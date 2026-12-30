#!/usr/bin/env python3
"""Offline safety checks for the Vast emergency pilot lifecycle."""
import importlib.machinery
import importlib.util
import io
import json
import os
import subprocess
import sys
import contextlib
from pathlib import Path
import tempfile
import types
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
loader = importlib.machinery.SourceFileLoader("vast_emergency", str(ROOT / ".local/bin/vast-emergency"))
spec = importlib.util.spec_from_loader(loader.name, loader)
vast = importlib.util.module_from_spec(spec)
loader.exec_module(vast)


class LifecycleTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.state_dir = patch.object(vast, "STATE_DIR", self.temp.name)
        self.state_dir.start()
        self.addCleanup(self.state_dir.stop)
        self.state = {"id": 42, "label": "opencode-pilot-example"}

    @contextlib.contextmanager
    def qwen4(self):
        names = ("QWEN4", "IMAGE_UUID", "MODEL", "GPU_NAME", "MIN_VRAM_MIB",
                 "DISK_GB", "ONSTART", "LABEL_PREFIX", "TUNNEL_LOCAL_PORT",
                 "TUNNEL_UNIT", "STATE_DIR", "KNOWN_HOSTS", "FINGERPRINT_FILE", "MODEL_REF",
                 "QWEN4_CONTEXT", "MAX_FIRST_USEFUL_HOUR")
        with patch.multiple(vast, **{name: getattr(vast, name) for name in names}):
            vast.use_qwen4()
            yield

    def qwen4_offer(self, **changes):
        offer = {"id": 10, "gpu_name": "RTX PRO 5000", "gpu_ram": 48935,
                 "cpu_ram": 65536, "cuda_max_good": 13.2, "disk_space": 100, "inet_down": 10000,
                 "reliability": 0.99, "direct_port_count": 3, "cpu_arch": "amd64",
                 "num_gpus": 1, "rentable": True, "verification": "verified",
                 "search": {"totalHour": 0.7}, "internet_down_cost_per_tb": 1,
                 "internet_up_cost_per_tb": 1}
        offer.update(changes)
        return offer

    def test_qwen4_namespace_never_uses_default_state_or_tunnel(self):
        original = (vast.STATE_DIR, vast.TUNNEL_UNIT, vast.TUNNEL_LOCAL_PORT,
                    vast.KNOWN_HOSTS, vast.LABEL_PREFIX, vast.MODEL_REF)
        with self.qwen4():
            for new, old in zip((vast.STATE_DIR, vast.TUNNEL_UNIT, vast.TUNNEL_LOCAL_PORT,
                                 vast.KNOWN_HOSTS, vast.LABEL_PREFIX, vast.MODEL_REF), original):
                self.assertNotEqual(new, old)
            self.assertEqual(vast.MODEL_REF, "vast-emergency/qwen4")
            self.assertIn("--kv-cache-dtype nvfp4", vast.ONSTART)
            self.assertIn("--max-model-len 262144 --max-num-seqs 2", vast.ONSTART)
            self.assertIn("--revision " + vast.QWEN4_REVISION, vast.ONSTART)

    def test_qwen4_model_endpoint_is_separate_from_default(self):
        config = json.loads((ROOT / ".config/opencode/opencode.json").read_text())
        provider = config["providers"]["vast-emergency"]
        self.assertEqual(provider["settings"]["baseURL"], "http://127.0.0.1:18991/v1")
        model = provider["models"]["qwen4"]
        self.assertEqual(model["settings"]["baseURL"], "http://127.0.0.1:18992/v1")
        self.assertEqual(model["modelID"], vast.QWEN4_MODEL)
        self.assertEqual(model["limit"]["context"], 262144)
        self.assertNotIn("qwen4-256k", provider["models"])

    def test_long_context_restricts_gpu_and_sets_launch(self):
        with self.qwen4():
            pro = self.qwen4_offer()
            other = self.qwen4_offer(id=11, gpu_name="RTX 5090", gpu_ram=32768)
            self.assertEqual(vast.select_qwen4([other, pro]), [pro])
            self.assertIn("--max-model-len 262144", vast.launch_body("x")["onstart"])
            self.assertEqual(vast.MODEL_REF, "vast-emergency/qwen4")

    def test_wait_running_absent_fails(self):
        with patch.object(vast, "instance_detail", side_effect=ValueError("not found")), \
             patch.object(vast, "complete_listing", return_value=[]):
            with self.assertRaisesRegex(RuntimeError, "absent.*state retained"):
                vast.wait_running("key", 42)

    def test_wait_running_retries_if_listing_unavailable(self):
        detail = {"id": 42, "actual_status": "running",
                  "ssh_host": "example.org", "ssh_port": 22}
        with patch.object(vast, "instance_detail", side_effect=[ValueError(), detail]), \
             patch.object(vast, "complete_listing", side_effect=OSError()), \
             patch.object(vast.time, "sleep") as sleep:
            self.assertEqual(vast.wait_running("key", 42), detail)
            sleep.assert_called_once()

    def test_qwen4_endpoint_requires_matching_context(self):
        with self.qwen4(), patch.object(vast, "http_json", return_value={
                "data": [{"id": vast.QWEN4_MODEL, "max_model_len": 65536}]}):
            with self.assertRaisesRegex(RuntimeError, "context does not match"):
                vast.wait_endpoint()

    def test_download_progress_uses_pinned_ssh_and_formats_estimate(self):
        with self.qwen4(), patch.object(vast.subprocess, "run") as run:
            run.return_value.stdout = json.dumps({"bytes": int(vast.QWEN4_DOWNLOAD_BYTES / 2),
                                                 "incomplete": 3, "large_blobs": 4})
            amount = vast.download_progress("example.org", 22, "/identity", "/known")
            self.assertIn("approximately 50.0%", vast.format_download_progress(amount))
            self.assertIn("incomplete files: 3", vast.format_download_progress(amount))
            args = run.call_args.args[0]
            self.assertIn("StrictHostKeyChecking=yes", args)
            self.assertIn("UserKnownHostsFile=/known", args)
            self.assertIn("-F", args)
            self.assertEqual(run.call_args.kwargs["timeout"], 10)

    def test_download_progress_unavailable_is_not_readiness(self):
        with patch.object(vast.subprocess, "run", side_effect=OSError("offline")):
            amount = vast.download_progress("example.org", 22, "/identity", "/known")
            self.assertIsNone(amount)
            self.assertIn("unavailable", vast.format_download_progress(amount))
        with patch.object(vast.subprocess, "run") as run:
            run.return_value.stdout = "not-a-number"
            self.assertIsNone(vast.download_progress("example.org", 22, "/identity", "/known"))

    def test_cache_measurement_follows_and_deduplicates_shared_blobs(self):
        root = Path(self.temp.name)
        cache = root / "cache"
        cache.mkdir()
        blob = root / "shared-blob"
        blob.write_bytes(b"x" * 8192)
        (cache / ("a" * 64)).symlink_to(blob)
        (cache / ("b" * 64)).symlink_to(blob)
        (cache / "partial.incomplete").write_bytes(b"x" * 4096)
        (cache / "missing").symlink_to(root / "not-yet-present")
        output = subprocess.run([sys.executable, "-c", vast.cache_progress_script(str(cache))],
                                check=True, capture_output=True, text=True)
        sample = json.loads(output.stdout)
        self.assertEqual(sample["incomplete"], 1)
        self.assertEqual(sample["bytes"], blob.stat().st_blocks * 512
                         + (cache / "partial.incomplete").stat().st_blocks * 512)

    def test_download_progress_separates_download_from_readiness_stages(self):
        with self.qwen4():
            total = int(vast.QWEN4_DOWNLOAD_BYTES)
            for size, incomplete, stage in ((total // 2, 1, "downloading"),
                                            (total, 1, "downloading"),
                                            (total, 0, "weights cached")):
                with self.subTest(size=size, incomplete=incomplete):
                    sample = {"bytes": size, "incomplete": incomplete, "large_blobs": 11}
                    output = vast.format_download_progress(sample)
                    self.assertIn("incomplete files: %d" % incomplete, output)
                    self.assertIn("stage: " + stage, output)
                    self.assertIn("not a readiness check", output)
            sample = {"bytes": 0, "incomplete": 0, "large_blobs": 0}
            self.assertIn("stage: waiting for download or initialization",
                          vast.format_download_progress(sample))
        with patch.object(vast, "QWEN4", False):
            self.assertNotIn("stage:", vast.format_download_progress(
                {"bytes": 1024**3, "incomplete": 0, "large_blobs": 0}))

    def test_wait_endpoint_reports_progress_without_hiding_readiness(self):
        unavailable = OSError("not ready")
        model = {"data": [{"id": vast.MODEL}]}
        with patch.object(vast, "http_json", side_effect=[unavailable, model]), \
             patch.object(vast.time, "sleep"), contextlib.redirect_stdout(io.StringIO()) as out:
            sample = {"bytes": 1024**3, "incomplete": 1, "large_blobs": 2}
            vast.wait_endpoint(lambda: vast.format_download_progress(sample))
        self.assertIn("model blob cache: 1.00 GiB", out.getvalue())
        self.assertIn("not a readiness check", out.getvalue())

    def test_download_reporter_growth_elapsed_eta_and_cost(self):
        state = {"created": 3600, "hourly": .5, "first_hour_estimate": 3,
                 "transfer_estimate": .2}
        samples = [{"bytes": 1024**3, "incomplete": 3, "large_blobs": 2},
                   {"bytes": 2 * 1024**3, "incomplete": 2, "large_blobs": 3}]
        with self.qwen4(), patch.object(vast, "download_progress", side_effect=samples), \
             patch.object(vast.time, "monotonic", side_effect=[10, 20]), \
             patch.object(vast.time, "time", return_value=7200):
            reporter = vast.DownloadReporter("example.org", 22, "/identity", "/known", state)
            first = reporter()
            second = reporter()
        self.assertNotIn("cache growth", first)
        self.assertIn("elapsed since rental: 60.0 min", second)
        self.assertIn("observed cache growth: 102.40 MiB/s", second)
        self.assertIn("estimated remaining:", second)
        self.assertIn("estimated spend so far: $0.70", second)

    def test_qwen4_budget_gpu_and_priority_screen(self):
        with self.qwen4():
            pro = self.qwen4_offer()
            cheaper_5090 = self.qwen4_offer(id=11, gpu_name="RTX 5090", gpu_ram=32768,
                                            search={"totalHour": 0.3})
            rejected = [self.qwen4_offer(id=12, search={"totalHour": 0.95}),
                        self.qwen4_offer(id=13, cpu_ram=64000),
                        self.qwen4_offer(id=14, cuda_max_good=13.0),
                        self.qwen4_offer(id=15, gpu_name="RTX PRO 6000", gpu_ram=96000),
                        self.qwen4_offer(id=16, gpu_ram=True)]
            self.assertEqual([o["id"] for o in vast.select_qwen4(
                [cheaper_5090, *rejected, pro])], [10])
            self.assertEqual(vast.search_query()["allocated_storage"], 100)
            self.assertNotIn("inet_down", vast.search_query())

    def test_download_speed_is_required_for_both_offer_selectors(self):
        l40s = {"id": 1, "gpu_name": "L40S", "num_gpus": 1, "rentable": True,
                "verification": "verified", "reliability": .99,
                "gpu_ram": 46068, "disk_space": 80, "search": {"totalHour": 1},
                "internet_down_cost_per_tb": 1, "internet_up_cost_per_tb": 1}
        for bad in (None, 0, -1, True, "1000", float("nan"), float("inf")):
            with self.subTest(speed=bad):
                self.assertEqual(vast.select_l40s([dict(l40s, inet_down=bad)]), [])
                with self.qwen4():
                    self.assertEqual(vast.select_qwen4([self.qwen4_offer(inet_down=bad)]), [])
        self.assertEqual(vast.select_l40s([dict(l40s, inet_down=100)]),
                         [dict(l40s, inet_down=100)])
        with self.qwen4():
            slow = self.qwen4_offer(inet_down=100, search={"totalHour": .01})
            self.assertEqual(vast.select_qwen4([slow]), [slow])

    def test_first_useful_hour_includes_download_startup_usage_and_transfer(self):
        with self.qwen4():
            offer = self.qwen4_offer(inet_down=347.6, search={"totalHour": .5519},
                                     internet_down_cost_per_tb=2.8,
                                     internet_up_cost_per_tb=0)
            result = vast.offer_estimate(offer)
            self.assertAlmostEqual(result["download_hours"] * 60, 179.8, delta=.2)
            self.assertAlmostEqual(result["transfer"], .168)
            self.assertAlmostEqual(result["useful_hour"], 2.4657, places=3)
            self.assertEqual(vast.select_qwen4([offer]), [])
            with patch.object(vast, "MAX_FIRST_USEFUL_HOUR", 2.50):
                self.assertEqual(vast.select_qwen4([offer]), [offer])
                self.assertEqual(vast.search_query()["dph_total"], {"lte": 2.50})

    def test_spend_report_does_not_count_future_useful_hour(self):
        state = {"created": 3600, "hourly": .5, "first_hour_estimate": 3,
                 "transfer_estimate": .2}
        self.assertEqual(vast.spend_report(state, now=7200), (1, .7))
        del state["transfer_estimate"]
        self.assertEqual(vast.spend_report(state, now=7200), (1, 3))

    def test_l40s_rank_uses_first_useful_hour_not_hourly_rate(self):
        base = {"id": 1, "gpu_name": "L40S", "num_gpus": 1, "rentable": True,
                "verification": "verified", "reliability": .99, "gpu_ram": 46068,
                "disk_space": 80, "internet_down_cost_per_tb": 1,
                "internet_up_cost_per_tb": 1}
        slow = dict(base, inet_down=100, search={"totalHour": .4})
        fast = dict(base, id=2, inet_down=10000, search={"totalHour": .6})
        self.assertEqual(vast.select_l40s([slow, fast]), [fast])
        with patch.object(vast, "MAX_FIRST_USEFUL_HOUR", .1):
            self.assertEqual(vast.select_l40s([slow, fast]), [])

    def test_budget_argument_is_validated_and_applied(self):
        for value in ("0", "-1", "nan", "inf", "abc"):
            with self.subTest(value=value), contextlib.redirect_stderr(io.StringIO()), \
                 self.assertRaises(SystemExit):
                vast.main(["check", "--qwen4", "--max-first-hour", value])
        with self.qwen4(), patch.object(vast, "cmd_check") as check:
            vast.main(["check", "--qwen4", "--max-first-hour", "2.5"])
            self.assertEqual(vast.MAX_FIRST_USEFUL_HOUR, 2.5)
            check.assert_called_once()
        with patch.object(vast, "MAX_FIRST_USEFUL_HOUR", None), \
             patch.object(vast, "cmd_check") as check:
            vast.main(["check", "--max-first-hour", "3"])
            self.assertEqual(vast.MAX_FIRST_USEFUL_HOUR, 3)
            check.assert_called_once()
        with self.qwen4(), patch.object(vast, "STATE_DIR", self.temp.name), \
             patch.object(vast, "cmd_up") as up:
            with patch.object(vast, "use_qwen4"):
                vast.main(["up", "--qwen4", "--max-first-hour", "2.75"])
            self.assertEqual(vast.MAX_FIRST_USEFUL_HOUR, 2.75)
            up.assert_called_once()

    def test_create_and_reconcile_preserve_transfer_estimate(self):
        identity = os.path.join(self.temp.name, "identity")
        Path(identity).touch()
        body = vast.launch_body(self.state["label"])
        with patch.object(vast, "api", return_value={"success": True, "new_contract": 42}):
            vast.create_once("key", 99, body, 3, .5, identity, .2)
        self.assertEqual(vast.read_state()["transfer_estimate"], .2)
        os.unlink(vast.state_path("instance.json"))
        with patch.object(vast, "reconcile_launch", return_value={
                "status": "found", "id": 42, "label": self.state["label"]}):
            self.assertEqual(vast.existing_state("key")["transfer_estimate"], .2)

    def test_qwen4_unsupported_gpu_fails_closed(self):
        with self.qwen4():
            state = {"id": 42, "label": "opencode-qwen4-example"}
            detail = dict(state, gpu_name="RTX PRO 6000", num_gpus=1, gpu_ram=96000,
                          image_uuid=vast.IMAGE_UUID, image_runtype=vast.IMAGE_RUNTYPE,
                          onstart=vast.ONSTART, inet_down=1000)
            with self.assertRaisesRegex(ValueError, "incompatible"):
                vast.compatible(detail, state)

    def test_qwen4_over_budget_never_rents(self):
        with self.qwen4(), \
             patch.object(vast, "STATE_DIR", self.temp.name), \
             patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "existing_state", return_value=None), \
             patch.object(vast, "api", return_value={"offers": [
                 self.qwen4_offer(search={"totalHour": 0.95})]}), \
             patch.object(vast, "create_once") as create:
            with self.assertRaisesRegex(ValueError, "nothing rented"):
                vast.cmd_up(None)
            create.assert_not_called()

    def test_qwen4_resumes_without_creating_or_touching_default_tunnel(self):
        with self.qwen4(), patch.object(vast, "STATE_DIR", self.temp.name):
            identity = os.path.join(self.temp.name, "identity")
            Path(identity).touch()
            state = {"id": 42, "label": "opencode-qwen4-example", "identity": identity}
            detail = dict(state, gpu_name="RTX PRO 5000", num_gpus=1, gpu_ram=48935,
                          image_uuid=vast.IMAGE_UUID, image_runtype=vast.IMAGE_RUNTYPE,
                          onstart=vast.ONSTART, ssh_host="example.org", ssh_port=22, inet_down=1000)
            with patch.object(vast, "require_key", return_value="key"), \
                 patch.object(vast, "existing_state", return_value=state), \
                 patch.object(vast, "api") as api, \
                 patch.object(vast, "wait_running", return_value=detail), \
                 patch.object(vast, "recover_pinned_host_key", return_value="/known"), \
                 patch.object(vast, "start_tunnel") as tunnel, \
                 patch.object(vast, "wait_endpoint"), \
                 patch.object(vast, "validate_inference"):
                vast.cmd_up(None)
                api.assert_not_called()
                tunnel.assert_called_once()
                self.assertEqual(vast.TUNNEL_UNIT, "vast-emergency-qwen4-tunnel.service")

    def test_qwen4_down_only_stops_qwen4_unit(self):
        with self.qwen4(), patch.object(vast, "STATE_DIR", self.temp.name):
            state = {"id": 42, "label": "opencode-qwen4-example"}
            vast.write_state(state)
            with patch.object(vast, "require_key", return_value="key"), \
                 patch.object(vast, "complete_listing", return_value=[]), \
                 patch.object(vast, "stop_units") as stop:
                vast.cmd_down(None)
                stop.assert_called_once_with(["vast-emergency-qwen4-tunnel.service"])

    def test_uncertain_create_blocks_duplicate(self):
        identity = os.path.join(self.temp.name, "identity")
        Path(identity).touch()
        with patch.object(vast, "api", side_effect=OSError("unknown")) as api:
            with self.assertRaises(OSError):
                vast.create_once("key", 99, vast.launch_body(self.state["label"]), 1.0, .5, identity)
            with self.assertRaises(RuntimeError):
                vast.create_once("key", 99, vast.launch_body(self.state["label"]), 1.0, .5, identity)
            self.assertEqual(api.call_count, 1)
        self.assertTrue(Path(vast.state_path("launch-intent.json")).exists())

    def test_create_uses_documented_endpoint_and_persists_contract(self):
        identity = os.path.join(self.temp.name, "identity")
        Path(identity).touch()
        body = vast.launch_body(self.state["label"])
        self.assertEqual(body["image"], vast.IMAGE_UUID)
        self.assertEqual(body["disk"], 80)
        self.assertEqual(body["runtype"], "ssh")
        self.assertNotIn("price", body)
        with patch.object(vast, "api", return_value={"success": True, "new_contract": 42}) as api:
            vast.create_once("key", 99, body, 1.0, .5, identity)
            api.assert_called_once_with("key", "PUT", "/asks/99/", body)
        self.assertEqual(vast.read_state()["id"], 42)

    def test_create_missing_contract_keeps_intent_without_state(self):
        identity = os.path.join(self.temp.name, "identity")
        Path(identity).touch()
        with patch.object(vast, "api", return_value={"success": True}):
            with self.assertRaisesRegex(ValueError, "reconcile"):
                vast.create_once("key", 99, vast.launch_body(self.state["label"]), 1.0, .5, identity)
        self.assertIsNone(vast.read_state())
        self.assertTrue(Path(vast.state_path("launch-intent.json")).exists())

    def test_unknown_launch_is_not_replaced(self):
        vast.write_launch_intent({"label": self.state["label"], "status": "requesting"})
        with patch.object(vast, "reconcile_launch", return_value={"status": "unknown"}):
            with self.assertRaisesRegex(ValueError, "unknown"):
                vast.existing_state("key")

    def test_conflicting_launch_record_blocks_existing_state(self):
        vast.write_state(self.state)
        vast.write_launch_intent({"label": "opencode-pilot-other"})
        with self.assertRaisesRegex(ValueError, "conflicting"):
            vast.existing_state("key")

    def test_conflicting_active_label_blocks_existing_state(self):
        vast.write_state(self.state)
        Path(vast.state_path("active-label")).write_text("opencode-pilot-other")
        with self.assertRaisesRegex(ValueError, "conflicting"):
            vast.existing_state("key")

    def test_up_reuses_compatible_state_without_renting(self):
        identity = os.path.join(self.temp.name, "identity")
        Path(identity).touch()
        state = dict(self.state, identity=identity)
        detail = dict(state, gpu_name=vast.GPU_NAME, num_gpus=1, gpu_ram=46068,
                      image_uuid=vast.IMAGE_UUID, image_runtype=vast.IMAGE_RUNTYPE,
                      onstart=vast.ONSTART, ssh_host="example.org", ssh_port=22, inet_down=1000)
        vast.write_state(state)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "api") as api, \
             patch.object(vast, "wait_running", return_value=detail), \
             patch.object(vast, "recover_pinned_host_key", return_value="/known"), \
             patch.object(vast, "start_tunnel") as tunnel, \
             patch.object(vast, "wait_endpoint"), patch.object(vast, "validate_inference") as infer:
            vast.cmd_up(None)
            api.assert_not_called()
            tunnel.assert_called_once()
            infer.assert_called_once()

    def test_down_waits_for_confirmed_absence(self):
        vast.write_state(self.state)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "complete_listing", side_effect=[[self.state], [self.state], []]), \
             patch.object(vast, "instance_detail", return_value=self.state), \
             patch.object(vast, "api", return_value={"success": True}) as api, \
             patch.object(vast, "stop_units") as stop, \
             patch.object(vast, "unit_state", return_value="inactive"), \
             patch.object(vast.time, "sleep"):
            vast.cmd_down(None)
            api.assert_called_once()
            stop.assert_called_once()
        self.assertFalse(Path(vast.state_path("instance.json")).exists())

    def test_down_retains_state_when_absence_unknown(self):
        vast.write_state(self.state)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "complete_listing", side_effect=[[self.state], OSError("offline")]), \
             patch.object(vast, "instance_detail", return_value=self.state), \
             patch.object(vast, "api", return_value={"success": True}), \
             patch.object(vast, "stop_units") as stop:
            with self.assertRaises(OSError):
                vast.cmd_down(None)
            stop.assert_not_called()
        self.assertTrue(Path(vast.state_path("instance.json")).exists())

    def test_down_refuses_label_mismatch(self):
        vast.write_state(self.state)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "complete_listing", return_value=[{"id": 42, "label": "other"}]), \
             patch.object(vast, "api") as api:
            with self.assertRaisesRegex(ValueError, "mismatch"):
                vast.cmd_down(None)
            api.assert_not_called()

    def test_down_preserves_receipt_when_tunnel_stop_fails(self):
        vast.write_state(self.state)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "complete_listing", return_value=[]), \
             patch.object(vast, "stop_units", side_effect=OSError("manager unavailable")):
            with self.assertRaises(OSError):
                vast.cmd_down(None)
        self.assertTrue(Path(vast.state_path("instance.json")).exists())

    def test_down_preserves_receipt_if_cleanup_interrupted(self):
        vast.write_state(self.state)
        Path(vast.state_path("active-label")).write_text(self.state["label"])
        original = os.unlink

        def unlink(path):
            if path.endswith("active-label"):
                raise OSError("cleanup interrupted")
            return original(path)

        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "complete_listing", return_value=[]), \
             patch.object(vast, "stop_units"), patch.object(vast.os, "unlink", side_effect=unlink):
            with self.assertRaises(OSError):
                vast.cmd_down(None)
        self.assertTrue(Path(vast.state_path("instance.json")).exists())

    def test_down_rejects_same_label_on_different_instance(self):
        vast.write_state(self.state)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "complete_listing", return_value=[{"id": 43, "label": self.state["label"]}]), \
             patch.object(vast, "api") as api, patch.object(vast, "stop_units") as stop:
            with self.assertRaisesRegex(ValueError, "another instance"):
                vast.cmd_down(None)
            api.assert_not_called()
            stop.assert_not_called()

    def test_incomplete_or_invalid_listing_never_confirms_absence(self):
        for data in ({"success": True, "instances": [], "next_token": "more"},
                     {"success": True, "instances": [self.state] * 25},
                     {"success": True, "instances": [None]},
                     {"success": True, "instances": [{"id": 42}]},
                     {"success": False, "instances": []}):
            with self.subTest(data=data), \
                 patch.object(vast.urllib.request, "urlopen",
                              return_value=io.BytesIO(json.dumps(data).encode())):
                with self.assertRaisesRegex(ValueError, "listing"):
                    vast.complete_listing("key")

    def test_unavailable_systemd_is_not_treated_as_stopped(self):
        with patch.object(vast.subprocess, "run", side_effect=OSError("unavailable")):
            with self.assertRaises(OSError):
                vast.stop_units([vast.TUNNEL_UNIT])

    def test_stop_rejects_ambiguous_unit_state(self):
        with patch.object(vast.subprocess, "run") as run:
            run.return_value.stdout = "LoadState=not-found\n"
            with self.assertRaisesRegex(ValueError, "could not verify"):
                vast.stop_units([vast.TUNNEL_UNIT])

    def test_first_host_key_is_automatically_pinned_without_prompt(self):
        with patch.dict(os.environ, {"XDG_RUNTIME_DIR": self.temp.name}), \
             patch.object(vast.subprocess, "run") as run, \
             patch("builtins.input", side_effect=AssertionError("unexpected prompt")):
            run.side_effect = [
                unittest.mock.Mock(stdout="[example.org]:22 ssh-ed25519 AAAA\n"),
                unittest.mock.Mock(stdout="256 SHA256:test host (ED25519)\n"),
            ]
            known = vast.accept_host_key("example.org", 22)
        self.assertEqual(Path(known).read_text(), "[example.org]:22 ssh-ed25519 AAAA\n")
        self.assertEqual(Path(known).stat().st_mode & 0o777, 0o600)

    def test_pinned_key_is_bound_to_label_and_strictly_checked(self):
        known = Path(self.temp.name, "first-key")
        known.write_text("[example.org]:22 ssh-ed25519 AAAA\n")
        vast.store_pinned_host_key(self.state["label"], str(known))
        with patch.dict(os.environ, {"XDG_RUNTIME_DIR": self.temp.name}):
            with self.assertRaisesRegex(ValueError, "mismatched"):
                vast.recover_pinned_host_key("opencode-pilot-other")
            restored = vast.recover_pinned_host_key(self.state["label"])
        self.assertEqual(Path(restored).read_text(), known.read_text())
        with patch.object(vast, "stop_units"), patch.object(vast.subprocess, "run") as run:
            vast.start_tunnel("example.org", 22, "/identity", restored)
            command = run.call_args_list[0].args[0]
            self.assertIn("StrictHostKeyChecking=yes", command)
            self.assertIn("UserKnownHostsFile=" + restored, command)

    def test_accept_change_never_rents_a_new_instance(self):
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "existing_state", return_value=None), \
             patch.object(vast, "create_once") as create:
            with self.assertRaisesRegex(ValueError, "refusing to rent"):
                vast.cmd_up(types.SimpleNamespace(accept_host_key_change=True))
            create.assert_not_called()

    def test_accept_change_requires_existing_pin_and_replaces_only_when_explicit(self):
        identity = os.path.join(self.temp.name, "identity")
        Path(identity).touch()
        state = dict(self.state, identity=identity)
        detail = dict(state, gpu_name=vast.GPU_NAME, num_gpus=1, gpu_ram=46068,
                      image_uuid=vast.IMAGE_UUID, image_runtype=vast.IMAGE_RUNTYPE,
                      onstart=vast.ONSTART, ssh_host="example.org", ssh_port=22, inet_down=1000)
        with patch.object(vast, "require_key", return_value="key"), \
             patch.object(vast, "existing_state", return_value=state), \
             patch.object(vast, "wait_running", return_value=detail), \
             patch.object(vast, "recover_pinned_host_key") as recover, \
             patch.object(vast, "accept_host_key", return_value="/new") as accept, \
             patch.object(vast, "store_pinned_host_key") as store, \
             patch.object(vast, "start_tunnel"), \
             patch.object(vast, "wait_endpoint"), patch.object(vast, "validate_inference"):
            recover.side_effect = FileNotFoundError
            with self.assertRaisesRegex(ValueError, "no pinned host key"):
                vast.cmd_up(types.SimpleNamespace(accept_host_key_change=True))
            accept.assert_not_called()
            recover.side_effect = None
            recover.return_value = "/old"
            vast.cmd_up(types.SimpleNamespace(accept_host_key_change=False))
            accept.assert_not_called()
            vast.cmd_up(types.SimpleNamespace(accept_host_key_change=True))
            accept.assert_called_once_with("example.org", 22, replacing=True)
            store.assert_called_once_with(state["label"], "/new")

    def test_host_key_wait_retries_unavailable_ssh(self):
        failure = vast.subprocess.CalledProcessError(1, ["ssh-keyscan"])
        success = unittest.mock.Mock(stdout="[example.org]:22 ssh-ed25519 AAAA\n")
        with patch.object(vast.subprocess, "run", side_effect=[failure, success]) as run, \
             patch.object(vast.time, "sleep") as sleep:
            self.assertEqual(vast.wait_host_key("example.org", 22),
                             ["[example.org]:22 ssh-ed25519 AAAA"])
        self.assertEqual(run.call_count, 2)
        sleep.assert_called_once()

    def test_wait_running_fails_early_if_provider_stopped_instance(self):
        detail = {"actual_status": "loading", "cur_state": "stopped",
                  "intended_status": "stopped", "status_msg": "provider error"}
        with patch.object(vast, "instance_detail", return_value=detail), \
             patch.object(vast.time, "sleep") as sleep:
            with self.assertRaisesRegex(RuntimeError, "recorded instance stopped"):
                vast.wait_running("key", 42)
            sleep.assert_not_called()

    def test_host_key_wait_times_out_without_trusting_or_replacing(self):
        failure = vast.subprocess.CalledProcessError(1, ["ssh-keyscan"])
        with patch.object(vast.subprocess, "run", side_effect=failure), \
             patch.object(vast.time, "monotonic", side_effect=[0, 20]), \
             patch.object(vast.time, "sleep") as sleep:
            with self.assertRaisesRegex(TimeoutError, "instance remains rented"):
                vast.wait_host_key("example.org", 22, timeout_s=10)
        sleep.assert_not_called()
        self.assertFalse(Path(self.temp.name, vast.KNOWN_HOSTS).exists())

    def test_invalid_numeric_offer_is_not_selected(self):
        offer = {"id": 1, "gpu_name": "L40S", "num_gpus": 1, "rentable": True,
                 "verification": "verified", "reliability": float("nan"),
                 "gpu_ram": 46068, "disk_space": 80, "inet_down": 1000, "search": {"totalHour": 1},
                 "internet_down_cost_per_tb": 1, "internet_up_cost_per_tb": 1}
        self.assertEqual(vast.select_l40s([offer]), [])
        offer["reliability"] = 1.0
        offer["internet_down_cost_per_tb"] = "invalid"
        self.assertEqual(vast.select_l40s([offer]), [])

    def test_offer_requires_80gb_and_query_prices_80gb(self):
        offer = {"id": 1, "gpu_name": "L40S", "num_gpus": 1, "rentable": True,
                 "verification": "verified", "reliability": .99,
                 "gpu_ram": 46068, "disk_space": 79, "inet_down": 1000, "search": {"totalHour": 1},
                 "internet_down_cost_per_tb": 1, "internet_up_cost_per_tb": 1}
        self.assertEqual(vast.select_l40s([offer]), [])
        offer["disk_space"] = 80
        self.assertEqual(vast.select_l40s([offer]), [offer])
        self.assertEqual(vast.search_query()["allocated_storage"], 80)
        self.assertEqual(vast.search_query()["disk_space"], {"gte": 80})

    def test_compatibility_does_not_allow_smaller_context(self):
        detail = dict(self.state, gpu_name=vast.GPU_NAME, num_gpus=1, gpu_ram=46068,
                      image_uuid=vast.IMAGE_UUID, image_runtype=vast.IMAGE_RUNTYPE,
                      onstart=vast.ONSTART, inet_down=1000)
        vast.compatible(detail, self.state)
        detail["onstart"] = detail["onstart"].replace("65536", "32768")
        with self.assertRaisesRegex(ValueError, "incompatible"):
            vast.compatible(detail, self.state)

    def test_recorded_instance_does_not_require_network_speed(self):
        detail = dict(self.state, gpu_name=vast.GPU_NAME, num_gpus=1, gpu_ram=46068,
                      image_uuid=vast.IMAGE_UUID, image_runtype=vast.IMAGE_RUNTYPE,
                      onstart=vast.ONSTART, inet_down=999)
        vast.compatible(detail, self.state)
        detail.pop("inet_down")
        vast.compatible(detail, self.state)

    def test_inference_uses_archived_opencode_and_checks_output(self):
        with patch.object(vast.subprocess, "run") as run:
            run.return_value.stdout = "READY\n"
            vast.validate_inference()
            self.assertEqual(run.call_args.args[0][:5],
                             ["opencode", "run", "--archived", "-m", "vast-emergency/qwen"])
            run.return_value.stdout = "ALREADY"
            with self.assertRaises(ValueError):
                vast.validate_inference()


if __name__ == "__main__":
    unittest.main()
