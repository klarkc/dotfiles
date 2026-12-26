#!/usr/bin/env python3
"""Exercise only the existing model selector, with synthetic provider data.

No server, real credentials, browser, account, or model request is used.
This proves local configuration selection, not Full Harness authentication.
"""
import copy
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

POLICY = Path(sys.argv.pop(1)).resolve()
SOURCE = Path(sys.argv.pop(1)).resolve()
PROVIDER = "opencode-chatgpt-web"
MODEL_KEY = "gpt-6.2-instant"
MODEL = f"{PROVIDER}/{MODEL_KEY}"
PACKAGE = "@opencode/ai/providers/openai/responses"
EXTRA_KEY = "gpt-6.2-extra-high"
EXTRA_MODEL = f"{PROVIDER}/{EXTRA_KEY}"
DENY_VLLM = {"action": "provider.use", "resource": "vllm", "effect": "deny"}


class InstantPolicyTest(unittest.TestCase):
    def setUp(self):
        self.root = tempfile.TemporaryDirectory()
        self.addCleanup(self.root.cleanup)
        self.path = Path(self.root.name) / "opencode.json"
        self.original = json.loads(SOURCE.read_text())
        self.data = copy.deepcopy(self.original)
        self.data.setdefault("providers", {})[PROVIDER] = {
            "name": "Synthetic Instant",
            "package": PACKAGE,
            "settings": {
                "baseURL": "http://127.0.0.1:17841/v1",
                "apiKey": "FIXTURE_ONLY",
                "explicitToolInventory": True,
            },
            "models": {MODEL_KEY: {"modelID": MODEL}},
        }
        self.marker = self.path.parent / ".llm-primary-mode"
        self.vllm_marker = self.path.parent / ".llm-web-mvp-provider.json"
        self.envdir = self.path.parent / "vllm"
        self.envdir.mkdir()
        (self.envdir / "fixture.env").write_text(
            "SERVED_MODEL_NAME=fixture\nDEFAULT_MAX_TOKENS=512\nMAX_MODEL_LEN=8192\nPORT=8000\n"
        )

    def save(self):
        self.path.write_text(json.dumps(self.data) + "\n")

    def run_policy(self, mode, *args):
        return subprocess.run(
            [sys.executable, str(POLICY), "--mode", mode, "--config-path", str(self.path),
             "--env-directory", str(self.envdir), *args],
            capture_output=True, text=True, timeout=10,
        )

    def assert_rejected(self):
        self.save()
        before = self.path.read_bytes()
        previous = self.marker.read_bytes() if self.marker.exists() else None
        proc = self.run_policy("instant")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(self.path.read_bytes(), before)
        self.assertEqual(self.marker.read_bytes() if self.marker.exists() else None, previous)

    def test_retired_anthropic_api_route_is_refused(self):
        self.save()
        proc = self.run_policy("claude")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(json.loads(self.path.read_text()), self.data)
        self.data["model"] = "anthropic/claude-opus-5-5"
        self.save()
        proc = self.run_policy("keep")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("claude-max", proc.stderr)
        self.assertEqual(json.loads(self.path.read_text())["model"], "anthropic/claude-opus-5-5")

    def test_claude_max_policy_and_keep(self):
        self.save()
        for mode in ("instant", "claude-max", "keep"):
            proc = self.run_policy(mode)
            self.assertEqual(proc.returncode, 0, proc.stderr)
        actual = json.loads(self.path.read_text())
        self.assertEqual(actual["model"], "claude-agent/opus")
        self.assertEqual(actual["small_model"], actual["model"])
        for name in ("build", "plan", "general", "explore", "summary", "title"):
            self.assertEqual(actual["agent"][name]["model"], actual["model"])
            self.assertEqual(actual["agent"][name]["variant"], "medium")
        self.assertNotIn(DENY_VLLM, actual.get("policies", []))
        self.marker.write_text("local\n")
        self.assertEqual(self.run_policy("keep").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["model"], "claude-agent/opus")

    def test_select_without_vllm(self):
        self.save()
        proc = self.run_policy("instant")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        actual = json.loads(self.path.read_text())
        self.assertEqual(actual["model"], MODEL)
        self.assertEqual(actual["small_model"], MODEL)
        self.assertEqual(self.marker.read_text().strip(), "instant")
        self.assertEqual(actual["providers"], self.data["providers"])
        self.assertEqual(actual["permission"], self.data["permission"])
        self.assertEqual(actual["mcp"], self.data["mcp"])
        self.assertEqual(actual["provider"], self.data["provider"])
        managed = {"build", "plan", "general", "explore", "title", "summary"}
        for name, agent in self.data["agent"].items():
            if name in managed:
                self.assertEqual(actual["agent"][name]["model"], MODEL)
            else:
                # compaction and unmanaged agents (e.g. zeroclaw) inherit the
                # session or global model, which the policy just set.
                self.assertNotIn("model", actual["agent"][name])
            for key in agent.keys() - {"model", "variant"}:
                self.assertEqual(actual["agent"][name][key], agent[key])

    def test_keep_after_vllm_restart(self):
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        proc = self.run_policy("keep", "--local-key", "fixture")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        actual = json.loads(self.path.read_text())
        self.assertEqual(actual["model"], MODEL)
        self.assertEqual(actual["small_model"], MODEL)
        self.assertEqual(actual["provider"]["vllm"]["models"]["fixture"]["limit"]["output"], 512)

    def test_stale_marker_never_selects_local(self):
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.marker.write_text("local\n")
        proc = self.run_policy("keep", "--local-key", "fixture")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(json.loads(self.path.read_text())["model"], MODEL)

    def test_missing_provider_does_not_fallback(self):
        self.data["providers"].pop(PROVIDER)
        self.assert_rejected()

    def test_disconnected_keep_does_not_fallback(self):
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.data = json.loads(self.path.read_text())
        self.data["providers"].pop(PROVIDER)
        self.save()
        before = self.path.read_bytes()
        self.assertNotEqual(self.run_policy("keep", "--local-key", "fixture").returncode, 0)
        self.assertEqual(self.path.read_bytes(), before)

    def test_no_explicit_inventory(self):
        self.data["providers"][PROVIDER]["settings"].pop("explicitToolInventory")
        self.assert_rejected()

    def test_other_model_catalog(self):
        self.data["providers"][PROVIDER]["models"]["another-model"] = {"modelID": "another-model"}
        self.assert_rejected()

    def test_wrong_model_identity(self):
        self.data["providers"][PROVIDER]["models"][MODEL_KEY]["modelID"] = "other"
        self.assert_rejected()

    def test_non_loopback_endpoint(self):
        self.data["providers"][PROVIDER]["settings"]["baseURL"] = "https://example.test/v1"
        self.assert_rejected()

    def test_wrong_package(self):
        self.data["providers"][PROVIDER]["package"] = "@example/provider"
        self.assert_rejected()

    def test_body_overrides_rejected(self):
        self.data["providers"][PROVIDER]["body"] = {"tools": []}
        self.assert_rejected()

    def test_native_agent_conflict(self):
        self.data["agents"] = {"build": {"model": "example/other"}}
        self.assert_rejected()

    def test_retired_extra_high_selection_rejected(self):
        self.data["providers"][PROVIDER]["models"][EXTRA_KEY] = {"modelID": EXTRA_MODEL}
        self.save()
        before = self.path.read_bytes()
        self.assertNotEqual(self.run_policy("extra-high").returncode, 0)
        self.assertEqual(self.path.read_bytes(), before)
        self.assertFalse(self.marker.exists())
        self.assert_rejected()

    def test_retired_extra_high_keep_fails_closed(self):
        self.data["model"] = EXTRA_MODEL
        self.marker.write_text("extra-high\n")
        self.save()
        before = self.path.read_bytes()
        self.assertNotEqual(self.run_policy("keep", "--local-key", "fixture").returncode, 0)
        self.assertEqual(self.path.read_bytes(), before)

    def test_effort_override_rejected(self):
        self.data["providers"][PROVIDER]["models"][MODEL_KEY]["body"] = {"reasoning": {"effort": "xhigh"}}
        self.assert_rejected()

    def test_web_mvp_disables_delegation_and_restores_missing_key(self):
        self.data.pop("experimental", None)
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        actual = json.loads(self.path.read_text())
        self.assertEqual(actual["experimental"], {"subagent_depth": 0})
        marker = self.path.parent / ".llm-web-mvp-delegation.json"
        self.assertTrue(marker.is_file())
        self.assertEqual(marker.stat().st_mode & 0o777, 0o600)
        self.assertEqual(self.run_policy("keep", "--local-key", "fixture").returncode, 0)
        self.assertEqual(self.run_policy("local", "--local-key", "fixture").returncode, 0)
        self.assertNotIn("experimental", json.loads(self.path.read_text()))
        self.assertFalse(marker.exists())

    def test_web_mvp_restores_existing_depth_and_preserves_other_options(self):
        self.data["experimental"] = {"subagent_depth": 3, "location_idle_timeout": "5 minutes"}
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["experimental"],
                         {"subagent_depth": 0, "location_idle_timeout": "5 minutes"})
        self.assertEqual(self.run_policy("full-gpt", "--local-key", "fixture").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["experimental"], self.data["experimental"])

    def test_web_mvp_refuses_conflicting_manual_depth_change(self):
        self.data["experimental"] = {"subagent_depth": 3}
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.data = json.loads(self.path.read_text())
        self.data["experimental"]["subagent_depth"] = 2
        self.save()
        before = self.path.read_bytes()
        result = self.run_policy("keep")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(before, self.path.read_bytes())
        result = self.run_policy("local", "--local-key", "fixture")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(before, self.path.read_bytes())

    def test_web_discovery_policy_reversible_across_restarts(self):
        self.data.pop("policies", None)
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["policies"], [DENY_VLLM])
        self.assertEqual(self.vllm_marker.stat().st_mode & 0o777, 0o600)
        for mode in ("keep", "instant", "keep"):
            self.assertEqual(self.run_policy(mode).returncode, 0)
            self.assertEqual(json.loads(self.path.read_text())["policies"], [DENY_VLLM])
        self.assertEqual(self.run_policy("local", "--local-key", "fixture").returncode, 0)
        self.assertNotIn("policies", json.loads(self.path.read_text()))
        self.assertFalse(self.vllm_marker.exists())

    def test_web_discovery_policy_preserves_existing_rules(self):
        rules = [{"action": "provider.use", "resource": "vllm", "effect": "allow"},
                 {"action": "provider.use", "resource": "example", "effect": "deny"}]
        self.data["policies"] = rules
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["policies"], [*rules, DENY_VLLM])
        self.assertEqual(self.run_policy("gpt", "--local-key", "fixture").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["policies"], rules)

    def test_existing_vllm_denial_is_never_removed(self):
        self.data["policies"] = [DENY_VLLM]
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.assertFalse(self.vllm_marker.exists())
        self.assertEqual(self.run_policy("local", "--local-key", "fixture").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["policies"], [DENY_VLLM])

    def test_web_discovery_policy_conflict_refuses_removal(self):
        self.save()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.data = json.loads(self.path.read_text())
        self.data["policies"].append({"action": "provider.use", "resource": "*", "effect": "deny"})
        self.save()
        before = self.path.read_bytes()
        marker = self.vllm_marker.read_bytes()
        self.assertNotEqual(self.run_policy("local", "--local-key", "fixture").returncode, 0)
        self.assertEqual(self.path.read_bytes(), before)
        self.assertEqual(self.vllm_marker.read_bytes(), marker)

    def test_web_discovery_policy_recovers_interrupted_config_replacement(self):
        self.save()
        before = self.path.read_bytes()
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.path.write_bytes(before)
        self.assertEqual(self.run_policy("instant").returncode, 0)
        self.assertEqual(json.loads(self.path.read_text())["policies"], [DENY_VLLM])
        self.assertEqual(self.run_policy("local", "--local-key", "fixture").returncode, 0)
        self.assertNotIn("policies", json.loads(self.path.read_text()))

    def test_explicit_native_gpt_and_keep(self):
        for model in ("openai/gpt-6.1-sol", "openai/gpt-6.2-sol", "openai/gpt-6.3-astra"):
            for mode in ("gpt", "full-gpt"):
                with self.subTest(model=model, mode=mode):
                    self.save()
                    result = self.run_policy(mode, "--local-key", "fixture", "--gpt-model", model)
                    self.assertEqual(result.returncode, 0, result.stderr)
                    result = self.run_policy("keep", "--local-key", "fixture")
                    self.assertEqual(result.returncode, 0, result.stderr)
                    actual = json.loads(self.path.read_text())
                    self.assertEqual(actual["model"], model)
                    self.assertEqual(actual["agent"]["build"]["model"], model)
                    self.assertEqual(actual["small_model"], "openai/gpt-6-luna" if mode == "full-gpt" else "vllm/fixture")
                    self.assertEqual(actual["providers"], self.data["providers"])

    def test_efficient_profile_without_vllm_and_restart(self):
        self.save()
        for mode, extra in (("gpt-efficient", ()), ("keep", ()), ("keep", ("--local-key", "fixture"))):
            result = self.run_policy(mode, *extra)
            self.assertEqual(result.returncode, 0, result.stderr)
        actual = json.loads(self.path.read_text())
        self.assertEqual(self.marker.read_text().strip(), "gpt-efficient")
        self.assertEqual(actual["model"], "openai/gpt-6.1-terra")
        self.assertEqual(actual["small_model"], "openai/gpt-6-luna")
        for name, model, variant in (
            ("build", "openai/gpt-6.1-terra", "medium"),
            ("plan", "openai/gpt-6.2-sol", "medium"),
            ("general", "openai/gpt-6-luna", "low"),
            ("explore", "openai/gpt-6-luna", "none"),
            ("summary", "openai/gpt-6-luna", "low"),
            ("title", "openai/gpt-6-luna", "none"),
        ):
            self.assertEqual(actual["agent"][name]["model"], model)
            self.assertEqual(actual["agent"][name]["variant"], variant)
        self.assertNotIn("model", actual["agent"]["compaction"])
        self.assertEqual(actual["agent"]["zeroclaw"], self.data["agent"]["zeroclaw"])
        result = self.run_policy("claude-max")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.marker.read_text().strip(), "claude-max")

    def test_default_efficient_profile_without_marker(self):
        self.data["model"] = "openai/gpt-6.1-terra"
        self.data["small_model"] = "openai/gpt-6-luna"
        self.data.setdefault("agent", {}).setdefault("plan", {})["model"] = "openai/gpt-6.2-sol"
        self.save()
        result = self.run_policy("keep")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.marker.read_text().strip(), "gpt-efficient")
        self.assertEqual(json.loads(self.path.read_text())["agent"]["build"]["model"], "openai/gpt-6.1-terra")

    def test_native_model_not_applied_to_web_policy(self):
        self.save()
        before = self.path.read_bytes()
        result = self.run_policy("instant", "--gpt-model", "openai/gpt-6.2-sol")
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(self.path.read_bytes(), before)

    def test_legacy_modes_still_work(self):
        for mode in ("local", "gpt", "full-gpt"):
            with self.subTest(mode=mode):
                self.save()
                result = self.run_policy(mode, "--local-key", "fixture")
                self.assertEqual(result.returncode, 0, result.stderr)
                actual = json.loads(self.path.read_text())
                self.assertNotEqual(actual["model"], MODEL)
                self.assertEqual(actual["providers"], self.data["providers"])
                self.assertEqual(actual["permission"], self.data["permission"])


if __name__ == "__main__":
    unittest.main()
