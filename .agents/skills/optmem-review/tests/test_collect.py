#!/usr/bin/env python3
"""Synthetic collector tests; no real session data or credentials."""
import json
import os
from pathlib import Path
import sqlite3
import subprocess
import sys
import tempfile
import unittest
import zipfile

SCRIPTS = Path(__file__).resolve().parents[1] / "scripts"
COLLECT = SCRIPTS / "collect.py"
LEDGER = SCRIPTS / "ledger.py"


def build_opencode_db(path, sessions, messages, parts):
    db = sqlite3.connect(path)
    db.executescript("""
        CREATE TABLE session_v2 (id TEXT PRIMARY KEY, parent_id TEXT);
        CREATE TABLE session_message (id TEXT PRIMARY KEY, session_id TEXT,
                                      seq INTEGER, data TEXT);
        CREATE TABLE session_part (message_id TEXT, ordinal INTEGER,
                                   type TEXT, call_id TEXT, data TEXT);
    """)
    db.executemany("INSERT INTO session_v2 VALUES (?, ?)", sessions)
    db.executemany("INSERT INTO session_message VALUES (?, ?, ?, ?)",
                   messages)
    db.executemany("INSERT INTO session_part VALUES (?, ?, ?, ?, ?)", parts)
    db.commit()
    db.close()


def build_zeroclaw_db(path, sessions, messages, calls):
    db = sqlite3.connect(path)
    db.executescript("""
        CREATE TABLE acp_sessions (id INTEGER PRIMARY KEY, session_uuid TEXT);
        CREATE TABLE acp_messages (id TEXT PRIMARY KEY, session_id INTEGER,
                                   content TEXT, reasoning_content TEXT,
                                   created_at TEXT);
        CREATE TABLE acp_tool_calls (id INTEGER PRIMARY KEY,
                                     message_id TEXT, tool_name TEXT,
                                     event_kind TEXT, payload TEXT,
                                     outcome TEXT);
    """)
    db.executemany("INSERT INTO acp_sessions VALUES (?, ?)", sessions)
    db.executemany("INSERT INTO acp_messages VALUES (?, ?, ?, ?, ?)",
                   messages)
    db.executemany("INSERT INTO acp_tool_calls VALUES (?, ?, ?, ?, ?, ?)",
                   calls)
    db.commit()
    db.close()


def make_zip(path, members):
    with zipfile.ZipFile(path, "w") as archive:
        for name, content in members.items():
            archive.writestr(name, content)


class CollectTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.root = Path(self.temp.name)
        self.env = {**os.environ, "XDG_STATE_HOME": str(self.root / "state")}
        self.oc_db = self.root / "opencode.db"
        self.zc_db = self.root / "zeroclaw.db"
        self.exports = self.root / "exports"
        self.exports.mkdir()
        self.out = self.root / "inventory.json"
        self.report = self.root / "coverage.json"

    def tearDown(self):
        self.temp.cleanup()

    def run_collect(self, ok=True):
        result = subprocess.run(
            [sys.executable, "-B", str(COLLECT),
             "--opencode-db", str(self.oc_db),
             "--zeroclaw-db", str(self.zc_db),
             "--chatgpt-dir", str(self.exports),
             "--output", str(self.out),
             "--coverage-report", str(self.report)],
            env=self.env, capture_output=True, text=True, check=False)
        self.assertEqual(result.returncode == 0, ok, result.stderr)
        inventory = json.loads(self.out.read_text())
        report = json.loads(self.report.read_text())
        return inventory, report

    def run_ledger(self, *args, ok=True):
        result = subprocess.run(
            [sys.executable, "-B", str(LEDGER), *args],
            env=self.env, capture_output=True, text=True, check=False)
        self.assertEqual(result.returncode == 0, ok, result.stderr)
        return result.stdout

    def pending(self, inventory):
        path = self.root / "pending-input.json"
        path.write_text(json.dumps(inventory))
        return json.loads(self.run_ledger("pending", "--inventory",
                                          str(path)))

    def fixture(self):
        """Whole synthetic history: 2 OpenCode sessions, ZeroClaw, exports."""
        build_opencode_db(
            self.oc_db,
            sessions=[("ses_root", None), ("ses_child", "ses_root")],
            messages=[
                ("msg_u1", "ses_root", 0,
                 json.dumps({"role": "user", "content": "hello"})),
                ("msg_a1", "ses_root", 1,
                 json.dumps({"role": "assistant", "content": "hi"})),
                ("msg_c1", "ses_child", 0,
                 json.dumps({"role": "assistant", "content": "sub"})),
            ],
            parts=[("msg_a1", 0, "tool", "call_1",
                    json.dumps({"output": "ok"}))],
        )
        build_zeroclaw_db(
            self.zc_db,
            sessions=[(1, "zc_sess_alpha")],
            messages=[
                ("zc_m1", 1, "zero question", None, "2026-01-01"),
                ("zc_m2", 1, None, "zero reasoning", "2026-01-02"),
            ],
            calls=[(1, "zc_m2", "optmem_search", "result",
                    json.dumps({"hits": 0}), "ok")],
        )
        make_zip(self.exports / "2026-01-01_first-export.zip",
                 {"conversation.md": "# first\ncontent one"})
        make_zip(self.exports / "2026-01-02_second-export.zip",
                 {"a.md": "# second", "b.md": "# more"})
        (self.exports / "2026-01-03_standalone.md").write_text("standalone")

    def test_first_run_discovers_whole_history(self):
        self.fixture()
        inventory, report = self.run_collect()
        sources = sorted({item["source"] for item in inventory})
        self.assertEqual(sources, ["chatgpt", "opencode", "zeroclaw"])
        self.assertEqual(len(self.pending(inventory)), len(inventory))
        stats = report["sources"]
        self.assertEqual(stats["opencode"]["discovered"], 3)
        self.assertEqual(stats["zeroclaw"]["discovered"], 2)
        self.assertEqual(stats["chatgpt"]["discovered"], 4)
        self.assertEqual(stats["opencode"]["status"], "ok")
        self.assertEqual(report["acp_links_to_opencode"], 0)

    def test_rerun_without_news_does_not_duplicate(self):
        self.fixture()
        first, _ = self.run_collect()
        second, _ = self.run_collect()
        self.assertEqual(first, second)
        keys = [json.dumps([i["source"], i["item"], i["revision"]])
                for i in first]
        self.assertEqual(len(keys), len(set(keys)))

    def test_new_message_old_session_and_old_conversation_new_export(self):
        self.fixture()
        self.run_collect()
        db = sqlite3.connect(self.oc_db)
        db.execute(
            "INSERT INTO session_message VALUES (?, ?, ?, ?)",
            ("msg_u2", "ses_root", 2,
             json.dumps({"role": "user", "content": "later question"})))
        db.commit()
        db.close()
        make_zip(self.exports / "2025-12-20_old-backfill.zip",
                 {"old.md": "# old conversation"})
        inventory, report = self.run_collect()
        items = {(i["source"], i["item"]) for i in inventory}
        self.assertIn(("opencode", "ses_root/msg_u2"), items)
        self.assertIn(("chatgpt", "2025-12-20_old-backfill/old.md"), items)
        self.assertEqual(report["sources"]["opencode"]["discovered"], 4)

    def test_revision_tracks_content_and_tool_outcomes(self):
        self.fixture()
        before = {(i["source"], i["item"]): i["revision"]
                  for i in self.run_collect()[0]}
        db = sqlite3.connect(self.oc_db)
        db.execute(
            "UPDATE session_message SET data = ? WHERE id = ?",
            (json.dumps({"role": "assistant", "content": "hi, changed"}),
             "msg_a1"))
        db.execute(
            "UPDATE session_part SET data = ? WHERE call_id = ?",
            (json.dumps({"output": "error"}), "call_1"))
        db.commit()
        db.close()
        after = {(i["source"], i["item"]): i["revision"]
                 for i in self.run_collect()[0]}
        self.assertNotEqual(before[("opencode", "ses_root/msg_a1")],
                            after[("opencode", "ses_root/msg_a1")])
        self.assertEqual(before[("opencode", "ses_root/msg_u1")],
                         after[("opencode", "ses_root/msg_u1")])

    def test_volatile_fields_do_not_change_revision(self):
        build_opencode_db(
            self.oc_db,
            sessions=[("ses_a", None)],
            messages=[("msg_v1", "ses_a", 0, json.dumps({
                "role": "user", "content": "stable",
                "time": {"created": 1}, "cost": 0,
                "tokens": {"input": 1}}))],
            parts=[],
        )
        first = self.run_collect()[0]
        db = sqlite3.connect(self.oc_db)
        db.execute(
            "UPDATE session_message SET data = ? WHERE id = ?",
            (json.dumps({
                "role": "user", "content": "stable",
                "time": {"created": 2}, "cost": 1.5,
                "tokens": {"input": 9}}), "msg_v1"))
        db.commit()
        db.close()
        second = self.run_collect()[0]
        self.assertEqual(first, second)

    def test_unavailable_sources_are_reported_not_silent(self):
        build_opencode_db(self.oc_db, [], [], [])
        self.zc_db.touch()  # empty file: invalid database
        inventory, report = self.run_collect()
        self.assertEqual(inventory, [])
        self.assertTrue(report["sources"]["zeroclaw"]["status"]
                        .startswith("unavailable"))
        self.assertEqual(report["sources"]["zeroclaw"]["discovered"], 0)
        missing = self.root / "missing-exports"
        result = subprocess.run(
            [sys.executable, "-B", str(COLLECT),
             "--opencode-db", str(self.oc_db),
             "--zeroclaw-db", str(self.zc_db),
             "--chatgpt-dir", str(missing),
             "--output", str(self.out)],
            env=self.env, capture_output=True, text=True, check=False)
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_acp_duplicate_is_counted_once(self):
        build_opencode_db(
            self.oc_db,
            sessions=[("ses_shared", None)],
            messages=[("msg_s1", "ses_shared", 0,
                       json.dumps({"role": "user", "content": "shared"}))],
            parts=[],
        )
        build_zeroclaw_db(
            self.zc_db,
            sessions=[(1, "ses_shared"), (2, "zc_only")],
            messages=[("zc_dup", 1, "duplicate", None, "2026-01-01"),
                      ("zc_own", 2, "zero only", None, "2026-01-01")],
            calls=[],
        )
        inventory, report = self.run_collect()
        items = {(i["source"], i["item"]) for i in inventory}
        self.assertNotIn(("zeroclaw", "ses_shared/zc_dup"), items)
        self.assertIn(("zeroclaw", "zc_only/zc_own"), items)
        self.assertEqual(report["acp_links_to_opencode"], 1)

    def test_unreadable_and_contentless_exports_stay_pending(self):
        (self.exports / "corrupt.zip").write_bytes(b"not a zip at all")
        make_zip(self.exports / "no-markdown.zip", {"photo.bin": b"\x00"})
        inventory, report = self.run_collect()
        items = {i["item"] for i in inventory}
        self.assertIn("corrupt", items)
        self.assertIn("no-markdown", items)
        notes = " ".join(report["notes"])
        self.assertIn("corrupt.zip", notes)
        self.assertIn("no-markdown.zip", notes)
        self.assertEqual(len(self.pending(inventory)), len(inventory))

    def test_recorded_items_drop_from_pending_after_recollect(self):
        self.fixture()
        inventory, _ = self.run_collect()
        item = next(i for i in inventory if i["source"] == "opencode"
                    and i["item"] == "ses_root/msg_u1")
        result = {**item, "coverage": "complete", "reviewed_at": "2026-01-01",
                  "findings": []}
        path = self.root / "result.json"
        path.write_text(json.dumps(result))
        self.run_ledger("record", "--result", str(path))
        again, report = self.run_collect()
        remaining = self.pending(again)
        self.assertNotIn(item, remaining)
        self.assertEqual(len(remaining), len(inventory) - 1)
        stats = report["sources"]["opencode"]
        self.assertEqual(stats["discovered"], 3)
        self.assertEqual(stats["reviewed"], 1)
        self.assertEqual(stats["pending"], 2)
        self.assertEqual(stats["legacy"], 0)
        self.assertEqual(self.run_ledger("results").count("ses_root/msg_u1"), 1)

    def test_superseded_revision_counts_as_legacy_not_reviewed(self):
        self.fixture()
        self.run_collect()
        item = next(i for i in self.run_collect()[0]
                    if i["item"] == "ses_root/msg_u1")
        path = self.root / "result.json"
        path.write_text(json.dumps({**item, "coverage": "complete",
                                    "reviewed_at": "2026-01-01",
                                    "findings": []}))
        self.run_ledger("record", "--result", str(path))
        db = sqlite3.connect(self.oc_db)
        db.execute(
            "UPDATE session_message SET data = ? WHERE id = ?",
            (json.dumps({"role": "user", "content": "changed after review"}),
             "msg_u1"))
        db.commit()
        db.close()
        _, report = self.run_collect()
        stats = report["sources"]["opencode"]
        self.assertEqual(stats["reviewed"], 0)
        self.assertEqual(stats["pending"], 3)
        self.assertEqual(stats["legacy"], 1)


if __name__ == "__main__":
    unittest.main()
