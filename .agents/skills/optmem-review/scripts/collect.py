#!/usr/bin/env python3
"""Read-only collector: stable inventory items with content revisions.

Sources: OpenCode local database, ZeroClaw native session database, and
ChatGPT export archives. Never extracts attachments to disk, never
executes content, never follows symlinks. Standard library only.
"""
import argparse
import datetime as dt
import hashlib
import json
import os
import sqlite3
import zipfile
from pathlib import Path

# Fields that change without any content or tool-outcome change.
VOLATILE_PREFIXES = ("time", "cost", "tokens")


def canonical(obj):
    return json.dumps(obj, sort_keys=True, ensure_ascii=False,
                      separators=(",", ":"))


def strip_volatile(obj):
    if isinstance(obj, dict):
        return {k: strip_volatile(v) for k, v in obj.items()
                if not k.startswith(VOLATILE_PREFIXES)}
    if isinstance(obj, list):
        return [strip_volatile(v) for v in obj]
    return obj


def parse_json(value):
    if value is None:
        return None
    try:
        return json.loads(value)
    except (ValueError, TypeError):
        return {"raw": value}


def digest(*chunks):
    h = hashlib.sha256()
    for chunk in chunks:
        if isinstance(chunk, bytes):
            h.update(chunk)
        else:
            h.update(canonical(chunk).encode("utf-8"))
    return h.hexdigest()


def opencode_collect(db_path):
    """Return (items, status) for the OpenCode database."""
    if not db_path.exists():
        return [], "unavailable: database missing"
    items = []
    try:
        db = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    except sqlite3.Error as exc:
        return [], f"unavailable: cannot open database ({type(exc).__name__})"
    try:
        messages = db.execute(
            "SELECT session_id, id, data FROM session_message "
            "ORDER BY session_id, seq").fetchall()
        parts = {}
        for message_id, ordinal, ptype, call_id, pdata in db.execute(
                "SELECT message_id, ordinal, type, call_id, data "
                "FROM session_part ORDER BY message_id, ordinal"):
            parts.setdefault(message_id, []).append(
                {"ordinal": ordinal, "type": ptype, "call_id": call_id,
                 "data": parse_json(pdata)})
        for session_id, message_id, data in messages:
            item = f"{session_id}/{message_id}"
            revision = digest(
                strip_volatile(parse_json(data)),
                parts.get(message_id, []))
            items.append({"source": "opencode", "item": item,
                          "revision": revision})
        return items, "ok"
    except sqlite3.Error as exc:
        return [], f"unavailable: read failed ({type(exc).__name__})"
    finally:
        db.close()


def zeroclaw_collect(db_path, opencode_session_ids):
    """Return (items, status, links) for the ZeroClaw native database.

    Messages whose session_uuid equals an observed OpenCode session id are
    ACP duplicates of material already inventoried; they are skipped and
    counted once as links. Guessing links is never done.
    """
    if not db_path.exists():
        return [], "unavailable: database missing", 0
    items = []
    links = 0
    try:
        db = sqlite3.connect(f"file:{db_path}?mode=ro", uri=True)
    except sqlite3.Error as exc:
        return [], f"unavailable: cannot open database ({type(exc).__name__})", 0
    try:
        messages = db.execute(
            "SELECT s.session_uuid, m.id, m.content, m.reasoning_content "
            "FROM acp_messages m JOIN acp_sessions s ON m.session_id = s.id "
            "ORDER BY s.session_uuid, m.created_at").fetchall()
        calls = {}
        for message_id, name, kind, payload, outcome in db.execute(
                "SELECT message_id, tool_name, event_kind, payload, outcome "
                "FROM acp_tool_calls ORDER BY message_id, id"):
            calls.setdefault(message_id, []).append(
                {"tool": name, "kind": kind, "payload": parse_json(payload),
                 "outcome": outcome})
        for session_uuid, message_id, content, reasoning in messages:
            if session_uuid in opencode_session_ids:
                links += 1
                continue
            revision = digest(
                {"content": content, "reasoning": reasoning},
                calls.get(message_id, []))
            items.append({"source": "zeroclaw",
                          "item": f"{session_uuid}/{message_id}",
                          "revision": revision})
        return items, "ok", links
    except sqlite3.Error as exc:
        return [], f"unavailable: read failed ({type(exc).__name__})", links
    finally:
        db.close()


def chatgpt_collect(export_dir):
    """Return (items, status, notes) for ChatGPT export archives.

    Only Markdown and conversations.json members are inspected, in memory;
    attachments are never extracted. Archives without inspectable content
    still produce one item keyed by the archive itself so they stay pending.
    """
    if not export_dir.is_dir():
        return [], "unavailable: directory missing", []
    items = []
    notes = []
    for path in sorted(export_dir.iterdir()):
        if not path.is_file() or path.is_symlink():
            continue
        if path.suffix == ".zip":
            try:
                with zipfile.ZipFile(path) as archive:
                    names = archive.namelist()
                    markdown = [n for n in names if n.endswith(".md")]
                    if "conversations.json" in names:
                        data = parse_json(
                            archive.read("conversations.json"))
                        conversations = data if isinstance(data, list) else []
                        for index, conversation in enumerate(conversations):
                            identity = conversation.get("id") or index
                            items.append({
                                "source": "chatgpt",
                                "item": f"{path.stem}/conversations.json#{identity}",
                                "revision": digest(
                                    strip_volatile(conversation))})
                        if markdown:
                            notes.append(
                                f"{path.name}: also contains "
                                f"{len(markdown)} markdown file(s)")
                        continue
                    if markdown:
                        for name in markdown:
                            items.append({
                                "source": "chatgpt",
                                "item": f"{path.stem}/{name}",
                                "revision": digest(archive.read(name))})
                        continue
                    notes.append(f"{path.name}: no inspectable content")
                    items.append({"source": "chatgpt", "item": path.stem,
                                  "revision": digest(path.read_bytes())})
            except (zipfile.BadZipFile, OSError) as exc:
                notes.append(f"{path.name}: unreadable ({type(exc).__name__})")
                try:
                    items.append({"source": "chatgpt", "item": path.stem,
                                  "revision": digest(path.read_bytes())})
                except OSError:
                    pass
        elif path.suffix == ".md":
            items.append({"source": "chatgpt", "item": path.stem,
                          "revision": digest(path.read_bytes())})
    status = "ok" if items or notes else "unavailable: no exports found"
    return items, status, notes


def build_report(inventory, statuses, links, ledger):
    """Per-source discovered/reviewed/pending/unavailable summary."""
    import ledger as ledger_mod
    seen = set()
    per_source = {}
    for source, status in statuses.items():
        per_source[source] = {"discovered": 0, "reviewed": 0, "pending": 0,
                              "legacy": 0, "status": status}
    for entry in inventory:
        source = entry["source"]
        stats = per_source.setdefault(
            source, {"discovered": 0, "reviewed": 0, "pending": 0,
                     "legacy": 0, "status": statuses.get(source, "ok")})
        digest_key = ledger_mod.key(entry)
        if digest_key in seen:
            continue
        seen.add(digest_key)
        stats["discovered"] += 1
        if digest_key in ledger:
            stats["reviewed"] += 1
        else:
            stats["pending"] += 1
    # Ledger records whose exact revision is no longer in the inventory
    # (superseded revisions or vanished items). They are preserved, never
    # counted as reviewed for current material. Records still matching the
    # current inventory were already counted as reviewed above.
    for digest, result in ledger.items():
        if digest in seen:
            continue
        source = result.get("source") if isinstance(result, dict) else None
        if source in per_source:
            per_source[source]["legacy"] += 1
    for stats in per_source.values():
        if stats["status"].startswith("unavailable"):
            stats["discovered"] = stats["reviewed"] = stats["pending"] = 0
    return {"sources": per_source, "acp_links_to_opencode": links}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--opencode-db", type=Path,
                        default=Path.home() / ".local/share/opencode/opencode.db")
    parser.add_argument("--zeroclaw-db", type=Path,
                        default=Path.home() / ".zeroclaw/data/sessions/sessions.db")
    parser.add_argument("--chatgpt-dir", type=Path,
                        default=Path.home() / "Downloads")
    parser.add_argument("--output", type=Path, required=True,
                        help="Private inventory JSON output path")
    parser.add_argument("--coverage-report", type=Path,
                        help="Optional per-source coverage report path")
    args = parser.parse_args()

    opencode_items, opencode_status = opencode_collect(args.opencode_db)
    session_ids = {item["item"].split("/", 1)[0] for item in opencode_items}
    zeroclaw_items, zeroclaw_status, links = zeroclaw_collect(
        args.zeroclaw_db, session_ids)
    chatgpt_items, chatgpt_status, notes = chatgpt_collect(args.chatgpt_dir)

    inventory = opencode_items + zeroclaw_items + chatgpt_items
    statuses = {"opencode": opencode_status, "zeroclaw": zeroclaw_status,
                "chatgpt": chatgpt_status}

    args.output.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    with args.output.open("w", encoding="utf-8") as out:
        json.dump(inventory, out, ensure_ascii=False, indent=2)
        out.write("\n")
    os.chmod(args.output, 0o600)

    if args.coverage_report:
        import ledger as ledger_mod
        root = ledger_mod.private_root()
        ledger = ledger_mod.load(root / "ledger.json", {})
        report = build_report(inventory, statuses, links, ledger)
        report["notes"] = notes
        report["generated_at"] = dt.datetime.now(dt.timezone.utc).isoformat()
        args.coverage_report.parent.mkdir(mode=0o700, parents=True,
                                          exist_ok=True)
        with args.coverage_report.open("w", encoding="utf-8") as out:
            json.dump(report, out, ensure_ascii=False, indent=2)
            out.write("\n")
        os.chmod(args.coverage_report, 0o600)

    print(f"collected {len(inventory)} items; "
          + "; ".join(f"{name}={status}" for name, status in statuses.items()))


if __name__ == "__main__":
    main()
