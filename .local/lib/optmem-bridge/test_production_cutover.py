#!/usr/bin/env python3
"""Offline full cutover rehearsal inside a disposable HOME; zero live changes.

When the approved October stage (production_operator.SOURCE) and the live
ZeroClaw store are present, the rehearsal copies them, as before. A restored
host lacks both, so the rehearsal then generates a synthetic 26-record stage
(with consent, QA, provenance and ingest journal evidence) and a synthetic
88-row native store inside the disposable HOME. Only the rehearsal child
process substitutes the synthetic LOG digest for the approved one; production
modules are not modified and never see the synthetic digest on the real host.
"""
from __future__ import annotations
from contextlib import closing
import hashlib
import json
import os
from pathlib import Path
import shutil
import sqlite3
import subprocess
import sys
import tempfile

LIVE=Path.home()
MODULE=Path(__file__).resolve().parent
SOURCE=Path(".local/state/optmem-migration-2026-10-09/global-staging-20261014/"
            "g2b-persistent-20261014/g4-authorized-local-20261015/optmem-test-memory")
JOURNAL=Path(".local/state/optmem-ingest-2026-10-09/events.jsonl")
NATIVE=Path(".zeroclaw/data/memory/brain.db")
MEMO=Path(".local/state/optmem-prototype-2026-10-08/memo")
LOG_REC=320
BASELINE=26
NATIVE_ROWS=88


def approved_digest() -> str:
    sys.path.insert(0,str(MODULE))
    import production_operator as po
    return po.APPROVED_SHA


def real_stage_available(approved: str) -> bool:
    log=LIVE/SOURCE/"LOG.txt"
    return log.is_file() and hashlib.sha256(log.read_bytes()).hexdigest()==approved


def record(index: int, day: str, text: str) -> bytes:
    raw=f"#{index} {day} {text}".encode()
    assert len(raw)<=LOG_REC-1
    return raw+b" "*(LOG_REC-1-len(raw))+b"\n"


def private_write(path: Path, data: bytes) -> None:
    path.parent.mkdir(mode=0o700,parents=True,exist_ok=True)
    fd=os.open(path,os.O_WRONLY|os.O_CREAT|os.O_EXCL|os.O_NOFOLLOW,0o600)
    with os.fdopen(fd,"wb") as stream:
        stream.write(data)


def synthetic_stage(fake: Path) -> str:
    """Same layout and evidence as the approved stage; synthetic text only."""
    stage=fake/SOURCE
    stage.mkdir(mode=0o700,parents=True)
    (stage/"TREE").mkdir(mode=0o700)
    log=b"".join(record(i,"2026-01-01",f"Synthetic rehearsal baseline fact {i:02d}.")
                 for i in range(BASELINE))
    private_write(stage/"LOG.txt",log)
    private_write(stage/"config",b"# Synthetic rehearsal memory: tool default sizes.\n")
    provenance="".join(json.dumps({"index":i,"source":"synthetic-rehearsal"},sort_keys=True)+"\n"
                       for i in range(BASELINE)).encode()
    journal="".join(json.dumps({"event":"synthetic-rehearsal","n":i},sort_keys=True)+"\n"
                    for i in range(3)).encode()
    private_write(stage/"PROVENANCE.jsonl",provenance)
    private_write(fake/JOURNAL,journal)
    private_write(stage/"CONSENT.json",json.dumps({
        "retention_user_authorized":True,
        "approved_semantically_deduplicated_memory_records":BASELINE}).encode())
    private_write(stage/"BUILD-QA.json",json.dumps({
        "memory_records_after_exact_anchor_dedup":BASELINE,
        "provenance_sha256":hashlib.sha256(provenance).hexdigest(),
        "journal_sha256":hashlib.sha256(journal).hexdigest()}).encode())
    return hashlib.sha256(log).hexdigest()


def synthetic_native(archive: Path) -> None:
    """88 rows covering the real shapes: eligible facts, duplicates, oversize,
    multiline and conversation rows. Synthetic text only."""
    rows=[]
    def add(category: str, content: str) -> None:
        n=len(rows)
        rows.append((f"synthetic-{n:03d}",f"key_{n:03d}",content,category,
                     f"2026-01-{1+n%28:02d}T00:00:00Z",f"2026-01-{1+n%28:02d}T00:00:00Z",
                     None,None,"default",0.5,None,0))
    for i in range(30):
        add("core",f"Synthetic rehearsal core preference number {i:02d} uses tabs.")
    for i in range(4):
        add("core",f"Synthetic rehearsal core preference number {i:02d} uses tabs.")
    for i in range(10):
        add("daily",f"Synthetic rehearsal daily note number {i:02d} was recorded.")
    for i in range(4):
        add("core",f"Synthetic oversized core row {i} "+"lorem ipsum "*60)
    for i in range(2):
        add("core",f"Synthetic multiline core row {i}\nsecond line")
    while len(rows)<NATIVE_ROWS:
        add("conversation",f"Synthetic conversation snapshot {len(rows)}: user and agent talked.")
    with closing(sqlite3.connect(archive)) as con:
        con.execute("""CREATE TABLE memories (id TEXT PRIMARY KEY, key TEXT NOT NULL,
            content TEXT NOT NULL, category TEXT NOT NULL, created_at TEXT NOT NULL,
            updated_at TEXT NOT NULL, session_id TEXT, embedding BLOB, namespace TEXT,
            importance REAL, superseded_by TEXT, pinned INTEGER NOT NULL DEFAULT 0)""")
        con.executemany("INSERT INTO memories VALUES (?,?,?,?,?,?,?,?,?,?,?,?)",rows)
        con.commit()


CHILD=r"""
import json, os, shutil
from pathlib import Path
import production_operator as po
import production_activate as act
import native_migrate as migration
import production_snapshot as snap
import production_preflight as gate
synthetic=os.environ.get("OPTMEM_REHEARSAL_SYNTHETIC_SHA")
if synthetic:
    # Rehearsal-only: this process's HOME is disposable and holds a synthetic
    # stage. Production modules on the real host keep the approved digest.
    assert Path.home()!=Path(os.environ["OPTMEM_REHEARSAL_LIVE_HOME"])
    po.APPROVED_SHA=synthetic
    act.APPROVED=synthetic
    gate.APPROVED_BASELINE_SHA256=synthetic
    po.w.APPROVED_BASELINE_SHA256=synthetic
prepared=po.stage_prepare()
try:
    assert prepared['candidate_records']==26
    archive=po.ARCHIVE_ROOT/'legacy-retained'
    po.native_archive(destination=archive,require_daemon_stopped=False)
    act.stopped=lambda:None
    migration.stopped=lambda:None
    start=act.install()
    assert start['historical_records']==26
    summary=migration.reconcile()
    sealed=snap.seal(snap.ROOT/'rehearsal-backup')
    assert sealed['snapshot_and_restore_verified']
    assert summary['source_rows']==88
    assert summary['accounted']==summary['source_rows']
    assert gate._native_counts(Path.home())==(summary['source_rows'],summary['source_rows'])
    # Same restored root, keys and upstream memory bytes, not only a checksum.
    proof=snap.restore_proof(snap.ROOT/'rehearsal-backup')
    assert proof['restored']
    done=act.rollback()
    assert done['original_canonical_restored']
    assert (Path.home()/'.optmem/memory/LOG.txt').stat().st_size==0
finally:
    # The paired candidate lives in the ignored writer fixture tree; remove
    # this run's copy so a later run never selects a stale baseline.
    shutil.rmtree(prepared['candidate'],ignore_errors=True)
print(json.dumps({'cutover':'PASS','stage':'synthetic' if synthetic else 'approved',
                  'native_accounted':summary['accounted'],
                  'outcomes':summary['outcomes'],'sealed_records':sealed['records'],
                  'restore':'PASS','rollback':'PASS'}))
"""


def main():
    # Intermediate directories of the disposable HOME must be private too.
    os.umask(0o077)
    approved=approved_digest()
    real=real_stage_available(approved)
    if not (LIVE/MEMO).is_file():
        raise SystemExit("Pinned upstream memo tool is missing; cannot rehearse")
    # Private (0700) disposable root outside live OptMem production state.
    with tempfile.TemporaryDirectory(prefix="optmem-rehearsal-") as temp:
        fake=Path(temp)/"home"
        fake.mkdir(mode=0o700)
        def d(relative):
            path=fake/relative
            path.mkdir(mode=0o700,parents=True,exist_ok=True)
            return path
        def copy(src,relative):
            dest=fake/relative
            d(dest.relative_to(fake).parent)
            shutil.copy2(src,dest)
            dest.chmod(0o600)
        env={**os.environ,"HOME":str(fake),"PYTHONDONTWRITEBYTECODE":"1"}
        env.pop("OPTMEM_REHEARSAL_SYNTHETIC_SHA",None)
        if real:
            for name in ("LOG.txt","config","PROVENANCE.jsonl","CONSENT.json","BUILD-QA.json"):
                copy(LIVE/SOURCE/name,SOURCE/name)
            for file in (LIVE/SOURCE/"TREE").rglob("*"):
                relative=file.relative_to(LIVE)
                if file.is_dir():
                    d(relative)
                else:
                    copy(file,relative)
            copy(LIVE/JOURNAL,JOURNAL)
        else:
            env["OPTMEM_REHEARSAL_SYNTHETIC_SHA"]=synthetic_stage(fake)
            env["OPTMEM_REHEARSAL_LIVE_HOME"]=str(LIVE)
        copy(LIVE/MEMO,MEMO)
        d(".optmem/memory")
        (fake/".optmem/memory/LOG.txt").touch(mode=0o600)
        d(".local/state/optmem-production/precutover-recovery-test")
        (fake/".local/state/optmem-production/precutover-recovery-test/manifest.json").write_text("{}")
        archive=d(NATIVE.parent)/NATIVE.name
        if real and (LIVE/NATIVE).is_file():
            # Live DB is read through SQLite's online backup, preserving WAL pages.
            with closing(sqlite3.connect(f"file:{LIVE/NATIVE}?mode=ro",uri=True)) as origin:
                with closing(sqlite3.connect(archive)) as target:
                    origin.backup(target)
        else:
            synthetic_native(archive)
        archive.chmod(0o600)
        run=subprocess.run([sys.executable,"-B","-c",CHILD],env=env,
                 cwd=MODULE,capture_output=True,text=True,timeout=300)
        if run.returncode:
            # Omit native text, keys and credentials from failure output.
            print("REHEARSAL_FAILED",run.stderr[-1200:].replace(str(fake),"[TEMP]"))
            raise SystemExit(run.returncode)
        print(run.stdout.strip())

if __name__=="__main__":
    main()
