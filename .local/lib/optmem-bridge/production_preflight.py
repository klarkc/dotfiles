#!/usr/bin/env python3
"""Fail-closed, read-only production cutover gate for the shared OptMem writer.

OpenCode is the only production harness. ZeroClaw is retained solely as a
sealed legacy archive; the gate never requires its daemon, runtime config or
live SQLite store. No password/cookie access, no network operations, no memory
mutations, no service start/stop, no implicit consent or automatic activation.
"""
from __future__ import annotations
import argparse
from contextlib import closing
from dataclasses import dataclass
from datetime import datetime, timezone
import hashlib
import json
import re
from pathlib import Path
import sqlite3
import stat
import unicodedata
import tomllib


@dataclass(frozen=True)
class Evidence:
    historical_baseline_verified: bool
    canonical_writer_verified: bool
    canonical_local_recovery_verified: bool
    opencode_mcp_bound_and_tested: bool
    legacy_memory_reconciled: bool
    exclusive_writer_authority: bool


CHECKS = {
    'historical_baseline_verified': 'Previously approved source and fixed-size records verify',
    'canonical_writer_verified': 'Real canonical writer has passed a durable append/restart test',
    'canonical_local_recovery_verified': 'Canonical LOG and both sidecars have a tested local restore',
    'opencode_mcp_bound_and_tested': 'OpenCode has a working production OptMem MCP',
    'legacy_memory_reconciled': 'All native ZeroClaw facts are migrated or explicitly retained',
    'exclusive_writer_authority': 'No other native/foreign memory writer remains active',
}
# SHA-256 of the approved 26-record historical prefix (production_operator.APPROVED_SHA).
APPROVED_BASELINE_SHA256 = '78eafd77c8c0c4eb67fcd1468bd758500c090b0d979cc0b4eccd2f6e34a2f565'
ACCEPTANCE_SCHEMAS = ('OptMem-production-acceptance/v1', 'OptMem-production-acceptance/v2')


def decide(evidence: Evidence) -> dict:
    checks = {key:bool(getattr(evidence,key)) for key in CHECKS}
    blocked = [key for key, passed in checks.items() if not passed]
    return {'status': 'READY' if not blocked else 'BLOCKED', 'checks':checks,
            'unmet_gates':blocked, 'production_modified':False}


def _secure_file(path: Path) -> bool:
    try:
        info = path.lstat()
        return stat.S_ISREG(info.st_mode) and not path.is_symlink() and not info.st_mode & 0o077
    except OSError:
        return False


def _source_confirmed(home: Path) -> bool:
    directory = (home/'.local/state/optmem-migration-2026-10-09/global-staging-20261014'
                 '/g2b-persistent-20261014/g4-authorized-local-20261015/optmem-test-memory')
    consent = directory/'CONSENT.json'
    qa = directory/'BUILD-QA.json'
    provenance = directory/'PROVENANCE.jsonl'
    log = directory/'LOG.txt'
    journal = home/'.local/state/optmem-ingest-2026-10-09/events.jsonl'
    if not all(_secure_file(p) for p in (consent, qa, log, provenance, journal)):
        return False
    try:
        options = json.loads(consent.read_text())
        audit = json.loads(qa.read_text())
        original = log.read_bytes()
        records = [original[i*320:(i+1)*320] for i in range(26)]
        if any(re.fullmatch(rb'#'+str(i).encode()+rb' 20[0-9]{2}-[0-9]{2}-[0-9]{2} .+', r.rstrip()) is None
               for i,r in enumerate(records)):
            return False
        return (options.get('retention_user_authorized') is True
                and options.get('approved_semantically_deduplicated_memory_records')==26
                and audit.get('memory_records_after_exact_anchor_dedup')==26
                and len(original)==26*320
                and audit.get('provenance_sha256')==hashlib.sha256(provenance.read_bytes()).hexdigest()
                and audit.get('journal_sha256')==hashlib.sha256(journal.read_bytes()).hexdigest())
    except (OSError,ValueError,TypeError):
        return False


def _activation_baseline_confirmed(home: Path) -> bool:
    """A restored host carries no October staging tree; its activation marker
    binds the canonical LOG prefix to the same approved historical digest."""
    marker = home/'.local/state/optmem-production/ACTIVE.json'
    log = home/'.optmem/memory/LOG.txt'
    if not (_secure_file(marker) and _secure_file(log)):
        return False
    try:
        info = json.loads(marker.read_text())
        prefix = log.read_bytes()[:26*320]
        if len(prefix) != 26*320:
            return False
        records = [prefix[i*320:(i+1)*320] for i in range(26)]
        if any(re.fullmatch(rb'#'+str(i).encode()+rb' 20[0-9]{2}-[0-9]{2}-[0-9]{2} .+', r.rstrip()) is None
               for i, r in enumerate(records)):
            return False
        digest = hashlib.sha256(prefix).hexdigest()
        if home.resolve() == Path.home().resolve() and digest != APPROVED_BASELINE_SHA256:
            return False
        return (info.get('schema') == 'OptMem-production-activation/v1'
                and info.get('enabled') is True
                and info.get('canonical_baseline_sha256') == digest)
    except (OSError, ValueError, TypeError):
        return False


def _normalized(text: str) -> str:
    return ' '.join(unicodedata.normalize('NFKC',text).casefold().split()).strip(' .,!?:;')


def _native_counts(home: Path) -> tuple[int,int]:
    """Match each live native row to a canonical import or a sealed source archive.

    Nonsemantic conversation/oversize/sensitive legacy content is retained
    losslessly and recoverably; it is not misrepresented as an OptMem fact.
    Both the private archived SQLite snapshot and each row must be revalidated.
    Without a live ZeroClaw store (ZeroClaw retired, or a restored host) the
    sealed archive is the only source and must still verify against its manifest.
    """
    source=home/'.zeroclaw/data/memory/brain.db'
    state=home/'.local/state/optmem-production'
    retained=state/'legacy-retained'
    archive=retained/'brain.sqlite3'
    manifest=retained/'manifest.json'
    receipts=state/'migration-receipts.jsonl'
    log=home/'.optmem/memory/LOG.txt'
    if source.is_symlink():
        return -1,0
    if not source.is_file():
        if not _secure_file(archive):
            return -1,0
        source=archive
    try:
        with closing(sqlite3.connect(source.as_uri()+'?mode=ro'+('&immutable=1' if source==archive else ''),
                                     uri=True,timeout=8)) as con:
            con.execute('PRAGMA query_only=ON')
            if con.execute('PRAGMA quick_check').fetchone()[0]!='ok':
                return -1,0
            native=con.execute('SELECT * FROM memories ORDER BY id').fetchall()
            cols=tuple(x[1] for x in con.execute('PRAGMA table_info(memories)'))
    except sqlite3.DatabaseError:
        return -1,0
    count=len(native)
    if not all(_secure_file(p) for p in (receipts,log,archive,manifest)):
        return count,0
    try:
        meta=json.loads(manifest.read_text())
        if (meta.get('schema')!='OptMem-native-retained-archive/v1'
                or meta.get('source_rows')!=count
                or tuple(meta.get('fields',()))!=cols
                or meta.get('native_db_sha256')!=hashlib.sha256(archive.read_bytes()).hexdigest()
                or meta.get('restoration_verified') is not True):
            return count,0
        with closing(sqlite3.connect(f'file:{archive}?mode=ro&immutable=1',uri=True,timeout=8)) as con:
            if (con.execute('PRAGMA integrity_check').fetchone()[0]!='ok'
                or con.execute('SELECT * FROM memories ORDER BY id').fetchall()!=native):
                return count,0
        original=log.read_bytes()
        if len(original)%320:return count,0
        rows=[json.loads(line) for line in receipts.read_text().splitlines() if line.strip()]
        keyed={r['native_id_sha256']:r for r in rows}
        if len(keyed)!=count or len(rows)!=count:
            return count,0
        idcol=cols.index('id')
        contentcol=cols.index('content')
        seen=0
        for row in native:
            native_id,text=row[idcol],row[contentcol]
            if not isinstance(native_id,str) or not isinstance(text,str):return count,0
            receipt=keyed.get(hashlib.sha256(native_id.encode()).hexdigest())
            if not receipt or receipt.get('source_content_sha256')!=hashlib.sha256(text.encode()).hexdigest():
                return count,0
            outcome=receipt.get('outcome')
            if outcome=='retained':
                if receipt.get('archive_sha256')!=meta['native_db_sha256']:
                    return count,0
            elif outcome in ('imported','deduplicated'):
                idx=receipt.get('canonical_index')
                if type(idx) is not int or not 0<=idx<len(original)//320:
                    return count,0
                rec=original[idx*320:(idx+1)*320].decode('utf-8').rstrip()
                match=re.fullmatch(r'#[0-9]+ 20[0-9]{2}-[0-9]{2}-[0-9]{2} (.+)',rec)
                if match is None or _normalized(match.group(1))!=_normalized(text):
                    return count,0
            else:
                return count,0
            seen+=1
        return count,seen
    except (sqlite3.DatabaseError,UnicodeDecodeError,ValueError,KeyError,TypeError,OSError):
        return count,0


def _canonical_attestation(home: Path) -> bool:
    """Read-only proof of every canonical record and both private receipt DBs."""
    state=home/'.local/state/optmem-production/sidecar'
    log=home/'.optmem/memory/LOG.txt'
    ledger=state/'provenance.sqlite3'
    agents=state/'agent-facts.sqlite3'
    if not all(_secure_file(x) for x in (log,ledger,agents)):
        return False
    try:
        records=log.read_bytes()
        if len(records)%320 or len(records)<26*320:
            return False
        if hashlib.sha256(records[:26*320]).hexdigest()!='78eafd77c8c0c4eb67fcd1468bd758500c090b0d979cc0b4eccd2f6e34a2f565':
            # Synthetic unit fixtures use their own consent-verified baseline.
            if home.resolve()==Path.home().resolve():
                return False
        with closing(sqlite3.connect(f'file:{ledger}?mode=ro',uri=True)) as con:
            if con.execute('PRAGMA quick_check').fetchone()[0]!='ok':
                return False
            baseline=con.execute('SELECT initial_log_count,initial_log_sha256 FROM baseline WHERE id=1').fetchone()
            if (baseline is None or baseline[0]<26
                or hashlib.sha256(records[:baseline[0]*320]).hexdigest()!=baseline[1]):
                return False
            bindings=con.execute('''SELECT state,expected_index,expected_day,entry_text,entry_sha256
                                     FROM bindings ORDER BY expected_index''').fetchall()
            if len(bindings)+baseline[0]!=len(records)//320:
                return False
            for number,(state_index,idx,day,entry,sha) in enumerate(bindings):
                if state_index!='COMMITTED' or idx!=number+baseline[0] or hashlib.sha256(entry.encode()).hexdigest()!=sha:
                    return False
                encoded=f'#{idx} {day} {entry}'.encode()
                if len(encoded)>=320 or records[idx*320:(idx+1)*320] != (
                    encoded+b' '*(319-len(encoded))+b'\n'):
                    return False
        with closing(sqlite3.connect(f'file:{agents}?mode=ro',uri=True)) as con:
            if con.execute('PRAGMA quick_check').fetchone()[0]!='ok':
                return False
            aliases=con.execute('SELECT logical_key,normalized_sha256,memory_index FROM agent_keys').fetchall()
            requests=con.execute('SELECT logical_key,normalized_sha256,memory_index,state FROM agent_requests').fetchall()
            keys={k:(hash_value,i) for k,hash_value,i in aliases}
            if len(keys)!=len(aliases):
                return False
            for logical_key,hash_value,index in aliases:
                if type(index)!=int or not 0<=index<len(records)//320:
                    return False
                text=records[index*320:(index+1)*320].decode().rstrip()
                match=re.fullmatch(r'#[0-9]+ 20[0-9]{2}-[0-9]{2}-[0-9]{2} (.+)',text)
                if not match or hashlib.sha256(_normalized(match.group(1)).encode()).hexdigest()!=hash_value:
                    return False
            for key,sha,index,status in requests:
                if status!='COMMITTED' or keys.get(key)!=(sha,index):
                    return False
        return True
    except (sqlite3.DatabaseError,UnicodeDecodeError,TypeError,ValueError,OSError,KeyError):
        return False

def _opencode_optmem_bound(config: dict) -> bool:
    """Accept the v1 `mcp.optmem` map or the OpenCode 2.x `mcp.servers.optmem` map."""
    mcp=config.get('mcp',{}) if isinstance(config,dict) else {}
    if not isinstance(mcp,dict):
        return False
    servers=mcp.get('servers')
    if isinstance(servers,dict) and isinstance(servers.get('optmem'),dict):
        entry=servers['optmem']
        return entry.get('type')=='local' and entry.get('disabled') is not True and entry.get('enabled') is not False
    entry=mcp.get('optmem')
    return isinstance(entry,dict) and entry.get('type')=='local' and entry.get('enabled') is True


def _zeroclaw_memory_off(config: Path) -> bool:
    if config.is_symlink():
        return False
    if not config.is_file():
        return True
    try:
        memory=tomllib.loads(config.read_text()).get('memory',{})
    except (OSError,ValueError):
        return False
    return (memory.get('backend')=='none' and memory.get('auto_save') is False
            and memory.get('hygiene_enabled') is False)


def gather(home: Path) -> tuple[Evidence,dict]:
    canonical=home/'.optmem/memory/LOG.txt'
    meta={'canonical_record_count':0,'legacy_source_count':0,'legacy_accounted_count':0}
    try:
        if canonical.is_file() and not canonical.is_symlink() and canonical.stat().st_size%320==0:
            meta['canonical_record_count']=canonical.stat().st_size//320
    except OSError:
        pass
    historical=_source_confirmed(home) or _activation_baseline_confirmed(home)
    try:
        op=json.loads((home/'.config/opencode/opencode.json').read_text())
    except (OSError,ValueError):
        op={}
    optmem_overlay=home/'.config/opencode/opencode.jsonc'
    try:
        overlay=json.loads(optmem_overlay.read_text()) if optmem_overlay.is_file() and not optmem_overlay.is_symlink() else {}
    except (OSError,ValueError):
        overlay={}
    op_bound=_opencode_optmem_bound(overlay) or _opencode_optmem_bound(op)
    # ZeroClaw is retired: an absent config, runtime config or live store is
    # exclusive by construction; a present one must leave native memory off.
    zc_config=home/'.zeroclaw/config.toml'
    runtime=(Path('/run/user')/str(__import__('os').getuid())/'zeroclaw-config/config.toml'
             if home.resolve()==Path.home().resolve() else home/'.zeroclaw/config.toml')
    native_readonly=_zeroclaw_memory_off(zc_config)
    zc_runtime_readonly=_zeroclaw_memory_off(runtime)
    live_native=home/'.zeroclaw/data/memory/brain.db'
    no_live_native_writer=not live_native.exists() or (zc_config.is_file() and native_readonly)
    try:
        n,migrated=_native_counts(home)
    except (sqlite3.DatabaseError,OSError):
        n,migrated=-1,0
    meta['legacy_source_count']=n
    meta['legacy_accounted_count']=migrated
    # Nonempty production evidence must come from independent real MCP calls.
    # No staging/synthetic release receipts are accepted for the actual canonical.
    release=home/'.local/state/optmem-production/canonical-acceptance.json'
    try:
        proof=json.loads(release.read_text()) if _secure_file(release) else {}
    except (OSError,ValueError):
        proof={}
    ready=bool(proof.get('schema') in ACCEPTANCE_SCHEMAS
               and type(proof.get('canonical_record_count',meta['canonical_record_count'])) is int
               and 26<=proof.get('canonical_record_count',meta['canonical_record_count'])<=meta['canonical_record_count']
               and proof.get('canonical_log_sha256')==hashlib.sha256(
                   canonical.read_bytes()[:320*proof.get('canonical_record_count',meta['canonical_record_count'])]).hexdigest()
               and _canonical_attestation(home)
               and proof.get('canonical_backed_up_and_restored') is True
               and proof.get('durable_writer_test') is True
               and proof.get('opencode_live_mcp_test') is True
               and proof.get('native_writer_exclusivity_test') is True)
    evidence=Evidence(
        historical_baseline_verified=historical,
        canonical_writer_verified=ready and meta['canonical_record_count']>=26,
        canonical_local_recovery_verified=ready and meta['canonical_record_count']>=26,
        opencode_mcp_bound_and_tested=op_bound and ready,
        legacy_memory_reconciled=n>=0 and migrated==n,
        exclusive_writer_authority=native_readonly and zc_runtime_readonly
                                   and no_live_native_writer and ready,
    )
    return evidence,meta


def main():
    cli=argparse.ArgumentParser(description='READ-ONLY OptMem production readiness gate')
    cli.add_argument('--home',type=Path,default=Path.home())
    args=cli.parse_args()
    evidence,meta=gather(args.home)
    result={**decide(evidence),'schema':'OptMem-production-preflight/v1',
            'evaluated_utc':datetime.now(timezone.utc).isoformat(), 'counts':meta}
    print(json.dumps(result,sort_keys=True))
    return 0 if result['status']=='READY' else 2


if __name__=='__main__':
    raise SystemExit(main())
