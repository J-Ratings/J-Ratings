"""Freeze checked resolver proposals for preparation; does not activate or rebuild."""
import csv
import argparse
import hashlib
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
AUDIT = BASE / 'reference/identity_resolution'


def read(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        return list(csv.DictReader(f))


def build_policy(rows, metadata):
    accepted = {r['name']: r for r in rows if r['status'] == 'accepted_proposal'}
    if len({r['name'] for r in rows}) != len(rows):
        raise ValueError('Duplicate identity names in resolver output')
    all_names = {r['name'] for r in rows}
    by_name = {r['name']: r for r in metadata}
    canonical_ids = {}
    identities = []
    for name, r in sorted(accepted.items()):
        target, fid = r['canonical_name'], r['fide_id']
        if not target or not fid.isdigit() or (';' in r['source_ids']) or (r['source_ids'] and r['source_ids'] != fid):
            raise ValueError(f'Conflicting identity evidence: {name}')
        if target in all_names and (target not in accepted or accepted[target]['fide_id'] != fid):
            raise ValueError(f'Unsafe canonical target: {name}')
        if target in canonical_ids and canonical_ids[target] != fid:
            raise ValueError(f'Canonical name belongs to multiple IDs: {target}')
        canonical_ids[target] = fid
        m = by_name.get(name)
        if not m or m['fide_id'] != fid or m['canonical_name'] != target:
            raise ValueError(f'Metadata and identity disagree: {name}')
        if m['gender'] not in ('', 'male', 'female'):
            raise ValueError(f'Invalid gender value: {name}')
        identities.append({k: m.get(k, '') for k in ('name', 'canonical_name', 'fide_id', 'federation', 'flag', 'gender')})
    body = {'version': 1, 'identities': identities}
    body['policy_id'] = hashlib.sha256(json.dumps(body, sort_keys=True, ensure_ascii=False).encode()).hexdigest()
    return body


def main(audit=AUDIT, work=None):
    receipt = json.loads((audit / 'input_receipt.json').read_text())
    for name, expected in receipt['inputs'].items():
        stat = (BASE / name).stat()
        if stat.st_size != expected['bytes'] or stat.st_mtime_ns != expected['mtime_ns']:
            raise RuntimeError(f'Resolver evidence is stale: {name}. Refresh the resolver before preparation.')
    resolver_hash = hashlib.sha256((ROOT / 'scripts/chess/07_resolve_identities.py').read_bytes()).hexdigest()
    if resolver_hash != receipt['resolver_sha256']:
        raise RuntimeError('Resolver code changed since the audit; regenerate the audit first.')
    policy = build_policy(read(audit / 'resolved_identities.csv'), read(audit / 'metadata_proposals.csv'))
    policy['audit_input_receipt'] = receipt
    work = work or BASE / 'rebuilds/full_two_pass_identities_v2'
    work.mkdir(parents=True, exist_ok=True)
    path = work / 'identity_policy.json'
    if path.exists() and json.loads(path.read_text(encoding='utf-8'))['policy_id'] != policy['policy_id']:
        raise RuntimeError('A different policy already occupies this rebuild folder; use a fresh rebuild folder.')
    temporary = path.with_suffix('.json.tmp')
    temporary.write_text(json.dumps(policy, ensure_ascii=False, separators=(',', ':')), encoding='utf-8')
    temporary.replace(path)
    print(f'Frozen {len(policy["identities"]):,} accepted identities. Policy is NOT active yet.')
    print(path)


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--audit', type=Path, default=BASE / 'reference/identity_resolution_unmerged')
    parser.add_argument('--work', type=Path, default=BASE / 'rebuilds/full_two_pass_identities_v2')
    args = parser.parse_args()
    main(args.audit, args.work)
