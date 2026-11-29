"""Read-only shared-FIDE-ID audit; writes reports, never merges identities."""
from collections import defaultdict
from pathlib import Path
import hashlib
import json

import historical_player_metadata as h


def shared_registry_ids(policy):
    groups=defaultdict(dict)
    for row in policy['identities']:
        fid=str(row.get('fide_id') or '').strip()
        if fid:groups[fid][row['player_id']]=row['canonical_name']
    return {fid:people for fid,people in groups.items() if len(people)>1}


def main():
    policy_path=h.BASE/'reference/identity_resolution/active_policy.json'
    policy=h.read(policy_path)
    canonical={r['canonical_name'].strip():r['player_id'] for r in policy['identities']}
    published=defaultdict(dict)
    fingerprints={str(policy_path.relative_to(h.ROOT)):hashlib.sha256(policy_path.read_bytes()).hexdigest()}
    for pool in ('classical','rapid','blitz','freestyle'):
        path=h.ROOT/'Chess/data'/pool/'players.json'
        fingerprints[str(path.relative_to(h.ROOT))]=hashlib.sha256(path.read_bytes()).hexdigest()
        for row in h.read(path):
            fid=str(row.get('fide_id') or '').strip()
            if not fid:continue
            pid=canonical.get(row['name'],row['id'])
            person=published[fid].setdefault(pid,dict(player_id=pid,names=[],entries=[]))
            if row['name'] not in person['names']:person['names'].append(row['name'])
            person['entries'].append({k:row.get(k) for k in ('id','name','rating','games','last_game') } | {'pool':pool})
    visible={fid:list(people.values()) for fid,people in published.items() if len(people)>1}
    registry=shared_registry_ids(policy)
    summary=dict(published_shared_id_groups=len(visible),registry_shared_id_groups=len(registry),
        registry_extra_identities=sum(len(p)-1 for p in registry.values()),
        ratings_changed=False,policy_changed=False,
        note='Candidates only: metadata IDs can be incorrect. Repeated appearances of one identity across pools are not counted.')
    output=h.BASE/'reference/shared_fide_id_audit'
    h.write(output/'report.json',dict(summary=summary,published=visible,registry=registry,input_sha256=fingerprints))
    lines=['# Shared FIDE ID audit','',summary['note'],'',
           '## Published profiles','', '| FIDE ID | Names | Pools |', '|---|---|---|']
    for fid,people in sorted(visible.items()):
        names=' / '.join(n for p in people for n in p['names'])
        pools=', '.join(sorted({e['pool'] for p in people for e in p['entries']}))
        lines.append(f'| {fid} | {names} | {pools} |')
    lines+=['','## Full registry candidates','','| FIDE ID | Distinct canonical identities |','|---|---|']
    for fid,people in sorted(registry.items()):lines.append(f"| {fid} | {' / '.join(sorted(people.values()))} |")
    h.write_text(output/'report.md','\n'.join(lines)+'\n')
    print(json.dumps(summary,indent=2))


if __name__=='__main__':main()
