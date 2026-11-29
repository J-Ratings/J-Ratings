"""Profile-level proposals from source rating distributions; no equivalent-game matching."""
import csv
from collections import defaultdict
import hashlib
import importlib.util
import json
from pathlib import Path
import sqlite3
import statistics

ROOT = Path(__file__).resolve().parents[2]
BASE = ROOT / 'Chess/pipeline_data'
spec = importlib.util.spec_from_file_location('resolver', ROOT/'scripts/chess/07_resolve_identities.py')
r = importlib.util.module_from_spec(spec)
spec.loader.exec_module(r)


def agreement(left, right):
    differences = []
    for year in left.keys() & right.keys():
        if len(left[year]) >= 3 and len(right[year]) >= 3:
            differences.append(abs(statistics.median(left[year])-statistics.median(right[year])))
    return dict(years=len(differences), median_difference=statistics.median(differences) if differences else None,
                max_difference=max(differences) if differences else None,
                supported=len(differences)>=3 and statistics.median(differences)<=50 and max(differences)<=100)


def main():
    audit=BASE/'reference/identity_resolution_unmerged'
    inputs=BASE/'rebuilds/unmerged_identity_inputs_v1/universe'
    output=BASE/'reference/profile_identity_proposals'
    output.mkdir(parents=True,exist_ok=True)
    rows=list(r.read(audit/'resolved_identities.csv'))
    # Original recorded Elo only; calculated J-Ratings are never read.
    history=inputs/'game_history_classical.csv'
    context=defaultdict(lambda:defaultdict(list))
    print('Building annual profiles from original recorded Classical Elo. No PGN parsing or game matching.',flush=True)
    for row in r.read(history):
        for name, field in ((row['White'],'WhiteElo'),(row['Black'],'BlackElo')):
            try: value=float(row[field])
            except (ValueError,TypeError): continue
            if 1000<=value<=3500: context[name][row['Date'][:4]].append(value)
    db=sqlite3.connect(f'file:{(BASE/"cache/fide_ids/identity_index.sqlite").as_posix()}?mode=ro',uri=True)
    db.row_factory=sqlite3.Row
    anchors=defaultdict(list)
    for row in rows:
        if row['status']=='accepted_proposal': anchors[row['fide_id']].append(row['name'])
    proposals=[]; evidence=[]
    for row in rows:
        if row['status']=='accepted_proposal': continue
        name=row['name']
        if row['source_ids'] or 'conflict' in row['reason'] or 'collision' in row['reason']: continue
        ids=[x.strip() for x in row['candidate_ids'].split(';') if x.strip()]
        if not ids: continue
        supported=[]
        for fid in ids:
            official=db.execute('SELECT * FROM players WHERE id=?',(fid,)).fetchone()
            if official is None: continue
            if official['birth'] and row['first_game'] and int(row['first_game'][:4])<official['birth']: continue
            anchor_profile=defaultdict(list)
            for anchor in anchors[fid]:
                for year, values in context[anchor].items(): anchor_profile[year].extend(values)
            proof=agreement(context[name],anchor_profile)
            evidence.append(dict(name=name,fide_id=fid,canonical_name=official['name'],**proof))
            if proof['supported']: supported.append((official,proof))
        if len(supported)==1:
            official,proof=supported[0]
            proposals.append(dict(name=name,canonical_name=official['name'],fide_id=official['id'],
                **proof,other_candidates=len(ids)-1,status='profile_supported_proposal',
                limitation='Unique supported anchored candidate; unanchored namesakes are not disproved'))
    r.write(output/'proposals.csv',proposals,['name','canonical_name','fide_id','years','median_difference','max_difference','supported','other_candidates','status','limitation'])
    r.write(output/'candidate_evidence.csv',evidence,['name','fide_id','canonical_name','years','median_difference','max_difference','supported'])
    # Identical display spellings across separate profiles are always reported.
    names=defaultdict(list)
    for row in rows: names[r.token_key(row['name'])].append(row['name'])
    collisions=[dict(normalized_name=k,names='; '.join(v)) for k,v in names.items() if len(v)>1]
    r.write(output/'equivalent_name_groups.csv',collisions,['normalized_name','names'])
    summary=dict(profile_supported_proposals=len(proposals),candidate_comparisons=len(evidence),
        equivalent_name_groups=len(collisions),ratings_changed=False,policy_activated=False,
        rules='At least 3 overlapping years with >=3 source ratings per profile/year; median annual difference <=50, every annual difference <=100; exactly one supported candidate; source-ID conflicts excluded.',
        note='Proposals only. Rating similarity supports identity but does not prove it; missing candidate context is explicitly reported.')
    (output/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    paths=[history,audit/'resolved_identities.csv',Path(__file__)]
    receipt={str(p.relative_to(ROOT)):dict(bytes=p.stat().st_size,mtime_ns=p.stat().st_mtime_ns) for p in paths}
    (output/'input_receipt.json').write_text(json.dumps(receipt,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))
    for name in ('Anand V','Wang Hao'):
        print(name,':',next((p for p in proposals if p['name']==name),'No supported proposal; see candidate_evidence.csv'))
    print('Reports:',output)


if __name__=='__main__': main()
