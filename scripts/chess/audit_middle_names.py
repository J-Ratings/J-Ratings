"""Propose profile-level middle-name merges; never activates policy or ratings."""
from collections import defaultdict,Counter
import csv
import hashlib
import importlib.util
import json
from pathlib import Path
import re

ROOT=Path(__file__).resolve().parents[2];BASE=ROOT/'Chess/pipeline_data'
spec=importlib.util.spec_from_file_location('profiles',ROOT/'scripts/chess/12_match_identity_profiles.py')
p=importlib.util.module_from_spec(spec);spec.loader.exec_module(p)
r=p.r

def parts(name):
    name=re.sub(r'\s*\((?:wh|bl)\)\s*$','',name,flags=re.I)
    name=re.sub(r'\s+\(?(?:'+ '|'.join(sorted(r.COUNTRY_CODES|{'FID','CFR'}))+r')\)?$','',name)
    if re.search(r'\d|\ufffd',name):return []
    if ',' in name:
        family,given=name.split(',',1);bits=r.normalized(given).split()
        return [(r.normalized(family),bits[0],tuple(bits[1:]))] if bits and len(bits[0])>1 else []
    words=r.normalized(name).split()
    if len(words)<2:return []
    result=[]
    if len(words[0])>1:result.append((words[-1],words[0],tuple(words[1:-1])))
    if len(words[1])>1:result.append((words[0],words[1],tuple(words[2:])))
    return result

def compatible(a,b):
    for x,y in zip(a,b):
        if x==y:continue
        if len(x)==1 and y.startswith(x):continue
        if len(y)==1 and x.startswith(y):continue
        return False
    return True

def main():
    out=BASE/'reference/middle_name_audit';out.mkdir(parents=True,exist_ok=True)
    path=BASE/'reference/identity_resolution/active_policy.json'
    raw=path.read_bytes();policy=json.loads(raw)
    aliases={x['name']:x for x in policy['identities']}
    canonical={x['canonical_name']:x for x in policy['identities']}
    live={}
    for file in sorted((BASE/'Elo').glob('final_ratings_*.csv')):
        for row in r.read(file):
            if row['name'] in canonical:live[row['name']]=canonical[row['name']]
    members=defaultdict(list);fids=defaultdict(set)
    for row in policy['identities']:
        members[row['player_id']].append(row['name'])
        if row['fide_id']:fids[row['player_id']].add(row['fide_id'])
    blocks=defaultdict(lambda:defaultdict(set))
    for name,row in live.items():
        for family,first,middle in parts(name):blocks[(family,first)][row['player_id']].add(middle)
    candidates={};conflicting_middle=[]
    for key,group in blocks.items():
        ids=sorted(group)
        if len(ids)>100:continue  # Unusually broad blocks are not matchable safely.
        for i,a in enumerate(ids):
            for b in ids[i+1:]:
                pair=(a,b)
                if any(not compatible(x,y) for x in group[a] for y in group[b]):
                    conflicting_middle.append(dict(player_a=a,player_b=b,reason='different full middle names or incompatible initials'));continue
                candidates.setdefault(pair,dict(family=key[0],first=key[1]))
    # If alternate name layouts contradict the middle names, a compatible
    # layout elsewhere cannot override that contradiction.
    for row in conflicting_middle:candidates.pop((row['player_a'],row['player_b']),None)
    needed={x for pair in candidates for x in pair}
    context=defaultdict(lambda:defaultdict(list));first_date={};last_date={};opponents=set()
    histories=sorted((BASE/'Elo').glob('game_history_*.csv'))
    inputs={str(x.relative_to(BASE)):dict(bytes=x.stat().st_size,mtime_ns=x.stat().st_mtime_ns) for x in histories}
    print(f'Checking {len(candidates):,} middle-name candidate pairs against original recorded rating profiles. No equivalent-game matching.',flush=True)
    for file in histories:
        classical='classical' in file.name
        with file.open(encoding='utf-8-sig',newline='') as f:
            reader=csv.reader(f);header=next(reader);di=header.index('Date')
            wi,bi=header.index('White'),header.index('Black');we,be=header.index('WhiteElo'),header.index('BlackElo')
            for row in reader:
                white=aliases.get(row[wi]);black=aliases.get(row[bi]);d=row[di]
                if white and black:
                    pair=tuple(sorted((white['player_id'],black['player_id'])))
                    if pair in candidates:opponents.add(pair)
                for subject,ei in ((white,we),(black,be)):
                    if not subject or subject['player_id'] not in needed:continue
                    ident=subject['player_id']
                    first_date[ident]=min(first_date.get(ident,d),d);last_date[ident]=max(last_date.get(ident,d),d)
                    if classical:
                        try:value=float(row[ei])
                        except ValueError:continue
                        if 1000<=value<=3500:context[ident][d[:4]].append(value)
    results=[];neighbors=defaultdict(set)
    for (a,b),block in candidates.items():
        proof=p.agreement(context[a],context[b])
        dates=[x for ident in (a,b) for x in (first_date.get(ident),last_date.get(ident)) if x]
        conflict=len(fids[a]|fids[b])>1
        span=max(int(x[:4]) for x in dates)-min(int(x[:4]) for x in dates) if dates else 0
        status=('blocked_conflicting_ids' if conflict else 'blocked_self_opponents' if (a,b) in opponents else
                'blocked_career_span' if span>80 else 'supported' if proof['supported'] else 'insufficient_profile_evidence')
        item=dict(player_a=a,player_b=b,names_a='; '.join(sorted(members[a])),names_b='; '.join(sorted(members[b])),
                  status=status,**block,**proof)
        results.append(item)
        if status=='supported':neighbors[a].add(b);neighbors[b].add(a)
    proposals=[]
    for item in results:
        if item['status']=='supported':
            a,b=item['player_a'],item['player_b']
            if len(neighbors[a])==len(neighbors[b])==1:
                item['status']='supported_unique_pair';proposals.append(item)
            else:item['status']='held_multiple_supported_candidates'
    fields=['player_a','player_b','names_a','names_b','status','family','first','years','median_difference','max_difference','supported']
    r.write(out/'candidate_profiles.csv',results,fields);r.write(out/'merge_proposals.csv',proposals,fields)
    r.write(out/'incompatible_middle_names.csv',conflicting_middle,['player_a','player_b','reason'])
    def id_for(name):return aliases[name]['player_id']
    petro=(id_for('Petrosian, Tigran V'),id_for('Petrosian, Tigran L'))
    petro_separate=petro[0]!=petro[1] and not any({x['player_a'],x['player_b']}==set(petro) for x in proposals)
    assert petro_separate,'Petrosian regression: distinct players would merge'
    spassky=[x for x in results if x['family']=='spassky' and x['first']=='boris']
    now={str(x.relative_to(BASE)):dict(bytes=x.stat().st_size,mtime_ns=x.stat().st_mtime_ns) for x in histories}
    if now!=inputs or path.read_bytes()!=raw:raise RuntimeError('Inputs changed during audit. Rerun after current rebuild finishes.')
    receipt=dict(policy_sha256=hashlib.sha256(raw).hexdigest(),inputs=inputs,
                 code_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest())
    (out/'input_receipt.json').write_text(json.dumps(receipt,indent=2),encoding='utf-8')
    summary=dict(candidate_pairs=len(results),decisions=dict(Counter(x['status'] for x in results)),
        incompatible_middle_pairs=len(conflicting_middle),additional_supported_pairs=len(proposals),
        petrosian_v_and_l_kept_separate=petro_separate,spassky_results=spassky,ratings_changed=False,policy_activated=False,
        rules='Same surname and full first name; compatible optional middle names/initials; >=3 overlapping years of original recorded ratings, median difference <=50 and maximum <=100; only mutually unique supported matches. Different IDs, middle-name contradictions and self-opponents blocked.')
    (out/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8');print(json.dumps(summary,indent=2))
    print('Reports:',out,flush=True)

if __name__=='__main__':main()
