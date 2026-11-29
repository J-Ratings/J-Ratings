"""Freeze draft registry plus supported profile pairs; never activates ratings/policy."""
import hashlib
import importlib.util
import json
import uuid
from collections import defaultdict
from pathlib import Path

ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('resolver',ROOT/'scripts/chess/07_resolve_identities.py')
r=importlib.util.module_from_spec(spec);spec.loader.exec_module(r)
BASE=ROOT/'Chess/pipeline_data'

def main():
    ref=BASE/'reference'
    aliases=list(r.read(ref/'player_registry_expanded/aliases.csv'))
    original={x['name']:x for x in r.read(ref/'identity_resolution_unmerged/resolved_identities.csv')}
    old=json.loads((ref/'identity_resolution/active_policy.json').read_text(encoding='utf-8'))
    metadata={x['name']:x for x in old['identities']}
    draft_groups=defaultdict(list)
    for a in aliases:draft_groups[a['player_id']].append(a)
    repaired=0
    for group in draft_groups.values():
        proof=set()
        for a in group:
            row=original[a['name']]
            proof.update(v.strip() for v in row['source_ids'].split(';') if v.strip())
            if row['status']=='accepted_proposal':proof.add(row['fide_id'])
        if len(proof)>1 and len(group)>1:
            repaired+=1
            for a in group:
                known=metadata.get(a['name'])
                key='fide:'+known['fide_id'] if known else 'name:'+a['name']
                a['player_id']='chess:'+str(uuid.uuid5(uuid.NAMESPACE_URL,'jratings/registry/'+key))
    parent={x['player_id']:x['player_id'] for x in aliases}
    ids=defaultdict(set); members=defaultdict(list)
    for a in aliases:
        n=a['name'];p=a['player_id'];members[p].append(n)
        row=original[n]
        ids[p].update(x.strip() for x in row['source_ids'].split(';') if x.strip())
        if row['status']=='accepted_proposal':ids[p].add(row['fide_id'])
    def find(p):
        while parent[p]!=p:parent[p]=parent[parent[p]];p=parent[p]
        return p
    for p in parent:
        if len(ids[p])>1 and len(members[p])>1:raise ValueError('Existing accepted group has conflicting IDs: '+str(members[p]))
    accepted=0;blocked=[]
    for pair in r.read(ref/'remaining_profile_evidence/supported_pairs.csv'):
        a,b=find(pair['player_a']),find(pair['player_b'])
        if a==b:continue
        names=members[a]+members[b]
        years=[int(original[n][k][:4]) for n in names for k in ('first_game','last_game') if original[n][k]]
        if len(ids[a]|ids[b])>1 or (years and max(years)-min(years)>80):
            blocked.append(pair);continue
        keep,drop=sorted((a,b));parent[drop]=keep;ids[keep]|=ids[drop];members[keep]+=members[drop];accepted+=1
    groups=defaultdict(list)
    for a in aliases:groups[find(a['player_id'])].append(a['name'])
    identities=[]
    for player_id,names in sorted(groups.items()):
        canonical=min(names,key=lambda n:(n not in metadata,original[n]['status']!='accepted_proposal',-int(original[n]['games']),n))
        known=[metadata[n] for n in names if n in metadata]
        fid=next(iter(ids[player_id]),'') if len(ids[player_id])==1 else ''
        official=next((x for x in known if x['fide_id']==fid),{})
        for name in sorted(names):
            identities.append(dict(name=name,canonical_name=canonical,player_id=player_id,fide_id=fid,
                **{k:official.get(k,'') for k in ('federation','flag','gender')}))
    # Existing accepted groups must never be split by a registry migration.
    lookup={x['name']:x for x in identities}
    previous=defaultdict(set)
    for row in old['identities']:previous[row['canonical_name']].add(lookup[row['name']]['player_id'])
    if any(len(x)>1 for x in previous.values()):raise ValueError('Registry would split an installed identity')
    for names in [('Anand V','Anand, Viswanathan'),('Wang Hao','Wang, Hao')]:
        if len({lookup[n]['player_id'] for n in names})!=1:raise ValueError('Known regression: '+str(names))
    body=dict(version=2,rebuild_work='full_two_pass_registry_v1',identities=identities)
    body['policy_id']=hashlib.sha256(json.dumps(body,sort_keys=True,ensure_ascii=False).encode()).hexdigest()
    work=BASE/'rebuilds/full_two_pass_registry_v1';work.mkdir(parents=True,exist_ok=True)
    target=work/'identity_policy.json'
    if target.exists() and json.loads(target.read_text(encoding='utf-8'))['policy_id']!=body['policy_id']:
        raise ValueError('Different frozen registry policy already exists; use a new version')
    target.write_text(json.dumps(body,ensure_ascii=False,separators=(',',':')),encoding='utf-8')
    summary=dict(names=len(identities),people=len(groups),consolidated_names=len(identities)-len(groups),
        added_supported_profile_merges=accepted,blocked_profile_merges=len(blocked),split_conflicting_draft_groups=repaired,activated=False)
    (work/'registry_summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))

if __name__=='__main__':main()
