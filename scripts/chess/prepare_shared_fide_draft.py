"""Merge every shared installed FIDE ID in a draft; live ratings stay untouched."""
from collections import defaultdict
import copy
import hashlib
import json
import re

import historical_player_metadata as h

OUT=h.BASE/'reference/shared_fide_identity_draft'


def merge_policy(policy, usage=None):
    usage=usage or {}
    groups=defaultdict(set)
    people={}
    for row in policy['identities']:
        people.setdefault(row['player_id'],row)
        if row.get('fide_id'):groups[str(row['fide_id'])].add(row['player_id'])
    mapping={pid:pid for pid in people}
    accepted=[]
    for fid,members in sorted(groups.items()):
        if len(members)<2:continue
        def score(pid):
            row=people[pid];name=row['canonical_name']
            clean=not re.search(r'[`?\ufffd]|https?://',name)
            return (clean,',' in name,usage.get(name.strip(),0),
                    sum(bool(row.get(k)) for k in ('federation','flag','gender')),name)
        target=max(members,key=score)
        for pid in members:
            if mapping[pid]!=pid:raise ValueError('One identity has conflicting FIDE IDs; cannot choose an arbitrary ID.')
            mapping[pid]=target
        accepted.append(dict(fide_id=fid,names=sorted(people[pid]['canonical_name'] for pid in members),
            target_name=people[target]['canonical_name'],profiles_consolidated=len(members)-1))
    draft=copy.deepcopy(policy)
    for row in draft['identities']:
        target=people[mapping[row['player_id']]]
        row.update(player_id=target['player_id'],canonical_name=target['canonical_name'])
        if target.get('fide_id'):row['fide_id']=target['fide_id']
        for key in ('federation','flag','gender'):
            if target.get(key):row[key]=target[key]
    return draft,accepted


def main():
    active=h.BASE/'reference/identity_resolution/active_policy.json'
    before=active.read_bytes();policy=json.loads(before)
    usage=defaultdict(int)
    for pool in ('classical','rapid','blitz','freestyle'):
        for row in h.read(h.ROOT/'Chess/data'/pool/'players.json'):
            usage[row['name']]+=row['games']
    draft,accepted=merge_policy(policy,usage)
    summary=dict(merge_groups=len(accepted),profiles_consolidated=sum(r['profiles_consolidated'] for r in accepted),
        accepted=accepted,ratings_changed=False,policy_activated=False)
    if accepted:
        draft['start_rank_baseline_work']=policy.get('start_rank_baseline_work',policy['rebuild_work'])
        draft['rebuild_work']='full_two_pass_shared_fide_'+hashlib.sha256(before).hexdigest()[:10]
        draft['shared_fide_id_merge_rule']=True
        draft['shared_fide_id_merge_evidence']=accepted
        draft.pop('policy_id',None)
        draft['policy_id']=hashlib.sha256(json.dumps(draft,sort_keys=True,ensure_ascii=False).encode()).hexdigest()
        h.write(OUT/'identity_policy_draft.json',draft)
    h.write(OUT/'summary.json',summary)
    if active.read_bytes()!=before:raise RuntimeError('Active policy changed while drafting.')
    print(json.dumps({k:v for k,v in summary.items() if k!='accepted'},indent=2))


if __name__=='__main__':main()
