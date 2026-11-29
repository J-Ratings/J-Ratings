"""Build a draft internal identity registry and historical candidates, without Elo changes."""
import csv
from collections import defaultdict
import importlib.util
import json
from pathlib import Path
import uuid

ROOT=Path(__file__).resolve().parents[2]
BASE=ROOT/'Chess/pipeline_data'
spec=importlib.util.spec_from_file_location('resolver',ROOT/'scripts/chess/07_resolve_identities.py')
r=importlib.util.module_from_spec(spec);spec.loader.exec_module(r)


def career_compatible(a,b):
    dates=[x[:4] for row in (a,b) for x in (row['first_game'],row['last_game']) if x]
    if not dates: return False
    return max(map(int,dates))-min(map(int,dates))<=80


def main():
    out=BASE/'reference/player_registry_draft'
    out.mkdir(parents=True,exist_ok=True)
    rows=list(r.read(BASE/'reference/identity_resolution_unmerged/resolved_identities.csv'))
    by_name={x['name']:x for x in rows}
    parent={n:n for n in by_name}
    ids={n:({x['fide_id']} if x['status']=='accepted_proposal' else set()) |
         {v.strip() for v in x['source_ids'].split(';') if v.strip()} for n,x in by_name.items()}
    def find(n):
        while parent[n]!=n:
            parent[n]=parent[parent[n]];n=parent[n]
        return n
    links=[]
    def link(a,b,reason):
        x,y=find(a),find(b)
        if x==y:return
        if len(ids[x]|ids[y])>1:return
        parent[y]=x;ids[x]|=ids[y]
        links.append(dict(name=a,other_name=b,reason=reason))
    official=defaultdict(list)
    for row in rows:
        if row['status']=='accepted_proposal':official[row['fide_id']].append(row['name'])
    for names in official.values():
        for name in names[1:]:link(names[0],name,'existing accepted FIDE identity')
    profile_path=BASE/'reference/profile_identity_proposals/proposals.csv'
    if profile_path.exists():
        for p in r.read(profile_path):
            if p['name'] in by_name and p['canonical_name'] in by_name:
                link(p['canonical_name'],p['name'],'draft: multi-year original-rating profile support')
    # Formatting equivalence is conservative: preserve word order, accents and
    # spelling. Comma/order changes and initials need separate candidate evidence.
    formatting=defaultdict(list)
    import re
    for name in by_name:
        key=' '.join(re.findall(r'[^\W_]+',name.casefold(),flags=re.UNICODE))
        formatting[key].append(name)
    for names in formatting.values():
        for name in names[1:]:
            if career_compatible(by_name[names[0]],by_name[name]):
                link(names[0],name,'draft: identical ordered words; punctuation/case only; compatible career')
    groups=defaultdict(list)
    for name in by_name:groups[find(name)].append(name)
    # Persist assigned IDs on subsequent runs. Never silently join two previously
    # assigned IDs; such a change needs an explicit redirect in a later activation.
    registry_path=out/'aliases.csv'
    prior={x['name']:x['player_id'] for x in r.read(registry_path)} if registry_path.exists() else {}
    aliases=[];people=[]
    for root,names in sorted(groups.items()):
        old={prior[n] for n in names if n in prior}
        if len(old)>1:raise RuntimeError('Draft groups changed across assigned IDs; preserve registry and review redirects first.')
        player_id=next(iter(old)) if old else 'chess:'+str(uuid.uuid4())
        canonical=min(names,key=lambda n:(by_name[n]['status']!='accepted_proposal',-int(by_name[n]['games']),n))
        for name in names:aliases.append(dict(name=name,player_id=player_id,canonical_name=canonical))
        people.append(dict(player_id=player_id,canonical_name=canonical,fide_id=next(iter(ids[find(root)]),''),aliases=len(names)))
    # Indexed candidate generation includes historical people with no FIDE entry.
    full=defaultdict(set); initials=defaultdict(set)
    for name in by_name:
        if r.full_name(name):
            full[r.token_key(name)].add(name)
            if ',' in name:
                family,given=name.split(',',1)
                initials[(r.normalized(family),''.join(t[0] for t in r.normalized(given).split()))].add(name)
            else:
                words=r.normalized(name).split()
                initials[(' '.join(words[:-1]),words[-1][0])].add(name)
                initials[(words[-1],''.join(t[0] for t in words[:-1]))].add(name)
    candidates=[];seen=set()
    def candidate(a,b,reason):
        if find(a)==find(b) or not career_compatible(by_name[a],by_name[b]):return
        key=tuple(sorted((a,b)))
        if key in seen:return
        seen.add(key)
        conflict=len(ids[find(a)]|ids[find(b)])>1
        candidates.append(dict(name_a=a,name_b=b,reason=reason,status='conflicting_ids' if conflict else 'needs_evidence',
            first_a=by_name[a]['first_game'],last_a=by_name[a]['last_game'],first_b=by_name[b]['first_game'],last_b=by_name[b]['last_game'],
            historical=bool(by_name[a]['last_game'] and by_name[b]['last_game'] and max(by_name[a]['last_game'],by_name[b]['last_game'])<'1971')))
    for names in full.values():
        names=sorted(names)
        for i,a in enumerate(names):
            for b in names[i+1:]:candidate(a,b,'same full-name tokens, possible name order/accent variant')
    for a in by_name:
        key=r.family_initials(a)
        if key:
            for b in initials[key]:candidate(a,b,'compatible surname and initials')
    r.write(registry_path,aliases,['name','player_id','canonical_name'])
    r.write(out/'players.csv',people,['player_id','canonical_name','fide_id','aliases'])
    r.write(out/'merge_evidence.csv',links,['name','other_name','reason'])
    r.write(out/'historical_candidates.csv',candidates,['name_a','name_b','reason','status','first_a','last_a','first_b','last_b','historical'])
    summary=dict(input_names=len(rows),draft_people=len(people),consolidated_names=len(rows)-len(people),
        people_without_fide=sum(not p['fide_id'] for p in people),remaining_candidate_pairs=len(candidates),
        historical_candidate_pairs=sum(c['historical'] for c in candidates),ratings_changed=False,activated=False,
        note='Draft only. Career compatibility filters candidates; it does not prove identity. Historical initial/order candidates are not automatically merged.')
    (out/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2));print('Reports:',out)


if __name__=='__main__':main()
