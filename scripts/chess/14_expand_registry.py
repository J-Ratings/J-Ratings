"""Extend draft identities using reversible full-name forms, independent of FIDE."""
import csv
from collections import defaultdict, Counter
import importlib.util
import json
from pathlib import Path
import re

ROOT=Path(__file__).resolve().parents[2]
BASE=ROOT/'Chess/pipeline_data/reference'
spec=importlib.util.spec_from_file_location('registry',ROOT/'scripts/chess/13_build_player_registry.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
r=m.r


def forms(name):
    # Digits may deliberately distinguish namesakes. Encoding loss cannot prove
    # equivalence. Never remove either to justify a merge.
    if re.search(r'\d|\ufffd',name):return set()
    n=r.normalized(name)
    if not r.full_name(name):return set()
    result={n}
    if ',' in name:
        family,given=name.split(',',1)
        result.add(r.normalized(given+' '+family))
    return result


def main():
    source=BASE/'player_registry_draft'
    out=BASE/'player_registry_expanded';out.mkdir(parents=True,exist_ok=True)
    people={x['player_id']:x for x in r.read(source/'players.csv')}
    aliases=list(r.read(source/'aliases.csv'))
    context={x['name']:x for x in r.read(BASE/'identity_resolution_unmerged/resolved_identities.csv')}
    parent={p:p for p in people}
    ids={p:({v['fide_id']} if v['fide_id'] else set()) for p,v in people.items()}
    members=defaultdict(list)
    for a in aliases:members[a['player_id']].append(a['name'])
    def find(p):
        while parent[p]!=p:parent[p]=parent[parent[p]];p=parent[p]
        return p
    groups=defaultdict(set)
    for a in aliases:
        for form in forms(a['name']):groups[form].add(a['player_id'])
    evidence=[];blocked=[]
    for form, players in sorted(groups.items()):
        roots=sorted({find(p) for p in players})
        if len(roots)<2:continue
        # Whole-group checks prevent a chain from crossing conflicting IDs or
        # implausibly long career spans.
        names=[n for p in roots for n in members[p]]
        dates=[context[n][k][:4] for n in names for k in ('first_game','last_game') if context[n][k]]
        all_ids=set().union(*(ids[p] for p in roots))
        reason='conflicting IDs' if len(all_ids)>1 else ('career span exceeds 80 years' if dates and max(map(int,dates))-min(map(int,dates))>80 else '')
        if reason:
            blocked.append(dict(form=form,names='; '.join(sorted(names)),reason=reason));continue
        keep=min(roots,key=lambda p:(not bool(ids[p]),p))
        for p in roots:
            if p==keep:continue
            evidence.append(dict(from_player_id=p,to_player_id=keep,form=form,reason='same full-name spelling after accent/case normalization or explicit comma reversal',names='; '.join(members[p])))
            parent[p]=keep;ids[keep]|=ids[p];members[keep].extend(members[p])
    for a in aliases:
        a['player_id']=find(a['player_id'])
    canonical={}
    for p in set(a['player_id'] for a in aliases):
        names=members[p]
        canonical[p]=min(names,key=lambda n:(context[n]['status']!='accepted_proposal',-int(context[n]['games']),n))
    for a in aliases:a['canonical_name']=canonical[a['player_id']]
    r.write(out/'aliases.csv',aliases,['name','player_id','canonical_name'])
    r.write(out/'redirects.csv',[dict(from_player_id=p,to_player_id=find(p)) for p in parent if find(p)!=p],['from_player_id','to_player_id'])
    r.write(out/'merge_evidence.csv',evidence,['from_player_id','to_player_id','form','reason','names'])
    r.write(out/'blocked_groups.csv',blocked,['form','names','reason'])
    remaining=[]
    lookup={a['name']:a['player_id'] for a in aliases}
    for c in r.read(source/'historical_candidates.csv'):
        if lookup[c['name_a']]!=lookup[c['name_b']]:remaining.append(c)
    r.write(out/'remaining_candidates.csv',remaining,['name_a','name_b','reason','status','first_a','last_a','first_b','last_b','historical'])
    summary=dict(input_names=len(aliases),draft_people=len(canonical),total_consolidated_names=len(aliases)-len(canonical),
        additional_profiles_consolidated=len(people)-len(canonical),blocked_full_name_groups=len(blocked),
        remaining_candidate_pairs=len(remaining),remaining_by_reason=dict(Counter(c['reason'] for c in remaining)),
        ratings_changed=False,activated=False,
        note='Draft extension only. Initials alone are not merged. Digits and damaged text are not discarded. Existing IDs retained via explicit redirects.')
    (out/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))
    for target in ('Anand V','Wang Hao'):
        found=lookup[target];names=[a['name'] for a in aliases if a['player_id']==found]
        print(target,':',names)


if __name__=='__main__':main()
