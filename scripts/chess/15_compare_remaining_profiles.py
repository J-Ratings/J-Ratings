"""Evaluate remaining draft profile pairs using original ratings, without FIDE dependence."""
from collections import defaultdict, Counter
import importlib.util
import json
from pathlib import Path

ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('profiles',ROOT/'scripts/chess/12_match_identity_profiles.py')
p=importlib.util.module_from_spec(spec);spec.loader.exec_module(p)
r=p.r
BASE=ROOT/'Chess/pipeline_data'

def main():
    source=BASE/'reference/player_registry_expanded'
    out=BASE/'reference/remaining_profile_evidence';out.mkdir(parents=True,exist_ok=True)
    aliases=list(r.read(source/'aliases.csv'))
    lookup={a['name']:a['player_id'] for a in aliases}
    candidates=list(r.read(source/'remaining_candidates.csv'))
    needed={lookup[c[k]] for c in candidates for k in ('name_a','name_b')}
    context=defaultdict(lambda:defaultdict(list))
    print('Comparing remaining profiles using original recorded ratings; no equivalent-game matching.',flush=True)
    for row in r.read(BASE/'rebuilds/unmerged_identity_inputs_v1/universe/game_history_classical.csv'):
        for name,field in ((row['White'],'WhiteElo'),(row['Black'],'BlackElo')):
            identity=lookup.get(name)
            if identity not in needed:continue
            try:value=float(row[field])
            except (TypeError,ValueError):continue
            if 1000<=value<=3500:context[identity][row['Date'][:4]].append(value)
    comparisons={}; pair_rows=defaultdict(list)
    for c in candidates:
        key=tuple(sorted((lookup[c['name_a']],lookup[c['name_b']])))
        pair_rows[key].append(c)
        if key not in comparisons:comparisons[key]=p.agreement(context[key[0]],context[key[1]])
    supported_neighbors=defaultdict(set)
    for (a,b),proof in comparisons.items():
        if proof['supported']:
            supported_neighbors[a].add(b);supported_neighbors[b].add(a)
    results=[]
    for (a,b),proof in comparisons.items():
        rows=pair_rows[(a,b)]
        conflict=any(c['status']=='conflicting_ids' for c in rows)
        status=('blocked_conflicting_ids' if conflict else
                'supported_unique_pair' if proof['supported'] and len(supported_neighbors[a])==len(supported_neighbors[b])==1 else
                'supported_multiple_candidates' if proof['supported'] else
                'insufficient_recorded_ratings' if proof['years']<3 else 'rating_profiles_disagree')
        results.append(dict(player_a=a,player_b=b,names_a='; '.join(sorted({c['name_a'] for c in rows})),
            names_b='; '.join(sorted({c['name_b'] for c in rows})),status=status,**proof))
    fields=['player_a','player_b','names_a','names_b','status','years','median_difference','max_difference','supported']
    r.write(out/'comparisons.csv',results,fields)
    r.write(out/'supported_pairs.csv',[x for x in results if x['status']=='supported_unique_pair'],fields)
    summary=dict(distinct_profile_pairs=len(results),results=dict(Counter(x['status'] for x in results)),
        ratings_changed=False,activated=False,
        note='Original rating evidence aggregated by draft person, not game equivalence. Missing historical ratings are not evidence against a merge. Supported pairs remain proposals until whole-group validation.')
    (out/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2))

if __name__=='__main__':main()
