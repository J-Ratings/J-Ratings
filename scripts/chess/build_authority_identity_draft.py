"""Consolidate profiles bound to the same documented biography, draft only.

Exact multilingual authority names and previously accepted biography matches
generate person bindings. A cited name change can add a binding. First names
are never made globally interchangeable (William is not always Wilhelm).
"""
from collections import defaultdict
import copy
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import unicodedata

spec=importlib.util.spec_from_file_location('metadata',Path(__file__).with_name('historical_player_metadata.py'))
h=importlib.util.module_from_spec(spec);spec.loader.exec_module(h)
OUT=h.BASE/'reference/authority_identity_draft'

# A documented authority alias, not a global given-name translation rule.
DOCUMENTED_ALIASES=[dict(authority='Q102648',names=['Steinitz, William','Steinitz, Wilhelm'],
    source='https://worldchesshof.org/wp-content/uploads/2025/02/FIDE-ChampBios.pdf',
    evidence='World Chess Hall of Fame biography: Wilhelm (later William) Steinitz',birth=1836,death=1900)]

USER_CONFIRMED_GROUPS=[
    ('Janowski', ['Janowski, Dawid','Janowsky, Dawid Markelowicz']),
    ('Nimzowitsch', ['Nimzowitsch, Aaron','Nimzowitsch, Aron']),
    ('Tartakower', ['Tartakower, Savielly','Tartakower, Saviely']),
    ('Petrov', ['Petrov, Vladimirs','Petrovs, Vladimirs']),
    ('Tseshkovsky', ['Cseshkovsky, Vitaly','Tseshkovsky, Vitaly']),
    ('Huebner', ['Huebner, Robert','Hubner, R.(wh)','Hubner, R.(bl)',
                 'Huebner, R.(wh)','Huebner, R.(bl)']),
    ('KirilGeorgiev', ['Georgiev, Ki','Georgiev, Kiril']),
    ('Panchenko', ['Panchenko, A','Panchenko, Alexander N']),
    ('Gavrikov', ['Gavrikov, V','Gavrikov, Viktor']),
    ('Gligoric', ['Gligori?, Svetozar','Gligoric, Svetozar']),
    ('Kuzmin', ['Kuzmin, Gennadi P','Kuzmin, Gennadiy']),
    ('LotharSchmid', ['Schmid, L','Schmid, Lothar']),
    ('PalBenko', ['Benk?, Pál','Benko, Pal']),
    ('IlyaKan', ['Kan, I','Kan, Ilya A','Kan, Ilia Abramovich']),
    ('MarcAndriaMaurizzi', ['Maurizzi, MarcAndria','Maurizzi, Marc`Andria'])
]


def name_key(name):
    if re.search(r'\d|[/()]',name):return None
    text=unicodedata.normalize('NFKD',name).encode('ascii','ignore').decode().lower()
    tokens=re.findall('[a-z]+',text)
    return tuple(sorted(tokens)) if len(tokens)>=2 and all(len(word)>1 for word in tokens) else None


def preferred_years(item,prop):
    rows=h.claims(item,prop)
    preferred=[row for row in rows if row.get('rank')=='preferred']
    return {year for row in (preferred or rows) if (year:=h.year_of(h.value(row))) is not None}


def career_valid(first,last,item):
    born=preferred_years(item,'P569');died=preferred_years(item,'P570')
    return len(born)==1 and min(born)+8<=first and last<=min(born)+105 and (not died or last<=max(died)+2)


def main():
    OUT.mkdir(parents=True,exist_ok=True)
    active=h.BASE/'reference/identity_resolution/active_policy.json'
    source_bytes=active.read_bytes();policy=json.loads(source_bytes)
    by_name={row['name']:row for row in policy['identities']}
    normalised_aliases=defaultdict(dict)
    for row in policy['identities']:
        normalised_aliases[' '.join(row['name'].split())][row['player_id']]=row
    for name,rows in normalised_aliases.items():
        if len(rows)==1:by_name.setdefault(name,next(iter(rows.values())))
    canonical={row['canonical_name']:row for row in policy['identities']}
    # Website exports trim whitespace; retain the exact internal canonical
    # identity while recognising an unambiguous trimmed export name.
    normalised=defaultdict(dict)
    for row in canonical.values():normalised[' '.join(row['canonical_name'].split())][row['player_id']]=row
    for name,rows in normalised.items():
        if len(rows)==1:canonical.setdefault(name,next(iter(rows.values())))
    entities={}
    for file in h.CACHE.glob('*.json'):
        for qid,item in h.read(file).get('entities',{}).items():entities.setdefault(qid,{}).update(item)
    authority_names=defaultdict(set)
    for qid,item in entities.items():
        occupations={h.value(row).get('id') for row in h.claims(item,'P106')}
        if 'Q10873124' not in occupations and not h.claims(item,'P2962'):continue
        labels=[row['value'] for row in item.get('labels',{}).values()]
        labels += [row['value'] for group in item.get('aliases',{}).values() for row in group]
        for label in labels:
            key=name_key(label)
            if key:authority_names[key].add(qid)
    people={};first={};last={};games=defaultdict(int)
    for pool in ('classical','rapid','blitz','freestyle'):
        folder=h.ROOT/'Chess/data'/pool
        for row in h.read(folder/'players.json'):
            if row['name'] not in canonical:continue
            pid=canonical[row['name']]['player_id']
            people[pid]=canonical[row['name']]['canonical_name'];games[pid]+=int(row.get('games',0))
            last[pid]=max(last.get(pid,0),int(row['last_game'][:4]))
        ids={row['id']:row['name'] for row in h.read(folder/'players.json')}
        for row in h.read(folder/'era_starts.json'):
            name=ids.get(row['id'])
            if name not in canonical:continue
            pid=canonical[name]['player_id'];first[pid]=min(first.get(pid,9999),int(row['era']))
    bindings=defaultdict(set);basis=defaultdict(set)
    for pid,name in people.items():
        for qid in authority_names.get(name_key(name),set()):
            if career_valid(first.get(pid,0),last[pid],entities[qid]):
                bindings[pid].add(qid);basis[pid].add('Exact multilingual authority name and compatible lifetime')
    metadata=h.read(h.OUT/'matched_players.json')
    for name,row in metadata.items():
        if name not in canonical:continue
        pid=canonical[name]['player_id'];qid=row['wikidata_id']
        if pid in first and qid in entities and career_valid(first[pid],last[pid],entities[qid]):
            bindings[pid].add(qid);basis[pid].add('Previously matched biography with compatible lifetime')
    for fact in DOCUMENTED_ALIASES:
        for name in fact['names']:
            if name not in by_name:continue
            pid=by_name[name]['player_id']
            if pid in first and fact['birth']+8<=first[pid] and last[pid]<=fact['death']+2:
                bindings[pid].add(fact['authority']);basis[pid].add(fact['source'])
    groups=defaultdict(set)
    for pid,qids in bindings.items():
        if len(qids)==1:groups[next(iter(qids))].add(pid)
    group_sources={}
    for label,names in USER_CONFIRMED_GROUPS:
        rows=[by_name.get(name) or canonical.get(' '.join(name.split())) for name in names]
        if any(row is None for row in rows):raise RuntimeError('Confirmed name missing from registry: '+label)
        group='user:'+label
        groups[group].update(row['player_id'] for row in rows)
        for row in rows:people.setdefault(row['player_id'],row['canonical_name'])
        group_sources[group]=['User confirmed these profiles are the same person in this chat (2026-11-28)']
        if label=='KirilGeorgiev':
            group_sources[group]=['User explicitly requested this merge (2026-11-29)',
                'Original recorded Elo: 19 overlapping years; median difference 3, p90 16, maximum 32. Krum Georgiev excluded.']
        if label=='IlyaKan':
            group_sources[group]=['User explicitly requested this merge (2026-11-29)',
                'Ilya / Ilia Abramovich Kan; abbreviated I and Ilya A. Igor Kan and Wai Shui Kan excluded.',
                'https://en.wikipedia.org/wiki/Ilya_Kan']
        if label=='MarcAndriaMaurizzi':
            group_sources[group]=['User reported the duplicate profiles in this chat',
                'Both installed website profiles have FIDE ID 36083534.',
                'https://ratings.fide.com/profile/36083534']
        proof={'Panchenko':'13 overlapping original-rating years; median difference 0',
               'Gavrikov':'16 overlapping original-rating years; median difference 0',
               'Gligoric':'15 overlapping original-rating years; median difference 0; maximum 5',
               'Kuzmin':'22 overlapping original-rating years; median difference 0',
               'LotharSchmid':'One comparable original-rating year; identical ratings; lower-confidence abbreviation match',
               'PalBenko':'Three comparable original-rating years; identical ratings; lower-confidence damaged-name match'}
        if label in proof:group_sources[group]=['User authorized merging these likely duplicates (2026-11-29)',proof[label]]
    quality_path=h.BASE/'reference/name_quality/supported_merges.json'
    quality_receipt=h.BASE/'reference/name_quality/receipt.json'
    if quality_path.exists():
        if h.read(quality_receipt)['policy_sha256']!=hashlib.sha256(source_bytes).hexdigest():
            raise RuntimeError('Run investigate_name_quality.py before using its identity proposals')
        for index,pair in enumerate(h.read(quality_path)):
            group='quality:'+str(index)
            groups[group].update((pair['player_a'],pair['player_b']))
            group_sources[group]=[pair['basis'], 'https://ratings.fide.com/profile/'+pair['fide_id'],
                'Original recorded Elo: '+json.dumps({key:pair[key] for key in ('years','median_difference','p90_difference','max_difference')})]
    parent={row['player_id']:row['player_id'] for row in policy['identities']}
    accepted=[];held=[];components={pid:{pid} for pid in parent};quarantined_ids=set()
    def find(pid):
        while parent[pid]!=pid:parent[pid]=parent[parent[pid]];pid=parent[pid]
        return pid
    for qid,members in sorted(groups.items()):
        roots={find(pid) for pid in members}
        if len(roots)<2:continue
        members=set().union(*(components[root] for root in roots))
        fids={row['fide_id'] for row in policy['identities'] if row['player_id'] in members and row.get('fide_id')}
        names=sorted(people[pid] for pid in members)
        if len(fids)>1 and not qid.startswith('user:'):
            held.append(dict(authority=qid,names=names,reason='Conflicting installed FIDE IDs'));continue
        if len(fids)>1:quarantined_ids.update(members)
        if qid in ('user:Gavrikov','user:Kuzmin'):
            # Historic GM aliases currently carry a modern namesake's ID.
            # Merge the supported game identities without propagating that ID.
            quarantined_ids.update(members)
        keep=max(members,key=lambda pid:(games[pid],pid))
        if qid=='user:IlyaKan':keep=by_name['Kan, Ilya A']['player_id']
        for pid in members:parent[pid]=keep
        for root in roots:components.pop(root)
        components[keep]=members
        evidence=group_sources.get(qid,sorted({source for pid in members for source in basis[pid]}))
        if qid.startswith('Q'):evidence=evidence+['https://www.wikidata.org/wiki/'+qid]
        accepted.append(dict(authority=qid,names=names,target_name=people[keep],target_id=keep,
                             sources=evidence,quarantined_conflicting_fide_ids=sorted(fids) if members.intersection(quarantined_ids) else [],
                             profiles_consolidated=len(roots)-1))
    draft=copy.deepcopy(policy)
    draft['rebuild_work']='full_two_pass_authority_identities_v4'
    draft['authority_identity_evidence']=accepted
    originals={row['player_id']:row for row in policy['identities']}
    group_ids=defaultdict(set)
    for row in policy['identities']:
        if row.get('fide_id') and row['player_id'] not in quarantined_ids:group_ids[find(row['player_id'])].add(row['fide_id'])
    for row in draft['identities']:
        target=find(row['player_id'])
        row['player_id']=target
        row['canonical_name']=originals[target]['canonical_name']
        row['fide_id']=next(iter(group_ids[target])) if len(group_ids[target])==1 else ''
        for field in ('federation','flag','gender'):row[field]='' if target in quarantined_ids else originals[target].get(field,'')
    # Prominent namesakes must remain separate in every transitive draft.
    assert parent[by_name['Petrosian, Tigran V']['player_id']]!=parent[by_name['Petrosian, Tigran L']['player_id']]
    assert parent[by_name['Steinitz, William']['player_id']]==parent[by_name['Steinitz, Wilhelm']['player_id']]
    draft.pop('policy_id',None)
    draft['policy_id']=hashlib.sha256(json.dumps(draft,sort_keys=True,ensure_ascii=False).encode()).hexdigest()
    h.write(OUT/'identity_policy_draft.json',draft)
    summary=dict(merge_groups=len(accepted),profiles_consolidated=sum(row['profiles_consolidated'] for row in accepted),
                 accepted=accepted,held=held,held_groups=len(held),ratings_changed=False,policy_activated=False,
                 note='Authority-linked draft. Restored source self-opponents and duplicate-copy validation still required before activation.')
    h.write(OUT/'summary.json',summary)
    h.write(OUT/'receipt.json',dict(source_policy_sha256=hashlib.sha256(source_bytes).hexdigest(),
                                  code_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest()))
    if active.read_bytes()!=source_bytes:raise RuntimeError('Active policy changed while drafting')
    print(json.dumps({key:value for key,value in summary.items() if key not in ('accepted','held')},indent=2))


if __name__=='__main__':main()
