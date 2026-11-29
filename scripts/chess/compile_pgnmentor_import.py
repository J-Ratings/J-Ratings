"""Compile staged additions and priority replacements; no live data writes."""
from collections import defaultdict, Counter
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import uuid
import argparse

ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('audit',ROOT/'scripts/chess/audit_pgnmentor_import.py')
a=importlib.util.module_from_spec(spec);spec.loader.exec_module(a)
r=a.r;BASE=a.BASE

def names_match(a,b):
    if ',' not in a or ',' not in b:return False
    af,ag=a.split(',',1);bf,bg=b.split(',',1)
    av=r.normalized(ag).split();bv=r.normalized(bg).split()
    return r.normalized(af)==r.normalized(bf) and av and bv and av[0]==bv[0] and (set(av)<=set(bv) or set(bv)<=set(av)) and all(len(t)>1 for t in av+bv)

def main(include_players=False):
    staging=BASE/'imports/pgnmentor';audit=staging/'audit';out=staging/('compiled_with_players' if include_players else 'compiled')
    out.mkdir(parents=True,exist_ok=True)
    if not (audit/'summary.json').exists():raise ValueError('Run the full import audit first')
    cache=audit/'ajedrez_historical_headers.csv'
    scan=json.loads((audit/'ajedrez_scan_receipt.json').read_text())
    original=BASE/'source/Ajedrez Data - OTB.pgn'
    if scan['source_bytes']!=original.stat().st_size or scan['source_mtime_ns']!=original.stat().st_mtime_ns:raise ValueError('Ajedrez changed since overlap scan')
    policy=json.loads((BASE/'reference/identity_resolution/active_policy.json').read_text(encoding='utf-8'))
    exact={x['name']:x for x in policy['identities']};keys=defaultdict(dict);family=defaultdict(dict)
    for x in policy['identities']:
        if not re.search(r'\d|\ufffd',x['name']):
            keys[r.token_key(x['name'])][x['player_id']]=x
            if ',' in x['name'] and r.full_name(x['name']):family[r.normalized(x['name'].split(',',1)[0])][x['player_id']]=x
    mapping={};new={}
    def identity(name):
        if name in mapping:return mapping[name]
        row=exact.get(name);reason='existing_alias'
        if row is None and r.full_name(name) and not re.search(r'\d|\ufffd',name):
            candidates=keys[r.token_key(name)]
            if len(candidates)==1:row=next(iter(candidates.values()));reason='unique_full_name_variant'
            elif not candidates:
                middle={pid:x for pid,x in family[r.normalized(name.split(',',1)[0])].items() if names_match(name,x['name'])} if ',' in name else {}
                if len(middle)==1:row=next(iter(middle.values()));reason='unique_full_given_name_extension'
                elif not middle:
                    key=r.token_key(name)
                    if key not in new:
                        new[key]=dict(name=name,canonical_name=name,player_id='chess:'+str(uuid.uuid5(uuid.NAMESPACE_URL,'jratings/pgnmentor/'+key)),fide_id='',federation='',flag='',gender='')
                    row=new[key];reason='new_profile'
        if row is None:answer=None
        else:answer=dict(row,match_reason=reason)
        mapping[name]=answer;return answer
    incoming=[];held=[];signatures=defaultdict(list)
    paths=sorted(staging.glob('*.pgn'))
    player_paths=sorted((staging/'player_collections/raw').glob('*.pgn')) if include_players else []
    if include_players and not player_paths:raise ValueError('No complete player collections downloaded')
    paths+=player_paths
    if len({p.name for p in paths})!=len(paths):raise ValueError('Source filenames collide across event/player collections')
    for path in paths:
        # Dedicated collections retain the whole career, including Philidor's
        # eighteenth-century records. Event imports retain their original scope.
        for row in a.records(path,minimum_year=1 if path in player_paths else 1800,before_year=10000 if path in player_paths else 1950):
            w,b=identity(row['White']),identity(row['Black'])
            reason=''
            if not w or not b:reason='unresolved name'
            elif w['player_id']==b['player_id']:reason='self opponent'
            elif row['Result'] not in ('1-0','0-1','1/2-1/2'):reason='unfinished result'
            elif row['FEN'] or row['SetUp']=='1' or row['Variant'] not in ('','Standard','Chess'):reason='nonstandard setup'
            elif int(row['plies'])<20:reason='short/incomplete game: overlap cannot be established reliably'
            elif re.search(r'simul|blindfold|odds|consultation|exhibition',row['Event'],re.I):reason='special event classification'
            elif re.search(r'\b(blitz|rapid|speed|lightning)\b',row['Event'],re.I):reason='nonclassical event needs classification'
            row.update(hold_reason=reason,canonical_white=w['canonical_name'] if w else '',canonical_black=b['canonical_name'] if b else '')
            if reason:held.append(row);continue
            row.update(white_id=w['player_id'],black_id=b['player_id'])
            signatures[(row['white_id'],row['black_id'],row['move_hash'],row['FEN'])].append(row)
            incoming.append(row)
    # Prefer the most precise date/round within the downloaded collection.
    kept=[];internal=[];index=defaultdict(list)
    def precision(row):return (row['Date'].count('?'),not a.round_known(row['Round']),row['source_file'],int(row['source_game']))
    for key,group in signatures.items():
        for row in sorted(group,key=precision):
            matches=[x for x in index[key] if a.equivalent(row,x)]
            if len(matches)==1:
                internal.append(dict(file=row['source_file'],game=row['source_game'],kept_file=matches[0]['source_file'],kept_game=matches[0]['source_game']));continue
            if len(matches)>1:
                held.append(dict(row,hold_reason='ambiguous internal overlap'));continue
            index[key].append(row);kept.append(row)
    replacements=[];conflict_incoming=set();conflicts=[];matched=set()
    for old in r.read(cache):
        w,b=identity(old['White']),identity(old['Black'])
        if not w or not b:continue
        key=(w['player_id'],b['player_id'],old['move_hash'],old['FEN'])
        candidates=index.get(key,[])
        matches=[x for x in candidates if a.equivalent(old,x)]
        if len(matches)==1:
            row=matches[0];ref=(row['source_file'],row['source_game']);matched.add(ref)
            replacements.append(dict(old,preferred_file=row['source_file'],preferred_game=row['source_game']))
        elif matches:
            conflict_incoming.update((x['source_file'],x['source_game']) for x in matches)
        # Same trajectory with conflicting metadata is a concrete uncertainty.
        # Hold the import rather than retaining two possible copies in Elo.
        for row in candidates:
            if row not in matches and row['Date'][:4]==old['Date'][:4]:
                ref=(row['source_file'],row['source_game']);conflict_incoming.add(ref)
                conflicts.append(dict(file=ref[0],game=ref[1],existing_game=old['source_game'],reason='same players and full moves but date/result/round conflict'))
    accepted=[]
    for row in kept:
        ref=(row['source_file'],row['source_game'])
        if ref in conflict_incoming:held.append(dict(row,hold_reason='existing metadata conflict'));continue
        accepted.append(row)
    accepted_refs={(x['source_file'],x['source_game']) for x in accepted}
    replacements=[x for x in replacements if (x['preferred_file'],x['preferred_game']) in accepted_refs]
    used_names={x[k] for x in accepted for k in ('White','Black')}
    identities=list(policy['identities'])
    for name in sorted(used_names):
        if name not in exact:
            row=mapping[name];identities.append({k:(name if k=='name' else row.get(k,'')) for k in ('name','canonical_name','player_id','fide_id','federation','flag','gender')})
    # Ensure every canonical label also exists as a named policy row.
    known={x['name'] for x in identities}
    for row in list(identities):
        if row['canonical_name'] not in known:
            identities.append(dict(row,name=row['canonical_name']));known.add(row['canonical_name'])
    policy['identities']=identities;policy['rebuild_work']='full_two_pass_pgnmentor_players_v1' if include_players else 'full_two_pass_pgnmentor_v1'
    policy['import_priority']='PGN Mentor over confirmed equivalent Ajedrez records'
    policy['import_inputs']=[str(x.relative_to(BASE)).replace('\\','/') for x in sorted(paths)]
    policy.pop('policy_id',None)
    policy['policy_id']=hashlib.sha256(json.dumps(policy,sort_keys=True,ensure_ascii=False).encode()).hexdigest()
    (out/'identity_policy.json').write_text(json.dumps(policy,ensure_ascii=False,separators=(',',':')),encoding='utf-8')
    fields=a.FIELDS+['canonical_white','canonical_black','hold_reason','white_id','black_id']
    a.write(out/'accepted_games.csv',accepted,fields);a.write(out/'held_games.csv',held,fields)
    a.write(out/'replace_existing.csv',replacements,a.FIELDS+['preferred_file','preferred_game'])
    a.write(out/'internal_exclusions.csv',internal,['file','game','kept_file','kept_game'])
    a.write(out/'metadata_conflicts.csv',conflicts,['file','game','existing_game','reason'])
    a.write(out/'name_mapping.csv',[dict(name=n,canonical_name=x['canonical_name'] if x else '',status=x['match_reason'] if x else 'unresolved') for n,x in mapping.items()],['name','canonical_name','status'])
    receipt_paths=[*sorted(paths),BASE/'reference/identity_resolution/active_policy.json']
    receipt={str(x.relative_to(BASE)).replace('\\','/'):hashlib.sha256(x.read_bytes()).hexdigest() for x in receipt_paths}
    (out/'input_receipt.json').write_text(json.dumps(receipt,indent=2),encoding='utf-8')
    summary=dict(player_collection_files=len(player_paths),accepted_mentor_records=len(accepted),accepted_before_1880=sum(x['Date'][:4]<'1880' for x in accepted),
        accepted_before_1900=sum(x['Date'][:4]<'1900' for x in accepted),held_records=len(held),
        held_reasons=dict(Counter(x['hold_reason'] for x in held)),internal_copies_excluded=len(internal),
        raw_existing_records_to_replace=len({x['source_game'] for x in replacements}),
        note='Replacement rows must still reconcile with prepared calculation records. Genuine nonmatches are accepted. Ratings and live inputs unchanged.')
    (out/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8');print(json.dumps(summary,indent=2))

if __name__=='__main__':
    parser=argparse.ArgumentParser();parser.add_argument('--include-players',action='store_true')
    main(parser.parse_args().include_players)
