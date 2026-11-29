"""Stage historical PGNs and source-priority evidence; never changes live inputs."""
import argparse
from collections import Counter, defaultdict
import csv
import hashlib
import importlib.util
import json
from pathlib import Path
import re

ROOT=Path(__file__).resolve().parents[2];BASE=ROOT/'Chess/pipeline_data'
def module(name,file):
    spec=importlib.util.spec_from_file_location(name,ROOT/'scripts/chess'/file)
    value=importlib.util.module_from_spec(spec);spec.loader.exec_module(value);return value
r=module('names','07_resolve_identities.py')
scanner=module('scanner','09_audit_flagged_pgns.py')
TAG=re.compile(r'^\[(\w+)\s+"(.*)"\]\s*$')
FIELDS=['source_file','source_game','Event','Date','Round','White','Black','Result','WhiteElo','BlackElo','StudyName','Variant','FEN','SetUp','move_hash','plies']

def records(path, minimum_year=1800, before_year=1950):
    headers={};moves=[];number=0
    def finish():
        if not headers:return None
        match=re.match(r'^(\d{4})',headers.get('Date',''))
        if not match or not minimum_year<=int(match[1])<before_year:return None
        tokens=scanner.mainline(''.join(moves))
        row={k:headers.get(k,'') for k in FIELDS}
        row.update(source_file=path.name,source_game=number,plies=len(tokens),
            move_hash=hashlib.sha256(' '.join(tokens).encode()).hexdigest() if tokens else '')
        return row
    with path.open(encoding='utf-8-sig',errors='replace') as stream:
        for line in stream:
            match=TAG.match(line.strip()) if line.lstrip().startswith('[') else None
            if match and match[1]=='Event':
                row=finish()
                if row:yield row
                headers={};moves=[];number+=1
                if number%200000==0:print(f'{path.name}: {number:,} records scanned',flush=True)
            if match:headers.setdefault(match[1],match[2])
            elif headers.get('Date','')[:4].isdigit() and minimum_year<=int(headers['Date'][:4])<before_year:moves.append(line)
        row=finish()
        if row:yield row

def write(path,rows,fields):
    with path.open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.DictWriter(f,fieldnames=fields,extrasaction='ignore');w.writeheader();w.writerows(rows)

def date_compatible(a,b):
    aa=a.replace('-','.').split('.');bb=b.replace('-','.').split('.')
    return len(aa)==len(bb)==3 and aa[0]==bb[0] and all(x==y or '?' in x or '?' in y for x,y in zip(aa,bb))

def round_known(value):return bool(re.fullmatch(r'[1-9]\d*(?:\.\d+)*',value))

def equivalent(a,b):
    if not date_compatible(a['Date'],b['Date']):return False
    if a['Result']!=b['Result']:return False
    if round_known(a['Round']) and round_known(b['Round']) and a['Round']!=b['Round']:return False
    # Short opening coincidences never establish duplicate games.
    return min(int(a['plies']),int(b['plies']))>=20 and a['move_hash']==b['move_hash'] and a['FEN']==b['FEN']

def main(imports_only=False):
    staging=BASE/'imports/pgnmentor';out=staging/'audit';out.mkdir(parents=True,exist_ok=True)
    paths=sorted(staging.glob('*.pgn'))
    if not paths:raise ValueError('No downloaded PGNs found')
    policy_path=BASE/'reference/identity_resolution/active_policy.json'
    policy=json.loads(policy_path.read_text(encoding='utf-8'))
    exact={x['name']:x for x in policy['identities']};keys=defaultdict(dict)
    for x in policy['identities']:
        if not re.search(r'\d|\ufffd',x['name']):keys[r.token_key(x['name'])][x['player_id']]=x
    mapping={}
    def identity(name):
        if name in mapping:return mapping[name]
        row=exact.get(name)
        candidates=keys[r.token_key(name)] if not re.search(r'\d|\ufffd',name) else {}
        if row:answer=(row['player_id'],row['canonical_name'],'existing_alias')
        elif len(candidates)==1 and r.full_name(name):
            row=next(iter(candidates.values()));answer=(row['player_id'],row['canonical_name'],'unique_full_name_variant')
        elif not candidates and r.full_name(name) and not re.search(r'\d|\ufffd',name):
            answer=('new:'+r.token_key(name),name,'new_profile_proposal')
        else:answer=('','','unresolved')
        mapping[name]=answer;return answer
    incoming=[]
    for path in paths:
        for row in records(path):
            w=identity(row['White']);b=identity(row['Black'])
            reason=''
            if not w[0] or not b[0]:reason='unresolved name'
            elif w[0]==b[0]:reason='self opponent after mapping'
            elif row['Result'] not in ('1-0','0-1','1/2-1/2'):reason='unfinished/unknown result'
            elif row['FEN'] or row['SetUp']=='1' or row['Variant'] not in ('','Standard','Chess'):reason='nonstandard setup/variant'
            elif re.search(r'simul|blindfold|odds|consultation|exhibition',row['Event'],re.I):reason='special event needs classification'
            row.update(white_id=w[0],black_id=b[0],canonical_white=w[1],canonical_black=b[1],hold_reason=reason)
            incoming.append(row)
    write(out/'name_mapping.csv',[dict(name=n,player_id=v[0],canonical_name=v[1],status=v[2]) for n,v in sorted(mapping.items())],['name','player_id','canonical_name','status'])
    extra=['white_id','black_id','canonical_white','canonical_black','hold_reason']
    write(out/'incoming_games.csv',incoming,FIELDS+extra)
    print(f'Staged {len(incoming):,} dated historical games; name mapping: {dict(Counter(v[2] for v in mapping.values()))}',flush=True)
    if imports_only:
        print('Import-only audit complete. Existing source overlap has NOT been scanned.',flush=True);return
    source=BASE/'source/Ajedrez Data - OTB.pgn'
    signature=dict(source_bytes=source.stat().st_size,source_mtime_ns=source.stat().st_mtime_ns,
        scanner_sha256=hashlib.sha256(Path(__file__).read_bytes()+Path(scanner.__file__).read_bytes()).hexdigest())
    cache=out/'ajedrez_historical_headers.csv';receipt=out/'ajedrez_scan_receipt.json'
    if not (cache.exists() and receipt.exists() and json.loads(receipt.read_text())==signature):
        print('Scanning historical Ajedrez records once; no rating calculation.',flush=True)
        temporary=cache.with_suffix('.csv.part')
        write(temporary,records(source),FIELDS);temporary.replace(cache)
        receipt.write_text(json.dumps(signature),encoding='utf-8')
    lookup=defaultdict(list)
    for row in incoming:
        if not row['hold_reason'] and int(row['plies'])>=20:
            lookup[(row['white_id'],row['black_id'],row['move_hash'],row['FEN'])].append(row)
    overlaps=[];conflicts=[];seen=set()
    with cache.open(encoding='utf-8-sig',newline='') as f:
        for old in csv.DictReader(f):
            w=identity(old['White']);b=identity(old['Black'])
            candidates=lookup.get((w[0],b[0],old['move_hash'],old['FEN']),[])
            matches=[new for new in candidates if equivalent(old,new)]
            for new in matches:
                overlaps.append(dict(existing_file=old['source_file'],existing_game=old['source_game'],
                    existing_date=old['Date'],existing_event=old['Event'],existing_white=old['White'],existing_black=old['Black'],
                    preferred_file=new['source_file'],preferred_game=new['source_game'],preferred_date=new['Date'],
                    canonical_white=new['canonical_white'],canonical_black=new['canonical_black'],reason='same mapped players, >=20-ply full move sequence, setup and compatible date/result/round'))
                seen.add((new['source_file'],new['source_game']))
            for new in candidates:
                if new not in matches:conflicts.append(dict(existing_file=old['source_file'],existing_game=old['source_game'],preferred_file=new['source_file'],preferred_game=new['source_game'],reason='moves and mapped players match but date/result/round conflict; do not auto-replace'))
    overlap_fields=['existing_file','existing_game','existing_date','existing_event','existing_white','existing_black','preferred_file','preferred_game','preferred_date','canonical_white','canonical_black','reason']
    write(out/'priority_replacements.csv',overlaps,overlap_fields)
    write(out/'conflicting_metadata.csv',conflicts,['existing_file','existing_game','preferred_file','preferred_game','reason'])
    # Internal import overlap is reported independently; never silently count
    # both a match collection and the same games inside a tournament collection.
    internal=[]
    for group in lookup.values():
        for i,a in enumerate(group):
            for b in group[i+1:]:
                if equivalent(a,b):internal.append(dict(file_a=a['source_file'],game_a=a['source_game'],file_b=b['source_file'],game_b=b['source_game']))
    write(out/'internal_overlap.csv',internal,['file_a','game_a','file_b','game_b'])
    summary=dict(staged_files=len(paths),historical_games=len(incoming),name_statuses=dict(Counter(identity(n)[2] for n in {x[c] for x in incoming for c in ('White','Black')})),
        held_games=sum(bool(x['hold_reason']) for x in incoming),mentor_records_matching_existing=len(seen),
        existing_records_with_preferred_copy=len({(x['existing_file'],x['existing_game']) for x in overlaps}),
        internal_overlap_pairs=len(internal),conflicting_metadata_pairs=len(conflicts),ratings_changed=False,
        imported_into_live_pipeline=False,priority='PGN Mentor over Ajedrez for verified duplicates',
        note='Nonmatches are not proven new: unresolved names, short/truncated games and metadata conflicts can hide overlap. Review audit before compiling replacement inputs.')
    (out/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2));print('Reports:',out)

if __name__=='__main__':
    parser=argparse.ArgumentParser();parser.add_argument('--imports-only',action='store_true')
    main(parser.parse_args().imports_only)
