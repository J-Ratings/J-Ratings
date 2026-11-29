"""Audit dedicated collections vs raw Ajedrez and calculated profile variants."""
from collections import Counter,defaultdict
import csv
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import time

ROOT=Path(__file__).resolve().parents[2];BASE=ROOT/'Chess/pipeline_data'
spec=importlib.util.spec_from_file_location('player_download',ROOT/'scripts/chess/download_historical_players.py')
download=importlib.util.module_from_spec(spec);spec.loader.exec_module(download)
OUT=BASE/'imports/pgnmentor/comparisons/name_consistency'
TARGETS={'Fischer':('fischer',{'robert','bobby'},'r'),
         'Botvinnik':('botvinnik',{'mikhail','michail'},'m'),
         'Spassky':('spassky',{'boris'},'b'),
         'Keres':('keres',{'paul'},'p')}
TAG=re.compile(r'^\[(\w+)\s+"(.*)"\]\s*$')
FAMILY=re.compile(r'(?<![a-z])(?:fischer|botvinnik|spassk(?:y|i|ij|ii)|keres)(?![a-z])',re.I)
FIELDS=['source_game','Event','Date','White','Black','Result']

def normalize(name):
    name=re.sub(r'\s*\((?:wh|bl)\)\s*$','',name,flags=re.I)
    name=re.sub(r'\s+\(?(?:URS|RUS|FRA|USA|EST|GER|FID|CFR)\)?$','',name)
    return ' '.join(re.findall('[a-z]+',name.lower()))

def candidate(name,stem):
    family,firsts,initial=TARGETS[stem]
    words=normalize(name).split()
    if stem=='Spassky':words=['spassky' if w in ('spasski','spasskij','spasskii') else w for w in words]
    if family not in words:return False
    given=[w for w in words if w!=family]
    # An initial is only a candidate, never proof that the identity is the same.
    return not given or given[0] in firsts or (len(given[0])<=2 and given[0].startswith(initial))

def records(path,progress=False,only_candidates=False):
    headers={};number=0;selected=False
    with path.open(encoding='utf-8-sig',errors='replace') as f:
        for line in f:
            if not line.lstrip().startswith('['):continue
            match=TAG.match(line.strip())
            if not match:continue
            tag,value=match.groups()
            if tag=='Event':
                if headers and (selected or not only_candidates):yield dict(headers,source_game=number)
                headers={};number+=1;selected=False
                if progress and number%200000==0:print(f'Ajedrez: {number:,} records scanned',flush=True)
            if tag in FIELDS:
                headers.setdefault(tag,value)
                if tag in ('White','Black') and FAMILY.search(value):selected=True
        if headers and (selected or not only_candidates):yield dict(headers,source_game=number)

def write(path,rows,fields):
    with path.open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.DictWriter(f,fieldnames=fields,extrasaction='ignore');w.writeheader();w.writerows(rows)

def stats(rows,stem):
    counts=Counter();ambiguous=0;no_subject=0
    for row in rows:
        names=[row.get(side,'') for side in ('White','Black') if candidate(row.get(side,''),stem)]
        if len(names)==1:counts[names[0]]+=1
        elif names:ambiguous+=1
        else:no_subject+=1
    total=sum(counts.values());normal=Counter()
    for name,count in counts.items():normal[normalize(name)]+=count
    return dict(candidate_subject_records=total,raw_name_variants=len(counts),format_normalized_variants=len(normal),
        dominant_name_share_percent=round(100*max(counts.values())/total,2) if total else 0,
        raw_names=dict(counts.most_common()),format_normalized_names=dict(normal.most_common()),
        two_possible_subjects=ambiguous,no_candidate_subject=no_subject)

def main():
    OUT.mkdir(parents=True,exist_ok=True)
    if (BASE/'Elo/two_pass_install_in_progress.rds').exists():raise RuntimeError('Wait for the current rebuild to finish.')
    rating_files=sorted((BASE/'Elo').glob('final_ratings_*.csv'))
    ratings_before={str(p):(p.stat().st_size,p.stat().st_mtime_ns) for p in rating_files}
    mentor={}
    manifest={}
    for stem in TARGETS:
        locations=[OUT/(stem+'.pgn'),BASE/'imports/pgnmentor/player_collections/raw'/(stem+'.pgn')]
        if stem=='Spassky':locations.append(BASE/'imports/pgnmentor/comparisons/spassky/Spassky.pgn')
        path=next((p for p in locations if p.exists()),None)
        if path is None:
            time.sleep(2)
            data=download.d.pgn_payload(download.fetch(f'https://www.pgnmentor.com/players/{stem}.zip'))
            path=OUT/(stem+'.pgn');tmp=path.with_suffix('.pgn.part');tmp.write_bytes(data);tmp.replace(path)
        if not download.d.valid_pgn(path.read_bytes()):raise ValueError('Invalid collection: '+str(path))
        mentor[stem]=list(records(path))
        manifest[stem]=dict(path=str(path.relative_to(BASE)),sha256=hashlib.sha256(path.read_bytes()).hexdigest())
        print(f'{stem}: {len(mentor[stem]):,} PGN Mentor records loaded.',flush=True)
    source=BASE/'source/Ajedrez Data - OTB.pgn'
    signature=dict(bytes=source.stat().st_size,mtime_ns=source.stat().st_mtime_ns,scanner_version=1)
    cache=OUT/'ajedrez_candidate_headers.csv';receipt=OUT/'scan_receipt.json'
    if not (cache.exists() and receipt.exists() and json.loads(receipt.read_text())==signature):
        print('Scanning Ajedrez once for all four players. No ratings or aliases change.',flush=True)
        temp=cache.with_suffix('.csv.part');write(temp,records(source,progress=True,only_candidates=True),FIELDS);temp.replace(cache)
        receipt.write_text(json.dumps(signature),encoding='utf-8')
    with cache.open(encoding='utf-8-sig',newline='') as f:existing=list(csv.DictReader(f))
    current=defaultdict(list)
    for path in rating_files:
        with path.open(encoding='utf-8-sig',newline='') as f:
            for row in csv.DictReader(f):
                for stem in TARGETS:
                    if candidate(row['name'],stem):
                        current[stem].append(dict(pool=path.stem.removeprefix('final_ratings_'),name=row['name'],games=int(row['games'])))
    results={};variant_rows=[]
    for stem in TARGETS:
        # Filter source rows to this surname before computing missing/ambiguous
        # counts. Other people with the same surname remain candidates only.
        source_rows=[row for row in existing if any(candidate(row.get(s,''),stem) for s in ('White','Black'))]
        ment=stats(mentor[stem],stem);old=stats(source_rows,stem)
        results[stem]=dict(pgnmentor=ment,ajedrez=old,current_profiles=current[stem])
        for label,result in (('PGN Mentor',ment),('Ajedrez',old)):
            for name,count in result['raw_names'].items():variant_rows.append(dict(player=stem,source=label,name=name,records=count,normalized_name=normalize(name)))
        print(f"{stem}: Mentor {ment['raw_name_variants']} raw / {ment['format_normalized_variants']} normalized name forms; dominant form {ment['dominant_name_share_percent']}%. Ajedrez {old['raw_name_variants']} raw / {old['format_normalized_variants']} normalized forms.",flush=True)
    after={str(p):(p.stat().st_size,p.stat().st_mtime_ns) for p in rating_files}
    if after!=ratings_before or source.stat().st_size!=signature['bytes'] or source.stat().st_mtime_ns!=signature['mtime_ns']:raise RuntimeError('Inputs changed during comparison; rerun after the build finishes.')
    summary=dict(players=results,ratings_changed=False,aliases_changed=False,
        note='A four-player sample, not a database-wide guarantee. Raw variants and punctuation/country-tag normalized variants are separate metrics. Same-surname/compatible-initial records are candidates, not confirmed identity matches. Raw source counts include possible repeated games.')
    (OUT/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    (OUT/'download_receipt.json').write_text(json.dumps(manifest,indent=2),encoding='utf-8')
    write(OUT/'name_variants.csv',variant_rows,['player','source','name','records','normalized_name'])
    print('\nDETAILED NAME COUNTS\n'+json.dumps(results,indent=2),flush=True)
    print('Reports:',OUT,flush=True)

if __name__=='__main__':main()
