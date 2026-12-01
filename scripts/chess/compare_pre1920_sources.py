"""Read-only pre-1920 comparison; candidate additions require review, never auto-import."""
from pathlib import Path
from collections import defaultdict,Counter
import csv,json,time,hashlib,re,importlib.util
ROOT=Path(__file__).resolve().parents[2];BASE=ROOT/'Chess/pipeline_data'
OUT=BASE/'imports/pre1920_three_sources'
spec=importlib.util.spec_from_file_location('historical_audit',ROOT/'scripts/chess/audit_pgnmentor_import.py')
a=importlib.util.module_from_spec(spec);spec.loader.exec_module(a)

def write(path,rows,fields):
    with path.open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.DictWriter(f,fieldnames=fields,extrasaction='ignore');w.writeheader();w.writerows(rows)

def main():
    started=time.monotonic();report=OUT/'report';report.mkdir(parents=True,exist_ok=True)
    paths=[(s,p) for s in ('britbase','chesscache','chessnerd') for p in sorted((OUT/s).rglob('*')) if p.suffix.lower()=='.pgn']
    for source_name in ('britbase','chesscache','chessnerd'):
        if not any(s==source_name for s,_ in paths):print(f'WARNING: no PGNs available for {source_name}; its coverage is NOT assessed.',flush=True)
    if not paths:raise RuntimeError('No downloaded PGNs. Run download_pre1920_sources.py first, or place PGNs in the source folders.')
    policy=json.loads((BASE/'reference/identity_resolution/active_policy.json').read_text(encoding='utf-8'))
    exact={x['name']:x['player_id'] for x in policy['identities']};norm=defaultdict(set)
    for x in policy['identities']:norm[a.r.token_key(x['name'])].add(x['player_id'])
    def identity(name):
        if name in exact:return exact[name]
        candidates=norm[a.r.token_key(name)]
        return next(iter(candidates)) if len(candidates)==1 and a.r.full_name(name) else 'name:'+a.r.token_key(name)
    def pair(row):return identity(row.get('White','')),identity(row.get('Black',''))
    def early(row):return row.get('Date','')[:4].isdigit() and 1<=int(row['Date'][:4])<1920
    # Reuse the existing Ajedrez header cache only when its source receipt matches.
    source=BASE/'source/Ajedrez Data - OTB.pgn';cached=BASE/'imports/pgnmentor/audit/ajedrez_historical_headers.csv'
    receipt=BASE/'imports/pgnmentor/audit/ajedrez_scan_receipt.json'
    valid=False
    if cached.exists() and receipt.exists():
        old=json.loads(receipt.read_text(encoding='utf-8'));valid=old.get('source_bytes')==source.stat().st_size and old.get('source_mtime_ns')==source.stat().st_mtime_ns
    if valid:
        print('Reusing validated Ajedrez historical header cache.',flush=True)
        with cached.open(encoding='utf-8-sig',newline='') as f:baseline=[r for r in csv.DictReader(f) if early(r)]
    else:
        local=report/'ajedrez_pre1920.csv';sig=report/'ajedrez_receipt.json'
        signature={'bytes':source.stat().st_size,'mtime':source.stat().st_mtime_ns,'scanner':hashlib.sha256(Path(a.__file__).read_bytes()+Path(a.scanner.__file__).read_bytes()).hexdigest()}
        if not (local.exists() and sig.exists() and json.loads(sig.read_text())==signature):
            print('Scanning Ajedrez once for pre-1920 records; this may take several minutes.',flush=True)
            write(local,a.records(source,minimum_year=1,before_year=1920),a.FIELDS);sig.write_text(json.dumps(signature),encoding='utf-8')
        with local.open(encoding='utf-8-sig',newline='') as f:baseline=list(csv.DictReader(f))
    # Previously compiled PGN Mentor additions are part of the existing collection.
    imported=BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'
    if not imported.exists():imported=BASE/'imports/pgnmentor/compiled/accepted_games.csv'
    if imported.exists():
        with imported.open(encoding='utf-8-sig',newline='') as f:baseline.extend(r for r in csv.DictReader(f) if early(r))
    by_moves=defaultdict(list);by_pair_year=defaultdict(list)
    for r in baseline:
        by_pair_year[(*pair(r),r['Date'][:4])].append(r)
        if int(r.get('plies') or 0)>=20:by_moves[(r['move_hash'],r.get('FEN',''))].append(r)
    incoming=[];inventory=[]
    for source_name,path in paths:
        rows=list(a.records(path,minimum_year=1,before_year=1920))
        inventory.append(dict(source=source_name,file=str(path.relative_to(OUT)),pre1920=len(rows)))
        for r in rows:r.update(source=source_name,source_file=str(path.relative_to(OUT)));incoming.append(r)
        print(f'{source_name}: {path.name}: {len(rows):,} pre-1920 records; elapsed {time.monotonic()-started:.1f}s',flush=True)
    # Index all incoming sources before classification, so overlap counts are independent of source order.
    cross=defaultdict(list)
    for i,r in enumerate(incoming):
        if int(r.get('plies') or 0)>=20:cross[(r['move_hash'],r.get('FEN',''))].append((i,r))
    for i,r in enumerate(incoming):
        plies=int(r.get('plies') or 0);key=(r['move_hash'],r.get('FEN',''))
        matches=by_moves.get(key,[]) if plies>=20 else []
        strong=[x for x in matches if pair(x)==pair(r) and a.equivalent(x,r)]
        other=[(j,x) for j,x in cross.get(key,[]) if j!=i and pair(x)==pair(r) and a.equivalent(x,r)]
        r['other_source_copies']='; '.join(sorted({x['source'] for _,x in other if x['source']!=r['source']}))
        r['duplicate_of_incoming']=next((f"{x['source_file']}#{x['source_game']}" for j,x in other if j<i),'')
        flags=[]
        if r['Result'] not in ('1-0','0-1','1/2-1/2'):flags.append('unknown result')
        if plies<20:flags.append('short/stub game')
        if r['FEN'] or r['SetUp']=='1' or r['Variant'].lower() not in ('','standard','chess'):flags.append('nonstandard setup')
        if re.search(r'simul|blindfold|odds|consultation|exhibition|cable|correspondence|rapid|blitz',r['Event'],re.I):flags.append('event needs classification')
        if '?' in r['Date']:flags.append('incomplete date')
        r['review_notes']='; '.join(flags)
        if strong:r['status']='existing_duplicate'
        elif matches:r['status']='matching_moves_review_names_or_metadata'
        elif by_pair_year.get((*pair(r),r['Date'][:4])):r['status']='same_players_year_review'
        elif flags:r['status']='held_for_review'
        elif r['duplicate_of_incoming']:r['status']='incoming_duplicate'
        else:r['status']='candidate_new'
        r['existing_match']= '; '.join(f"{x.get('source_file','')}#{x.get('source_game','')}" for x in strong[:5])
    fields=['source','status','source_file','source_game','Date','White','Black','Result','Event','Round','plies','other_source_copies','duplicate_of_incoming','existing_match','review_notes']
    write(report/'all_pre1920_games.csv',incoming,fields)
    write(report/'candidate_new_games.csv',[r for r in incoming if r['status']=='candidate_new'],fields)
    write(report/'needs_review.csv',[r for r in incoming if 'review' in r['status']],fields)
    write(report/'files.csv',inventory,['source','file','pre1920'])
    counts=Counter((r['source'],r['status']) for r in incoming)
    summary=[dict(source=s,status=k,games=n) for (s,k),n in sorted(counts.items())]
    write(report/'summary.csv',summary,['source','status','games'])
    years=Counter((r['source'],r['Date'][:4],r['status']) for r in incoming)
    write(report/'by_year.csv',[dict(source=s,year=y,status=k,games=n) for (s,y,k),n in sorted(years.items())],['source','year','status','games'])
    (report/'README.txt').write_text('Comparison baseline: Ajedrez historical records plus compiled PGN Mentor additions. Active identity aliases resolve names. Same mapped players, full move sequence (20+ plies), setup and compatible date/result/round establish clear duplicates. Same moves with different names/metadata and same players/year are held for review. Candidate new means no match found by these checks, not proven unique; aliases, transcription errors, shortened scores and other sources can cause missed overlap. Cross-source copies are reported. Unknown-year games are excluded; 1920 is excluded. No imports, ratings or public files changed.\n',encoding='utf-8')
    print('\nSource / status / count',flush=True)
    for r in summary:print(f"{r['source']}: {r['status']}: {r['games']:,}",flush=True)
    print(f'COMPLETE in {time.monotonic()-started:.1f}s. Reports: {report}',flush=True)
if __name__=='__main__':main()
