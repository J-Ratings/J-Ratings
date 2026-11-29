"""Read-only comparison of PGN Mentor's Spassky collection and local variants."""
from collections import Counter,defaultdict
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
a=module('import_audit','audit_pgnmentor_import.py')
download=module('player_download','download_historical_players.py')
OUT=BASE/'imports/pgnmentor/comparisons/spassky'

def is_spassky(name):
    return bool(re.search(r'(?<![a-z])spassk(?:y|i|ij|ii)(?![a-z])',name,re.I))

def targeted_records(path):
    headers={};moves=[];number=0;selected=False
    def finish():
        if not any(is_spassky(headers.get(c,'')) for c in ('White','Black')):return None
        tokens=a.scanner.mainline(''.join(moves))
        result={k:headers.get(k,'') for k in a.FIELDS}
        result.update(source_file=path.name,source_game=number,plies=len(tokens),
            move_hash=hashlib.sha256(' '.join(tokens).encode()).hexdigest() if tokens else '')
        return result
    with path.open(encoding='utf-8-sig',errors='replace') as f:
        for line in f:
            match=a.TAG.match(line.strip()) if line.lstrip().startswith('[') else None
            if match and match[1]=='Event':
                row=finish()
                if row:yield row
                headers={};moves=[];number+=1;selected=False
                if number%200000==0:print(f'Ajedrez: {number:,} source records scanned',flush=True)
            if match:
                headers.setdefault(match[1],match[2])
                if match[1] in ('White','Black') and is_spassky(match[2]):selected=True
            elif selected:moves.append(line)
        row=finish()
        if row:yield row

def subject(row):
    sides=[c for c in ('White','Black') if is_spassky(row[c])]
    return sides[0] if len(sides)==1 else None

def game_key(row):
    side=subject(row)
    if not side or int(row['plies'])<20:return None
    return side,row['move_hash'],row['FEN'],row['Variant'].lower() or 'standard'

def profile(rows):
    names=Counter();dates=Counter();total=precise=0
    for row in rows:
        side=subject(row)
        if not side:continue
        total+=1;names[row[side]]+=1
        date=row['Date']
        if re.fullmatch(r'\d{4}\.\d{2}\.\d{2}',date) and '.00' not in date:precise+=1
        if date[:4].isdigit():dates[date[:3]+'0s']+=1
    return dict(games=total,subject_name_variants=dict(names),decades=dict(sorted(dates.items())),
                complete_dates=precise,complete_date_percent=round(100*precise/total,1) if total else 0)

def main():
    OUT.mkdir(parents=True,exist_ok=True)
    if (BASE/'Elo/two_pass_install_in_progress.rds').exists():raise RuntimeError('Ratings installation in progress; run this comparison after the rebuild finishes.')
    history_paths=sorted((BASE/'Elo').glob('game_history_*.csv'))
    start_stats={str(p):(p.stat().st_size,p.stat().st_mtime_ns) for p in history_paths}
    path=OUT/'Spassky.pgn'
    if not path.exists():
        data=download.d.pgn_payload(download.fetch('https://www.pgnmentor.com/players/Spassky.zip'))
        temp=path.with_suffix('.pgn.part');temp.write_bytes(data);temp.replace(path)
    elif not download.d.valid_pgn(path.read_bytes()):raise ValueError('Existing Spassky download is invalid; preserved for inspection')
    mentor=list(targeted_records(path))
    source=BASE/'source/Ajedrez Data - OTB.pgn'
    signature=dict(bytes=source.stat().st_size,mtime_ns=source.stat().st_mtime_ns,
                   code=hashlib.sha256(Path(__file__).read_bytes()).hexdigest())
    cache=OUT/'ajedrez_spassky.csv';receipt=OUT/'scan_receipt.json'
    if not (cache.exists() and receipt.exists() and json.loads(receipt.read_text())==signature):
        print('Scanning Ajedrez for Spassky variants once. No ratings or mappings changed.',flush=True)
        temp=cache.with_suffix('.csv.part');a.write(temp,targeted_records(source),a.FIELDS);temp.replace(cache)
        receipt.write_text(json.dumps(signature),encoding='utf-8')
    existing=list(a.r.read(cache))
    live=[];live_stats=defaultdict(lambda:dict(games=0,first='',last=''))
    for history in history_paths:
        pool=history.stem.removeprefix('game_history_')
        for row in a.r.read(history):
            for side in ('White','Black'):
                if is_spassky(row[side]):
                    s=live_stats[(pool,row[side])];s['games']+=1;date=row['Date']
                    s['first']=min(s['first'],date) if s['first'] else date;s['last']=max(s['last'],date)
    for (pool,name),stats in sorted(live_stats.items()):live.append(dict(pool=pool,name=name,**stats))
    a.write(OUT/'current_profiles.csv',live,['pool','name','games','first','last'])
    # Compare exact normalized full move sequences. Subject/opponent name
    # differences are reported, never applied as identity merges.
    index=defaultdict(list)
    for row in existing:
        key=game_key(row)
        if key:index[key].append(row)
    pairs=[];mentor_matched=set();old_matched=set();unmatched=[];conflicts=[]
    for row in mentor:
        candidates=index.get(game_key(row),[])
        matches=[old for old in candidates if a.date_compatible(old['Date'],row['Date']) and old['Result']==row['Result']]
        if matches:
            mentor_matched.add(row['source_game'])
            for old in matches:
                old_matched.add(old['source_game']);side=subject(row);other='Black' if side=='White' else 'White'
                pairs.append(dict(mentor_game=row['source_game'],existing_game=old['source_game'],
                    mentor_name=row[side],existing_name=old[side],mentor_opponent=row[other],existing_opponent=old[other],
                    mentor_date=row['Date'],existing_date=old['Date'],mentor_round=row['Round'],existing_round=old['Round'],
                    mentor_event=row['Event'],existing_event=old['Event']))
        else:unmatched.append(row)
        for old in candidates:
            if old not in matches:conflicts.append(dict(mentor_game=row['source_game'],existing_game=old['source_game'],mentor_date=row['Date'],existing_date=old['Date'],mentor_result=row['Result'],existing_result=old['Result']))
    fields=['mentor_game','existing_game','mentor_name','existing_name','mentor_opponent','existing_opponent','mentor_date','existing_date','mentor_round','existing_round','mentor_event','existing_event']
    a.write(OUT/'matched_game_comparison.csv',pairs,fields)
    a.write(OUT/'mentor_without_exact_match.csv',unmatched,a.FIELDS)
    a.write(OUT/'existing_without_exact_match.csv',[x for x in existing if x['source_game'] not in old_matched],a.FIELDS)
    a.write(OUT/'date_result_conflicts.csv',conflicts,['mentor_game','existing_game','mentor_date','existing_date','mentor_result','existing_result'])
    variants=Counter((x['mentor_name'],x['existing_name']) for x in pairs)
    a.write(OUT/'matched_name_variants.csv',[dict(mentor_name=k[0],existing_name=k[1],matched_pairs=v) for k,v in variants.items()],['mentor_name','existing_name','matched_pairs'])
    # Detect outputs changing underneath the comparison.
    if start_stats!={str(p):(p.stat().st_size,p.stat().st_mtime_ns) for p in history_paths}:raise RuntimeError('Rating histories changed during comparison; rerun once the build finishes.')
    summary=dict(pgnmentor=profile(mentor),ajedrez_source=profile(existing),current_profiles=live,
        mentor_games_with_exact_match=len(mentor_matched),existing_records_with_exact_match=len(old_matched),
        mentor_without_exact_match=len(mentor)-len(mentor_matched),same_moves_date_or_result_conflicts=len(conflicts),
        ratings_changed=False,aliases_changed=False,
        note='Candidate Spassky surname variants only; not all are assumed to be Boris. PGN Mentor raw collection vs Ajedrez raw source differs from filtered current rating histories. Nonmatches are not necessarily new games.')
    (OUT/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2));print('Reports:',OUT,flush=True)

if __name__=='__main__':main()
