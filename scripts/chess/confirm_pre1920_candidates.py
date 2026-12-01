"""Broader, read-only move-score comparison. Stages likely additions; never imports."""
from pathlib import Path
from collections import defaultdict,Counter
import csv,json,time,re,hashlib,importlib.util,difflib
import chess
from datetime import datetime
ROOT=Path(__file__).resolve().parents[2]
spec=importlib.util.spec_from_file_location('review',ROOT/'scripts/chess/review_pre1920_candidates.py')
r=importlib.util.module_from_spec(spec);spec.loader.exec_module(r)
BASE=r.BASE;STAGE=r.c.OUT;OUT=STAGE/'confirmation'
VERSION='1'
TAG=re.compile(r'^\[(\w+)\s+"(.*)"\]\s*$')

def decode(data):
    try:return data.decode('utf-8-sig')
    except UnicodeDecodeError:return data.decode('cp1252',errors='replace')

def records(path,refs=None):
    """Stream all records, retaining only pre-1920 moves or requested record numbers."""
    headers={};moves=[];number=0;read_bytes=0;reported=time.monotonic()
    with path.open('rb') as f:
        for line in f:
            read_bytes+=len(line)
            if time.monotonic()-reported>15:
                print(f'  {path.name}: {read_bytes/path.stat().st_size:.0%} read',flush=True);reported=time.monotonic()
            if line.lstrip().startswith(b'['):
                text=decode(line).strip();m=TAG.match(text)
                if m and m[1]=='Event':
                    if headers and moves:yield number,headers,''.join(moves)
                    number+=1;headers={};moves=[]
                if m:headers.setdefault(m[1],m[2])
            elif headers and (refs is None or number in refs):
                year=headers.get('Date','')[:4]
                if year.isdigit() and 1<=int(year)<1920:moves.append(decode(line))
        if headers and moves:yield number,headers,''.join(moves)

def tokens(text):return r.c.a.scanner.mainline(text)
def grams(seq,n=12,step=6):
    return {tuple(seq[i:i+n]) for i in range(0,len(seq)-n+1,step)}

def relation(a,b):
    """Returns evidence for review, never automatic deletion."""
    if min(len(a),len(b))<20:return None
    common=next((i for i,(x,y) in enumerate(zip(a,b)) if x!=y),min(len(a),len(b)))
    if a==b:return ('identical_moves',1.0,common)
    if common==min(len(a),len(b)):return ('shortened_score',1.0,common)
    # Only compare similar lengths; long shared openings alone prove nothing.
    if min(len(a),len(b))/max(len(a),len(b))<0.65:return None
    ratio=difflib.SequenceMatcher(None,a,b,autojunk=False).ratio()
    if ratio>=0.88 and (common>=12 or ratio>=0.95):return ('similar_score',round(ratio,4),common)
    return None

def valid_date(value):
    try:
        datetime.strptime(value,'%Y.%m.%d');return True
    except ValueError:return False

def legal(seq):
    board=chess.Board()
    try:
        for san in seq:board.push_san(san)
        return ''
    except ValueError as e:return str(e)

def write(path,rows,fields):return r.c.write(path,rows,fields)

def main():
    started=time.monotonic();OUT.mkdir(parents=True,exist_ok=True)
    with (STAGE/'report/remaining_candidates.csv').open(encoding='utf-8-sig',newline='') as f:shortlist=list(csv.DictReader(f))
    wanted=defaultdict(set)
    for row in shortlist:wanted[row['source_file']].add(int(row['source_game']))
    incoming=[]
    for filename,refs in wanted.items():
        for n,h,moves in records(STAGE/filename,refs):
            if n in refs:incoming.append(dict(h,source_file=filename,source_game=n,tokens=tokens(moves),movetext=moves))
    if len(incoming)!=len(shortlist):raise RuntimeError('Shortlist and downloaded PGNs do not agree')
    print(f'Checking {len(incoming)} candidates; no rating passes or public exports.',flush=True)
    # Existing Ajedrez plus only PGN Mentor records actually accepted by compilation.
    accepted=BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'
    if not accepted.exists():accepted=BASE/'imports/pgnmentor/compiled/accepted_games.csv'
    source_refs=defaultdict(set)
    with accepted.open(encoding='utf-8-sig',newline='') as f:
        for row in csv.DictReader(f):
            if row.get('Date','')[:4].isdigit() and int(row['Date'][:4])<1920:source_refs[row['source_file']].add(int(row['source_game']))
    inputs=[(BASE/'source/Ajedrez Data - OTB.pgn',None)]
    for name,refs in source_refs.items():
        choices=[BASE/'imports/pgnmentor'/name,BASE/'imports/pgnmentor/player_collections/raw'/name]
        found=[p for p in choices if p.exists()]
        if len(found)!=1:raise RuntimeError(f'Expected one existing PGN Mentor source for {name}, found {len(found)}')
        inputs.append((found[0],refs))
    signature={'version':VERSION,'scanner':hashlib.sha256(Path(r.c.a.scanner.__file__).read_bytes()).hexdigest(),'inputs':[(str(p.relative_to(BASE)),p.stat().st_size,p.stat().st_mtime_ns,sorted(refs) if refs is not None else None) for p,refs in inputs]}
    receipt=OUT/'existing_scores_receipt.json';cache=OUT/'existing_scores.jsonl'
    # Normalize tuples to JSON-compatible lists for repeatable receipt checks.
    signature=json.loads(json.dumps(signature))
    if not(cache.exists() and receipt.exists() and json.loads(receipt.read_text(encoding='utf-8'))==signature):
        print('Reading existing pre-1920 scores once (including the 3 GB Ajedrez file). Subsequent runs reuse this cache.',flush=True)
        tmp=cache.with_suffix('.jsonl.part');total=0
        with tmp.open('w',encoding='utf-8') as f:
            for path,refs in inputs:
                for n,h,moves in records(path,refs):
                    seq=tokens(moves)
                    if len(seq)<20:continue
                    row={k:h.get(k,'') for k in ('White','Black','Date','Result','Event','Round','FEN')}
                    row.update(source_file=str(path.relative_to(BASE)),source_game=n,tokens=seq)
                    f.write(json.dumps(row,ensure_ascii=False)+'\n');total+=1
                print(f'  Cached {total:,} existing scores; elapsed {time.monotonic()-started:.1f}s',flush=True)
        tmp.replace(cache);receipt.write_text(json.dumps(signature),encoding='utf-8')
    else:print('Reusing validated existing move-score cache.',flush=True)
    with cache.open(encoding='utf-8') as f:existing=[json.loads(line) for line in f]
    # Shared 12-move-token sequences retrieve possible duplicates even with
    # different names, years, colours or move numbering. Full similarity decides review.
    index=defaultdict(set)
    for i,row in enumerate(existing):
        for g in grams(row['tokens']):index[g].add(i)
    # Same-surname pairs add recall for scores whose differences disrupt n-grams.
    family_index=defaultdict(set)
    for i,row in enumerate(existing):
        w,b=r.parts(row['White']),r.parts(row['Black'])
        if w and b:family_index[w[0],b[0]].add(i)
    decisions=[];evidence=[];seen=[];staged=[]
    for number,row in enumerate(incoming,1):
        seq=row['tokens'];possible=set()
        for g in grams(seq,step=1):possible.update(index.get(g,()))
        w,b=r.parts(row['White']),r.parts(row['Black'])
        if w and b:possible.update(family_index.get((w[0],b[0]),()))
        matches=[]
        for i in possible:
            old=existing[i];match=relation(seq,old['tokens'])
            if match:matches.append((old,match))
        internal=[(old,relation(seq,old['tokens'])) for old in seen]
        internal=[(old,m) for old,m in internal if m]
        error=legal(seq)
        reason='';status='likely_new'
        if matches:status='hold_possible_existing_score';reason='Existing full, shortened or substantially similar move score'
        elif internal:status='hold_duplicate_candidate';reason='Substantially matching score elsewhere in candidate batch'
        elif error:status='hold_illegal_or_unparsed_moves';reason=error
        elif not w or not b or any(len(t)==1 for t in w[1]+b[1]) or '\ufffd' in row['White']+row['Black']:status='hold_player_identity';reason='Incomplete or damaged player name'
        elif not valid_date(row['Date']):status='hold_date';reason='Incomplete date'
        elif row.get('Result') not in ('1-0','0-1','1/2-1/2'):status='hold_result';reason='Unfinished or unknown result'
        elif row.get('FEN') or row.get('SetUp')=='1' or row.get('Variant','').lower() not in ('','standard','chess'):status='hold_setup';reason='Nonstandard setup'
        elif re.search(r'\b(sim(?:ul\w*)?|blindf\w*|odds|consultation|exhibition|cable|correspondence|rapid|blitz|handicap|casual\w*|friendly)\b',row.get('Event',''),re.I):status='hold_event';reason='Event needs inclusion review'
        if status=='likely_new':staged.append(row)
        seen.append(row)
        decisions.append(dict(source_file=row['source_file'],source_game=row['source_game'],Date=row['Date'],White=row['White'],Black=row['Black'],Event=row.get('Event',''),Result=row['Result'],plies=len(seq),decision=status,reason=reason,existing_matches=len(matches),candidate_matches=len(internal)))
        for old,match in matches+internal:
            evidence.append(dict(candidate_file=row['source_file'],candidate_game=row['source_game'],match_file=old['source_file'],match_game=old['source_game'],match_date=old.get('Date',''),match_white=old.get('White',''),match_black=old.get('Black',''),kind=match[0],similarity=match[1],common_opening_plies=match[2]))
        if number%50==0:print(f'Compared {number}/{len(incoming)}; elapsed {time.monotonic()-started:.1f}s',flush=True)
    fields=['source_file','source_game','Date','White','Black','Event','Result','plies','decision','reason','existing_matches','candidate_matches']
    write(OUT/'decisions.csv',decisions,fields)
    write(OUT/'likely_new_games.csv',[d for d in decisions if d['decision']=='likely_new'],fields)
    write(OUT/'overlap_evidence.csv',evidence,['candidate_file','candidate_game','match_file','match_game','match_date','match_white','match_black','kind','similarity','common_opening_plies'])
    # Analysis-only PGN, explicitly separate from pipeline source/import activation.
    with (OUT/'likely_new_games.pgn').open('w',encoding='utf-8',newline='\n') as f:
        for row in staged:
            for k in ('Event','Site','Date','Round','White','Black','Result'):
                value=row.get(k,'?').replace('\\','\\\\').replace('"','\\"')
                f.write(f'[{k} "{value}"]\n')
            f.write('\n'+row['movetext'].strip()+'\n\n')
    counts=Counter(d['decision'] for d in decisions)
    summary={'candidates':len(incoming),'existing_scores':len(existing),'decisions':dict(counts),'elapsed_seconds':round(time.monotonic()-started,1),'ratings_changed':False,'limitations':['Likely new is reasonable-confidence screening, not proof. Name misspellings, heavily corrupted scores and missing baseline records can evade matching.','Identities are not merged. Full names in the staged PGN still require identity-policy reconciliation before rating import.','Existing comparison includes raw Ajedrez and accepted PGN Mentor records; excluded old source records are conservatively treated as potential overlaps.']}
    (OUT/'summary.json').write_text(json.dumps(summary,indent=2),encoding='utf-8')
    print(json.dumps(summary,indent=2),flush=True);print('Reports and staged PGN:',OUT,flush=True)
if __name__=='__main__':main()
