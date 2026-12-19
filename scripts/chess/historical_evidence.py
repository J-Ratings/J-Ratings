"""Read-only evidence for all rated pre-2000 classical games, across events."""
from pathlib import Path
import csv, re, hashlib, mmap, time
from collections import defaultdict, Counter
from audit_pgnmentor_import import scanner
from speed_classification import time_control_category

BASE = Path(__file__).resolve().parents[2]/'Chess/pipeline_data'
AJ = 'Ajedrez Data - OTB.pgn'
HEAD = re.compile(rb'^\[(\w+) "(.*)"\]\r?$',re.M)
DATE = re.compile(rb'\[Date "(\d{4})')
def raw_games(before=2000):
    with (BASE/'source'/AJ).open('rb') as f, mmap.mmap(f.fileno(),0,access=mmap.ACCESS_READ) as m:
        pos=m.find(b'[Event "')
        while pos>=0:
            end=m.find(b'\n[Event "',pos+1)
            limit=end if end>=0 else len(m)
            d=DATE.search(m,pos,min(limit,pos+2048))
            if d and int(d[1])<before:
                block=m[pos:limit].replace(b'\r',b'')
                header,_,moves=block.partition(b'\n\n')
                h={k.decode():v.decode('utf8','replace') for k,v in HEAD.findall(header)}
                yield h,moves,pos
            pos=end+1 if end>=0 else -1

def key(h,source):
    d=h['Date'].replace('.','-')
    if '?' in d or '-00' in d: d=d[:4]+'-07-01'
    return '|'.join((d,h.get('Event',''),h.get('StudyName',''),h.get('White',''),h.get('Black',''),h.get('Result',''),source))

def flags(event,tc='',fen='',variant=''):
    tags=[]
    for what,pattern in [
        ('simul',r'\b(?:simul\w*|simultan\w*|sim|blindsim|seance|séance)\b'),
        ('handicap',r'\b(?:odds|handicap\w*|giving (?:a )?(?:pawn|rook|knight)|forfeit odds)\b'),
        ('special',r'\b(?:armageddon|blindfold|blind|consultation|exhibition|tandem|correspondence|corr)\b'),
        ('Blitz',r'\b(?:blitz|bullet|lightning|bulletchess|blz)\b'),
        ('Rapid',r'\b(?:rapid\w*|active chess|quickplay|speed chess|rpd)\b')]:
        if re.search(pattern,event,re.I): tags.append(what)
    for match in re.finditer(r'(?<!\w)(?:g\s*/\s*(\d{1,3})(?:\s*\+\s*\d+)?|(\d{1,2})\s*\+\s*\d{1,2})(?![\d.])',event,re.I):
        minutes=int(match[1] or match[2])
        if 0<minutes<=30:tags.append('label '+('Blitz' if minutes<10 else 'Rapid'))
    category=time_control_category(tc)
    if category:tags.append('PGN '+category)
    if fen and fen.split()[0]!='rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR':tags.append('nonstandard position')
    if variant.lower() not in ('','normal','standard','chess','?'):tags.append('variant '+variant)
    return '; '.join(dict.fromkeys(tags))

def main():
    out=BASE/'reports'/('historical_evidence_'+time.strftime('%Y%m%d_%H%M%S'))
    out.mkdir(parents=True)
    rated=defaultdict(list)
    with (BASE/'Elo/game_history_classical.csv').open(encoding='utf-8-sig') as f:
        for r in csv.DictReader(f):
            if r['Date'][:4]<'2000':
                rated[r['GameKey'].split('|identity:')[0]].append((r['Seq'],r['White'],r['Black'],r['Event'],r['Date'],r['Result']))
    print(out, len(rated),'keys',flush=True)
    found=defaultdict(list)
    def add(k,h,ref,hashval,plies):
        found[k].append((ref,h.get('Date',''),h.get('Round',''),h.get('TimeControl',''),h.get('FEN',''),h.get('Variant',''),hashval,plies))
    for h,moves,offset in raw_games():
        k=key(h,AJ)
        if k not in rated: continue
        tokens=scanner.mainline(moves.decode('utf8','replace'))
        add(k,h,offset,hashlib.sha256(' '.join(tokens).encode()).hexdigest() if tokens else '',len(tokens))
    with (BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv').open(encoding='utf-8-sig') as f:
        for h in csv.DictReader(f):
            source='pgnmentor__'+h['source_file']
            k=key(h,source)
            if k not in rated:
                k=key(dict(h,White=h['canonical_white'],Black=h['canonical_black']),source)
            if k in rated:add(k,h,h['source_game'],h['move_hash'],int(h['plies']))
    report(out,rated,found)
    shortlist(out)

def shortlist(out):
    """Produce proposals only. Never decide which copy survives from a hash alone."""
    from itertools import groupby
    counts=Counter()
    pairs=Counter()
    def read(name):
        with (out/name).open(encoding='utf-8-sig') as f:
            yield from csv.DictReader(f)
    with (out/'priority_duplicates.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(['SeqA','SeqB','EventA','EventB','White','Black','Result','Plies','DateA','DateB','RoundA','RoundB','MoveHash'])
        for digest,rows in groupby(read('repeated_moves.csv'),lambda r:r['MoveHash']):
            games=list(rows)
            if len(games)!=2:continue
            a,b=games
            if (a['Evidence']!='same players and result' or int(a['Plies'])<40
                or a['Date'][:4]!=b['Date'][:4] or a['Event']==b['Event']
                or a['White']==a['Black'] or 'NN' in (a['White'],a['Black'])):continue
            if all(re.fullmatch(r'\d{4}[.](?!00)\d{2}[.](?!00)\d{2}',r['OriginalDate']) for r in games) and a['OriginalDate']!=b['OriginalDate']:continue
            pairs[(a['Date'][:4],*sorted([a['Event'],b['Event']]))]+=1
            w.writerow([a['Seq'],b['Seq'],a['Event'],b['Event'],a['White'],a['Black'],a['Result'],a['Plies'],a['OriginalDate'],b['OriginalDate'],a['Round'],b['Round'],digest])
    with (out/'event_overlap.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(['Year','EventA','EventB','MatchingPairs'])
        for pair,n in pairs.most_common():w.writerow([*pair,n])
    with (out/'proposals.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(['Seq','Proposal','Evidence','Event','Date','White','Black','Source'])
        for r in read('eligibility.csv'):
            action={'simul':'exclude simul','handicap':'exclude handicap','label Rapid':'move to Rapid','label Blitz':'move to Blitz'}.get(r['Flags'],'review')
            if re.match(r'^corr\b',r['Event'],re.I):action='check correspondence'
            counts[action]+=1
            w.writerow([r['Seq'],action,r['Flags'],r['Event'],r['Date'],r['White'],r['Black'],r['Source']])
    print(sum(pairs.values()),'priority pairs',pairs.most_common(4),counts)

def report(out,rated,found):
    groups=defaultdict(list)
    counts=Counter()
    cols=['Seq','White','Black','Event','Date','Result','Source','OffsetOrGame','OriginalDate','Round','TC','Flags','Plies','MoveHash']
    with (out/'eligibility.csv').open('w',newline='',encoding='utf-8-sig') as a,(out/'unlinked.csv').open('w',newline='',encoding='utf-8-sig') as b,(out/'partial_dates.csv').open('w',newline='',encoding='utf-8-sig') as c:
        review,amb,dates=map(csv.writer,(a,b,c))
        review.writerow(cols);dates.writerow(cols);amb.writerow(cols[:7]+['RatedCount','SourceCount'])
        for k,rows in rated.items():
            source=k.rsplit('|',1)[-1]
            ok=len(rows)==len(found.get(k,()))==1
            for row in rows:
                if ok:
                    ref,d,r,tc,fen,var,m,n=found[k][0]
                    counts['linked']+=1
                else:
                    amb.writerow((*row,source,len(rows),len(found.get(k,()))))
                    counts['unlinked']+=1
                    ref=d=r=tc=fen=var=m='';n=0
                label=flags(row[3],tc,fen,var)
                data=(*row,source,ref,d,r,tc,label,n,m)
                if label and label!='PGN Classical':
                    review.writerow(data);counts['review']+=1
                if re.fullmatch(r'\d{4}[.](0[1-9]|1[0-2])[.](00|[?]{2})',d):
                    dates.writerow(data);counts['known_month']+=1
                if m and n>=20 and not fen and var.lower() in ('','normal','standard','chess'):
                    groups[m].append(data);counts['compared']+=1
    with (out/'repeated_moves.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f);w.writerow(['Evidence']+cols)
        for records in groups.values():
            if len(records)<2:continue
            same=len({(r[1],r[2],r[5]) for r in records})==1
            evidence='same players and result' if same else 'review names or result'
            counts[evidence]+=1
            for r in records:w.writerow([evidence,*r])
    print(counts)
    (out/'summary.txt').write_text(str(counts),encoding='utf8')

if __name__=='__main__': main()

