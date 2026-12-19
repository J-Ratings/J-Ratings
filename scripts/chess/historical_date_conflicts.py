"""Check source dates against other pairings in the same tournament round."""
import csv
import mmap
import re
from collections import defaultdict
from historical_duplicates import BASE, AJ, moves, read, precision


def main():
    reports = BASE/'reports'
    pairs = [p for p in read(reports/'duplicate_review_20261219_115749_740412/decisions.csv')
             if 'date conflict' in p['Reason']]
    ids = {p['Seq'+i] for p in pairs for i in 'AB'}
    rows = {}
    calendar = defaultdict(lambda: defaultdict(lambda: defaultdict(set)))
    for r in read(reports/'historical_evidence_20261219_114936/repeated_moves.csv'):
        if r['Seq'] in ids:
            rows[r['Seq']] = r
        if not re.fullmatch(r'[1-9]\d?',r['Round']) or not re.fullmatch(r'\d{4}\.\d\d\.\d\d',r['OriginalDate']):
            continue
        if r['OriginalDate'].endswith('.00') or '.00.' in r['OriginalDate']:
            continue
        calendar[r['Event'],r['Date'][:4]][int(r['Round'])][r['OriginalDate']].add((r['White'],r['Black']))
    out = reports/'date_conflict_evidence.csv'
    n = 0
    with out.with_suffix('.tmp').open('w',newline='',encoding='utf-8-sig') as f, (BASE/'source'/AJ).open('rb') as src, mmap.mmap(src.fileno(),0,access=mmap.ACCESS_READ) as db:
        w = csv.DictWriter(f,fieldnames=[*pairs[0],'EvidenceRound','OtherPairings','OrderedRounds'])
        w.writeheader()
        for p in pairs:
            a,b = sorted((rows[p['Seq'+s]] for s in 'AB'),key=lambda r:precision(r['OriginalDate'])[2],reverse=True)
            if any(r['Source']!=AJ or r['Flags'] or any(r[k]!=p[k] for k in ('White','Black','Result','Plies','MoveHash')) for r in (a,b)):
                raise ValueError(a['Seq'])
            if moves(db,a)!=moves(db,b): raise ValueError('move mismatch')
            p.update(Reason='neither date exact',EvidenceRound='',OtherPairings=0,OrderedRounds=0)
            day = a['OriginalDate']
            if precision(day)[2] and not precision(b['OriginalDate'])[2]:
                p.update(Reason='insufficient round evidence')
                if re.fullmatch(r'[1-9]\d?',a['Round']):
                    rnd = int(a['Round'])
                    cal = calendar[a['Event'],day[:4]]
                    others = sum(not set(t).intersection((a['White'],a['Black'])) for t in cal[rnd][day])
                    ordered = sum(len(d)==1 and ((i<rnd and max(d)<day) or (i>rnd and min(d)>day)) for i,d in cal.items())
                    conflict = any((i<rnd and max(d)>day) or (i>rnd and min(d)<day) for i,d in cal.items())
                    p.update(EvidenceRound=rnd,OtherPairings=others,OrderedRounds=ordered)
                    if others and ordered>=2 and not conflict and len(cal[rnd])==1 and day.replace('.','-')==a['Date']:
                        p.update(Decision='proposed',KeepSeq=a['Seq'],SetAsideSeq=b['Seq'],Reason='exact date supported by round and chronology')
                        n+=1
            w.writerow(p)
    out.with_suffix('.tmp').replace(out)
    print(n,len(pairs))

if __name__=='__main__':
    main()
