from gap_sources import *
from collections import defaultdict
dest=out.parent/'gap_followup'
def surname(n):return n.split(',')[0].lower()
def lookup(y,e,w,b,res):return y,e,surname(w),surname(b),res
wanted={lookup(r['Date'][:4],r['Event'],r['White'],r['Black'],r['Result']) for r in held()}
with (dest/'raw.csv').open('w',encoding='utf8',newline='') as f:
    w=csv.writer(f)
    w.writerow('Year Event White Black Result Round Date Hash Plies Flags Offset'.split())
    for h,m,pos in raw_games():
        y=h['Date'][:4]
        p,q=h.get('White',''),h.get('Black','')
        k=lookup(y,h['Event'],p,q,h.get('Result',''))
        if k in wanted or (y=='1992' and {surname(p),surname(q)}=={'fischer','spassky'}):
            t=scanner.mainline(m.decode('utf8','replace'))
            w.writerow([y,h['Event'],p,q,h['Result'],h.get('Round',''),h['Date'],hashlib.sha256(' '.join(t).encode()).hexdigest() if t else '',len(t),flags(h['Event'],h.get('TimeControl',''),h.get('FEN',''),h.get('Variant','')),pos])
