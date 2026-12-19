from gap_sources import *
from collections import defaultdict,Counter
import re
p=out.parent/'elite_review'
dest=out.parent/'final_gap'
dest.mkdir(exist_ok=True)
def names(h):
    return tuple(re.sub('[^a-z]','',h[k].split(',')[0].lower()) for k in ('White','Black'))
wanted={int(r['Offset']) for r in rows(p/'archive_candidates.csv') if r['Type']=='exact'}
pairs={names(r) for r in rows(p/'archive_candidates.csv') if r['Type']=='exact'}
with (dest/'evidence.csv').open('w',newline='',encoding='utf-8-sig') as f:
    w=csv.writer(f)
    w.writerow('Date Event White Black Result Round Offset Plies Digest Target'.split())
    def save(h,m,pos):
        tokens=scanner.mainline(m.decode('utf8','replace'))
        w.writerow([h.get(n,'') for n in 'Date Event White Black Result Round'.split()]+[pos,len(tokens),hashlib.sha256(' '.join(tokens).encode()).hexdigest(),int(pos in wanted)])
    for h,m,pos in raw_games():
        if 'White' in h and 'Black' in h and names(h) in pairs:save(h,m,pos)
    for h in rows(BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'):
        if names(h) in pairs:w.writerow([h.get(n,'') for n in 'Date Event White Black Result Round'.split()]+[h['source_file'],h['plies'],h['move_hash'],0])
