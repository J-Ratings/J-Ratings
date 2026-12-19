"""Triage gaps without treating a surname match as identity evidence."""
from gap_sources import *
from collections import defaultdict,Counter
p=out.parent/'elite_review'
gaps=list(rows(p/'gaps.csv'))
watch=defaultdict(list)
for i,g in enumerate(gaps):
    for year in range(int(g['LastGame'][:4])+1,int(g['Return'][:4])):
        watch[str(year),g['Player'].split(',')[0].casefold()].append(i)
def matches(r):
    for side in ('White','Black'):
        n=r.get(side,'')
        for i in watch.get((r['Date'][:4],n.split(',')[0].casefold()),[]):
            yield i,n
sums=defaultdict(Counter)
follow={r['CleanupInputRow']:r for r in rows(p.parent/'gap_followup/decisions.csv')}
for row in rows(p.parent/'gap_preview/decisions.csv'):
    r=follow.get(row['CleanupInputRow'],row)
    if r['Decision'] in ('restore','reconstructed as complete match'):continue
    for i,n in matches(r):
        if n==gaps[i]['Player']:sums[i]['held']+=1
with (p/'archive_candidates.csv').open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.writer(f)
    w.writerow(['Player','Last','Return','Type','Date','Event','White','Black','Result','Offset'])
    for h,m,pos in raw_games():
        for i,n in matches(h):
            g=gaps[i]
            if n==g['Player']:tag='exact'
            elif ', ' in n and ', ' in g['Player'] and n.split(', ')[1][:1]==g['Player'].split(', ')[1][:1]:tag='initial'
            else:continue
            if flags(h['Event'],h.get('TimeControl',''),h.get('FEN',''),h.get('Variant','')):continue
            sums[i][tag]+=1
            w.writerow([g['Player'],g['LastGame'],g['Return'],tag,h['Date'],h['Event'],h['White'],h['Black'],h['Result'],pos])
with (p/'triage.csv').open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.writer(f)
    w.writerow(list(gaps[0])+['HeldExact','ArchiveExact','ArchiveInitial'])
    for i,g in enumerate(gaps):w.writerow(list(g.values())+[sums[i][k] for k in ('held','exact','initial')])
print(Counter(k for s in sums.values() for k in s))
