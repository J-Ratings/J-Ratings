import stability as s
from gap_sources import rows
import csv
from collections import defaultdict,Counter
s.out=p=s.base/'reports/final_gap'
prev=p.parent/'elite_review'
before=defaultdict(list)
for r in rows(prev/'elite_top20.csv'):before[s.month(r['Month'])].append(r['Player'])
games=list(s.load(p/'latest.csv'))
tail=[g for g in s.load('before.csv') if g[0]>='2000']
omit=Counter((r['Played'],r['White'],r['Black']) for r in rows(p/'decisions.csv') if r['Decision']=='restore' and r['Precision'] in ('year','event','month'))
alt=[]
for g in games:
    if omit[g[:3]]:omit[g[:3]]-=1
    else:alt.append(g)
assert not any(omit.values())
print('sensitivity omissions',len(games)-len(alt))
after,_=s.replay('archive',games,tail,20)
test,_=s.replay('sensitivity',alt,tail,20)
assert after.keys()==before.keys()==test.keys()
with (p/'monthly.csv').open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.writer(f)
    w.writerow('Month OldLeader NewLeader ChangedTop10 ChangedTop20 RankOrderChanged SensitivityLeader SensitivityTop10'.split())
    for t,a in sorted(before.items()):
        b,c=list(after[t]),list(test[t])
        w.writerow([s.label(t),a[0],b[0],int(set(a[:10])!=set(b[:10])),int(set(a)!=set(b)),int(a[:10]!=b[:10]),c[0],int(set(c[:10])!=set(b[:10]))])
for start,end in [(0,2000),(0,1900),(1900,1950),(1950,2000)]:
    q=[r for r in rows(p/'monthly.csv') if start<=int(r['Month'][:4])<end]
    print(start,end,len(q),sum(r['OldLeader']!=r['NewLeader'] for r in q),*[sum(int(r[k]) for r in q) for k in ('ChangedTop10','ChangedTop20','RankOrderChanged','SensitivityTop10')],sum(r['NewLeader']!=r['SensitivityLeader'] for r in q))
print(Counter((r['OldLeader'],r['NewLeader']) for r in rows(p/'monthly.csv') if r['OldLeader']!=r['NewLeader']))
