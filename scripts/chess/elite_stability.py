import stability as s
from gap_sources import rows
import csv,json
from collections import defaultdict,Counter
s.out=p=s.base/'reports/elite_review'
prev=p.parent/'gap_followup'
games=list(s.load(p/'latest.csv'))
changes=[]
frames,_=s.replay('elite',games,[r for r in s.load('before.csv') if r[0]>='2000'],20,changes)
before=defaultdict(list)
for r in rows(prev/'second_top20.csv'):before[s.month(r['Month'])].append(r['Player'])
assert frames.keys()==before.keys()
def write(name,headers,data):
    with (p/name).open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow(headers.split())
        w.writerows(data)
write('monthly.csv','Month OldLeader NewLeader ChangedTop10 ChangedTop20',((s.label(t),a[0],b[0],int(set(a[:10])!=set(b[:10])),int(set(a)!=set(b))) for t,a in before.items() for b in [list(frames[t])]))
elite={r['Player'] for tag in ['first','second'] for r in rows(prev/(tag+'_top20.csv'))}|{n for frame in frames.values() for n in frame}
folder=s.base.parent/'data/classical'
birth=json.loads((folder/'birth_years.json').read_text(encoding="utf8"))
born={r['name']:birth[r['id']] for r in json.loads((folder/'players.json').read_text(encoding="utf8")) if r['id'] in birth}
history={n:[] for n in elite}
for d,w,b,*_ in games:
    for n in (w,b):
        if n in elite:history[n].append(d)
summary=[]
gaps=[]
for n,dates in sorted(history.items()):
    if not dates:
        summary.append((n,0))
        continue
    durations=[(s.month(y)-s.month(x),x,y,i) for i,(x,y) in enumerate(zip(dates,dates[1:]),1)]
    long=[item for item in durations if item[0]>=60]
    for months,x,y,i in long:gaps.append((n,x,y,months,i,len(dates)-i,born.get(n,'')))
    summary.append((n,len(dates),dates[0],dates[-1],born.get(n,''),int(dates[0][:4])-born[n] if n in born else '',len(long),max(durations,default=(0,))[0]))
write('players.csv','Player Games First Last Birth FirstAge Gaps5Years LongestMonths',summary)
write('gaps.csv','Player LastGame Return Months BeforeGames AfterGames Birth',sorted(gaps,key=lambda r:-r[3]))
write('rating_checks.csv','Player LastGame Return Before After Change Opponent',(r for r in changes if r[0] in elite))
print(len(elite),len(gaps),len(set(r[0] for r in gaps)),[r for r in summary if len(r)>5 and r[5]!='' and r[5]<6][:8])
