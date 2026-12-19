import sys
tag=sys.argv.pop()
assert tag in ("first","second")
import stability as s
import csv,sys
s.out=s.base/'reports/gap_followup'
s.out.mkdir(exist_ok=True)

path=s.out if tag=='second' else s.out.parent/'gap_preview'
changes=[]
frames,_=s.replay(tag,list(s.load(path/'latest.csv')),[g for g in s.load('before.csv') if g[0]>='2000'],20,changes)
elite={p for frame in frames.values() for p in frame}
with (s.out/(tag+'_audit.csv')).open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.writer(f)
    w.writerow(['Player','Last','Date','Before','After','Change','Opponent'])
    w.writerows(r for r in changes if r[0] in elite)
if tag=='second':
    old={}
    with (s.out/'first_top20.csv').open(encoding='utf-8-sig') as f:
        for r in csv.DictReader(f):old.setdefault(s.month(r['Month']),[]).append(r['Player'])
    with (s.out/'monthly.csv').open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow(['Month','OldLeader','NewLeader','ChangedTop10','ChangedTop20'])
        for t in sorted(old.keys() & frames.keys()):
            a,b=old[t],list(frames[t])
            w.writerow([s.label(t),a[0],b[0],int(set(a[:10])!=set(b[:10])),int(set(a)!=set(b))])
    print('new/lost',len(frames.keys()-old.keys()),len(old.keys()-frames.keys()))
