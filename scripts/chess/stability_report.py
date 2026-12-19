import csv,pickle
from stability import out,label
with (out/'frames.pkl').open('rb') as f:data=pickle.load(f)
def compare(left,right,start=1850):
    a,pa=data[left]
    b,pb=data[right]
    months=sorted(m for m in a.keys()&b.keys() if m>=start*12)
    changes=[]
    leaders=set()
    for m in months:
        x,y=a[m],b[m]
        p,q=next(iter(x)),next(iter(y))
        leaders.update([p,q])
        changes.append((label(m),p,q,p!=q,len(x.keys()-y.keys()),sum(i!=j for i,j in zip(x,y)),max(abs(x[i]-y[i]) for i in x.keys()&y.keys()),x[p]-x.get(q,x[p]),y[q]-y.get(p,y[q])))
    with (out/f'{left}_vs_{right}_{start}.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f);w.writerow('Month PreviousLeader NextLeader LeaderChanged Entrants PositionsChanged LargestSharedRatingChange PreviousMargin NewMargin'.split());w.writerows(changes)
    print(left,right,start,len(months),[sum(bool(r[i]) for r in changes) for i in [3,4,5]],sum(r[5] for r in changes),sum(r[3] and r[7]>5 and r[8]>5 for r in changes))
    peaks=sorted([(abs(pa[p][0]-pb[p][0]),p,pa[p],pb[p]) for p in leaders if p in pa and p in pb],reverse=True)
    print(len(peaks),sum(x[0]>5 for x in peaks),peaks[:1])
    return changes
for left,right in [('original','latest'),('tournaments','reviewed'),('reviewed','latest'),('latest','sensitivity')]:
    compare(left,right)
    compare(left,right,1950)
