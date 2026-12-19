"""Monthly historical classical leaderboard sensitivity. Does not publish ratings."""
import csv,heapq
from collections import Counter
from short_compare import run,load,base
out=base/'reports/stability'
def month(d):return int(d[:4])*12+int(d[5:7])-1
def label(t):return f'{t//12}-{t%12+1:02}'
def replay(tag,first,tail,depth=10,changes=None):
    games=first+tail
    count=Counter()
    last={}
    for d,w,b,*_ in games:
        count[w]+=1
        count[b]+=1
        last[w]=last[b]=d
    eligible={p for p,n in count.items() if p!='NN' and n>=(10 if last[p]<'1950' else 50)}
    active={}
    peaks={}
    frames={}
    cursor=month(games[0][0])
    def advance(t):
        nonlocal cursor
        while cursor<t and cursor<2000*12:
            cutoff=cursor-(60 if cursor<1900*12 else 12)
            for p in [p for p,(_,m) in active.items() if m<=cutoff]:del active[p]
            if len(active)>=10:
                frames[cursor]={p:active[p][0] for p in heapq.nsmallest(depth,active,key=lambda p:(-active[p][0],p))}
            cursor+=1
    previous={}
    def collect(d,w,b,rw,rb):
        if d>='2000':return
        t=month(d)
        if t<cursor:raise ValueError('Unsorted input')
        advance(t)
        for p,r in ((w,rw),(b,rb)):
            if p in eligible:
                if changes is not None:
                    if p in previous:
                        date,old=previous[p]
                        if t-month(date)>=36 or abs(r-old)>=25:
                            changes.append((p,date,d,old,r,r-old,b if p==w else w))
                    previous[p]=(d,r)
                active[p]=(r,t)
                if p not in peaks or peaks[p][0]<r:peaks[p]=(r,d)
    trace=run(games,collect)
    advance(2000*12)
    if tag=='original':assert max(abs(r-ref) for d,r,ref in trace)<.001
    with (out/(tag+f'_top{depth}.csv')).open('w',newline='',encoding='utf-8-sig') as f:
        writer=csv.writer(f)
        writer.writerow(['Month','Rank','Player','Rating'])
        for t,frame in frames.items():
            for i,(p,r) in enumerate(frame.items(),1):writer.writerow([label(t),i,p,r])
    print(tag,len(first),len(frames),flush=True)
    return frames,peaks

if __name__=='__main__':
    before=list(load('before.csv'))
    tail=[g for g in before if g[0]>='2000']
    results={'original':replay('original',[g for g in before if g[0]<'2000'],tail)}
    del before
    for tag,path in [('tournaments','short_comparison/after.csv'),('reviewed','stability/reviewed.csv'),('latest','stability/latest.csv'),('sensitivity','stability/sensitivity.csv')]:
        results[tag]=replay(tag,list(load(base/'reports'/path)),tail)
    import pickle
    with (out/'frames.pkl').open('wb') as f:pickle.dump(results,f)
