"""Compare offline rating histories. Fail if reproduced ratings disagree with R."""
from integrity_plan import *
from integrity_index import BASE
import heapq,math
from short_compare import run
def month(d):return int(d[:4])*12+int(d[5:7])-1
def label(t):return f'{t//12}-{t%12+1:02}'
def project(tag):
    alt=tag!='prior'
    if alt:
        drop={int(x['Seq']) for f in ('withheld.csv','newyork_drops.csv') for x in read(P/f)}
        adjust={int(x['Seq']):x['Date'] for x in read(P/'dates.csv')}
        ren={int(x['Seq']):(x['White'],x['Black']) for x in read(P/'aliases.csv')}
        assert not drop.intersection(adjust.keys() | ren.keys())
        if tag in ('two_pass','revised','calendar_only'):
            adjust.update({int(x['Seq']):x['Date'] for x in read(P/'calendar/overlay.csv')})
            duplicates=list(read(P/'calendar/duplicates.csv'))
            if tag=='calendar_only':
                for x in duplicates:
                    adjust[int(x['Seq'])]=adjust[int(x['KeepSeq'])]
            else:
                drop.update(int(x['Seq']) for x in duplicates)
                drop.update(int(x['Seq']) for x in read(P/'calendar/forfeits.csv'))
    else:
        drop={x['GameKey'] for x in read(OUT/'proposals.csv')}
        adjust={x['GameKey']:x['NewDate'] for x in read(OUT/'chronology.csv')}
        ren={}
    arr=[]
    for i,d,w,b,s,e,k in games():
        key=i if alt else k
        if key in drop:continue
        if key in ren:w,b=ren[key]
        arr.append((adjust.get(key,d),w,b,s,None))
    assert len(arr)==1244710-len(drop)
    if alt:
        for x in (*read(P/'matches.csv'), *read(P/'newyork_games.csv')):
            arr.append((x['Date'],x['White'],x['Black'],float(x['WhiteScore']),None))
    arr.sort(key=lambda v:v[0])
    assert sum(d.startswith('1992') and {a,b}=={BOB,'Spassky, Boris V'} for d,a,b,_,_ in arr)==30
    return arr
def replay(tag):
    games=project(tag)
    print(tag,len(games),flush=True)
    starts={x['name']:float(x['performance_rating']) for x in read(BASE/'Elo/retro_start_ratings.csv') if x['category']=='Classical'}
    ref={(x['Player'],x['Date']):float(x['Rating']) for x in read(OUT/'chronology_trial.csv') if x['Scenario']=='Chronology'}
    focus=set(x[0] for x in ref)|{BOB,TIG,'Tal, Mikhail','Smyslov, Vasily','Carlsen, Magnus','Spassky, Boris V','Korchnoi, Viktor','Short, Nigel D'}
    count=Counter()
    last={}
    for d,w,b,_,_ in games:
        count[w]+=1;count[b]+=1;last[w]=last[b]=d
    eligible={n for n,v in count.items() if n!='NN' and v>=(10 if last[n]<'1950' else 50)}
    active={}
    daily={}
    trace={}
    peaks={}
    jumps=[]
    frames=[]
    prev={}
    cursor=month(games[0][0])
    current=None
    def flush():
        if not current:return
        t=month(current)
        for n,(rating,num) in daily.items():
            if n not in eligible:continue
            if n in focus:trace[n,current]=rating
            if n in prev:
                day,old=prev[n]
                if abs(rating-old)>=30 and max(rating,old)>=2600:
                    jumps.append((n,day,current,num,round(old,2),round(rating,2),round(rating-old,2)))
            if n not in peaks or peaks[n][0]<rating:peaks[n]=rating,current
            prev[n]=current,rating
            active[n]=(rating,t)
        daily.clear()
    def advance(stop):
        nonlocal cursor
        while cursor<stop:
            cutoff=cursor-(60 if cursor<1900*12 else 12)
            for p in [p for p,(_,m) in active.items() if m<=cutoff]:del active[p]
            if cursor>=1857*12 and len(active)>=10:
                for j,n in enumerate(heapq.nsmallest(10,active,key=lambda p:(-active[p][0],p)),1):
                    frames.append((label(cursor),j,n,round(active[n][0],3)))
            cursor+=1
    def observe(d,w,b,rw,rb):
        nonlocal current
        if current!=d:
            flush();advance(month(d));current=d
        for n,v in ((w,rw),(b,rb)):
            daily[n]=(v,daily.get(n,(0,0))[1]+1)
    if tag in ('two_pass','calendar_only'):run(games,observe)
    else:
        rating=defaultdict(lambda:2450.,starts)
        rating['NN']=2000.
        played=Counter()
        for d,w,b,s,_ in games:
            rw,rb=rating[w],rating[b]
            dv=s-1/(1+10**((rb-rw)/400))
            if w!='NN':rating[w]=rw+dv*(20 if b=='NN' else 1+.38*min(50,played[b]))
            if b!='NN':rating[b]=rb-dv*(20 if w=='NN' else 1+.38*min(50,played[w]))
            played[w]+=1;played[b]+=1
            observe(d,w,b,rating[w],rating[b])
    flush();advance(month(current)+1)
    if tag=='prior':
        err=max(abs(trace[k]-v) for k,v in ref.items())
        print('Max error',err,len(ref))
        assert err<.05  # sensitivity tolerance in rating points
    write(tag+'_swings.csv','Player Previous Date Games Before After Change',sorted(jumps,key=lambda x:-abs(x[-1])))
    write(tag+'_peaks.csv','Player Peak Date Games',[(n,round(v,3),d,count[n]) for n,(v,d) in sorted(peaks.items(),key=lambda i:-i[1][0])])
    write(tag+'_monthly.csv','Month Rank Player Rating',frames)
    write(tag+'_trace.csv','Player Date Rating',[(n,d,v) for (n,d),v in trace.items()])
    print(len(jumps),len(frames),flush=True)
if __name__=='__main__':
    for tag in ('prior','revised','calendar_only','two_pass'):replay(tag)

