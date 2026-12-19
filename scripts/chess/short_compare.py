import csv,sys
from pathlib import Path
from collections import defaultdict
base=Path(__file__).resolve().parents[2]/'Chess/pipeline_data'
out=base/'reports/short_comparison'
name=sys.argv[1] if len(sys.argv)>1 else 'Short, Nigel D'
top={r['name'] for r in csv.DictReader((base/'Elo/retro_start_ratings.csv').open(encoding='utf-8-sig')) if r['category']=='Classical' and r['top20_debut']=='TRUE'}
def load(file):
    with (out/file).open(encoding='utf-8-sig') as f:
        reader=csv.reader(f);next(reader)
        for day,w,b,s,*vals in reader:
            yield day,sys.intern(w),sys.intern(b),float(s),float(vals[0 if w==name else 1]) if vals and name in (w,b) else None
def perf(lst):
    if len(lst)<25:return 2450.
    score=sum(s for r,s,d in lst)
    if score==0:return max(0,min(r for r,s,d in lst)-800)
    if score==len(lst):return min(6000,max(r for r,s,d in lst)+800)
    lo,hi=0,6000
    for i in range(40):
        m=(lo+hi)/2
        if sum(1/(1+10**((r-m)/400)) for r,s,d in lst)<score:lo=m
        else:hi=m
    return m
def run(games,observe=None):
    starts={}
    for first in [True,False]:
        ratings=defaultdict(lambda:2450.,starts)
        ratings['NN']=2000.
        counts=defaultdict(int)
        debut={}
        evidence=defaultdict(list)
        trace=[]
        for day,w,b,s,ref in games:
            rw,rb=ratings[w],ratings[b]
            a,c=counts[w],counts[b]
            if first:
                if not a:debut[w]=day
                if not c:debut[b]=day
                if a<40 and c>=50 and b!='NN':evidence[w].append((rb,s,day))
                if c<40 and a>=50 and w!='NN':evidence[b].append((rw,1-s,day))
            delta=s-1/(1+10**((rb-rw)/400))
            if w!='NN':ratings[w]=rw+delta*(20 if b=='NN' else 1+.38*min(50,c))
            if b!='NN':ratings[b]=rb-delta*(20 if w=='NN' else 1+.38*min(50,a))
            counts[w]+=1;counts[b]+=1
            if not first and observe:observe(day,w,b,ratings[w],ratings[b])
            if not first and name in (w,b):trace.append((day,ratings[name],ref))
        if first:
            for player,lst in evidence.items():
                starts[player]=perf(lst)
                if player in top:
                    day=debut[player]
                    end=str(int(day[:4])+3)+day[4:].replace('-02-29','-02-28')
                    starts[player]=min(starts[player],perf([v for v in lst if v[2]<end]))
    print(trace[0],len(trace),starts[name],max(trace,key=lambda x:x[1]),trace[-1],flush=True)
    return trace
    
if __name__=='__main__':
    games=list(load('before.csv'))
    before=run(games)
    print('max error',max(abs(v-r) for d,v,r in before),flush=True)
    if '--special' in sys.argv: out=base/'reports/historical_special'
    games=list(load('after.csv'))+[g for g in games if g[0]>='2000']
    after=run(games)
    with (out/(name.split(',')[0].lower()+'.csv')).open('w',newline='') as f:
        wr=csv.writer(f);wr.writerow(['series','date','rating','replay'])
        for d,v,r in before:wr.writerow(['Before',d,r,v])
        for d,v,r in after:wr.writerow(['After',d,v,v])
    
    
