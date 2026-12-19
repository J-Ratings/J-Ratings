"""Independent end-of-day comparisons from full R exports."""
import csv,json
from collections import defaultdict,Counter
from integrity_scan import P,H,write,read
from itertools import groupby
def month(d):return int(d[:4])*12+int(d[5:7])-1
def label(t):return f'{t//12}-{t%12+1:02}'
def summarize(src,tag):
    last={}
    jumps=[]
    peaks={}
    counts=Counter()
    trace=defaultdict(list)
    focus={x['Player'] for t in ['prior','two_pass'] for x in read(P/(t+'_monthly.csv'))}
    focus.update(x['Player'] for x in read(P/'calendar/previous/podium_review.csv'))
    with src.open(encoding='utf-8-sig') as f:
        reader=csv.reader(f);header=next(reader)
        di,wi,bi,ri,si,ei=[header.index(n) for n in ['Date','White','Black','Rw_After','Rb_After','Event']]
        for d,group in groupby(reader,lambda row:row[di]):
            daily={}
            for r in group:
                for n,j in [(r[wi],ri),(r[bi],si)]:
                    if n=='NN':continue
                    if n not in daily:daily[n]=[0,Counter()]
                    daily[n][0]=float(r[j])
                    daily[n][1][r[ei]]+=1
                    counts[n]+=1
            for n,(v,events) in daily.items():
                total=sum(events.values())
                if n in focus:trace[n].append([d,round(v,1),total])
                if n in last:
                    prev,old=last[n]
                    if abs(v-old)>=30 and max(v,old)>=2600:
                        jumps.append([n,prev,d,total,round(old,2),round(v,2),round(v-old,2),' / '.join(e+' ('+str(k)+')' for e,k in events.most_common(5))])
                last[n]=(d,v)
                if n not in peaks or v>peaks[n][0]:peaks[n]=v,d
    assert d=='2026-11-30'
    jumps=[r for r in jumps if counts[r[0]]>=(10 if last[r[0]][0]<'1950' else 50)]
    jumps.sort(key=lambda x:-abs(x[6]))
    write(tag+'_flags.csv','Player Previous Date Games Before After Change MainEvents',jumps)
    with (P/(tag+'_daily.json')).open('w') as f:json.dump(trace,f)
    print(tag,'swings',len(jumps),sum(abs(r[6])>=75 for r in jumps),'July',sum(r[2].endswith('07-01') for r in jumps))
    return trace,peaks,counts
def generate():
    live,lp,lc=summarize(H,'baseline')
    trial,tp,tc=summarize(P/'candidate_ratings.csv','candidate')
    names=sorted(set(live)&set(trial))
    ranks={(r['Month'],r['Player']):int(r['Rank']) for r in read(P/'two_pass_monthly.csv')}
    priority=[]
    for r in read(P/'candidate_flags.csv'):
        d,n=r['Date'],r['Player']
        before,after=[ranks.get((label(t),n),11) for t in (month(d)-1,month(d))]
        if min(before,after)<=3 and abs(float(r['Change']))>=50 and int(r['Games'])>1:
            priority.append([n,d,r['Change'],r['Games'],before if before<=10 else '>10 or inactive',
                             after if after<=10 else '>10 or inactive',r['MainEvents']])
    write('podium_review.csv','Player Date Change Games PriorMonthRank MonthEndRank MainEvents',priority)
    print('Priority cases',len(priority),'July',sum(x[1].endswith('07-01') for x in priority))
    shortcuts=json.dumps([x[:3] for x in priority if x[0] in names]).replace('<',chr(92)+'u003c')
    peaks=[(n,lc[n],tc[n],round(lp[n][0],2),lp[n][1],round(tp[n][0],2),tp[n][1],round(tp[n][0]-lp[n][0],2)) for n in sorted(set(lp)&set(tp))]
    write('peak_changes.csv','Player OriginalGames CandidateGames OriginalPeak OriginalDate RevisedPeak RevisedDate Change',sorted(peaks,key=lambda x:-abs(x[-1])))
    ref={r['Player']:float(r['Peak']) for r in read(P/'two_pass_peaks.csv')}
    print('Largest independent peak difference',max((abs(ref[n]-tp[n][0]),n) for n in ref))
    rows=[]
    for tag in ['prior','two_pass']:
        z={x['Month']:x['Player'] for x in read(P/(tag+'_monthly.csv')) if x['Rank']=='1'}
        if tag=='prior':old=z
        else:rows=[(k,old[k],v) for k,v in z.items() if v!=old[k]]
    write('leader_changes.csv','Month PreviousTrial Candidate',rows)
    print(len(rows),len(z),'changed leaders')
    for n in ['Botvinnik, Mikhail URS','Karpov, Anatoly','Kasparov, Garry','Chigorin, Mikhail','Fischer, Robert J','Morozevich, Alexander','Anand, Viswanathan']:
        print(n,lc[n],tc[n],round(lp[n][0]),round(tp[n][0]),tp[n][1])
    html=(__import__('pathlib').Path(__file__).with_name('integrity_view.html')).read_text(encoding='utf8')
    data=json.dumps({n:[live[n],trial[n]] for n in names},separators=(',',':')).replace('<','\\u003c')
    (P/'review.html').write_text(html.replace('/*CASES*/',shortcuts).replace('/*DATA*/',data),encoding='utf8')
    print('Players',len(names))
if __name__=='__main__':generate()
