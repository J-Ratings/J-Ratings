"""Independent end-of-day/month comparison of the two frozen R trials."""
from integrity_scan import read,P
from collections import defaultdict,Counter
from itertools import groupby
from pathlib import Path
import heapq,csv,json,statistics
from html import escape
T=P/'podium'
def save(file,header,rows):
    with (T/file).open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f);w.writerow(header.split());w.writerows(rows)
def month(d):return int(d[:4])*12+int(d[5:7])-1
def label(t):return f'{t//12}-{t%12+1:02}'
def summary(root):
    ct=Counter();last={}
    with (root/'candidate_ratings.csv').open(encoding='utf-8-sig') as f:
        reader=csv.reader(f);next(reader)
        for d,w,b,*_ in reader:
            ct[w]+=1;ct[b]+=1;last[w]=last[b]=d
    eligible={n for n in ct if n!='NN' and ct[n]>=(10 if last[n]<'1950' else 50)}
    focus=set(json.loads((P/'candidate_daily.json').read_text()))
    active={};prev={};peaks={};trace=defaultdict(list);flags=[];months={};cursor=1857*12
    biggest={}
    def close(stop):
        nonlocal cursor
        while cursor<stop:
            cutoff=cursor-(60 if cursor<1900*12 else 12)
            for n in [n for n in active if active[n][1]<=cutoff]:del active[n]
            if len(active)>=10:
                top=heapq.nsmallest(10,active,key=lambda n:(-active[n][0],n))
                months[label(cursor)]={n:active[n][0] for n in top}
            cursor+=1
    with (root/'candidate_ratings.csv').open(encoding='utf-8-sig') as f:
        reader=csv.reader(f);next(reader)
        for d,rows in groupby(reader,lambda r:r[0]):
            t=month(d);close(t)
            day={}
            for _,w,b,_,rw,rb,event,*_ in rows:
                for n,v in [(w,rw),(b,rb)]:
                    if n not in eligible:continue
                    if n not in day:day[n]=[None,Counter()]
                    day[n][0]=float(v);day[n][1][event]+=1
            for n,(v,events) in day.items():
                num=sum(events.values())
                if n in focus:trace[n].append([d,round(v,1),num])
                if n in prev:
                    delta=v-prev[n]
                    key=n,d[:4]
                    if abs(delta)>abs(biggest.get(key,[0])[0]):biggest[key]=(delta,d,num)
                    if abs(delta)>=30 and max(prev[n],v)>=2600:
                        flags.append((n,d,delta,num,' / '.join(f'{e} ({k})' for e,k in events.most_common(5))))
                prev[n]=v;active[n]=v,t
                if n not in peaks or peaks[n][0]<v:peaks[n]=v,d
    close(month(d)+1)
    def rank(n,t):
        names=list(months.get(label(t),{}))
        return names.index(n)+1 if n in names else 11
    podium=[]
    for n,d,v,num,events in sorted(flags,key=lambda x:-abs(x[2])):
        r1,r2=rank(n,month(d)-1),rank(n,month(d))
        if num>1 and abs(v)>=50 and min(r1,r2)<=3:podium.append([n,d,round(v,2),num,r1,r2,events])
    print(root.name,'flags',len(flags),'podium',len(podium),'months',len(months),'games',sum(ct.values())//2,flush=True)
    return months,peaks,trace,podium,biggest
def run():
    old,op,before,prior,ob=summary(P)
    ref=defaultdict(list)
    for r in read(P/'two_pass_monthly.csv'):ref[r['Month']].append(r['Player'])
    assert {d:list(v) for d,v in old.items()}==ref
    assert {(r['Player'],r['Date']) for r in read(P/'podium_review.csv')}=={(n,d) for n,d,*_ in prior}
    new,np,after,flags,nb=summary(T)
    assert old.keys()==new.keys()
    save('podium_review.csv','Player Date Change Games PreviousRank CurrentRank Events',flags)
    summary_rows=[];select=[];seen=set()
    current={(n,d[:4]) for n,d,*_ in flags}
    for group,rows in [('Original',prior),('New',flags)]:
        for n,d,*_ in rows:
            k=n,d[:4]
            if k in seen:continue
            seen.add(k)
            def swing(b):
                v,date,games=b[k];return round(v,2),date,games
            summary_rows.append((*k,*swing(ob),*swing(nb),group,k in current))
            select.append([n,d,group])
    save('swings.csv','Player Year Before BeforeDate BeforeGames After AfterDate AfterGames Group FlaggedNow',summary_rows)
    changes=[];diff=[];positions=0
    for d in old:
        a,b=list(old[d]),list(new[d])
        replaced=len(set(a)-set(b))
        positions+=sum(x!=y for x,y in zip(a,b))
        if a!=b:changes.append((d,a[0],b[0],replaced,' | '.join(a),' | '.join(b)))
        diff.extend(abs(old[d][n]-new[d][n]) for n in old[d] if n in new[d])
    print('Leader, set, order, replacements, positions, mean',sum(a!=b for d,a,b,*_ in changes),sum(r[3]>0 for r in changes),len(changes),sum(r[3] for r in changes),positions,statistics.mean(diff))
    save('months.csv','Month Previous Revised Replacements PreviousOrder RevisedOrder',changes)
    leaders={next(iter(q)) for q in (*old.values(),*new.values())}
    pool={n for q in (*old.values(),*new.values()) for n in q}
    peaks=sorted([(n,round(op[n][0],2),op[n][1],round(np[n][0],2),np[n][1],round(np[n][0]-op[n][0],2),n in leaders) for n in pool if n in op and n in np],key=lambda r:-abs(r[5]))
    save('peaks.csv','Player Before BeforeDate After AfterDate Difference MonthlyLeader',peaks)
    for rows in (peaks,[r for r in peaks if r[6]]):
        print('Peak changes',len(rows),statistics.median(abs(r[5]) for r in rows),sum(abs(r[5])<5 for r in rows),rows[:2])
    print('Champions',[(n,v) for n,_,_,_,_,v,_ in peaks if n.split(',')[0] in 'Steinitz Lasker Capablanca Alekhine Euwe Botvinnik Smyslov Tal Petrosian Spassky Fischer Karpov Kasparov Kramnik Anand Carlsen Morphy'.split()])
    html=Path(__file__).with_name('integrity_view.html').read_text(encoding='utf-8-sig')
    names=sorted(set(before)&set(after))
    assert all(n in names for n,_,_ in select)
    html=html.replace('Original archive','Before the 15 cases').replace('Revised trial','After the 15 cases')
    html=html.replace('How did the ratings change?', 'The 15 historical rating swings')
    html=html.replace('Large swings near the top three','Choose a flagged period')
    def display(delta):
        return f'{delta:+.1f}'
    def case_row(idx,r):
        n,year,old_delta,d1,g1,new_delta,d2,g2,group,flag=r
        return (f'<tr><td><button onclick="const c=document.getElementById(\'cases\');c.value=\'{idx}\';c.onchange();document.getElementById(\'plot\').scrollIntoView({{block:\'center\'}})">{escape(n.split(",")[0])} · {year}</button></td>'
                f'<td class="old">{display(old_delta)}<br><small>{d1} · {g1} games</small></td>'
                f'<td class="new">{display(new_delta)}<br><small>{d2} · {g2} games</small></td>'
                f'<td>{"Yes" if flag else "No"}</td></tr>')
    overview='<h2>Largest single-day move in each calendar year</h2><p>Select a name to inspect the three years around that case. A flag requires at least 50 points on a multi-game day, a rating touching 2600 and a top-three rank this month or last month. A large move can remain even when a flag clears.</p>'
    overview+='<table><thead><tr><th>Player and year</th><th>Before</th><th>After</th><th>Still flagged</th></tr></thead><tbody>'
    overview+=''.join(case_row(i,r) for i,r in enumerate(summary_rows))+'</tbody></table>'
    html=html.replace('<footer>',overview+'<footer>').replace('· 1 games</small>', '· 1 game</small>')
    html=html.replace('/*DATA*/',json.dumps({n:[before[n],after[n]] for n in names},separators=(',',':')).replace('<','\\u003c'))
    html=html.replace('/*CASES*/',json.dumps(select).replace('<','\\u003c')).replace('canvas.onpointerleave=()=>draw();full()', "canvas.onpointerleave=()=>draw();el('cases').value='0';el('cases').onchange()")
    (T/'comparison.html').write_text(html,encoding='utf8')
if __name__=='__main__':run()
