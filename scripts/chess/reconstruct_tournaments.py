"""Propose year-specific tournament links, calendar estimates and round-robin gaps."""
from collections import Counter, defaultdict
import csv
from datetime import date
import re
from historical_duplicates import BASE,read,precision

reports=BASE/'reports'
builds=BASE/'rebuilds'
stages=['dedup_20261219_120058','rounds_20261219_121321','conflicts_20261219_121510']
def write(name,fields,rows):
    with (reports/(name+'.csv')).open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow(fields.split())
        w.writerows(rows)

def main():
    restored={r['SetAsideSeq'] for r in read(builds/'historical_draws_20261219_121857/draw_decisions.csv') if r['Restore'].upper()=='TRUE'}
    skip={r['OriginalSeq'] for r in read(builds/'historical_eligibility_20261219_121041/decisions.csv') if r['Action'] in ('Exclude','Rapid','Blitz')}
    links=defaultdict(set)
    for stage in stages:
        for p in read(builds/('historical_'+stage)/'removed.csv'):
            if p['SetAsideSeq'] in restored: continue
            skip.add(p['SetAsideSeq'])
            a,b=sorted((p['EventA'],p['EventB']))
            links[p['DateA'][:4],a,b].add((p['White'],p['Black']))
    assert len(skip)==24936
    counts=Counter()
    live=Counter()
    for r in read(BASE/'Elo/game_history_classical.csv'):
        y=r['Date'][:4]
        if y>='2000': continue
        counts[y,r['Event']]+=1
        if r['Seq'] not in skip: live[y,r['Event']]+=1
    assert sum(live.values())==687951
    candidates=[]
    degree=Counter()
    for (y,a,b),pairs in links.items():
        n=len(pairs)
        if n<10 or n<0.5*max(counts[y,a],counts[y,b]):continue
        candidates.append((y,a,b,n,counts[y,a],counts[y,b]))
        degree[y,a]+=1
        degree[y,b]+=1
    def weak(e):
        return re.fullmatch(r'(?i)(open|it(?: [ab])?|match|ch|tournament|active|sim|[?])(\s+\d+)?',e.strip())
    aliases=[]
    for y,a,b,n,na,nb in candidates:
        if degree[y,a]==degree[y,b]==1 and not (weak(a) or weak(b)):
            aliases.append((y,a,b,n,na,nb))
    write('tournament_links','Year EventA EventB MatchingPairings GamesA GamesB',sorted(aliases,key=lambda t:-t[3]))
    events=defaultdict(list)
    for r in read(reports/'tournament_sources.csv'):
        if r['Seq'] in skip:continue
        event=r['Event']
        if weak(event) or not re.fullmatch(r'[1-9]\d?',r['Round']):continue
        try: y,m,d=precision(r['OriginalDate'])
        except ValueError: continue
        events[str(y),event].append((int(r['Round']),r['White'],r['Black'],m,d,r['Seq'],r['GameKey'],r['OriginalDate']))
    dates=[]
    gaps=[]
    tested=errors=0
    trial_counts=Counter()
    extra=[]
    for (y,event),games in events.items():
        if len(games)<10 or any('NN' in row[1:3] for row in games):continue
        seats=Counter((rnd,p) for rnd,w,b,*_ in games for p in (w,b))
        if max(seats.values())>1:continue
        rounds={r[0] for r in games}
        if len(rounds)<4:continue
        calendar=defaultdict(list)
        for rnd,w,b,m,d,seq,*_ in games:
            if d:calendar[rnd].append((date(int(y),m,d),seq))
        timeline=[(rnd,sorted(set(v[0] for v in calendar[rnd]))) for rnd in sorted(calendar)]
        # Leave each known date out before evaluating round unanimity.
        for rnd,anchors in calendar.items():
            if len(anchors)<2 or len(timeline)<3:continue
            for day,seq in anchors:
                other={dt for dt,s in anchors if s!=seq}
                if len(other)!=1:continue
                predicted=next(iter(other))
                trial=[predicted if i==rnd else ds[0] for i,ds in timeline if i==rnd or len(ds)==1]
                if len(trial)==len(timeline) and all(a<b for a,b in zip(trial,trial[1:])) and (trial[-1]-trial[0]).days<=45:
                    if len(anchors)<4:
                        trial_counts[len(anchors)-1,predicted==day]+=1
                        continue
                    tested+=1
                    errors+=predicted!=day
        if len(timeline)>=3 and all(len(ds)==1 for _,ds in timeline):
            days=[ds[0] for _,ds in timeline]
            if all(a<b for a,b in zip(days,days[1:])) and (days[-1]-days[0]).days<=45:
                for rnd,w,b,m,d,seq,key,raw in games:
                    anchors=calendar[rnd]
                    if not anchors:continue
                    if d:
                        # Only estimate missing days.
                        continue
                    day=anchors[0][0]
                    if m and day.month!=m:continue
                    (dates if len(anchors)>=3 else extra).append((seq,key,event,rnd,raw,day,len(anchors),'|'.join(x[1] for x in anchors)))
        people=sorted({p for _,w,b,*_ in games for p in (w,b)})
        n=len(people)
        if not (6<=n<=24 and len(games)==live[y,event] and max(rounds)==n-1 and n%2==0):continue
        pairings={tuple(sorted((w,b))) for _,w,b,*_ in games}
        if len(pairings)!=len(games) or not 1<=n*(n-1)//2-len(games)<=2:continue
        for rnd in range(1,n):
            missing=[p for p in people if not seats[rnd,p]]
            if len(missing)==2 and tuple(missing) not in pairings:gaps.append((y,event,rnd,*missing,n))
    print(trial_counts,Counter(r[6] for r in extra))
    write('tournament_dates_review','Seq GameKey Event EvidenceRound OriginalDate EstimatedDate Support AnchorSeqs',extra)
    write('tournament_dates','Seq GameKey Event EvidenceRound OriginalDate EstimatedDate Support AnchorSeqs',dates)
    write('tournament_gaps','Year Event Round PlayerA PlayerB Players',gaps)
    print(len(links),len(aliases),len(dates),len(gaps),tested,errors)
    print(Counter(d[2] for d in dates).most_common(8))

if __name__=='__main__':
    main()


