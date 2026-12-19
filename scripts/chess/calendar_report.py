"""Compare only this calendar intervention with the preceding New York trial."""
from calendar_plan import P,C,OLD,save,read
from pathlib import Path
from collections import Counter
import json
def rank(f):
    return {r['Month']:r['Player'] for r in read(f) if r['Rank']=='1'}
def compare():
    old=rank(OLD/'two_pass_monthly.csv')
    dates=rank(P/'calendar_only_monthly.csv')
    new=rank(P/'two_pass_monthly.csv')
    assert old.keys()==dates.keys()==new.keys()
    rows=[(d,old[d],dates[d],new[d]) for d in old if old[d]!=new[d] or old[d]!=dates[d]]
    save('leaders.csv','Month Previous DatesOnly Revised',rows)
    print('Frames',len(old),'calendar',sum(a!=b for d,a,b,c in rows),'final',sum(a!=c for d,a,b,c in rows),'exclusions',sum(b!=c for d,a,b,c in rows))
    print('Recent',[(d,a,c) for d,a,b,c in rows if d>='2000' and a!=c])
    before,after=[json.loads((f/'candidate_daily.json').read_text()) for f in (OLD,P)]
    cases=list(read(OLD/'podium_review.csv'))
    flags=list(read(P/'podium_review.csv'))
    prior={(r['Player'],r['Date'][:4]) for r in cases}
    current={(r['Player'],r['Date'][:4]) for r in flags}
    print('Prior player-years',len(prior),'still flagged',len(prior&current),'new',len(current-prior),'total',len(flags))
    compare=[];select=[]
    for group,arr in [('Previously flagged',cases),('Newly flagged',flags)]:
        for r in arr:
            n,d=r['Player'],r['Date']
            y=d[:4]
            if group=='Newly flagged' and (n,y) in prior:continue
            if n not in before or n not in after:continue
            out=[]
            for data in (before,after):
                series=data[n]
                changes=[(round(v[1]-u[1],1),v[0],v[2]) for u,v in zip(series,series[1:]) if v[0].startswith(y)]
                out.extend(max(changes,key=lambda x:abs(x[0]),default=(0,'',0)))
            compare.append((n,y,*out,(n,y) in prior,(n,y) in current))
            select.append([n,d,group])
    save('swings.csv','Player Year PreviousSwing PreviousDate PreviousGames RevisedSwing RevisedDate RevisedGames FlaggedBefore FlaggedNow',compare)
    print('Largest daily swing smaller',sum(abs(r[2])>abs(r[5]) for r in compare if r[-2]))
    html=Path(__file__).with_name('integrity_view.html').read_text(encoding='utf-8-sig')
    names=sorted(set(before)&set(after))
    html=html.replace('Original archive','Before calendar review').replace('Revised trial','After calendar review')
    html=html.replace('How did the ratings change?', 'Historical calendar corrections')
    html=html.replace('Large swings near the top three','Review a flagged period')
    html=html.replace('Player list drawn from monthly top tens in the review.', 'Both series include the New York 1927 correction. The teal line adds tournament dates and excludes repeated and unplayed games. Both use the same rating formula. Mid-month and tournament midpoint dates are estimates. Ranks are monthly review estimates.')
    html=html.replace('/*DATA*/',json.dumps({n:[before[n],after[n]] for n in names},separators=(',',':')).replace('<','\\u003c'))
    html=html.replace('/*CASES*/',json.dumps(select).replace('<','\\u003c')).replace('canvas.onpointerleave=()=>draw();full()', "canvas.onpointerleave=()=>draw();el('cases').value='0';el('cases').onchange()")
    (C/'comparison.html').write_text(html,encoding='utf8')
    print('Chart',len(names),len(select))
if __name__=='__main__':compare()
