"""Second pass. Never feed new links back into the identity test within a run."""
from gap_sources import *
from collections import defaultdict,Counter
import re,datetime
dest=out.parent/'gap_followup'
dest.mkdir(exist_ok=True)
elite={r['Player'] for r in rows(dest/'first_top20.csv')}
a=[r for r in rows(out/'decisions.csv') if r['Decision']=='identity review']
assert len(a)==11144
def players(r):return r['White'],r['Black']
def flagged(r):return r['GapExcludedPlayers'].split('; ')
def family(n):return n.split(',')[0].casefold()
def pair(r):return (r['Date'][:4],*map(family,players(r)))
def lookup(r):return (*pair(r),r['Event'],r['Result'],r['Round'])
wanted={pair(r) for r in a}
existing=set()
years=defaultdict(set)
known=defaultdict(set)
watch={n for r in a for n in flagged(r)}
for r in rows(out/'latest.csv'):
    w,b=players(r)
    if pair(r) in wanted:existing.add(pair(r))
    for n,o in ((w,b),(b,w)):
        if n in watch:
            years[n].add(int(r['Date'][:4]))
            known[n].add(o)
valid={h["hash"] for h in rows(out/"sources.csv") if int(h["plies"])>=12 and h["flags"] in ("","PGN Classical")}
raw=defaultdict(list)
match={}
for r in rows(dest/'raw.csv'):
    raw[lookup(r)].append(r)
    if r['Year']=='1992' and r['Event']=='St Stefan/Belgrade m' and set(pair(r)[1:])=={'fischer','spassky'}:
        i=int(r['Round'])
        assert i not in match and r['Hash'] and not r['Flags']
        match[i]=r
assert len(match)==len({r['Hash'] for r in match.values()})==30
peers=defaultdict(set)
for r in a:
    for n in flagged(r):
        peers[n,int(r['Date'][:4])].update(set(players(r))-{n})
def identity(n,y):
    if not years[n] or not re.search(r', [^\W\d_]{3}',n) or 'petros' in n.lower() or n=='Fischer, Robert J':return False
    distance=min(abs(t-y) for t in years[n])
    span=max(max(years[n]),y)-min(min(years[n]),y)
    local=set().union(*(peers[n,t] for t in range(y-3,y+4)))
    shared=(known[n]&local)-{'NN'}
    return span<=65 and (distance<=4 or (distance<=12 and len(shared)>=1) or (distance<=8 and len(local)>=6 and span<=40))
def review(r):
    if pair(r)[1:] in [('fischer','spassky'),('spassky','fischer')] and r['Date'].startswith('1992'):return 'reconstructed as complete match'
    if any(n not in players(r) or not identity(n,int(r['Date'][:4])) for n in flagged(r)):return 'identity uncertain'
    if 'NN' in players(r) or pair(r) in existing:return 'possible overlap or unknown'
    if not r['MoveHash'] and r['SourceFile']==AJ and r['Round'].isdigit():
        hits=raw[lookup(r)]
        if len(hits)==1:
            h=hits[0]
            if not h['Flags'] and int(h['Plies'])>=12 and all(x.replace('.','').strip()==y.strip() for x,y in zip(players(h),(r['IdentityOriginalWhite'],r['IdentityOriginalBlack']))):
                r['MoveHash']=h['Hash']
                valid.add(h['Hash'])
    if r['MoveHash'] not in valid:return 'source uncertain'
    if flags(r['Event']) or re.search(r'\b(informal|exh|sim|odds|consult|corr|blind|computer|theme|thematic|casual)\b',r['Event'],re.I):return 'special'
    existing.add(pair(r))
    return 'restore'
for r in a:
    r['Top20']=int(bool(elite.intersection(players(r))))
    r['Decision']=review(r)
    if r['Decision']=='restore':r['GameKey']+='|followup:'+r['CleanupInputRow']
print(Counter(r['Decision'] for r in a))
template=next(r for r in a if r['Decision']=='reconstructed as complete match')
# OlimpBase m-fiscspas92. Fischer score by round, D = draw.
scores='1DD00D111D10DDD11DD01DDD10DDD1'
for i in range(1,31):
    h=match[i]
    w,b='Fischer, Robert J','Spassky, Boris V'
    if i%2==0:w,b=b,w
    assert family(w)==family(h['White'])
    s={'1-0':1,'0-1':0,'1/2-1/2':0.5}[h['Result']]
    assert (s if i%2 else 1-s)=={'1':1,'0':0,'D':0.5}[scores[i-1]],i
    d=str(datetime.date(1992,9,2)+datetime.timedelta(days=round((i-1)*64/29)))
    r=dict.fromkeys(template,'')
    original='|'.join(['1992-07-01',h['Event'],'',*players(h),h['Result'],AJ])
    r.update(Date=d,OriginalDate='1992-07-01',Event='Sveti Stefan / Belgrade match',Category='Classical',White=w,Black=b,WhiteScore=str(s),BlackScore=str(1-s),Result=h['Result'],ResultCode=str(int(2*s)),GameKey=original+'|round:'+str(i),IdentityOriginalGameKey=original,IdentityOriginalWhite=h['White'],IdentityOriginalBlack=h['Black'],SourceFile=AJ,Round=str(i),EvidenceSupported='FALSE',DayEstimatedFromMonth='FALSE',MoveHash=h['Hash'],Decision='restore',Top20=1,DayEstimatedFromRound=str(i not in (1,30)).upper())
    a.append(r)
with (dest/'decisions.csv').open('w',encoding='utf-8-sig',newline='') as f:
    w=csv.DictWriter(f,list(a[0])+['DayEstimatedFromRound'])
    w.writeheader()
    w.writerows(a)
