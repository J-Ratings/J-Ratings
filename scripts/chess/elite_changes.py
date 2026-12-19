"""Reviewed overrides against the frozen second career recovery. No live writes."""
from gap_sources import *
from collections import defaultdict, Counter
import datetime as dt,re
p=out.parent/'elite_review'
pool=list(rows(p/'pool.csv'))
ale='Alekhine, Alexander'
def pair(r):return r['White'],r['Black']
changes=[]
def change(r,why,action='hold',**kw):
    changes.append(dict(ID=r['CleanupInputRow'],GameKey=r['GameKey'],Action=action,Reason=why,OldWhite=r['White'],OldBlack=r['Black'],OldDate=r['Date'],**kw))
def add(w,b,res,date,event,source,ref,rd='',estimate='unknown'):
    changes.append(dict(ID='',GameKey='elite|'+source+'|'+str(ref),Action='add',Reason=event,White=w,Black=b,Result=res,Date=date,Event=event,SourceFile=source,Round=rd,Estimate=estimate))
for r in pool:
    y=int(r['Date'][:4])
    if r['CleanupInputRow']=='78538' and r['Event']=='Gijon':change(r,'Gijon 1945 Medina alias duplicate')
    if y==1866 and 'Morphy, Paul' in pair(r) and 'Maurian, Charles Amedee' in pair(r):change(r,'Knight odds, BCCF bulletin 397')
    if y<=1970 and 'Piket, Jeroen' in pair(r):
        if r['Event'] in ['IBM','Hoogovens','Beverwijk II','Leeuwarden ch-NED']:
            change(r,'Joop Piket on tournament roster','rename',White=r['White'].replace('Piket, Jeroen','Piket, Joop'),Black=r['Black'].replace('Piket, Jeroen','Piket, Joop'))
        else:change(r,'Piket identity uncertain')
    if y>1955 and 'Winter, William' in pair(r):change(r,'After death of William Winter')
    if y==1949 and 'Gulko, Boris' in pair(r) and r['Event']=='exhibition':change(r,'Exhibition')
    for n,b in [('Fedorov, Alexei',1972),('Akopian, Vladimir',1971),('Sokolov, Andrei',1963)]:
        if n in pair(r) and y-b<5:change(r,'Implausible age, verify identity or year')
# Compare every pairing against the tournament file. Keep one existing record when possible.
def family(n):
    s=n.split(',')[0].lower().replace('-',' ')
    return {'bluemich':'blumich','reger':'regedzinski','medina garcia':'medina garcia'}.get(s,s)
def sig(r):return (*map(family,pair(r)),r['Result'])
def audit_event(file,labels,extra,expected):
    year=file[-4:]
    candidates=[r for r in pool if ale in pair(r) and r['Date'][:4]==year and (r['Event'].strip() in labels or r['CleanupInputRow'] in extra)]
    data=(BASE/'imports/pgnmentor'/(file+'.pgn')).read_text(encoding='utf8',errors='replace')
    games=[]
    for i,g in enumerate(data.split('[Event ')[1:],1):
        h=dict(re.findall(r'\[(\w+) "([^"]*)"',g))
        if ale in pair(h):
            assert len(scanner.mainline(g.strip().split('\n\n')[-1]))>=8
            games.append((i,h))
    assert len(games)==expected
    remain=candidates.copy()
    for i,h in games:
        options=[r for r in remain if sig(r)==sig(h)]
        if options:
            best=min(options,key=lambda r:(r['Event']=='It',r['Date'].endswith('07-01'),r['Event'] not in labels))
            remain.remove(best)
            if file=='Prague1942':
                change(best,'Duras Memorial round order','date',Date='1942-12-%02d'%(int(h['Round'])+4 if int(h['Round'])<11 else 16),Round=h['Round'],Estimate='round')
            continue
        print('missing',file,pair(h),h['Result'])
        if file=='Prague1942':
            assert h['Black']=='Hromadka, Karel'
            add(*pair(h),h['Result'],'1942-12-05','Duras 60 Memorial','pgnmentor__Prague1942.pgn',i,'1','exact')
        elif file=='Krakow1941':
            assert h['White']=='Hahn'
            add('Hahn, Eduard',ale,h['Result'],'1941-10-15','Krakow/Warsaw','pgnmentor__Krakow1941.pgn',i,'3','month')
        elif file=='Gijon1944':
            def scoped(n):
                return n+' [Gijon 1944]' if n.endswith('.') else n
            add(*map(scoped,pair(h)),h['Result'],'1944-07-15','Gijon','pgnmentor__Gijon1944.pgn',i,'','month')
        else:raise ValueError(file)
    for r in remain:
        if any(sig(r)==sig(h) for i,h in games):change(r,file+' surplus copy')
        elif file in ('Munich1942','Gijon1944'):change(r,file+' pairing absent from event roster or crosstable')
        else:raise ValueError(r)
for args in [
 ('Krakow1941',['Krakow','Krakow/Warsaw'],['76584','76595'],11),
 ('Munich1941',['Munich','Munchen'],['76599'],15),
 ('Prague1942',['Duras 60 mem','Duras 60 Memorial'],[],11),
 ('Salzburg1942',['Salzburg'],['77110','77115'],10),
 ('Munich1942',['Munich'],['77122','77124'],11),
 ('Prague1943',['Prague','Prague+'],[],20),
 ('Salzburg1943',['Salzburg'],[],10),
 ('Gijon1944',['Gijon'],['77994'],8)]:audit_event(*args)
raw=[r for r in rows(p.parent/'gap_followup/raw.csv') if ale in pair(r) and int(r['Plies'])>=12 and not r['Flags']]
for r in raw:
    w,b=pair(r)
    if r['Event']=='Madrid' and r['Year']=='1945' and w==ale and b in ('Perez, F..','Sanz, J..'):
        add(w,b.rstrip('.')+'. [Madrid 1945]',r['Result'],'1945-07-01','Madrid',AJ,r['Offset'])
    if (r['Year'],r['Event'],w,b) in [('1915','Moscow','Nenarokov, Vladimir',ale),('1919','Moscow',ale,'Isakov, Dmitrij'),('1918','Moscow m',ale,'Rabinovich, Abram')]:
        assert not any(pair(x)==pair(r) and x['Date'][:4]==r['Year'] for x in pool)
        add(w,b,r['Result'],r['Year']+'-07-01',r['Event'],AJ,r['Offset'],r['Round'])
    if r['Event']=='Zaragoza m' and r['Year']=='1944':
        rd=int(r['Round'])
        assert r['Result']==('1-0' if rd==2 else '1/2-1/2')
        add(w,b,r['Result'],'1944-04-'+['08','09','11','12'][rd-1],'Zaragoza m',AJ,r['Offset'],rd,'exact' if rd in (1,4) else 'round')
assert len(set(r['GameKey'] for r in changes))==len(changes)
print(Counter(r['Action'] for r in changes))
with (p/'changes.csv').open('w',newline='',encoding='utf-8-sig') as f:
    w=csv.DictWriter(f,sorted(set().union(*(r.keys() for r in changes))))
    w.writeheader()
    w.writerows(changes)
