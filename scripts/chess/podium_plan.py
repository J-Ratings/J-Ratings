"""Second calendar trial. Always read the frozen first calendar trial, never production."""
from calendar_plan import P,C,read,name,valid
import csv,json,re
from collections import Counter,defaultdict
from datetime import date,timedelta
T=P/'podium'
T.mkdir(exist_ok=True)
def save(file,fields,rows):
    with (T/file).open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f);w.writerow(fields.split());w.writerows(rows)
def sample():
    assert (P/'candidate.txt').read_text().strip()=='classical_1c1436592f25.rds'
    years={x['Date'][:4] for x in read(P/'podium_review.csv')}
    a={r['ReviewID'].split('-')[-1]:r for r in read(P/'candidate_ratings.csv') if r['Date'][:4] in years}
    for x in read(C/'local.csv'):
        if x['Seq'] in a:a[x['Seq']].update({k:x[k] for k in ('Site','Raw','Origin','Digest','Plies')},RawRound=x['Round'])
    (T/'sample.json').write_text(json.dumps(a))
if not (T/'sample.json').exists():sample()
a=json.loads((T/'sample.json').read_text())
def short(x):
    n=name(x)
    n={'vonballa':'balla','sirovs':'shirov'}.get(n,n)
    n={'vonpopiel':'popiel','moeller':'mueller','duzkhotimirsky':'duschotimirsky',
       'bjoernsson':'bjornsson','diezdelcorralrivas':'diezdelcorral','quinonescarillo':'quinonescarrillo'}.get(n,n)
    return {'boehm':'bohm','shiffers':'schiffers','liavdansky':'ljavdansky','yusupov':'jussupow'}.get(n,n)
def pair(x):return tuple(short(x[k]) for k in ('White','Black'))
def score(x):return {'1-0':'1','0-1':'0','1/2-1/2':'0.5'}[x['Result']]
def url(r):return r.get('URL') or 'https://www.olimpbase.org/'+r['Path']
def schedule(f):
    src=C/'public'/f'{f}.csv'
    return list(read(src if src.exists() else T/'schedules'/f'{f}.csv'))
edits={};removed={};added=[]
def edit(i,d,rd,kind,event,src):
    assert i not in removed and i not in edits and valid(str(d))
    edits[i]=(str(d),str(rd),kind,event,src)
def drop(i,why,src):
    assert i not in edits and i not in removed
    removed[i]=(why,src)
def interp(start,end,r,n):
    span=(date.fromisoformat(end)-date.fromisoformat(start)).days
    return date.fromisoformat(start)+timedelta(days=round(span*(int(r)-1)/(n-1)))
def match(f,year,players,pattern,total,points,bounds=None):
    # Each published round used once. Repeated games with the same score and
    # identical players/colours are interchangeable for rating purposes only.
    games=[x for x in schedule(f) if set(pair(x))==set(players)]
    assert len(games)==total and len({x['Round'] for x in games})==total
    assert sum(float(score(x)) if pair(x)[0]==players[0] else 1-float(score(x)) for x in games)==points
    pool=[i for i,x in a.items() if x['Date'].startswith(year) and set(pair(x))==set(players) and re.search(pattern,x['Event'],re.I)]
    names={short(a[i][k]):a[i][k] for i in pool for k in ['White','Black']}
    assert len(names)==2
    used=set()
    for mode in ('hash','dated','score'):
        for r in games:
            rd=r['Round'].split('.')[-1]
            if rd in used:continue
            d=valid(r['Date']) or interp(*bounds,rd,total)
            candidates=[i for i in pool if pair(a[i])==pair(r) and a[i]['WhiteScore']==score(r)]
            if mode=='hash':candidates=[i for i in candidates if a[i].get('Digest')==r['Hash']]
            if mode=='dated':candidates=[i for i in candidates if a[i]['Date']==str(d)]
            if not candidates:continue
            i=max(candidates,key=lambda i:'pgnmentor' in a[i].get('Origin',''))
            pool.remove(i);used.add(rd)
            edit(i,d,rd,'published' if not bounds else 'estimated round',f,url(r))
    for i in pool:
        if i=='110969':
            assert any(r['Hash']==a[i]['Digest'] and r['Round']=='1.8' for r in games)
            drop(i,'replaced reversed colours in game 8',url(games[0]))
            continue
        assert any(pair(r)==pair(a[i]) and score(r)==a[i]['WhiteScore'] for r in games)
        drop(i,'excess match copy '+f,url(games[0]))
    for r in games:
        rd=r['Round'].split('.')[-1]
        if rd in used:continue
        assert valid(r['Date']) and int(r['Plies'])>10
        added.append((f,rd,valid(r['Date']),*(names[n] for n in pair(r)),score(r),url(r),r['Hash']))
    print(f,players,len(used),'restored',total-len(used),'excess',pool)
for cycle,n,targets in [('1969','spassky',[('geller',8,5.5),('larsen',8,5.5),('korchnoi',10,6.5)]),
                         ('1975','korchnoi',[('mecking',13,7.5),('petrosian',5,3.5),('karpov',24,11.5)])]:
    for tag,(opp,total,pts) in zip(('qf','sf','f'),targets):
        match('wc'+cycle+'-cand'+tag,str(int(cycle)-1),(n,opp),r'cand|^FIDE|^ct|^Cm |^Augusta$|^f, ct',total,pts)
match('janowski-showalter-match-1898-99','1898',('janowsky','showalter'),'^New York m$',13,9)
match('schlechter-janowski-1902','1902',('schlechter','janowsky'),'^Karlsbad m$',10,7.5,('1902-06-02','1902-06-25'))
match('marshall-duras-match-1913','1913',('marshall','duras'),'^New York m$',5,3.5)
def berger(names,j):
    # Opponents faced by Pillsbury in order. One player is fixed.
    m=len(names); half=(m+1)//2
    pos={((i+1-j)%m):n for i,n in enumerate(names)}
    fixed=pos[0];pos[0]='pillsbury'
    pairs={}
    for r in range(1,m+1):
        a=(r-j)*half%m
        for k in range(half):
            w,b=(pos[(a+k)%m],pos[(a-k)%m]) if k else (pos[a],fixed)
            if k==0 and not r%2:w,b=b,w
            pairs[w,b]=r;pairs[b,w]=r+m
    return pairs
v='caro lipke schwarz halprin maroczy steinitz marco schlechter showalter blackburne chigorin janowsky schiffers tarrasch alapin walbrodt burn trenchard baird'.split()
g='swiderski gunsberg marshall chigorin teichmann schlechter marco maroczy mieses'.split()

def vienna(year,players,j,days,events,extra,book):
    pairs=berger(players,j)
    src='https://www.chessarch.com/market/Pope/Harry_N_Pillsbury_'+book+'.pdf'
    rows=defaultdict(list)
    for i,x in a.items():
        if x['Date'][:4]==year and x['Event'] in events and pair(x) in pairs:rows[pairs[pair(x)]].append(i)
    if year=='1898':
        assert pairs['steinitz','chigorin']==1 and pairs['schlechter','halprin']==1
        assert pairs['schwarz','blackburne']==2 and pairs['janowsky','trenchard']==38
        assert sorted(r for (w,b),r in pairs.items() if 'schwarz' in (w,b) and r<=8)==list(range(1,9))
    else:
        assert pairs['marco','marshall']==1 and pairs['teichmann','chigorin']==18
    for r,ids in rows.items():
        seen=set()
        for i in ids:
            x=a[i];key=pair(x)
            if int(i) in extra:
                other=[k for k in ids if k!=i and pair(a[k])==key and a[k]['WhiteScore']==x['WhiteScore']]
                assert len(other)==1 and int(x['Plies'])>=36
                drop(i,'same scheduled game '+other[0],src)
            else:
                assert key not in seen and ('schwarz' not in key or r<=8)
                seen.add(key)
                edit(i,year+'-'+days[r-1],r,'published' if 'pillsbury' in key else 'reconstructed pairing','Vienna '+year,src)
    print(year,len(rows),sum(map(len,rows.values()))-len(extra))
    return src
src=vienna('1898',v,11,['06-%02d'%d for d in [1,3,4,6,7,8,10,11,13,14,15,17,18,20,21,22,24,25,27,28]]+
    ['07-%02d'%d for d in [1,2,4,5,6,8,9,11,12,13,15,16,18,19,20,22,23,25]],
    ['Vienna','Vienna+','Austria Vienna','Vienna AUT'],{5876,5914,5985,6115},'v1_1872-1899')
for r,i in enumerate(['6118','6117','6119','6116'],1):
    edit(i,'1898-07-'+str(26+r),r,'published','Vienna playoff',src)
vienna('1903',g,9,['05-%02d'%d for d in [2,4,5,7,8,9,11,12,14,15,16,18,19,21,22,23,25,26]],
    ['Vienna Gambit','Vienna','Wien GAM'],{7726,7728,7729,7820},'v2_1900-1906')
# Match games in the specified tournament, never an unrestricted pairing across a year.
def tournament(f,y,pat,bounds=None):
    slots=defaultdict(list)
    for r in schedule(f):slots[pair(r),score(r)].append(r)
    group=defaultdict(list)
    for i,x in a.items():
        if i in edits or i in removed or x['Date'][:4]!=y:continue
        if not re.search(pat,x['Event']+'|'+x.get('Site',''),re.I):continue
        options=slots.get((pair(x),x['WhiteScore']),[])
        if len(options)!=1:continue
        r=options[0];group[pair(r),score(r)].append((i,x,r))
    for k,items in group.items():
        if len(items)>1:
            # Single scheduled slot, same colours, event and score. Require a confirmed copy.
            if len({x['WhiteScore'] for i,x,r in items})!=1:continue
            hits=[i for i,x,r in items if x.get('Digest')==r['Hash']]
            if not hits or any(int(x.get('Plies') or 0)<36 for i,x,r in items):continue
            if len({(x['White'],x['Black']) for i,x,r in items})!=1:continue
            for i,x,r in items:
                if i!=hits[0]:drop(i,'same scheduled game '+hits[0],url(r))
            items=[z for z in items if z[0]==hits[0]]
        i,x,r=items[0];d=valid(r['Date']);rd=r['Round']
        if x['Date'][5:] not in ['07-01','05-15','06-15','03-15','12-15','07-15','08-15','09-15','04-15'] and str(d)!=x['Date']:continue
        if d:edit(i,d,rd,'published',f,url(r))
        elif bounds:
            if rd.isdigit():edit(i,interp(*bounds[:2],rd,bounds[2]),rd,'estimated round',f,url(r))
            elif len(bounds)==4:edit(i,bounds[3],'','estimated window',f,url(r))
    print(f,sum(v[3]==f for v in edits.values()))
for gone,keep,source in [('14703','14635','bad-pistyan-1922'),('14705','14698','bad-pistyan-1922'),
                         ('15270','15001','it-vienna1922'),('15274','15001','it-vienna1922'),
                         ('81961','81839','wc1966-iz'),('81962','81840','wc1966-iz')]:
    q=a[gone];z=a[keep]
    options=[r for r in schedule(source) if pair(r)==pair(z) and score(r)==z['WhiteScore']]
    assert len(options)==1 and q['WhiteScore']==z['WhiteScore']
    r=options[0]
    assert q['Digest']==r['Hash'] or z.get('Digest')==r['Hash'] or (q['RawRound']==r['Round'] and pair(q)==pair(z))
    drop(gone,'same scheduled game '+keep,url(r))
assert a['193844']['Digest']==a['192820']['Digest'] and a['193844']['Plies']=='37'
drop('193844','same scheduled game 192820','London 1980, local matching moves and pairing')
# Residual 1994 clusters revealed by the first replay, plus round conflicts.
def duplicate(i,k,ref):
    assert a[i]['WhiteScore']==a[k]['WhiteScore'] and pair(a[i])==pair(a[k]),(i,k)
    drop(i,'same scheduled game '+k,ref)
for i,k in [('9332','10064'),('9334','10014'),('9335','10016')]:
    assert a[i]['RawRound']==a[k]['RawRound']
    duplicate(i,k,'https://www.mieses.info/turnier-wien-1907.html')
duplicate('12440','12441','https://www.brasilbase.pro.br/Frank.htm')
duplicate('6132','5729',url(schedule('ger-1898')[0]))
# Bad Pistyan was single round robin. Resolve spelling variants only in that event.
bp=schedule('bad-pistyan-1922')
for r in bp:
    ids=[i for i,x in a.items() if x['Date'][:4]=='1922' and 'Pistyan' in x['Event']+x.get('Site','') and i not in removed and pair(x)==pair(r) and x['WhiteScore']==score(r)]
    if len(ids)!=2:continue
    k=max(ids,key=lambda i:(a[i]['Date']==str(valid(r['Date'])), 'Von Balla' not in a[i]['White']+a[i]['Black']))
    i=next(i for i in ids if i!=k)
    if any(a[j].get('Digest')==r['Hash'] for j in ids) or (a[k]['Date']==str(valid(r['Date'])) and a[i].get('RawRound')==r['Round']):
        duplicate(i,k,url(r))
twic='https://theweekinchess.com/html/twic09.html'
baires='https://theweekinchess.com/html/twic05.html'
for i,x in a.items():
    if x['Date'][:4]!='1994':continue
    e=x['Event'];s=x.get('Site','')
    if e in ['PCA/Intel-GP','Intel Chess Grand Prix (active)','Intel GP London','Moscow Intel GP','PCA Kr-St']:
        drop(i,'non-classical Intel rapid',twic)
    elif i in ('478234','507378','507379','483823','483824','483853','483854') or (e=='It' and s=="Cap d'Agde FRA" and x.get('RawRound')=='6'):
        drop(i,'non-classical Cap d Agde final or tiebreak',twic)
    elif i in ('483990','483991','489296','489297','489298'):
        drop(i,'non-classical Amber','https://www.independent.co.uk/arts-entertainment/chess-anand-speedily-plays-a-blinder-1369482.html')
    elif e in ('North Bay','North Bay Open') and s=='North Bay CAN':
        edit(i,'1994-08-06','','estimated window','North Bay','https://groups.google.com/g/rec.games.chess/c/tR7-x3v64QY')
    elif e=='It' and s=="Cap d'Agde FRA" and x.get('RawRound') in list('12345'):
        rd=x['RawRound']
        edit(i,date(1994,10,28)+timedelta(days=int(rd)),rd,'published','Cap d Agde',twic)
for i,k,ref in [('493473','493472',url(schedule('novgorod-1994')[0])),
 ('482455','506195',url(schedule('it-horgen1994')[0])),('495881','485337','KB Cup and Pardubice identical 47 plies'),
 ('494093','490416','https://www.olimpbase.org/1994/1994fa05.html'),
 ('494099','491689','https://www.olimpbase.org/1994/1994fa11.html'),('494101','508762','https://www.olimpbase.org/1994/1994fa04.html'),
 ('473347','506982',baires),('499850','506963',baires),('499849','507335',baires),('473040','507204',baires),
 ('487973','467805','https://www.chessfocus.com/tournament-results/1994-torneo-magistral'),
 ('476871','505391',url(schedule('dortmund-1994')[0]))]:
    duplicate(i,k,ref)
edit('486849','1994-02-26','', 'published','Linares',url(schedule('linares-1994')[0]))
assert a['476867']['Digest']==a['476868']['Digest']
duplicate('476868','476867',url(schedule('dortmund-1994')[0]))
for f,y,pat in [
    ('it-horgen1994','1994','^Horgen[|]|Credit Suisse Masters'),
    ('ger-1898','1898','DSB-11'),('it-karlsbad1907','1907','Karlsbad|Carlsbad'),
    ('it-ostend1907c','1907','Oostende|Ostend'),('nordiccongress-1907','1907','Copenhagen'),
    ('manhattan-1913','1913','New York National'),('bad-pistyan-1922','1922','Pistyan'),
    ('it-vienna1922','1922','Vienna'),('it-riga1959','1959','Riga'),
    ('cchc-1959','1959','Alekhine Mem'),('reykjavik-1964','1964','Reykjavik'),
    ('cchc-1964','1964','Kislovodsk'),('wc1966-iz','1964','Amsterdam.*(iz|interz)|interz.*Amsterdam'),
    ('palma-1968','1968','Palma de Ma'),('clarin-1980','1980','Clarin|Buenos Aires'),
    ('tata-1980','1980','Hoogovens|Wijk aan Zee'),('ned-1980','1980','Leeuwarden|NED Ch|^NED[|]')]:
    tournament(f,y,pat)
# Interpolations are explicit estimates. AVRO and Leningrad have known
# openings and month ranges but no final date in our local schedules.
for f,y,pat,start,end,n in [
    ('novgorod-1994','1994','^Novgorod[|]','1994-08-12','1994-08-26',10),
    ('dortmund-1994','1994','^Dortmund|Dortmund GER','1994-07-15','1994-07-24',9),
    ('doshermanas-1994','1994','Dos Hermanas','1994-04-10','1994-04-20',9),
    ('urs-1964','1964','URS-ch32|Kiev|Ch URS','1964-12-26','1965-01-27',19),
    ('it-avro1973','1973','AVRO|Hilversum','1973-06-12','1973-07-01',14),
    ('ibm-1980','1980','IBM','1980-06-27','1980-07-14',14),
    ('it-leningrad1987','1987','Leningrad','1987-05-26','1987-06-11',13),
    ('wc1990-izszirak','1987','Szirak','1987-07-17','1987-08-10',17),
    ('urs-1987playoff','1987','Minsk.*playoff','1987-03-31','1987-04-05',4)]:
    tournament(f,y,pat,(start,end,n))
tournament('urs-1987','1987','^URS-ch54|^Soviet-ch54|^Minsk ch-URS[|]',('1987-03-04','1987-03-29',17,'1987-03-15'))
frank='https://www.brasilbase.pro.br/Frank.htm'
for i,x in a.items():
    if i in edits or i in removed:continue
    y=x['Date'][:4];e=x['Event'];s=x.get('Site','');rd=x.get('RawRound','')
    if y=='1974' and e=='New York' and 'Korchnoi, Viktor' in (x['White'],x['Black']):
        drop(i,'non-classical New York','https://www.mark-weeks.com/aboutcom/mw16g04.htm')
    if y=='1907' and (e=='Vienna' or 'Vienna' in s) and rd.isdigit():
        if i=='10065':
            # Both players already have opponents in round one. Only round 7 is free.
            rd='7'
        edit(i,interp('1907-01-10','1907-01-26',rd,13),rd,'estimated round','Vienna 1907','https://www.mieses.info/turnier-wien-1907.html')
    if y=='1913' and e=='New York Progressive' and rd.isdigit():
        edit(i,interp('1913-08-27','1913-09-12',rd,6),rd,'estimated round',e,frank)
    if y=='1913' and e=='Havana' and x['Date']=='1913-07-01':
        edit(i,'1913-02-24','','estimated window',e,frank)
    if y=='1959' and e=='URS Team Ch' and 'Moscow' in s:
        edit(i,'1959-08-10','','estimated window',e,'https://www.olimpbase.org/1959st/1959in.html')
    if i in ('64700','64709','64743','64744','64745'):
        edit(i,'1959-08-10','','estimated window','Soviet team Moscow','https://www.olimpbase.org/1959st/1959in.html')
    if y=='1994' and e=='Las Palmas' and set(pair(x))<=set('kamsky lautier topalov karpov epishin shirov adams polgar illescascordoba morovicfernandez'.split()):
        edit(i,'1994-05-27','','estimated window',e,'https://www.chessfocus.com/tournament-results/1994-las-palmas')
assert not set(edits)&set(removed)
rounds=set()
for i,(d,rd,kind,event,src) in edits.items():
    if not rd:continue
    for n in ('White','Black'):
        k=(event,rd,a[i][n])
        assert k not in rounds,k
        rounds.add(k)
save('dates.csv','Seq OldDate Date Round Evidence Event URL',[(i,a[i]['Date'],*v) for i,v in edits.items()])
save('removed.csv','Seq White Black Event Reason URL',[(i,a[i]['White'],a[i]['Black'],a[i]['Event'],*v) for i,v in removed.items()])
save('restored.csv','Event Round Date White Black WhiteScore URL Hash',added)
print('Dates',Counter(v[2] for i,v in edits.items() if v[0]!=a[i]['Date']),'dropped',len(removed),'added',len(added))
for r in read(P/'podium_review.csv'):
    ids=[i for i,x in a.items() if x['Date']==r['Date'] and r['Player'] in (x['White'],x['Black'])]
    print(r['Player'],r['Date'],len(ids),[a[i]['Event'] for i in ids if i not in edits and i not in removed])
