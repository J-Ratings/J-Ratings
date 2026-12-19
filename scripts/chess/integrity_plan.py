"""Build a reversible alternative history. Only writes to reports/integrity."""
from integrity_scan import P,read,write
from classical_chronology import OUT,surname,interpolate,windows
from collections import defaultdict,Counter
from datetime import date
import csv,json,re,sys

BOB='Fischer, Robert J'
TIG='Petrosian, Tigran V'
CANON={n.split(',')[0]:n for n in ['Botvinnik, Mikhail URS','Bronstein, David I','Smyslov, Vasily','Tal, Mikhail',TIG,'Spassky, Boris V',BOB,'Karpov, Anatoly','Korchnoi, Viktor','Kasparov, Garry']}
CANON['Kortschnoj']=CANON['Korchnoi']
for n in ['Zukertort, Johannes','Steinitz, William','Chigorin, Mikhail','Gunsberg, Isidor','Lasker, Emanuel','Marshall, Frank','Tarrasch, Siegbert','Janowsky, Dawid Markelowicz','Schlechter, Carl','Capablanca, Jose','Alekhine, Alexander','Bogoljubow, Efim','Euwe, Max','Reshevsky, Samuel','Keres, Paul']:
    CANON[n.split(',')[0]]=n
CANON['Janowski']=CANON['Janowsky']
SC=P/'schedules'
for y,a,b in [('1939','0415','0516'),('1945','0601','0703'),('1947','0202','0308'),('1948','1110','1213'),('1952','1129','1229'),('1954','0107','0207'),('1956','0110','0215'),('1957','0120','0222'),('1958','0112','0214'),('1959','0109','0211'),('1960','0126','0226'),('1961a','0111','0211'),('1963','1123','1227')]:
    windows['urs-'+y]=tuple(y[:4]+'-'+x[:2]+'-'+x[2:] for x in (a,b))
windows['wc1951-cand']=('1950-04-09','1950-05-16')
# Narrow, era-bounded corrections. Do not strip initials globally.
SUFFIX={
 'Kortchnoi, V':('Korchnoi, Viktor',1946,2012),
 'Korchnoi, V':('Korchnoi, Viktor',1946,2012),
 'Yusupov, A':('Jussupow, Artur',1978,1998),
 'Jussupow, A':('Jussupow, Artur',1978,2019),
 'Petrosian, T':(TIG,1945,1984),
 'Spassky, B':('Spassky, Boris V',1948,2000),
 'Smyslov, V':('Smyslov, Vasily',1938,2001),
 'Karpov, A':('Karpov, Anatoly',1978,1994),
 'Kasparov, G':('Kasparov, Garry',1978,2005),
 'Tal, M':('Tal, Mikhail',1950,1992),
 'Short, N':('Short, Nigel D',1980,2019),
 'Ivanchuk, V':('Ivanchuk, Vasyl',1984,2019),
 'Polgar, J':('Polgar, Judit',1986,2014),
 'Topalov, V':('Topalov, Veselin',1988,2019),
 'Anand, V':('Anand, Viswanathan',1984,2019),
 'Carlsen, M':('Carlsen, Magnus',2001,2019),
 'Shirov, A':('Shirov, Alexei',1985,2019),
 'Kramnik, V':('Kramnik, Vladimir',1989,2019)}
NAMES={'Yusupov, Artur URS':'Jussupow, Artur','Short, Nigel ENG':'Short, Nigel D',
       'Ivanchuk, Vassily':'Ivanchuk, Vasyl','Shirov, Alexej':'Shirov, Alexei',
       'Anand, Vishwanathan':'Anand, Viswanathan'}
def alias(n,d):
    if n=='Petrosian, Tigran URS' and '1962'<=d<'1979':return TIG
    if n in NAMES:return NAMES[n]
    if n.endswith(('.(wh)','.(bl)')) and n[:-5] in SUFFIX:
        name,start,end=SUFFIX[n[:-5]]
        if start<=int(d[:4])<=end:return name
    if n=='Fischer, Bobby' and '1956'<=d<'1973' or n=='Fischer, Robert' and d.startswith('1959'):return BOB
    if n=='Petrosian' and '1949'<=d<'1970':return TIG
    return n
def title_matches():
    pairs=set()
    official=[]
    for path in [OUT/'wc1951-wch.json',*sorted(SC.glob('*wch*.json'))]:
        link,rr=json.loads(path.read_text())
        for x in rr:
            if not x['Plies']:
                assert path.stem=='wc1972-wch' and x['Round']=='2'
                continue
            w,b=[CANON[x[k].split(',')[0]] for k in ('White','Black')]
            dt=x['Date'].replace('.','-')
            date.fromisoformat(dt)
            pairs.add((dt[:4],frozenset((w,b))))
            official.append((dt,w,b,{'1-0':1,'0-1':0,'1/2-1/2':.5}[x['Result']],path.stem,x['Round'],x['Hash'],link))
    assert len({(x[4],x[5],x[1]) for x in official})==len(official)
    return pairs,official

def metadata():
    meta={}
    ambiguous=set()
    for f in [OUT/'sources.csv',P/'elite_source.csv',P/'extra.csv']:
        for r in read(f):
            k=r['key']
            v=(r['hash'],int(r['plies']),r['site'],r['date'],r['round'])
            if k in meta and meta[k]!=v:ambiguous.add(k)
            else:meta[k]=v
    from historical_evidence import BASE,key
    for x in read(BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv'):
        if x['Date'][:4]>'1948':continue
        for a in [x,dict(x,White=x['canonical_white'],Black=x['canonical_black'])]:
            k=key(a,'pgnmentor__'+x['source_file'])
            v=(x['move_hash'],int(x['plies']),'',x['Date'],x['Round'])
            if k in meta and meta[k][0]!=v[0]:ambiguous.add(k)
            else:meta[k]=v
    for k in ambiguous:del meta[k]
    return meta

def schedules():
    byhash=defaultdict(list)
    possible=defaultdict(list)
    for path in [*SC.glob('*.json'),*OUT.glob('*.json')]:
        name=path.stem
        if name in ('it-paris1900','it-lvov1981') or 'wch' in name or name in ('reggio-1990','reggio-1991'):continue
        link,z=json.loads(path.read_text())
        n=max(int(x['Round']) for x in z)
        for x in z:
            if not x['Plies']:continue
            rd=int(x['Round'])
            if '?' not in x['Date']:
                day=x['Date'].replace('.','-')
                kind='published'
            elif name in windows:
                day=interpolate(*map(date.fromisoformat,windows[name]),rd-1,n-1)
                kind='estimated'
            else:continue
            a,b=map(surname,(x['White'],x['Black']))
            a,b=['korchnoi' if t=='kortschnoj' else t for t in (a,b)]
            score={'1-0':1,'0-1':0,'1/2-1/2':.5}.get(x['Result'])
            value=(name,rd,day,kind,x['Hash'])
            key=(a,b,score)
            byhash[x['Hash']].append((key,value))
            possible[day[:4],key].append(value)
    return byhash,possible

def games():
    with (P/'history.csv').open(encoding='utf8') as f:
        it=csv.reader(f);next(it)
        for i,d,a,b,s,e,k,x,y in it:
            yield int(i),d,sys.intern(a),sys.intern(b),float(s),e,k
def build():
    pairs,official=title_matches()
    byhash,possible=schedules()
    meta=metadata()
    previous={r['GameKey']:r for r in read(OUT/'proposals.csv')}
    prevdates={r['GameKey']:r for r in read(OUT/'chronology.csv')}
    excluded={}
    dates={}
    ids={}
    assigned=defaultdict(list)
    conflicts=[]
    extras=[]
    matchhash={x[6] for x in official}
    fmt=re.compile(r'\b(rapid|blitz|blind|blindfold|simul|blindsim|armageddon|bullet|correspondence|handicap|active chess)\b',re.I)
    confirmed=defaultdict(list)
    for i,d,w,b,s,e,k in games():
        if d>='2020':
            if d.startswith('2020') and e in ('Magnus Carlsen Invitational | Final 4','Chessable Masters | Final 8','chess24 Legends of Chess | Prelims'):
                excluded[i]='online rapid'
            elif d.startswith('2021-05') and e=='European Hybrid World Cup Qualifier | Swiss Tiebreaker':
                excluded[i]='ECU Swiss 10+3'
            elif re.search(r'tie[ -]?break',k,re.I) and e in ('World Cup 2021','World Cup 2023','FIDE World Cup','World Cup (women)','European Hybrid Qualification for the FIDE World Cup','European Hybrid World Cup Qualifier') and d[:4] in ('2021','2023'):
                excluded[i]='World Cup tiebreak'
            continue
        if d.startswith('1992') and {w,b}=={BOB,'Spassky, Boris V'}:continue
        a,c=alias(w,d),alias(b,d)
        raw=k.split('|identity:')[0]
        h,l,site,original,rd=meta.get(raw,('',0,'','',''))
        # Other encounters in the same years are explicitly preserved.
        if d.startswith('1937') and e in ('Wch17 Exhibition','Post wch-m','World Championship 17. exh') and {a,c}=={'Alekhine, Alexander','Euwe, Max'}:
            excluded[i]='exhibition';continue
        other=(d[:4]=='1896' and e in ('Nuremberg','St Petersburg9596','Tournament') or d[:4]=='1927' and e in ('New','New York') or d[:4]=='1934' and e=='Zuerich' or d[:4]=='1937' and e in ('Bad Nauheim','Bad Nauheim/Stuttgart/Garmisch','It'))
        if (d[:4],frozenset((a,c))) in pairs and not other and e not in ('Moskou ch-URS','Santa Monica','URS Team Ch','Palma de Mallorca','Duesseldorf','SWIFT'):
            excluded[i]='title replacement'
            if h and h not in matchhash:extras.append((i,d,w,b,e,rd,l))
            continue
        if i==8429 and w==b=='NN':excluded[i]='two unknown players';continue
        if w=='Fischer, Bobby' or b=='Fischer, Bobby':
            if d.startswith('1943') and e=='Fischer':excluded[i]='impossible birth year';continue
        if k in previous and previous[k]['Decision']!='duplicate proposal':
            excluded[i]=previous[k]['Decision'];continue
        if re.search(r'\b(?:chess960|fischer random|freestyle|exhibition|speed chess)\b',e,re.I):
            excluded[i]='special event';continue
        if re.search(r'\bg/(?:[1-9]|[12][0-9]|30)\b',e,re.I) or (e=='Corsican Circuit Final' and d.startswith('2019')) or (e=='Intel Grand Prix' and d.startswith('1995')):
            excluded[i]='speed label';continue
        amber={'2005':('0319','0331'),'2006':('0318','0330'),'2007':('0317','0329'),'2008':('0314','0328'),'2009':('0314','0326')}
        if d[:4] in amber and e.startswith('It ') and '\\' in e:
            start,end=amber[d[:4]]
            if site in (('Nice FRA',) if d[:4]>='2008' else ('Monaco MNC','Monte Carlo MNC')) and start<=original.replace('.','')[4:]<=end:
                excluded[i]='Amber window';continue
        flag=fmt.search(site)
        if flag or e in ('Amber','Ch World (corr.) (final) XVIII') or (site=='Monaco MNC' and original.startswith(('2004.03','2004.04.01')) and e.startswith('It ') and '\\' in e):
            excluded[i]='format '+(flag[0] if flag else e);continue
        if (w,b)!=(a,c):
            assert a!=c,(i,a,c)
            ids[i]=(a,c)
        if k in previous:
            excluded[i]='previous duplicate';continue
        if k in prevdates:
            r=prevdates[k]
            dates[i]=(r['NewDate'],r['Evidence'],r['Tournament'],r['Round'])
        if l>=30 and a!='NN' and c!='NN':
            confirmed[h,a,c,s].append((i,d,l,site,original,rd,e))
        if d<'1895' or d>='1993':continue
        key=(surname(a),surname(c),s)
        candidates=[v for q,v in byhash.get(h,()) if q==key and abs(int(v[2][:4])-int(d[:4]))<=1 and l>=16]
        exact=bool(candidates)
        if not exact:
            for v in possible.get((d[:4],key),()):
                if v[0].startswith('urs-') and re.search(r'urs|soviet|ch su|ch ussr|ussr ch',e,re.I) and not re.search('team|semi|junior',e,re.I):
                    candidates.append(v)
                elif v[0].startswith('it-') and any(q in e.lower() for q in {'it-petersburg1914':['petersburg'],'it-ostend1905':['ostend'],'it-barmen1905a':['barmen-a'],'it-karlsbad1923':['karlsbad'],'it-ostrava1923':['ostrau','ostrava'],'it-hastings1895':['hastings'],'it-nottingham1936':['nottingham'],'it-zandvoort1936':['zandvoort'],'it-london1899':['london'],'it-bled1931':['bled'],'it-bled1961':['bled'],'it-moscow1971':['moscow','alekhine'],'it-moscow1936':['moscow']}.get(v[0],[])):candidates.append(v)
                elif v[0].endswith('-cand') and re.search('cand|candid|kandidat',e,re.I):candidates.append(v)
        if len(candidates)==1:
            name,num,dt,kind,mh=candidates[0]
            if not exact and original and '?' not in original and original.replace('.','-')!=dt:continue
            if kind=='estimated' and original and '?' not in original:dt=d;kind='unchanged'
            assigned[name,num,dt,*key].append((i,dt,kind,exact,d,h))
    for (name,num,slotday,a,c,s),entries in assigned.items():
        entries.sort(key=lambda x:(not x[3],x[4]!=x[1],x[0]))
        first=entries[0]
        if len(entries)>1 and not first[3]:
            conflicts.append((name,num,a,c,len(entries)));continue
        for i,dt,kind,exact,d,h in entries[1:]:
            if exact or name.startswith('urs-') or name.startswith(('it-nottingham','it-zandvoort','it-barmen','it-ostrava','it-moscow1971')):
                excluded[i]='repeat schedule slot '+str(first[0])
            else:conflicts.append((name,num,a,c,len(entries)))
        i,dt,kind,exact,d,h=first
        if dt!=d:dates[i]=(dt,kind,name,num)
    for key,group in confirmed.items():
        if len(group)<2:continue
        group=[g for g in group if g[0] not in excluded]
        group.sort(key=lambda g:(g[0] not in dates,'?' in g[4],g[1].endswith('07-01'),g[0]))
        if len(group)<2:continue
        j,d0,_,site0,o0,r0,e0=group[0]
        for i,d,l,site,orig,rd,e in group[1:]:
            if abs(int(d[:4])-int(d0[:4]))>1:continue
            if l>=60 and ('?' in orig+o0 or d==d0) or (l>=36 and d==d0 and site==site0 and site not in ('','?') and rd==r0 and rd.isdigit()):
                excluded[i]='same moves '+str(j)
    assert all(int(v.split()[-1]) not in excluded for v in excluded.values() if v.startswith('same moves '))
    write('withheld.csv','Seq Reason',sorted(excluded.items()))
    write('dates.csv','Seq Date Evidence Tournament Round',[(i,*v) for i,v in sorted(dates.items()) if i not in excluded])
    write('aliases.csv','Seq White Black',[(i,*v) for i,v in ids.items() if i not in excluded])
    write('matches.csv','Date White Black WhiteScore Match Round Hash URL',official)
    write('uncertain_slots.csv','Tournament Round White Black Count',conflicts)
    write('check_matches.csv','Seq Date White Black Event Round Plies',extras)
    print(Counter(r.rsplit(' ',1)[0] if r.startswith(('same moves','repeat schedule')) else r for r in excluded.values()))
    print(len(official),len(extras),len(dates),len(ids),len(conflicts))
if __name__=='__main__':build()


