"""Build a separate, reversible set of leader-review inputs from the frozen podium trial."""
from collections import Counter
from datetime import date, timedelta
import csv, re
from integrity_scan import P, read

T = P / 'podium'
O = T / 'leaders'
C = P / 'calendar' / 'public'
OL = 'https://www.olimpbase.org/'
assert (T/'candidate.txt').read_text().strip() == 'classical_253023037f79.rds'
games = {}
for row in read(T/'candidate_ratings.csv'):
    if row['Date'] > '1980-12-31':
        break
    if row['Date'][:4] in {'1902','1959','1960','1961','1965','1980'} and row['ReviewID'].startswith('archive-adb6eb51-'):
        games[int(row['ReviewID'].split('-')[-1])] = row
dates, removed, restored = {}, {}, []

def save(file, header, rows):
    with (O/file).open('w', encoding='utf-8-sig', newline='') as f:
        w = csv.writer(f)
        w.writerow(header.split())
        w.writerows(rows)

def change(i, day, rd, event, url, kind='published'):
    assert i not in dates and i not in removed
    dates[i] = (i, games[i]['Date'], str(day), rd, kind, event, url)

def drop(i, why, url):
    assert i not in dates and i not in removed
    x = games[i]
    removed[i] = (i, x['White'], x['Black'], x['Event'], why, url)

def pair(x):
    return tuple(x[k].split(',')[0] for k in ('White','Black'))

def key(x):
    return pair(x) + (x['WhiteScore'] if 'WhiteScore' in x else
                      {'1-0':'1','0-1':'0','1/2-1/2':'0.5'}[x['Result']],)

def match(pool, schedule, title, url):
    # Same-colour repeats retained up to the verified multiplicity, including short draws.
    # Matching by score identifies a rating input, not necessarily the original scoresheet.
    pool = set(pool)
    rounds = {j:r for j,r in enumerate(schedule)}
    local = {int(x['Seq']):x for x in read(P/'calendar/local.csv') if int(x['Seq']) in pool}
    for stage in ('moves','date','result'):
        for j,r in list(rounds.items()):
            day = date.fromisoformat(r['Date'].replace('.','-'))
            options = sorted(i for i in pool if key(games[i]) == key(r))
            if stage == 'moves':
                options = [i for i in options if local.get(i,{}).get('Digest') == r['Hash']]
            elif stage == 'date':
                options = [i for i in options if games[i]['Date'] == str(day)]
            if options:
                i = options[0]
                change(i,day,r['Round'],title,url)
                pool.remove(i)
                del rounds[j]
    assert not rounds, rounds
    for i in sorted(pool):
        assert any(key(games[i]) == key(x) for x in schedule)
        drop(i, title+' excess over crosstable',url)

cand = list(read(C/'wc1960-cand.csv'))
names = set(n for r in cand for n in pair(r))
assert len(cand)==112 and len(names)==8
for rd in range(1,29):
    assert Counter(n for r in cand if r['Round']==str(rd) for n in pair(r)) == Counter(names)
pool = [i for i,x in games.items() if x['Date'][:4]=='1959' and set(pair(x)) <= names and
        re.search('cand|FIDE| ct',x['Event'],re.I)]
assert len(pool)==153
assert len({games[i][k] for i in pool for k in ('White','Black')})==8
match(pool,cand,'1959 Candidates',OL+'ind-wcc/wc1960-cand.html')

for i,day,rd in [(66682,'1960-05-14',1),(66681,'1960-05-15',2)]:
    assert set(pair(games[i]))=={'Keres','Ojanen'}
    change(i,day,rd,'Finland v Estonia',OL+'other/friendlies.html')

hast = [r for r in read(T/'schedules/hastings-premier-1961-62.csv') if 'Botvinnik' in pair(r)]
assert len(hast)==9
url = hast[0]['URL']
assert games[70496]['White']=='Littlewood, Paul E' and games[70383]['White']=='Littlewood, John E'
drop(70496,'Hastings duplicate under wrong Littlewood',url)
match([70381,70382,70383,70384,69385,69388,69389,69390,73073],hast,'Hastings 1961/62',url)

# Fischer's round order from the local PGN Mentor collection. Estimate intermediate
# days within the recorded calendar. Do not treat the interpolated days as exact.
url='https://www.belgianchesshistory.be/tournament/4th-capablanca-memorial-havana/'
assert key(games[87387]) == key(games[92011]) == ('Fischer','Smyslov','1')
drop(87387,'Havana round 2 repeated',url)
ids=[92003,92011,88056,88110,88242,88113,88187,88112,88116,92022,92021,88107,88175,88108,88142,88109,92055,92056,88080,88111,92074]
assert len({n for i in ids for n in pair(games[i])})==22
assert sum(float(games[i]['WhiteScore']) if pair(games[i])[0]=='Fischer' else 1-float(games[i]['WhiteScore']) for i in ids)==15
for rd,i in enumerate(ids,1):
    day = date(1965,8,25)+timedelta(days=round(32*(rd-1)/20))
    if rd in (1,2,17,18,21):
        day=date.fromisoformat(games[i]['Date'])
    change(i,day,rd,'Havana 1965',url,'estimated round' if rd not in (1,2,17,18,21) else 'published')
url='https://jeuxechecs.fr/e_book/Bobby_Fischer_-_1961_a_1967.pdf#page=196'
assert key(games[92467])==key(games[92471])==('Fischer','Rossolimo','1')
drop(92467,'US championship round 10 repeated',url)
change(91111,'1965-12-30',11,'US championship 1965/66',url,'estimated round')

url=OL+'1980e/1980urs.html'
for i,j in [(191466,188971),(191474,194701)]:
    assert key(games[i])==key(games[j])
    drop(i,'Skara duplicate',url)
change(191460,'1980-01-18',1,'Skara 1980',url,'estimated round')
for i,j in [(195829,192263),(195828,192259)]:
    assert key(games[i])==key(games[j]) and games[i]['Round']==games[j]['Round']
    drop(i,'IBM duplicate',OL+'ind-benelux/games/ibm-1980.pgn')
change(192422,'1980-09-19',1,'Tilburg 1980',OL+'ind-benelux/games/tilburg-1980.pgn')
for i in [191448,191449,191450,191451,191452,195566,195567,195577,195582]:
    change(i,'1980-08-24','','Dortmund juniors','https://danbase.skak.dk/skakbladet/1980/1980-10.pdf','estimated window')

url=OL+'1980/1980urs.html'
for i,j in [(193226,197781),(193227,197262),(196893,197776),(196997,197330),(197397,193230),(197706,193192)]:
    assert games[i]['WhiteScore']==games[j]['WhiteScore']
    assert pair(games[i])==pair(games[j]) or i in (196893,196997)
    drop(i,'Malta duplicate, one encounter per team',url)
change(193224,'1980-11-25',5,'Malta 1980',url)
change(196852,'1980-11-27',7,'Malta 1980',url)
restored.append(('Malta 1980',8,'1980-11-28','Miles, Anthony J','Karpov, Anatoly','0.5',
                 OL+'1980/1980fa08.html','1980-ENG-URS-board1'))
for n,pts in [('Kasparov',9.5),('Karpov',9)]:
    scores=[float(x['WhiteScore']) if pair(x)[0]==n else 1-float(x['WhiteScore'])
            for i,x in games.items() if i not in removed and x['Date'].startswith('1980') and n in pair(x)
            and re.search('Malta|Val+etta',x['Event'])]
    if n=='Karpov':
        scores.append(.5)
    assert len(scores)==12 and sum(scores)==pts

# Remaining cases resolved after the initial timing stress test.
url=OL+'ind-ger/games/ger-1902.pgn'
for i,r in [(7068,8),(7091,4),(7104,5)]:
    ref, = [x for x in read(C/'ger-1902.csv') if 'Pillsbury' in pair(x) and int(x['Round'])==r]
    assert tuple(n.removeprefix('Von ') for n in key(games[i]))==key(ref)
    change(i,ref['Date'].replace('.','-'),r,'Hanover 1902',url)

# Two Stockholm editions in different years. Only assign a holiday window
# where an exact day cannot be established.
url='https://danbase.skak.dk/skakbladet/1960/1960-02.pdf#page=5'
fingerprints={int(r['Seq']):r['Digest'] for r in read(P/'calendar/local.csv')
              if r['Seq'] in {'64926','71525','66025','71521'}}
for i,j in [(71525,64926),(71521,66025)]:
    assert key(games[i])==key(games[j]) and fingerprints[i] and fingerprints[i]==fingerprints[j]
    drop(i,'Stockholm 1959/60 duplicate in wrong year',url)
for i in [64926,66025,71517,71518,71519,71523]:
    change(i,'1959-12-30' if i==64926 else '1960-01-03','','Stockholm 1959/60',url,'estimated window')
url=OL+'ind-varia/it-stockholm1960.html'
for i,j in [(67764,71528),(71529,69074)]:
    assert key(games[i])==key(games[j])
    drop(i,'Stockholm 1960/61 duplicate',url)
change(67763,'1961-01-05',8,'Stockholm 1960/61',url)
ref, = [x for x in read(C/'it-stockholm1960.csv') if x['Round']=='7' and pair(x)==('Kotov','Tal')]
restored.append(('Stockholm 1960/61',7,'1961-01-04','Kotov, Alexander','Tal, Mikhail','0.5',url,ref['Hash']))

url=OL+'ind-tmatch/tm-gerurs1960.html'
for i,j in [(66642,67927),(66645,67943),(66646,68407),(66643,67935)]:
    assert key(games[i])==key(games[j])
    drop(i,'Hamburg duplicate',url)
pool=[67927,67939,67941,67942,67943,67944,67946,67950,68407,68378,68379,68380,
      68381,68383,68384,66644,66677,67935,67936,68399,68400,68403]
for i in pool:
    ref, = [x for x in read(C/'tm-gerurs1960.csv') if key(x)==key(games[i])]
    change(i,ref['Date'].replace('.','-'),ref['Round'],'Hamburg 1960',url)

url=OL+'ind-varia/it-nimzowitsch1960.html'
for i in [66581,66584,66588,66589,66590,66591,67486,67500,67501,67502,67503,67506]:
    ref, = [x for x in read(C/'it-nimzowitsch1960.csv') if key(x)==key(games[i])]
    change(i,ref['Date'].replace('.','-'),ref['Round'],'Copenhagen 1960',url)
url=OL+'ind-benelux/games/tata-1960.pgn'
drop(66688,'Beverwijk duplicate Donner',url)
for i in [66691,66696,66704,66705,66706,66707,66708,66712,66714]:
    ref, = [x for x in read(C/'tata-1960.csv') if tuple(n.replace('Hiong Liong Tan','Tan') for n in key(x))==key(games[i])]
    change(i,'1960-01-15','','Beverwijk 1960',url,'estimated window')

O.mkdir(exist_ok=True)
save('dates.csv','Seq OldDate Date Round Evidence Event URL',dates.values())
save('removed.csv','Seq White Black Event Reason URL',removed.values())
save('restored.csv','Event Round Date White Black WhiteScore URL Hash',restored)
print(len(dates),'checked,',sum(x[1]!=x[2] for x in dates.values()),'redated,',len(removed),'removed,',len(restored),'restored')
