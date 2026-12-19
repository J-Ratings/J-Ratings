from short_compare import base,load,run
from collections import defaultdict
import csv
players="""Morphy, Paul|Paul Morphy
Steinitz, William|Wilhelm Steinitz
Lasker, Emanuel|Emanuel Lasker
Capablanca, Jose|José Raúl Capablanca
Alekhine, Alexander|Alexander Alekhine
Euwe, Max|Max Euwe
Botvinnik, Mikhail URS|Mikhail Botvinnik
Smyslov, Vasily|Vasily Smyslov
Tal, Mikhail|Mikhail Tal
Petrosian, Tigran V|Tigran Petrosian
Spassky, Boris V|Boris Spassky
Fischer, Robert J|Bobby Fischer
Karpov, Anatoly|Anatoly Karpov
Kasparov, Garry|Garry Kasparov
Kramnik, Vladimir|Vladimir Kramnik
Anand, Viswanathan|Viswanathan Anand
Carlsen, Magnus|Magnus Carlsen
Khalifman, Alexander|Alexander Khalifman
Ponomariov, Ruslan|Ruslan Ponomariov
Kasimdzhanov, Rustam|Rustam Kasimdzhanov
Topalov, Veselin|Veselin Topalov"""
names=dict(s.split('|') for s in players.splitlines())
folder=base/'reports/champions'
def capture(games):
    records=defaultdict(list)
    def collect(d,w,b,rw,rb):
        if w in names:records[w].append((d,rw))
        if b in names:records[b].append((d,rb))
    run(games,collect)
    return records
if __name__=='__main__':
    folder.mkdir(exist_ok=True)
    games=list(load('before.csv'))
    before=capture(games)
    refs=defaultdict(list)
    with (base/'reports/short_comparison/before.csv').open(encoding='utf-8-sig') as f:
        rows=csv.reader(f);next(rows)
        for d,w,b,_,rw,rb in rows:
            if w in names:refs[w].append((d,float(rw)))
            if b in names:refs[b].append((d,float(rb)))
    for n in names:
        assert len(before[n])==len(refs[n])>0
        assert all(d==e and abs(x-y)<.00001 for (d,x),(e,y) in zip(before[n],refs[n])),n
    after=capture(list(load(base/'reports/stability/latest.csv'))+[r for r in games if r[0]>='2000'])
    with (folder/'ratings.csv').open('w',encoding='utf-8-sig',newline='') as f:
        wr=csv.writer(f);wr.writerow(['Player','Version','Game','Date','Rating'])
        for n,title in names.items():
            print(title,len(refs[n]),len(after[n]),after[n][0][0],after[n][-1][0],round(max(x for d,x in refs[n]),1),round(max(x for d,x in after[n]),1))
            for tag,a in [('Before',refs[n]),('After',after[n])]:
                for i,(d,x) in enumerate(a,1):wr.writerow([title,tag,i,d,x])
