"""Immutable history projection and basic integrity checks for offline review."""
from integrity_index import P,H,BASE,read
from collections import Counter,defaultdict
import csv,json,sys,re
def write(path,fields,rows):
    with (P/path).open('w',encoding='utf-8-sig',newline='') as f:
        w=csv.writer(f)
        w.writerow(fields.split())
        w.writerows(rows)
def scan():
    folder=BASE.parent/'data/classical'
    years=json.loads((folder/'birth_years.json').read_text(encoding='utf8'))
    born={r['name']:int(years[r['id']]) for r in json.loads((folder/'players.json').read_text(encoding='utf8')) if str(years.get(r['id'])).isdigit()}
    ages=Counter()
    risks=[]
    names=defaultdict(list)
    same=Counter()
    counts=Counter()
    last=''
    elo={}
    bad=[]
    with (P/'history.csv').open('w',newline='',encoding='utf8') as f:
        w=csv.writer(f)
        w.writerow('Seq Date White Black WhiteScore Event GameKey WhiteElo BlackElo'.split())
        for i,r in enumerate(read(H),1):
            d,a,b=r['Date'],r['White'],r['Black']
            assert d>=last and i==int(r['Seq'])
            last=d
            if a==b or float(r['WhiteScore'])+float(r['BlackScore'])!=1:bad.append(i)
            w.writerow([i,d,a,b,r['WhiteScore'],r['Event'],r['GameKey'],r['WhiteElo'],r['BlackElo']])
            same[d,a,b,r['Result']]+=1
            for n,s in [(a,'White'),(b,'Black')]:
                y=int(d[:4])
                if n in born and (y-born[n]<6 or y-born[n]>85):ages[n,born[n],y]+=1
                e=r[s+'Elo']
                if e.isdigit() and int(e)>1000:
                    key=n,y
                    v=int(e)
                    if key not in elo:elo[key]=[v,v]
                    else:
                        z=elo[key];z[0]=min(z[0],v);z[1]=max(z[1],v)
                counts[n]+=1
    print(i,len(counts),last,len(bad),len(ages),sum(v-1 for v in same.values()))
    write('age_flags.csv','Player Birth Year Games',[(n,x,y,v) for (n,x,y),v in ages.most_common()])
    write('identity_flags.csv','Player Year Low High Spread',sorted([(n,y,x,z,z-x) for (n,y),(x,z) in elo.items() if z-x>=250],key=lambda r:-r[-1]))
    write('repeated_results.csv','Date White Black Result Games',[(*k,v) for k,v in same.most_common() if v>1])
if __name__=='__main__':scan()
