"""Offline special-event and near-copy review. No exclusions from similarity alone."""
from collections import Counter, defaultdict
from itertools import combinations
import csv, mmap, re
from historical_duplicates import BASE, AJ, read, scanner
from historical_evidence import HEAD
out=BASE/'reports/historical_special'
pat=re.compile(r'harvard|computer|computers?ch|machine|microcomp|deep blue|deep thought|chess genius|chessmaster|chessmachine|chessbase|rebel \d|mephisto|fidelity|socrates|kasparov.s gambit|\b(?:comp|cpu|fritz|hiarcs|shredder|junior \d|crafty|genius|chessgenius|chesssystem|m-chess|tasc|chessprogram|exhib\w*|thema\w*|theme|consult\w*|simul\w*|handicap\w*|odds|blindfold\w*)\b',re.I)
def strip(k):return k.split('|identity:')[0]
def main():
    data=[]
    freq=Counter()
    for r in read(out/'pool.csv'):
        k=strip(r['GameKey'])
        group=(r['Date'][:4],r['White'],r['Black'])
        data.append((group,k,r['Event'],r['Result']))
        freq[group]+=1
    wanted={k for g,k,e,v in data if freq[g]>1 or pat.search(k) or ('Kasparov, Garry' in g and g[0]=='1993')}
    src={strip(r['GameKey']):(r['Seq'],r['OriginalDate'],r['Round'],r['OffsetOrGame']) for r in read(BASE/'reports/tournament_sources.csv') if strip(r['GameKey']) in wanted}
    groups=defaultdict(list)
    with (BASE/'source'/AJ).open('rb') as file,mmap.mmap(file.fileno(),0,access=mmap.ACCESS_READ) as db,(out/'events.csv').open('w',newline='',encoding='utf-8-sig') as log:
        w=csv.writer(log)
        w.writerow('Seq Year Event Site White Black Result OriginalDate Round Plies Opening GameKey'.split())
        for g,k,e,result in data:
            site=''
            seq,day,rnd,ref=src.get(k,('','','',''))
            t=[]
            if ref and k.endswith('|'+AJ):
                i=int(ref)
                end=db.find(b'\n[Event "',i+1)
                header,_,body=db[i:end if end>=0 else len(db)].replace(b'\r',b'').partition(b'\n\n')
                tags=dict(HEAD.findall(header))
                site=tags.get(b'Site',b'').decode('utf8','replace')
                if (freq[g]>1 or pat.search(k+' '+site) or 'Kasparov, Garry' in g) and not tags.get(b'FEN'):
                    t=scanner.mainline(body.decode('utf8','replace'))
            if pat.search(k+' '+site) or ('Kasparov, Garry' in g and g[0]=='1993'):
                w.writerow([seq,g[0],e,site,g[1],g[2],result,day,rnd,len(t),' '.join(t[:10]),k])
            if freq[g]>1 and len(t)>=16:groups[g].append((seq,e,day,rnd,result,t))
    print(len(data),sum(map(len,groups.values())),flush=True)
    with (out/'near.csv').open('w',newline='',encoding='utf-8-sig') as log:
        w=csv.writer(log)
        w.writerow('Year White Black SeqA EventA DateA RoundA ResultA SeqB EventB DateB RoundB ResultB PliesA PliesB Differences'.split())
        for g,rows in groups.items():
            for a,b in combinations(rows,2):
                x,y=a[-1],b[-1]
                if abs(len(x)-len(y))>2 or x==y:continue
                diff=[i+1 for i,(u,v) in enumerate(zip(x,y)) if u!=v]
                if len(diff)+abs(len(x)-len(y))<=2:
                    w.writerow([*g,*a[:-1],*b[:-1],len(x),len(y),' '.join(map(str,diff))])
if __name__=='__main__':main()
