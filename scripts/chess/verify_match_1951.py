"""Reconstruct the 1951 match as a separate, evidence-backed reference."""
from classical_chronology import read, OUT, pairing
import csv, json
from collections import defaultdict

def main():
    url,games=json.loads((OUT/'wc1951-wch.json').read_text())
    local=defaultdict(list)
    keys=defaultdict(set)
    for x in read(OUT/'sources.csv'):
        if 'Botvinnik' in x['key'] and 'Bronstein' in x['key'] and x['key'].startswith('1951-'):
            local[x['hash']].append(x)
            keys[x['key']].add(x['hash'])
    assert len(games)==len({x['Hash'] for x in games})==24
    rows=[]
    for i,x in enumerate(games,1):
        assert int(x['Round'])==i and (i==1 or games[i-2]['Date']<x['Date'])
        matches=[]
        for s in local[x['Hash']]:
            w,b,r=s['key'].split('|')[3:6]
            if pairing(dict(White=w,Black=b,Result=r))==pairing(x):
                matches.append(s)
        assert matches,i
        s=min(matches,key=lambda m:len(keys[m['key']]))
        rows.append([i,x['Date'].replace('.','-'),x['White'],x['Black'],x['Result'],x['Hash'],s['offset'],s['key'],len(keys[s['key']]),url])
    with (OUT/'match_1951_verified.csv').open('w',newline='',encoding='utf-8-sig') as f:
        w=csv.writer(f)
        w.writerow(['Round','Date','White','Black','Result','MoveHash','LocalOffset','SourceKey','DistinctScoresWithKey','Reference'])
        w.writerows(rows)
    print(len(rows),'verified rounds')
if __name__=='__main__':main()
