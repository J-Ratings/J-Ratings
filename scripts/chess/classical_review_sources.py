"""Build local source evidence for repeated pairings and suspect classical events."""
import csv, re, hashlib
from collections import Counter
from historical_evidence import BASE, AJ, raw_games, key, scanner

OUT=BASE/'reports'/'classical_review_2019'
def rows():
    with (BASE/'Elo/game_history_classical.csv').open(encoding='utf-8-sig') as f:
        for r in csv.DictReader(f):
            if r['Date'][:4]<'2020':
                yield r

def pair(r):
    return (r['Date'][:4],r['White'],r['Black'],r['Result'])

def source(r):
    return r['GameKey'].split('|identity:')[0]

def build():
    OUT.mkdir(exist_ok=True,parents=True)
    counts=Counter(map(pair,rows()))
    wanted={source(r) for r in rows() if counts[pair(r)]>1 or
            re.search('amber|ordix|championship of israel prel',r['Event'],re.I) or
            ('2004-03-20'<=r['Date']<='2004-04-01')}
    print(sum(counts.values()),len(wanted),flush=True)
    with (OUT/'sources.csv').open('w',newline='',encoding='utf8') as f:
        w=csv.writer(f)
        w.writerow(['key','date','round','site','plies','hash','offset'])
        for h,m,o in raw_games(2020):
            k=key(h,AJ)
            if k not in wanted:
                k=key(dict(h,White=h.get("White","").rstrip("."),Black=h.get("Black","").rstrip(".")),AJ)
            if k in wanted:
                t=scanner.mainline(m.decode('utf8','replace'))
                w.writerow([k,h['Date'],h.get('Round'),h.get('Site'),len(t),hashlib.sha256(' '.join(t).encode()).hexdigest(),o])
        with (BASE/'imports/pgnmentor/compiled_with_players/accepted_games.csv').open(encoding='utf-8-sig') as g:
            for h in csv.DictReader(g):
                s='pgnmentor__'+h['source_file']
                for k in dict.fromkeys([key(h,s),key(dict(h,White=h['canonical_white'],Black=h['canonical_black']),s)]):
                    if k in wanted:
                        w.writerow([k,h['Date'],h.get('Round'),h.get('Site'),h['plies'],h['move_hash'],h['source_game']])
if __name__=='__main__':
    build()


