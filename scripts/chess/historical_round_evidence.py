"""Verify repeated moves where one event feed assigns every matched game round 1."""
import csv
import mmap
from collections import defaultdict
from historical_duplicates import read, moves, precision, AJ, BASE

def main():
    reports = BASE/'reports'
    pairs = list(read(reports/'duplicate_review_20261219_115749_740412/decisions.csv'))
    candidates = [p for p in pairs if p['PossibleDefaultRoundSeq'] and p['Reason']=='round conflict']
    ids = {p['Seq'+s] for p in candidates for s in 'AB'}
    rows = {r['Seq']:r for r in read(reports/'historical_evidence_20261219_114936/repeated_moves.csv') if r['Seq'] in ids}
    groups = defaultdict(list)
    for p in pairs:
        groups[(p['DateA'][:4],*sorted((p['EventA'],p['EventB'])))].append(p)
    out = reports/'round_evidence.csv'
    with out.with_suffix('.tmp').open('w',newline='',encoding='utf-8-sig') as f, (BASE/'source'/AJ).open('rb') as src, mmap.mmap(src.fileno(),0,access=mmap.ACCESS_READ) as db:
        w = csv.DictWriter(f,fieldnames=[*pairs[0],'MatchedGames','PlayersAcrossRounds','EvidenceRound','RoundSourceSeq'])
        w.writeheader()
        n = 0
        for group in groups.values():
            if len(group)<10: continue
            for event in (group[0]['EventA'],group[0]['EventB']):
                players = defaultdict(set)
                rounds = set()
                for p in group:
                    i,j = ('A','B') if p['EventA']==event else ('B','A')
                    if p['Round'+i]!='1': break
                    rnd = p['Round'+j]
                    if rnd.isdigit() and 1<=int(rnd)<=30:
                        rounds.add(rnd)
                        for player in (p['White'],p['Black']):
                            players[player].add(rnd)
                else:
                    count = sum(len(s)>=2 for s in players.values())
                    if len(rounds)<3 or count<2: continue
                    for p in group:
                        if p['Reason']!='round conflict' or not p['PossibleDefaultRoundSeq']: continue
                        a,b = rows[p['PossibleDefaultRoundSeq']],rows[p['SeqB'] if p['PossibleDefaultRoundSeq']==p['SeqA'] else p['SeqA']]
                        if a['Event']!=event or b['Round'] not in rounds: continue
                        x,y = precision(a['OriginalDate']),precision(b['OriginalDate'])
                        if any(u and v and u!=v for u,v in zip(x,y)): continue
                        for r in (a,b):
                            if (r['Source']!=AJ or r['Flags'] or any(r[k]!=p[k] for k in ('White','Black','Result','Plies','MoveHash'))):
                                raise ValueError(r['Seq'])
                        if moves(db,a)!=moves(db,b): raise ValueError('move mismatch')
                        keep,drop = (a,b) if x>y else (b,a)
                        w.writerow(dict(p,Decision='proposed',Reason='uniform round 1 across matched games',KeepSeq=keep['Seq'],SetAsideSeq=drop['Seq'],MatchedGames=len(group),PlayersAcrossRounds=count,EvidenceRound=b['Round'],RoundSourceSeq=b['Seq']))
                        n+=1
    out.with_suffix('.tmp').replace(out)
    print(n,'verified pairs')

if __name__=='__main__':
    main()
