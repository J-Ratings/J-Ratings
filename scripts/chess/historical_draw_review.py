"""Flag staged draw removals needing extra tournament evidence before rebuild."""
from collections import Counter, defaultdict
from historical_duplicates import BASE, read, rnd
import csv

def event(p):
    return (p['DateA'][:4],*sorted((p['EventA'],p['EventB'])))

def main():
    reports = BASE/'reports'
    matches = defaultdict(set)
    for p in read(reports/'historical_evidence_20261219_114936/priority_duplicates.csv'):
        matches[event(p)].add((p['White'],p['Black']))
    stages = ['dedup_20261219_120058','rounds_20261219_121321','conflicts_20261219_121510']
    counts = Counter()
    with (reports/'draw_review.csv').open('w',newline='',encoding='utf-8-sig') as f:
        fields = 'KeepSeq SetAsideSeq EventA EventB White Black DateA DateB RoundA RoundB Plies MoveHash Reason'.split()
        w = csv.writer(f)
        w.writerow(['Stage','MatchingPairings','DifferentReportedRounds',*fields])
        for stage in stages:
            for p in read(BASE/'rebuilds'/('historical_'+stage)/'removed.csv'):
                if p['Result']!='1/2-1/2': continue
                n = len(matches[event(p)])
                a,b = [rnd({'Round':p['Round'+s]}) for s in 'AB']
                conflict = bool(a and b and a!=b)
                if n<3 or conflict and not p['PossibleDefaultRoundSeq']:
                    counts[n<3,conflict,int(p['Plies'])<60]+=1
                    w.writerow([stage,n,conflict,*[p[k] for k in fields]])
    print(sum(counts.values()),counts)

if __name__=='__main__':
    main()
