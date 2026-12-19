"""Retain only partial-source games or unresolved July rows from the frozen trial."""
from calendar_sources import C,OLD,read
from collections import defaultdict,Counter
import csv
def main():
    info=defaultdict(list)
    for r in read(C/'source.csv'):
        for n in r['Seq'].split():
            info[n].append((r['Date'],r['Round'],r['Site'],r['Hash'],r['Plies'],r['SourceID']))
    errors={r['ArchiveSeq']:r['SourceDate'] for r in read(OLD/'july_conflicts.csv')}
    stats=Counter()
    with (C/'local.csv').open('w',encoding='utf8',newline='') as f:
        w=csv.writer(f)
        w.writerow('Seq Date White Black Score Event Raw Round Site Digest Plies Origin'.split())
        for r in read(OLD/'candidate_ratings.csv'):
            if r['Date']>='2020':break
            if not r['ReviewID'].startswith('archive-'):continue
            i=r['ReviewID'].split('-')[-1]
            values=info.get(i,[])
            if not values and not r['Date'].endswith('07-01'):continue
            meta=[a[0] if len(set(a))==1 else '' for a in zip(*values)] if values else ['']*6
            if i in errors:stats['same' if meta[0]==errors[i] else 'different']+=1
            w.writerow([i,r['Date'],r['White'],r['Black'],r['WhiteScore'],r['Event'],*meta])
            stats['rows']+=1
    print(stats)
if __name__=='__main__':main()
