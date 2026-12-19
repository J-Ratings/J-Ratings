"""Attach known month precision to surviving historical records for review."""
from pathlib import Path
import csv
import re
import sys
from collections import Counter


def rows(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        yield from csv.DictReader(f)


def main(stage, evidence):
    removed = {r['SetAsideSeq'] for r in rows(stage/'removed.csv')}
    months = {}
    for r in rows(evidence/'partial_dates.csv'):
        if r['Seq'] in removed:
            continue
        if not re.fullmatch(r'\d{4}\.(0[1-9]|1[012])\.(\?\?|00)', r['OriginalDate']):
            continue
        if r['Seq'] in months:
            raise ValueError('Repeated source link')
        months[r['Seq']] = r
    counts = Counter()
    with (stage/'known_months.csv').open('x', encoding='utf-8-sig', newline='') as f:
        w = csv.writer(f)
        w.writerow(['OriginalSeq','GameKey','OriginalDate','KnownMonth','RatedDate','MonthDiffers','Source','OffsetOrGame'])
        for h in rows(stage.parents[1]/'Elo/game_history_classical.csv'):
            r = months.pop(h['Seq'], None)
            if not r:
                continue
            if any(h[k]!=r[k] for k in ('White','Black','Result','Date','Event')):
                raise ValueError(h['Seq'])
            ym = r['OriginalDate'][:7].replace('.','-')
            changed = ym!=h['Date'][:7]
            counts[changed]+=1
            w.writerow([h['Seq'],h['GameKey'],r['OriginalDate'],ym,h['Date'],changed,r['Source'],r['OffsetOrGame']])
    if months:
        raise ValueError('Missing rated records')
    print('Known months',sum(counts.values()),'different',counts[True])


if __name__ == '__main__':
    main(*map(Path,sys.argv[1:]))
