"""Audit actual exported annual flag coverage, including ties at rank 20."""
import argparse
from collections import defaultdict
import json
from pathlib import Path

ROOT=Path(__file__).resolve().parents[2]


def audit(pool='classical',start=1830,end=1949,top=20):
    years=defaultdict(dict)
    for row in json.loads((ROOT/'Chess/data'/pool/'era_starts.json').read_text(encoding='utf-8')):
        year=int(row['era'])
        if start<=year<=end:
            prior=years[year].get(row['id'])
            if not prior or row['elo']>prior['elo']:years[year][row['id']]=row
    missing=defaultdict(list)
    total=filled=pending=0
    per_year=[]
    for year,rows in sorted(years.items()):
        ranked=sorted(rows.values(),key=lambda r:(-r['elo'],r['id']))
        cut=ranked[min(top,len(ranked))-1]['elo']
        selected=[r for r in ranked if r['elo']>=cut]
        blanks=[r for r in selected if not r.get('flag')]
        total+=len(selected);filled+=len(selected)-len(blanks)
        pending+=sum(bool(r.get('country_history_pending')) for r in selected)
        for row in blanks:missing[row['name']].append(year)
        per_year.append(dict(year=year,positions=len(selected),missing=len(blanks)))
    return dict(pool=pool,start=start,end=end,top=top,includes_cutoff_ties=True,
                years_checked=len(years),positions=total,filled=filled,missing=total-filled,
                provisional_or_needs_review=pending,
                missing_profiles=[dict(name=name,years=ys) for name,ys in sorted(missing.items(),key=lambda kv:(-len(kv[1]),kv[0]))],
                per_year=per_year)


if __name__=='__main__':
    parser=argparse.ArgumentParser()
    parser.add_argument('--pool',default='classical')
    parser.add_argument('--start',type=int,default=1830)
    parser.add_argument('--end',type=int,default=1949)
    parser.add_argument('--output',type=Path)
    args=parser.parse_args();report=audit(args.pool,args.start,args.end)
    if args.output:
        args.output.parent.mkdir(parents=True,exist_ok=True)
        args.output.write_text(json.dumps(report,ensure_ascii=False,indent=2)+'\n',encoding='utf-8')
    print(json.dumps({k:v for k,v in report.items() if k not in ('missing_profiles','per_year')},ensure_ascii=False))
