"""Read-only diagnosis of the Carlsen/Kasparov era-score difference."""
from collections import deque
from statistics import mean,pstdev
from preview_era_adjustment import ROOT,write_csv


def compare(rows,snapshots):
    centers=deque(maxlen=12); spreads=deque(maxlen=12)
    monthly=[]
    for row,ranked in zip(rows,snapshots):
        values=[rating for _,rating in ranked[:100]]
        centers.append(mean(values) if values else None)
        spreads.append(pstdev(values) if len(values)>1 else None)
        good=[x for x in centers if x is not None]
        good_sd=[x for x in spreads if x is not None and x>0]
        if not good or not good_sd: continue
        center=mean(good);sd=mean(good_sd)
        lookup=dict(ranked)
        for name in ('Kasparov, Garry','Carlsen, Magnus'):
            if name not in lookup: continue
            rating=lookup[name]
            rivals=[r for n,r in ranked if n!=name]
            monthly.append(dict(name=name,month=row['month'],rating=rating,
                strongest_rival_gap=rating-rivals[0],next_nine_gap=rating-mean(rivals[:9]),
                top100_mean=center,top100_sd=sd,z=(rating-center)/sd,
                score=2500+100*(rating-center)/sd,
                strongest_rival=next(n for n,_ in ranked if n!=name)))
    output=ROOT/'Chess/pipeline_data/reports/era_dominance_audit'
    output.mkdir(parents=True,exist_ok=True)
    write_csv(output/'monthly.csv',monthly)
    summaries=[]
    for name in ('Kasparov, Garry','Carlsen, Magnus'):
        data=[r for r in monthly if r['name']==name]
        for label,key in (('Highest raw month','rating'),('Highest adjusted month','z')):
            p=max(data,key=lambda r:r[key])
            summaries.append(dict(basis=label,**p))
        windows=[]
        for end in range(35,len(data)):
            chunk=data[end-35:end+1]
            def month_index(s):
                y,m=map(int,s.split('-'));return y*12+m
            if month_index(chunk[-1]['month'])-month_index(chunk[0]['month'])!=35: continue
            p=dict(name=name,month=chunk[0]['month']+' to '+chunk[-1]['month'])
            for key in ('rating','strongest_rival_gap','next_nine_gap','top100_mean','top100_sd','z','score'):
                p[key]=mean(r[key] for r in chunk)
            p['strongest_rival']='varies'
            windows.append(p)
        for label,key in (('Best 36 months: adjusted score','z'),('Best 36 months: rival lead','strongest_rival_gap')):
            summaries.append(dict(basis=label,**max(windows,key=lambda r:r[key])))
    write_csv(output/'summary.csv',summaries)
    lines=['# Carlsen and Kasparov dominance audit','',
        'Month-end public J-Ratings, not official FIDE ratings. Gaps use current-month rivals; top-100 mean and SD are trailing 12-month averages. Negative rival gaps mean the player was behind the strongest rival.',
        '','| Player | Selection | Month / period | Rating | Lead over strongest rival | Lead over best nine other players | Top-100 mean | Top-100 SD | SD above mean |',
        '|---|---|---|---:|---:|---:|---:|---:|---:|']
    for r in summaries:
        lines.append(f"| {r['name']} | {r['basis']} | {r['month']} | {r['rating']:.1f} | {r['strongest_rival_gap']:.1f} | {r['next_nine_gap']:.1f} | {r['top100_mean']:.1f} | {r['top100_sd']:.1f} | {r['z']:.2f} |")
    lines+=['','Each best 36-month window maximises its named metric independently. Existing three-year inactivity eligibility applies, including carried ratings. No public data modified.']
    (output/'comparison.md').write_text('\n'.join(lines)+'\n',encoding='utf-8')
    print('\n'.join(lines))
