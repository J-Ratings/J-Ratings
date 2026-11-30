"""Reference and report for an isolated genuine pass-two starting-rating trial."""
import argparse
import csv
import json
from collections import defaultdict,deque
from datetime import date
from statistics import mean,pstdev
from pathlib import Path
from extend_historical_activity import recent
from monthly_rating_averages import monthly_averages
from preview_era_spread import reference_count
from preview_era_adjustment import write_csv


def read_csv(path):
    with path.open(encoding='utf-8-sig',newline='') as f: return list(csv.DictReader(f))


def histories(path):
    groups=defaultdict(list)
    for r in read_csv(path): groups[r['name']].append(dict(date=r['date'],rating=float(r['rating'])))
    return groups


def reference_rows(groups,as_of):
    updates=defaultdict(dict)
    for name,points in groups.items():
        for p in sorted(points,key=lambda p:p['date']):
            played=date.fromisoformat(p['date'])
            updates[played.year,played.month][name]=(played,p['rating'])
    y,m=min(updates);latest={};centers=deque(maxlen=12);spreads=deque(maxlen=12);result=[]
    import calendar
    while (y,m)<=(as_of.year,as_of.month):
        # Statistics saved BEFORE this month's updates: no same-month future games.
        good=[x for x in centers if x is not None]
        sd=[x for x in spreads if x is not None and x>0]
        prior_center=mean(good) if good else ''
        prior_sd=mean(sd) if sd else ''
        latest.update(updates.get((y,m),{}))
        day=min(date(y,m,calendar.monthrange(y,m)[1]),as_of)
        ranked=sorted((r for played,r in latest.values() if recent(played,day)),reverse=True)
        n=reference_count(len(ranked),percent=20)
        # This trial's minimum is 15, rather than the preview's minimum of 10.
        n=min(len(ranked),max(15,n))
        values=ranked[:n]
        center=mean(values) if values else None
        spread=pstdev(values) if len(values)>1 else None
        result.append(dict(month=f'{y:04d}-{m:02d}',pool_count=len(ranked),reference_count=n,
            monthly_mean=center if center is not None else '',monthly_sd=spread if spread is not None else '',
            prior_12_month_mean=prior_center,prior_12_month_sd=prior_sd))
        centers.append(center);spreads.append(spread)
        y,m=(y+1,1) if m==12 else (y,m+1)
    return result


def report(folder):
    baseline=read_csv(folder/'baseline_monthly.csv');as_of=date.fromisoformat(baseline[-1]['snapshot_date'])
    trial=monthly_averages(histories(folder/'trial/monthly_updates.csv').items(),as_of)
    write_csv(folder/'trial/monthly_averages.csv',trial)
    write_csv(folder/'monthly_comparison.csv',[dict(scenario=label,**r) for label,rows in [('original',baseline),('recalculated',trial)] for r in rows])
    audit=read_csv(folder/'starting_rating_comparison.csv')
    changed=[r for r in audit if abs(float(r['new_start'])-float(r['performance_rating']))>1e-8]
    print(f'Changed {len(changed)} of {len(audit)} starting estimates.')
    print(f"Starts left unchanged for missing/zero-spread reference: {sum(r['reference_status']=='unavailable' for r in audit)}")
    print(f"Extreme reference targets left unchanged: {sum(r['reference_status']=='out_of_bounds_unchanged' for r in audit)}")
    players=sorted(read_csv(folder/'trial/players.csv'),key=lambda r:-float(r['peak']))
    print('Recalculated top 10 daily peaks (eligible public career profiles):')
    for p in players[:10]: print(p['name'],p['peak'],p['peak_date'])
    original={p['name']:p for p in json.loads((folder/'baseline_players.json').read_text(encoding='utf-8'))}
    print('Selected peaks: original -> recalculated')
    for name in ['Fischer, Robert J','Kasparov, Garry','Carlsen, Magnus','Capablanca, Jose','Lasker, Emanuel']:
        p=next((p for p in players if p['name']==name),None)
        if p and name in original: print(name,original[name]['peak'],'->',p['peak'])
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    plt.style.use('dark_background')
    fig,axes=plt.subplots(3,1,figsize=(15,10),sharex=True,layout='constrained')
    for ax,n in zip(axes,(10,100,1000)):
        for label,rows in [('Original',baseline),('Recalculated starts',trial)]:
            values=[r for r in rows if r['month']>='1850-01' and r[f'top_{n}_mean']!='']
            ax.plot([date.fromisoformat(r['snapshot_date']) for r in values],[float(r[f'top_{n}_mean']) for r in values],label=label)
        ax.set_ylabel(f'Top {n:,} mean');ax.grid(alpha=.2)
    axes[0].legend();axes[0].set_title('Genuine pass-2 replay | top 20% start normalisation, minimum 15')
    fig.savefig(folder/'comparison.png',dpi=150);plt.close(fig)
    print('No display warping applied to trial ratings. Website unchanged.')
    print(folder/'comparison.png')


if __name__=='__main__':
    p=argparse.ArgumentParser();p.add_argument('mode',choices=['reference','report']);p.add_argument('folder',type=Path);a=p.parse_args()
    if a.mode=='report': report(a.folder)
    else:
        as_of=date.fromisoformat(read_csv(a.folder/'baseline_monthly.csv')[-1]['snapshot_date'])
        write_csv(a.folder/'pass1_reference.csv',reference_rows(histories(a.folder/'pass1_monthly_updates.csv'),as_of))
        print('Built pass-one top-20% reference, minimum 15; prior 12 completed months.')
