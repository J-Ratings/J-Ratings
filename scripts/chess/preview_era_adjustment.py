"""Offline monthly era adjustment preview; public ratings are read-only."""
import calendar
import argparse
import csv
import json
from collections import defaultdict, deque
from datetime import date
from pathlib import Path

from extend_historical_activity import recent

ROOT = Path(__file__).resolve().parents[2]


def offsets(rows, window=12, reference=2500, top=100):
    """Trailing mean including current month; shorter window at dataset start."""
    values = deque(maxlen=window)
    result = []
    for row in rows:
        value = row[f'top_{top}_mean']
        if value != '':
            values.append(float(value))
        result.append(sum(values)/len(values)-reference if values else 0)
    return result


def write_csv(path, rows):
    with path.open('w', encoding='utf-8', newline='') as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader(); w.writerows(rows)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--top',type=int,choices=(0,10,50,100,250,1000),default=100,help='0 means all active eligible players')
    parser.add_argument('--compare-original',action='store_true',help='Compare against unaltered ratings instead of top-100 adjustment')
    parser.add_argument('--spread-comparison',action='store_true',help='Preview raw, mean-only and mean-plus-spread methods')
    parser.add_argument('--dominance-audit',action='store_true',help='Compare Carlsen and Kasparov against their contemporary rivals')
    parser.add_argument('--blend-dominance',action='store_true',help='Preview a 50/50 broad-elite and closest-rival dominance score')
    parser.add_argument('--top-percent',type=float,help='Reference percentage of active players; rounded up, minimum 10 or all available')
    args = parser.parse_args()
    if args.top_percent is not None and not 0<args.top_percent<=100:
        parser.error('--top-percent must be greater than zero and at most 100')
    top = args.top
    label = f'top-{top}' if top else 'whole-pool'
    folder = ROOT/'Chess/data/classical'
    players = json.loads((folder/'players.json').read_text(encoding='utf-8'))
    meta = json.loads((folder/'meta.json').read_text(encoding='utf-8'))
    as_of = date.fromisoformat(meta.get('asof') or meta['updated_to'])
    updates = defaultdict(dict)
    for p in players:
        points = json.loads((folder/'history'/(p['id']+'.json')).read_text(encoding='utf-8'))
        for point in sorted(points, key=lambda x:x['date']):
            played = date.fromisoformat(point['date'])
            if played <= as_of:
                updates[played.year,played.month][p['name']] = (played,float(point['rating']))
    year, month = min(updates)
    latest = {}; snapshots = []; rows = []
    while (year,month) <= (as_of.year,as_of.month):
        latest.update(updates.get((year,month),{}))
        day = min(date(year,month,calendar.monthrange(year,month)[1]),as_of)
        ranked = sorted(((name,rating) for name,(played,rating) in latest.items() if recent(played,day)), key=lambda x:(-x[1],x[0]))
        rows.append(dict(month=f'{year:04d}-{month:02d}',snapshot_date=day.isoformat(),eligible_players=len(ranked),
                         top_10_mean=sum(r for _,r in ranked[:10])/len(ranked[:10]) if ranked else '',
                         top_50_mean=sum(r for _,r in ranked[:50])/len(ranked[:50]) if ranked else '',
                         top_250_mean=sum(r for _,r in ranked[:250])/len(ranked[:250]) if ranked else '',
                         top_1000_mean=sum(r for _,r in ranked[:1000])/len(ranked[:1000]) if ranked else '',
                         top_0_mean=sum(r for _,r in ranked)/len(ranked) if ranked else '',
                         reference_count=min(top,len(ranked)) if top else len(ranked),
                         top_100_mean=sum(r for _,r in ranked[:100])/len(ranked[:100]) if ranked else ''))
        snapshots.append(ranked)
        year,month = (year+1,1) if month==12 else (year,month+1)
    if args.dominance_audit:
        from audit_era_dominance import compare
        compare(rows,snapshots)
        return
    if args.spread_comparison or args.blend_dominance or args.top_percent is not None:
        from preview_era_spread import compare
        compare(rows,snapshots,as_of,top=top,blend=args.blend_dominance,percent=args.top_percent)
        return
    adjustment = offsets(rows,top=top)
    top100_adjustment = offsets(rows)
    peaks = {}; top_points = defaultdict(list)
    for i,(row,ranked,offset) in enumerate(zip(rows,snapshots,adjustment)):
        row['offset'] = offset
        row['adjusted_reference_mean'] = row[f'top_{top}_mean']-offset if ranked else ''
        for name,rating in ranked:
            adjusted = rating-offset
            if name not in peaks or adjusted > peaks[name]['adjusted_peak']:
                peaks[name] = dict(name=name,adjusted_peak=adjusted,month=row['month'],original_rating_at_peak=rating)
        for name,rating in ranked[:10]: top_points[name].append((i,rating-top100_adjustment[i] if top!=100 and not args.compare_original else rating,rating-offset))
    output = ROOT/'Chess/pipeline_data/reports'/('era_adjustment_preview_total' if top==0 else f'era_adjustment_preview_top{top}' if top!=100 else 'era_adjustment_preview')
    output.mkdir(parents=True,exist_ok=True)
    write_csv(output/'monthly_reference.csv',rows)
    ranked_peaks = sorted(peaks.values(),key=lambda p:-p['adjusted_peak'])
    write_csv(output/'monthly_peaks.csv',ranked_peaks)
    (output/'method.json').write_text(json.dumps(dict(reference=2500,window=f'Trailing 12 month-end {label} means, including current month; shorter window at dataset start.',
        scope=f'All eras; all active eligible classical players. Reference: {label}.',
        precision='Monthly snapshots, not daily peaks. Same-date ranking and gaps unchanged.',
        baseline='Current public classical histories. No trial starting adjustments added.',
        caveat=f'Measures standing relative to contemporaries. Constant {label} strength is an assumption. Sparse early coverage affects the reference.',
        public_files_modified=False,as_of=str(as_of)),indent=2),encoding='utf-8')
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    import numpy as np
    plt.style.use('dark_background')
    fig,axes = plt.subplots(3,1,figsize=(17,12),sharex=True,layout='constrained',gridspec_kw={'height_ratios':[2,2,1]})
    dates = [date.fromisoformat(r['snapshot_date']) for r in rows]
    colors = plt.get_cmap('tab20')
    for j,(name,points) in enumerate(top_points.items()):
        for panel,column in ((0,1),(1,2)):
            values = np.full(len(rows),np.nan)
            for point in points: values[point[0]] = point[column]
            axes[panel].plot(dates,values,color=colors(j%20),lw=1.1,alpha=.85)
        if name.split(',')[0] in {'Fischer','Carlsen','Kasparov','Capablanca','Lasker','Morphy','Botvinnik'}:
            for panel,column in ((0,1),(1,2)):
                peak = max(points,key=lambda p:p[column])
                axes[panel].annotate(name.split(',')[0],(dates[peak[0]],peak[column]),xytext=(3,5),textcoords='offset points',fontsize=9)
    axes[0].set_title('Top-100 era adjustment | monthly top 10' if top!=100 and not args.compare_original else 'Unaltered classical ratings | monthly top 10',loc='left')
    axes[1].set_title(f'{label.capitalize()} era adjustment | subtract trailing {label} mean minus 2500',loc='left')
    axes[2].plot(dates,[float(r[f'top_{top}_mean']) if r[f'top_{top}_mean']!='' else np.nan for r in rows],label=f'Original {label} mean',color='#58a6ff')
    axes[2].plot(dates,[float(r['adjusted_reference_mean']) if r['adjusted_reference_mean']!='' else np.nan for r in rows],label=f'Era-adjusted {label} mean',color='#e3b341')
    axes[2].axhline(2500,color='white',alpha=.3,lw=.8)
    axes[2].legend(loc='upper left',fontsize=9)
    for ax in axes:
        ax.set_facecolor('#0d1117');ax.grid(alpha=.16);ax.set_ylabel('Rating')
    axes[0].set_ylim(2300,2900 if top==10 else 3050);axes[1].set_ylim(2300,2900 if top==10 else 3050)
    axes[2].set_xlim(date(1850,1,1),as_of)
    fig.set_facecolor('#0d1117')
    fig.supxlabel(f'Month-end snapshots; reference: {label}. Adjusted reference anchored at 2500. Original Elo calculation unchanged.',fontsize=10)
    image_path = output/('unaltered_comparison.png' if args.compare_original else 'era_adjustment.png')
    fig.savefig(image_path,dpi=150);plt.close(fig)
    print('Monthly-snapshot peaks (not exact daily peaks):')
    for p in ranked_peaks[:10]: print(p['name'],round(p['adjusted_peak']),p['month'])
    print(image_path)


if __name__=='__main__': main()
