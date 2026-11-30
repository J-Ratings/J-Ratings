"""Three-way offline era comparison; consumes monthly public-rating snapshots."""
from collections import defaultdict, deque
from datetime import date
import json
from math import isfinite,ceil
from statistics import mean, pstdev

from preview_era_adjustment import ROOT, write_csv


def transform(rating, center, spread):
    return 2500 + 100*(rating-center)/spread if isfinite(spread) and spread>0 else None


def blended_score(broad_score,rival_gap):
    """Equal weights; one broad SD and a 50-Elo rival lead each map to 100 points."""
    return 2500 + .5*(broad_score-2500) + .5*(100*rival_gap/50)


def reference_count(pool_size,top=100,percent=None):
    if percent is not None:
        return min(pool_size,max(10,ceil(pool_size*percent/100)))
    return min(pool_size,top) if top else pool_size


def compare(rows,snapshots,as_of,top=100,blend=False,percent=None):
    if blend and percent is not None: raise ValueError('The dominance blend uses a fixed top-100 reference.')
    if blend and top!=100: raise ValueError('The dominance blend uses the top-100 benchmark.')
    label=f'Top {percent:g}%' if percent is not None else f'Top-{top}' if top else 'Whole-pool'
    means=deque(maxlen=12); spreads=deque(maxlen=12)
    points=defaultdict(list); peaks={}; references=[]
    for i,(row,ranked) in enumerate(zip(rows,snapshots)):
        count=reference_count(len(ranked),top,percent)
        values=[r for _,r in ranked[:count]]
        # Empty/one-player months cannot define a meaningful spread.
        means.append(mean(values) if values else None)
        spreads.append(pstdev(values) if len(values)>=2 else None)
        valid_means=[v for v in means if v is not None]
        valid_spreads=[v for v in spreads if v is not None and v>0]
        center=mean(valid_means) if valid_means else None
        spread=mean(valid_spreads) if valid_spreads else None
        references.append(dict(month=row['month'],pool_count=len(ranked),count=len(values),mean=center if center is not None else '',
                               standard_deviation=spread if spread is not None else ''))
        for rank,(name,rating) in enumerate(ranked):
            broad=transform(rating,center,spread) if spread is not None else None
            rival_gap=rating-ranked[1 if rank==0 else 0][1] if len(ranked)>1 else None
            transformed=([rating,broad,blended_score(broad,rival_gap) if broad is not None and rival_gap is not None else None]
                         if blend else [rating,rating-center+2500,broad])
            methods=('raw','mean_and_spread','blend') if blend else ('raw','mean_only','mean_and_spread')
            for method,value in zip(methods,transformed):
                if value is None: continue
                key=(method,name)
                if key not in peaks or value>peaks[key]['peak']:
                    peaks[key]=dict(method=method,name=name,peak=value,month=row['month'])
            if rank<10: points[name].append((i,*transformed))
    output=ROOT/'Chess/pipeline_data/reports'/(f'era_spread_preview_percent{percent:g}' if percent is not None else 'era_dominance_blend_preview' if blend else 'era_spread_preview' if top==100 else 'era_spread_preview_total' if top==0 else f'era_spread_preview_top{top}')
    output.mkdir(parents=True,exist_ok=True)
    write_csv(output/'monthly_reference.csv',references)
    ranked_peaks=sorted(peaks.values(),key=lambda p:(p['method'],-p['peak']))
    write_csv(output/'monthly_peaks.csv',ranked_peaks)
    (output/'method.json').write_text(json.dumps(dict(
        mean_only=f'2500 + raw rating - trailing 12-month {label} mean',
        mean_and_spread=f'2500 + 100 * (raw rating - trailing 12-month {label} mean) / trailing 12-month mean of monthly {label} population standard deviations',
        scale='100 points per standard deviation is a fixed display scale, not Elo points.',
        blend=('2500 + 0.5 * (top-100 spread score - 2500) + 0.5 * (100 * strongest-other-player gap / 50)' if blend else None),
        blend_calibration='50 Elo of rival lead = 100 display points. Fixed illustrative scale, not fitted to any player. Rival gap is current-month; broad reference is smoothed over 12 months.',
        coverage=f'{label}: '+(f'ceil({percent:g}% of active eligible pool), minimum 10 or all available when fewer than 10' if percent is not None else 'all active eligible players' if top==0 else f'up to {top} available players')+'; shorter smoothing window at dataset start; undefined spread omitted.',
        interpretation='Same-date order preserved; mean-only preserves gaps, spread adjustment rescales gaps. Neither measures absolute strength.',
        limitations='Sparse historical coverage and unusual or erroneous ratings affect the mean and standard deviation. Historical dominance is deliberately rescaled.',
        snapshots='Month-end, same inactivity and public career eligibility in all three methods.',
        public_files_modified=False,as_of=str(as_of)),indent=2),encoding='utf-8')
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    import numpy as np
    import matplotlib.dates as mdates
    plt.style.use('dark_background')
    fig,axes=plt.subplots(3,1,figsize=(17,13),sharex=True,layout='constrained')
    dates=[date.fromisoformat(r['snapshot_date']) for r in rows]
    colors=plt.get_cmap('tab20')
    labels={'Fischer, Robert J':'Fischer','Carlsen, Magnus':'Carlsen','Kasparov, Garry':'Kasparov',
            'Capablanca, Jose':'Capablanca','Lasker, Emanuel':'Lasker','Morphy, Paul':'Morphy','Botvinnik, Mikhail URS':'Botvinnik'}
    for j,(name,series) in enumerate(points.items()):
        for panel in range(3):
            values=np.full(len(rows),np.nan)
            for p in series:
                if p[panel+1] is not None: values[p[0]]=p[panel+1]
            axes[panel].plot(dates,values,color=colors(j%20),lw=1.1,alpha=.85)
            valid=[p for p in series if p[panel+1] is not None and dates[p[0]]>=date(1850,1,1)]
            if name in labels and valid:
                peak=max(valid,key=lambda p:p[panel+1])
                axes[panel].annotate(labels[name],(dates[peak[0]],peak[panel+1]),xytext=(3,5),textcoords='offset points',fontsize=9)
    titles=['Raw classical ratings',f'{label} mean adjustment | 2500 + rating minus smoothed mean',
            f'{label} mean and spread adjustment | 2500 + 100 points per standard deviation']
    if blend:
        titles=['Raw classical ratings','Previous top-100 average-and-spread score',
                '50/50 dominance blend | top-100 spread score + strongest-rival lead (50 Elo = 100 points)']
    visible=[p for series in points.values() for p in series if dates[p[0]]>=date(1850,1,1)]
    lower=min(p[k] for p in visible for k in (1,2,3) if p[k] is not None)-25
    upper=max(p[k] for p in visible for k in (1,2,3) if p[k] is not None)+45
    for ax,title in zip(axes,titles):
        ax.set_title(title,loc='left');ax.set_facecolor('#0d1117');ax.grid(alpha=.16)
        ax.set_ylim(lower,upper);ax.set_ylabel('Rating / display score')
    axes[-1].set_xlim(date(1850,1,1),as_of)
    axes[-1].xaxis.set_major_locator(mdates.YearLocator(20))
    fig.set_facecolor('#0d1117')
    fig.supxlabel('Monthly top-10 stretches; identical vertical scales. Adjustments use trailing 12-month references. Sparse early coverage remains a limitation.',fontsize=10)
    fig.savefig(output/'comparison.png',dpi=150);plt.close(fig)
    for method in methods:
        print('\n'+method)
        selected=[p for p in ranked_peaks if p['method']==method]
        for p in selected[:10]: print(p['name'],round(p['peak']),p['month'])
        for p in selected:
            if p['name']=='Carlsen, Magnus': print('Carlsen rank:',selected.index(p)+1,'peak:',round(p['peak']))
    print(output/'comparison.png')
