"""Side-by-side monthly top-ten player curves, saved pass one vs installed pass two."""
from collections import defaultdict
from datetime import date
from pathlib import Path
import calendar,json,argparse
from percentile_start_trial import histories
from preview_era_adjustment import ROOT
from extend_historical_activity import recent
from preview_era_adjustment import write_csv


def curves(groups,as_of):
    updates=defaultdict(dict)
    for name,points in groups:
        for p in sorted(points,key=lambda p:p['date']):
            played=date.fromisoformat(p['date'])
            if played<=as_of: updates[played.year,played.month][name]=(played,float(p['rating']))
    latest={};result=defaultdict(list)
    y,m=min(updates)
    while (y,m)<=(as_of.year,as_of.month):
        latest.update(updates.get((y,m),{}))
        day=min(date(y,m,calendar.monthrange(y,m)[1]),as_of)
        if day>=date(1850,1,1):
            ranked=sorted(((n,r) for n,(played,r) in latest.items() if recent(played,day)),key=lambda p:(-p[1],p[0]))[:10]
            for name,rating in ranked: result[name].append((day,rating))
        y,m=(y+1,1) if m==12 else (y,m+1)
    return result


def main():
    import numpy as np
    parser=argparse.ArgumentParser()
    parser.add_argument('--fixed-k-folder',type=Path)
    args=parser.parse_args()
    folder=args.fixed_k_folder or ROOT/'Chess/pipeline_data/reports/fixed2500_single_pass'
    public=ROOT/'Chess/data/classical'
    meta=json.loads((public/'meta.json').read_text(encoding='utf-8'))
    as_of=date.fromisoformat(meta.get('asof') or meta['updated_to'])
    first=histories(folder/'monthly_updates.csv')
    players=json.loads((folder/'baseline_players.json').read_text(encoding='utf-8'))
    def original():
        for p in players:
            if p['name'] in first:
                yield p['name'],json.loads((public/'history'/(p['id']+'.json')).read_text(encoding='utf-8'))
    data=([curves(original(),as_of),curves(first.items(),as_of)] if args.fixed_k_folder else
          [curves(first.items(),as_of),curves(original(),as_of)])
    # Uncapped average includes every active named player, not just public profiles.
    def whole_pool(path):
        updates=defaultdict(dict)
        for name,points in histories(path).items():
            for p in points:
                played=date.fromisoformat(p['date'])
                updates[played.year,played.month][name]=(played,p['rating'])
        latest={};rows=[]
        y,m=min(updates)
        while (y,m)<=(as_of.year,as_of.month):
            latest.update(updates.get((y,m),{}))
            day=min(date(y,m,calendar.monthrange(y,m)[1]),as_of)
            values=[r for played,r in latest.values() if recent(played,day)]
            quantiles=np.quantile(values,[.1,.25,.5,.75,.9]) if values else ['']*5
            rows.append(dict(date=day.isoformat(),active_players=len(values),mean=sum(values)/len(values) if values else '',
                             **{f'p{p}':v for p,v in zip((10,25,50,75,90),quantiles)}))
            y,m=(y+1,1) if m==12 else (y,m+1)
        return rows
    averages=[whole_pool(folder/f'all_profiles_pass{n}_monthly.csv') for n in (1,2)]
    write_csv(folder/'whole_pool_monthly_means.csv',[dict(rating_pass=n,**r) for n,rows in enumerate(averages,1) for r in rows])
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    import matplotlib.dates as mdates
    plt.style.use('dark_background')
    fig,axes=plt.subplots(1,2,figsize=(22,8),sharex=True,sharey=True,layout='constrained')
    names=sorted(set(data[0])|set(data[1]));colors=plt.get_cmap('tab20')
    selected={'Fischer, Robert J':'Fischer','Carlsen, Magnus':'Carlsen','Kasparov, Garry':'Kasparov','Capablanca, Jose':'Capablanca','Lasker, Emanuel':'Lasker','Morphy, Paul':'Morphy','Botvinnik, Mikhail URS':'Botvinnik'}
    all_dates=sorted({day for d in data for pts in d.values() for day,_ in pts})
    titles=(['Main two-pass model | K=40 for first 100 games, then 20','Trial two-pass model | K=20 from debut'] if args.fixed_k_folder else
            ['First pass | every named player starts at 2500','Main second pass | performance-based starts and existing safeguards'])
    for ax,d,average,title in zip(axes,data,averages,titles):
        for i,name in enumerate(names):
            pts=d.get(name,[])
            if not pts: continue
            lookup=dict(pts)
            ax.plot(all_dates,[lookup.get(day,np.nan) for day in all_dates],lw=1.1,color=colors(i%20),alpha=.85)
            if name in selected:
                day,rating=max(pts,key=lambda p:p[1])
                ax.annotate(selected[name],(day,rating),xytext=(2,6),textcoords='offset points',fontsize=9)
        mean_rows=[r for r in average if r['date']>='1850-01-01' and r['mean']!='']
        ax.plot([date.fromisoformat(r['date']) for r in mean_rows],[r['mean'] for r in mean_rows],color='white',lw=2.6,ls='--',label='Whole-pool monthly average',zorder=10)
        for p,color in [(90,'#66d9ff'),(75,'#ffb86c'),(50,'#f1fa8c'),(25,'#ffb86c'),(10,'#66d9ff')]:
            ax.plot([date.fromisoformat(r['date']) for r in mean_rows],[r[f'p{p}'] for r in mean_rows],
                    color=color,lw=1.8,ls='-' if p>=50 else ':',label=f'{p}th percentile'+(' (median)' if p==50 else ''),zorder=9)
        ax.legend(loc='upper left',fontsize=9,ncol=2)
        ax.set_title(title,loc='left',fontsize=13);ax.grid(alpha=.18);ax.set_facecolor('#0d1117')
        ax.set_xlim(date(1850,1,1),as_of);ax.set_ylim(min(2300,min(r['p10'] for rows in averages for r in rows if r['date']>='1850-01-01' and r['mean']!='')-25),3070)
        ax.xaxis.set_major_locator(mdates.YearLocator(25))
    axes[0].set_ylabel('J-Rating')
    fig.set_facecolor('#0d1117')
    fig.supxlabel('Monthly top-10 player curves + whole-pool mean and percentiles | ALL active named profiles, including short careers; NN excluded | Same scales',fontsize=11)
    path=folder/('main_vs_fixed_k.png' if args.fixed_k_folder else 'first_vs_second_side_by_side.png')
    fig.savefig(path,dpi=150);plt.close(fig);print(path)


if __name__=='__main__': main()
