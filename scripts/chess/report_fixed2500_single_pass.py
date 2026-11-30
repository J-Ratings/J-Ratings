"""Compare validated fixed-start pass one to the installed two-pass ratings."""
import csv,json
from datetime import date
from pathlib import Path
from percentile_start_trial import histories,read_csv
from monthly_rating_averages import monthly_averages,ROOT
from preview_era_adjustment import write_csv


def main():
    out=ROOT/'Chess/pipeline_data/reports/fixed2500_single_pass'
    meta=json.loads((ROOT/'Chess/data/classical/meta.json').read_text(encoding='utf-8'))
    as_of=date.fromisoformat(meta.get('asof') or meta['updated_to'])
    players=json.loads((out/'baseline_players.json').read_text(encoding='utf-8'))
    fixed_histories=histories(out/'monthly_updates.csv')
    missing=[p['name'] for p in players if p['name'] not in fixed_histories]
    players=[p for p in players if p['name'] in fixed_histories]
    print('Matched career profiles:',len(players),'; excluded from both curves:',missing)
    (out/'comparison_coverage.json').write_text(json.dumps(dict(matched=len(players),excluded_from_both=missing),indent=2),encoding='utf-8')
    def baseline():
        for p in players:
            points=json.loads((ROOT/'Chess/data/classical/history'/(p['id']+'.json')).read_text(encoding='utf-8'))
            yield p['name'],points
    original=monthly_averages(baseline(),as_of)
    fixed=monthly_averages(fixed_histories.items(),as_of)
    write_csv(out/'monthly_comparison.csv',[dict(scenario=s,**r) for s,rows in [('original',original),('fixed2500',fixed)] for r in rows])
    peaks=sorted(read_csv(out/'players.csv'),key=lambda p:-float(p['peak']))
    print('Fixed-2500 single-pass top 10 daily peaks:')
    for p in peaks[:10]: print(p['name'],p['peak'],p['peak_date'])
    for name in ['Fischer, Robert J','Kasparov, Garry','Carlsen, Magnus','Capablanca, Jose','Lasker, Emanuel']:
        p=next(p for p in peaks if p['name']==name)
        print(name,'peak',p['peak'],p['peak_date'])
    for label,rows in [('original',original),('fixed2500',fixed)]:
        for r in rows:
            if r['month'] in ['1920-12','1972-12','1990-12','2026-10']:
                print(label,r['month'],'top10',r['top_10_mean'],'top100',r['top_100_mean'])
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    plt.style.use('dark_background')
    fig,axes=plt.subplots(3,1,figsize=(15,10),sharex=True,layout='constrained')
    for ax,n in zip(axes,(10,100,1000)):
        for label,rows in [('Original two-pass',original),('Single pass: starts fixed at 2500',fixed)]:
            data=[r for r in rows if r['month']>='1850-01' and r[f'top_{n}_mean']!='']
            ax.plot([date.fromisoformat(r['snapshot_date']) for r in data],[r[f'top_{n}_mean'] for r in data],label=label)
        ax.set_ylabel(f'Top {n:,} mean');ax.grid(alpha=.2)
    axes[0].legend();axes[0].set_title('Fixed-2500 single pass versus original two-pass ratings')
    fig.savefig(out/'comparison.png',dpi=150);plt.close(fig)
    print(out/'comparison.png')


if __name__=='__main__': main()
