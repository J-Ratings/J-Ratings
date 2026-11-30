"""Offline monthly averages of the public classical ranking pool. No Elo rerun."""
import argparse
import calendar
import csv
from collections import defaultdict
from datetime import date
import json
from pathlib import Path

from extend_historical_activity import recent

ROOT=Path(__file__).resolve().parents[2]


def monthly_averages(histories, as_of):
    # Only the final recorded rating for each person in each month is needed.
    updates=defaultdict(dict)
    for ident,points in histories:
        for point in sorted(points,key=lambda p:p['date']):
            played=date.fromisoformat(point['date'])
            if played<=as_of:
                updates[played.year,played.month][ident]=(played,float(point['rating']))
    if not updates:return []
    year,month=min(updates)
    latest={};rows=[]
    while (year,month)<=(as_of.year,as_of.month):
        latest.update(updates.get((year,month),{}))
        snapshot=min(date(year,month,calendar.monthrange(year,month)[1]),as_of)
        ratings=sorted((rating for played,rating in latest.values() if recent(played,snapshot)),reverse=True)
        row=dict(month=f'{year:04d}-{month:02d}',snapshot_date=snapshot.isoformat(),eligible_players=len(ratings))
        for top in (10,100,1000):
            values=ratings[:top]
            row[f'top_{top}_mean']=round(sum(values)/len(values),4) if values else ''
            row[f'top_{top}_count']=len(values)
        rows.append(row)
        year,month=(year+1,1) if month==12 else (year,month+1)
    return rows


def main():
    parser=argparse.ArgumentParser()
    parser.add_argument('--pool',choices=('classical','rapid','blitz','freestyle'),default='classical')
    args=parser.parse_args()
    folder=ROOT/'Chess/data'/args.pool
    meta=json.loads((folder/'meta.json').read_text(encoding='utf-8'))
    as_of=date.fromisoformat(meta.get('asof') or meta['updated_to'])
    players=json.loads((folder/'players.json').read_text(encoding='utf-8'))
    def histories():
        for player in players:
            path=folder/'history'/(player['id']+'.json')
            yield player['id'],json.loads(path.read_text(encoding='utf-8'))
    rows=monthly_averages(histories(),as_of)
    output=ROOT/'Chess/pipeline_data/reports/monthly_rating_averages'/args.pool
    output.mkdir(parents=True,exist_ok=True)
    with (output/'monthly_averages.csv').open('w',encoding='utf-8',newline='') as f:
        writer=csv.DictWriter(f,fieldnames=list(rows[0]));writer.writeheader();writer.writerows(rows)
    (output/'method.json').write_text(json.dumps(dict(pool=args.pool,as_of=as_of.isoformat(),
        basis='Month-end rating held after recorded games; final month capped at latest pool data date.',
        eligibility='Same lifetime game-count eligibility as exported website players; no rating before recorded debut.',
        inactivity='Five years before 1900, three years from 1900; expire at anniversary.',
        precision='Uses the rounded daily ratings displayed on the website.',
        small_pools='Use min(requested rank count, eligible players); counts included in CSV.',
        interpretation='Trends alone do not separate rating inflation, player strength, pool size and recording coverage.'),indent=2)+'\n',encoding='utf-8')
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    import matplotlib.dates as mdates
    plt.style.use('dark_background')
    fig,ax=plt.subplots(figsize=(14,7),layout='constrained')
    fig.set_facecolor('#0d1117');ax.set_facecolor('#0d1117')
    plotted=[r for r in rows if r['snapshot_date']>='1850-01-01' and r['eligible_players']]
    dates=[date.fromisoformat(r['snapshot_date']) for r in plotted]
    for top,color in ((10,'#58a6ff'),(100,'#e3b341'),(1000,'#7ee787')):
        ax.plot(dates,[r[f'top_{top}_mean'] for r in plotted],label=f'Top {top:,}',color=color,lw=1.7)
    ax.set_title(f'Monthly average J-Rating | {args.pool.title()} | 1850-{as_of.year}',loc='left',fontsize=18,pad=16)
    ax.set_ylabel('Mean J-Rating');ax.grid(alpha=.18)
    ax.xaxis.set_major_locator(mdates.YearLocator(20));ax.xaxis.set_major_formatter(mdates.DateFormatter('%Y'))
    ax.legend(loc='upper left',frameon=False)
    fig.supxlabel('Month-end snapshots; use all available players when fewer than the requested number.\nFive-year inactivity allowance before 1900; three years thereafter.',fontsize=10)
    fig.savefig(output/'monthly_averages.png',dpi=160)
    plt.close(fig)
    print(f'{len(rows)} monthly snapshots through {as_of}; {len(players)} eligible career profiles. No ratings changed.')
    for year in (1850,1900,1950,1970,1990,2000,2010,2020,as_of.year):
        candidates=[r for r in rows if r['month'].startswith(str(year)) and r['eligible_players']]
        if candidates:
            r=candidates[-1]
            print(r['month'],r['eligible_players'],*[round(r[f'top_{n}_mean'],1) for n in (10,100,1000)])
    print(output)


if __name__=='__main__':main()
