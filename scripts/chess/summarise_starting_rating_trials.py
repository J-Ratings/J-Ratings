"""Compare isolated starting-rating trials; never writes public data."""
import csv
import json
import sys
from collections import defaultdict
from datetime import date
from pathlib import Path
from monthly_rating_averages import monthly_averages


def read_csv(path):
    with path.open(encoding='utf-8-sig', newline='') as f:
        return list(csv.DictReader(f))


def write_csv(path, rows):
    with path.open('w', encoding='utf-8', newline='') as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader()
        w.writerows(rows)


def summarise(folder):
    baseline = read_csv(folder/'baseline_monthly.csv')
    as_of = date.fromisoformat(baseline[-1]['snapshot_date'])
    scenarios = {'original': baseline}
    players = {'original': {p['name']: p for p in json.loads((folder/'baseline_players.json').read_text(encoding='utf-8'))}}
    for variant in ('top100', 'early_results'):
        histories = defaultdict(list)
        for r in read_csv(folder/variant/'monthly_updates.csv'):
            histories[r['name']].append({'date': r['date'], 'rating': float(r['rating'])})
        scenarios[variant] = monthly_averages(histories.items(), as_of)
        write_csv(folder/variant/'monthly_averages.csv', scenarios[variant])
        players[variant] = {p['name']: p for p in read_csv(folder/variant/'players.csv')}
    write_csv(folder/'monthly_comparison.csv', [dict(scenario=s, **r) for s, rows in scenarios.items() for r in rows])
    method = json.loads((folder/'method.json').read_text(encoding='utf-8'))
    starts = read_csv(folder/'starting_rating_comparison.csv')
    lines = ['# Starting-rating trials', '', method['scope'], '',
             'Top-100 trial: subtract the change in the original trailing 12-month average from fallback starts, relative to January 1920. Pre-1920 starts stay unchanged.',
             '', method['early_results'], '', '| Trial | Starts lowered | Starts raised |', '|---|---:|---:|']
    for variant in ('top100', 'early_results'):
        deltas = [float(r[variant+'_start'])-float(r['performance_rating']) for r in starts]
        lines.append(f'| {variant} | {sum(d < -1e-8 for d in deltas)} | {sum(d > 1e-8 for d in deltas)} |')
    lines += ['', '| Player | Trial | Peak | Peak date | Final rating |', '|---|---|---:|---|---:|']
    for name in ('Fischer, Robert J', 'Kasparov, Garry', 'Carlsen, Magnus', 'Capablanca, Jose Raul'):
        for variant, profiles in players.items():
            p = profiles.get(name)
            if p:
                lines.append(f"| {name} | {variant} | {p.get('peak', '')} | {p.get('peak_date', '')} | {p.get('rating', '')} |")
    lines += ['', 'Monthly averages and player counts are in monthly_comparison.csv. All scenarios use the same published career profiles and inactivity rules.',
              '', 'These experiments measure sensitivity to starting assumptions. They do not establish absolute playing strength across eras. The early top-100 reference uses fewer players where fewer are available.',
              '', 'Live ratings and website data were not changed.']
    (folder/'comparison.md').write_text('\n'.join(lines)+'\n', encoding='utf-8')
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt
    plt.style.use('dark_background')
    fig, axes = plt.subplots(3, 1, figsize=(14, 11), sharex=True, layout='constrained')
    for ax, top in zip(axes, (10, 100, 1000)):
        for variant, rows in scenarios.items():
            rows = [r for r in rows if r['month'] >= '1850-01' and r[f'top_{top}_mean'] != '']
            ax.plot([date.fromisoformat(r['snapshot_date']) for r in rows], [float(r[f'top_{top}_mean']) for r in rows], label=variant, lw=1.3)
        ax.set_ylabel(f'Top {top:,} mean'); ax.grid(alpha=.2)
    axes[0].legend(); axes[0].set_title('Starting-rating experiments | Classical')
    fig.savefig(folder/'comparison.png', dpi=150)
    plt.close(fig)
    print('\n'.join(lines))


if __name__ == '__main__':
    summarise(Path(sys.argv[1]))
