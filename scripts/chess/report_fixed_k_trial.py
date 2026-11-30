"""Read-only comparison of main two-pass and constant-base-K two-pass trial."""
import csv,json,subprocess,sys
from pathlib import Path


def main(folder):
    status=subprocess.run([sys.executable,str(Path(__file__).with_name('plot_first_second_pass.py')),'--fixed-k-folder',str(folder)])
    status.check_returncode()
    original={p['name']:p for p in json.loads((folder/'baseline_players.json').read_text(encoding='utf-8'))}
    with (folder/'players.csv').open(encoding='utf-8-sig') as f: players=sorted(csv.DictReader(f),key=lambda p:-float(p['peak']))
    print('K=20 throughout both passes: top 10 daily peaks')
    for p in players[:10]: print(p['name'],p['peak'],p['peak_date'])
    print('Selected daily peaks: main -> trial')
    for name in ['Fischer, Robert J','Kasparov, Garry','Carlsen, Magnus','Capablanca, Jose','Lasker, Emanuel']:
        p=next(p for p in players if p['name']==name)
        print(name,original[name]['peak'],'->',p['peak'])
    with (folder/'whole_pool_monthly_means.csv').open(encoding='utf-8') as f:
        for r in csv.DictReader(f):
            if r['date'] in ['1972-12-31','1990-12-31','2026-10-31']:
                print('main' if r['rating_pass']=='1' else 'trial',r['date'],'whole-pool mean',round(float(r['mean']),1),'90th percentile',round(float(r['p90']),1))


if __name__=='__main__': main(Path(sys.argv[1]))
