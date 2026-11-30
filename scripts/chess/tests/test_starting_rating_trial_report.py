import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest

SCRIPTS = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(SCRIPTS))
from summarise_starting_rating_trials import summarise, write_csv, read_csv


class TrialReportTest(unittest.TestCase):
    def test_month_end_activity_and_comparison(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            write_csv(folder/'baseline_monthly.csv', [dict(month='2000-01', snapshot_date='2000-01-31', eligible_players=1,
                **{f'top_{n}_{field}': value for n in (10,100,1000) for field,value in [('mean',2500),('count',1)]})])
            (folder/'baseline_players.json').write_text(json.dumps([dict(name='Fischer, Robert J',rating=2500,peak=2500)]),encoding='utf-8')
            (folder/'method.json').write_text(json.dumps(dict(scope='Trial only',early_results='Neutral prior')),encoding='utf-8')
            write_csv(folder/'starting_rating_comparison.csv',[dict(performance_rating=2500,top100_start=2400,early_results_start=2450)])
            for variant in ('top100','early_results'):
                (folder/variant).mkdir()
                write_csv(folder/variant/'monthly_updates.csv',[dict(name='Fischer, Robert J',date='2000-01-15',rating=2400)])
                write_csv(folder/variant/'players.csv',[dict(name='Fischer, Robert J',rating=2400,peak=2400,peak_date='2000-01-15')])
            summarise(folder)
            rows=read_csv(folder/'monthly_comparison.csv')
            self.assertEqual(len(rows),3)
            self.assertEqual(float(rows[1]['top_100_mean']),2400)
            self.assertTrue((folder/'comparison.png').exists())
            self.assertIn('| top100 | 1 | 0 |',(folder/'comparison.md').read_text(encoding='utf-8'))


if __name__=='__main__': unittest.main()
