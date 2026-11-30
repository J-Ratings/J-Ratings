import sys
from datetime import date
from pathlib import Path
import unittest
sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from monthly_rating_averages import monthly_averages


class MonthlyAverages(unittest.TestCase):
    def test_month_end_no_future_and_smaller_pools(self):
        rows=monthly_averages([
            ('a',[dict(date='2000-01-01',rating=2400),dict(date='2000-01-30',rating=2600)]),
            ('b',[dict(date='2000-02-01',rating=2800)]),
            ('future',[dict(date='2000-02-20',rating=5000)])],date(2000,2,15))
        self.assertEqual(rows[0]['top_10_mean'],2600)
        self.assertEqual(rows[0]['top_1000_count'],1)
        self.assertEqual(rows[1]['top_10_mean'],2700)
        self.assertEqual(rows[1]['snapshot_date'],'2000-02-15')

    def test_carry_expiry_and_return(self):
        rows=monthly_averages([('a',[dict(date='2000-01-15',rating=2500),
                                     dict(date='2004-02-01',rating=2600)])],date(2004,2,29))
        by_month={r['month']:r for r in rows}
        self.assertEqual(by_month['2002-12']['top_10_mean'],2500)
        self.assertEqual(by_month['2003-01']['eligible_players'],0)
        self.assertEqual(by_month['2003-01']['top_10_mean'],'')
        self.assertEqual(by_month['2004-02']['top_10_mean'],2600)


if __name__=='__main__':unittest.main()
