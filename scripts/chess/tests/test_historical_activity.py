from datetime import date
import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('activity',Path(__file__).parents[1]/'extend_historical_activity.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Activity(unittest.TestCase):
    def test_expiry(self):
        self.assertTrue(m.recent(date(1854,7,1),date(1859,1,1)))
        self.assertFalse(m.recent(date(1854,7,1),date(1859,7,1)))
    def test_modern_three_year_window_and_leap_day(self):
        self.assertTrue(m.recent(date(2000,7,1),date(2003,1,1)))
        self.assertFalse(m.recent(date(2000,7,1),date(2003,7,1)))
        self.assertTrue(m.recent(date(2000,2,29),date(2003,2,27)))
        self.assertFalse(m.recent(date(2000,2,29),date(2003,2,28)))
    def test_carry_no_future(self):
        p={'a':dict(id='a',name='A')}
        h={'a':[dict(date='1858-07-01',rating=2500),dict(date='1860-07-01',rating=2700)]}
        self.assertEqual(m.carry(1859,[],h,p)[0]['elo'],2500)
        original=[dict(id='a',name='A',era='1859',elo=2600)]
        self.assertEqual(m.carry(1859,original,h,p)[0]['elo'],2500)
        self.assertFalse(m.carry(1866,[],h,p))
    def test_january_list_excludes_later_debut_and_january_games(self):
        p={'a':dict(id='a',name='A')}
        self.assertEqual(m.carry(1973,[],{'a':[dict(date='1973-03-01',rating=2700)]},p),[])
        h={'a':[dict(date='1972-08-27',rating=2800),dict(date='1973-01-01',rating=2850)]}
        self.assertEqual(m.carry(1973,[],h,p)[0]['elo'],2800)
if __name__=='__main__':unittest.main()
