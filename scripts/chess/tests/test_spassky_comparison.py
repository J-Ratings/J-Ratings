import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('comparison',Path(__file__).parents[1]/'compare_spassky.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Comparison(unittest.TestCase):
    def test_names(self):
        for name in ('Spassky, Boris V','Boris Spassky','Spasski, B'):self.assertTrue(m.is_spassky(name))
        self.assertFalse(m.is_spassky('Spasskaya, Irina'))
    def test_profile(self):
        row=dict(White='Spassky, Boris',Black='Other',Date='1960.??.??')
        report=m.profile([row,dict(row,White='Spassky, Boris V',Date='1961.01.01')])
        self.assertEqual(report['games'],2);self.assertEqual(len(report['subject_name_variants']),2)
        self.assertEqual(report['complete_date_percent'],50)
if __name__=='__main__':unittest.main()
