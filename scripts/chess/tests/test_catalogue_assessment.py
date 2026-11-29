import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('coverage',Path(__file__).parents[1]/'assess_pgnmentor_coverage.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Coverage(unittest.TestCase):
    def test_catalogue(self):
        rows=m.catalogue('<tr><td><a href="players/Spassky.zip">Download</a></td><td>Boris Spassky, 2,231 games</td></tr>')
        self.assertEqual(rows[0]['listed_games'],2231);self.assertEqual(rows[0]['name'],'Boris Spassky')
    def test_fingerprint(self):
        h=dict(White='A, Alice',Black='B, Bob',Date='1950.01.01',Result='1-0')
        moves=' '.join(['e4','e5']*12)
        self.assertEqual(m.fingerprint(h,moves),m.fingerprint(dict(h,White='A,Alice'),moves))
        self.assertNotEqual(m.name_key('Schmidt, Gerhard1'),m.name_key('Schmidt, Gerhard'))
        self.assertNotEqual(m.fingerprint(h,moves),m.fingerprint(dict(h,Result='0-1'),moves))
        self.assertIsNone(m.fingerprint(h,'e4 e5'))
if __name__=='__main__':unittest.main()
