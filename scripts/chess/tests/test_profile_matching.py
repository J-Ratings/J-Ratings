import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('profiles',Path(__file__).parents[1]/'12_match_identity_profiles.py')
p=importlib.util.module_from_spec(spec)
spec.loader.exec_module(p)

class Profiles(unittest.TestCase):
    def test_thresholds(self):
        a={str(y):[2700]*3 for y in range(2000,2003)}
        self.assertTrue(p.agreement(a,{y:[2730]*3 for y in a})['supported'])
        self.assertFalse(p.agreement(a,{'2000':[2700]*3})['supported'])
        self.assertFalse(p.agreement(a,{y:[2850]*3 for y in a})['supported'])
        self.assertFalse(p.agreement(a,{y:[2700]*2 for y in a})['supported'])

if __name__=='__main__': unittest.main()
