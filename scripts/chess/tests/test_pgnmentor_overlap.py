import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('audit',Path(__file__).parents[1]/'audit_pgnmentor_import.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Overlap(unittest.TestCase):
    def test_conservative_match(self):
        a=dict(Date='1851.??.??',Round='?',Result='1-0',plies=40,move_hash='x',FEN='')
        b=dict(a,Date='1851.05.26',Round='1')
        self.assertTrue(m.equivalent(a,b))
        for delta in [dict(Date='1852.05.26'),dict(Result='0-1'),dict(plies=4),dict(FEN='other')]:
            self.assertFalse(m.equivalent(a,dict(b,**delta)))
        self.assertFalse(m.equivalent(dict(a,Round='2'),b))
if __name__=='__main__':unittest.main()
