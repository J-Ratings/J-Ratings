import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('names',Path(__file__).parents[1]/'compare_player_names.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Names(unittest.TestCase):
    def test_candidates(self):
        self.assertTrue(m.candidate('Fischer R','Fischer'))
        self.assertTrue(m.candidate('Fischer, Robert J','Fischer'))
        self.assertFalse(m.candidate('Fischer, Ralf','Fischer'))
        self.assertTrue(m.candidate('Botvinnik, Mikhail URS','Botvinnik'))
        self.assertFalse(m.candidate('Botvinnik, Ilia','Botvinnik'))
    def test_metrics(self):
        rows=[dict(White='Spassky, Boris V.',Black='Other'),dict(White='Spassky, Boris V',Black='Other'),dict(White='Spassky,B',Black='Other')]
        result=m.stats(rows,'Spassky')
        self.assertEqual(result['raw_name_variants'],3)
        self.assertEqual(result['format_normalized_variants'],2)
if __name__=='__main__':unittest.main()
