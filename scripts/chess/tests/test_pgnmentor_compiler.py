import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('compile_import',Path(__file__).parents[1]/'compile_pgnmentor_import.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Names(unittest.TestCase):
    def test_full_given_extensions(self):
        self.assertTrue(m.names_match('Zukertort, Johannes Hermann','Zukertort, Johannes'))
        self.assertFalse(m.names_match('Zukertort, J','Zukertort, Johannes'))
        self.assertFalse(m.names_match('Schmidt, Hans','Schmidt, Heinrich'))
        self.assertFalse(m.names_match('Smith, John','Jones, John'))
if __name__=='__main__':unittest.main()
