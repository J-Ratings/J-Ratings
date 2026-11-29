import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('expand',Path(__file__).parents[1]/'14_expand_registry.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Forms(unittest.TestCase):
    def test_reversible_names(self):
        self.assertTrue(m.forms('Carlsen, Magnus') & m.forms('Magnus Carlsen'))
        self.assertTrue(m.forms('Kozak, Adam') & m.forms('Kozak Adam (HUN)'))
        self.assertFalse(m.forms('Schmidt, Gerhard1'))
        self.assertFalse(m.forms('Chaud� de Silans, Chantal'))
        self.assertFalse(m.forms('Anand V'))
        self.assertFalse(m.forms('Wei Yi') & m.forms('Yi Wei'))
if __name__=='__main__':unittest.main()
