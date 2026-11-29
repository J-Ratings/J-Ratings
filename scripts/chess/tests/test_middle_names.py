import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('middle',Path(__file__).parents[1]/'audit_middle_names.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class MiddleNames(unittest.TestCase):
    def test_parts(self):
        self.assertIn(('spassky','boris',('v',)),m.parts('Spassky, Boris V.'))
        self.assertIn(('spassky','boris',('vasily',)),m.parts('Spassky, Boris Vasily'))
        self.assertIn(('spassky','boris',()),m.parts('Spassky, Boris URS'))
        self.assertFalse(m.parts('Spassky, B.'))
        self.assertFalse(m.parts('Smith, John1'))
    def test_namesakes(self):
        self.assertTrue(m.compatible(('v',),('vasily',)))
        self.assertTrue(m.compatible((),('vasily',)))
        self.assertFalse(m.compatible(('v',),('l',)))
        self.assertFalse(m.compatible(('vladimir',),('vasily',)))
if __name__=='__main__':unittest.main()
