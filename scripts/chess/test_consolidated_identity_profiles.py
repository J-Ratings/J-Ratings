"""Safety boundaries for the broadened identity candidate generator."""
import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location('consolidated', Path(__file__).with_name('consolidate_identity_profiles.py'))
c = importlib.util.module_from_spec(spec)
spec.loader.exec_module(c)


class IdentityBoundaries(unittest.TestCase):
    def test_initials_are_candidates(self):
        self.assertEqual(c.relation('Fischer, R', 'Fischer, Robert James'), 'initial')
        self.assertEqual(c.relation('Botvinnik, M', 'Mikhail Botvinnik'), 'initial')

    def test_middle_name_expansion(self):
        self.assertEqual(c.relation('Spassky, Boris V', 'Spassky, Boris Vasily'), 'full_given_name')
        self.assertEqual(c.relation('Keres, Paul', 'Keres, Paul Petrovich'), 'full_given_name')

    def test_conflicting_patronymics(self):
        self.assertEqual(c.relation('Petrosian, Tigran V', 'Petrosian, Tigran L'), 'conflicting_middle_names')
        self.assertEqual(c.relation('Ivanov, Alexander Vladimir', 'Ivanov, Alexander Vasily'), 'conflicting_middle_names')

    def test_numeric_namesakes_preserved(self):
        self.assertIsNone(c.relation('Botvinnik, Mikhail2', 'Botvinnik, Mikhail'))

    def test_source_tags(self):
        self.assertEqual(c.relation('Botvinnik, Mikhail URS', 'Botvinnik, M'), 'initial')
        self.assertEqual(c.relation('Spassky, B.(wh)', 'Spassky, Boris V'), 'initial')

    def test_different_first_names_not_equal(self):
        self.assertIsNone(c.relation('Petrosian, Tigran', 'Petrosian, Arshak'))

    def test_no_elo_is_not_support(self):
        self.assertFalse(c.p.agreement({}, {})['supported'])
        self.assertFalse(c.p.agreement({'1960': [2600]*5}, {'1960': [2600]*5})['supported'])


if __name__ == '__main__':
    unittest.main()
