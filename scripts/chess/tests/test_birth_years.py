import sys
from pathlib import Path
import unittest

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from export_birth_years import choose_birth


class BirthYears(unittest.TestCase):
    def test_matching_sources_and_missing_sources(self):
        self.assertEqual(choose_birth([1951,1951],1968,2010),1951)
        self.assertIsNone(choose_birth([],1968,2010))

    def test_conflicts_and_wrong_namesake_lifetimes_are_held(self):
        self.assertIsNone(choose_birth([1951,1952],1968,2010))
        self.assertIsNone(choose_birth([2002],1968,2010))
        self.assertIsNone(choose_birth([1800],1968,2010))


if __name__=='__main__':unittest.main()
