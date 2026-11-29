import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location('historical', Path(__file__).with_name('build_historical_identity_draft.py'))
h = importlib.util.module_from_spec(spec)
spec.loader.exec_module(h)


class HistoricalCareerRules(unittest.TestCase):
    def test_fischer_career(self):
        self.assertTrue(h.career_fits(['1956-07-01', '1971-07-01'], ['1956-07-01', '1972-08-27']))

    def test_botvinnik_career(self):
        self.assertTrue(h.career_fits(['1926-07-01', '1969-07-01'], ['1926-11-06', '1969-07-01']))

    def test_late_namesake_not_attached(self):
        self.assertFalse(h.career_fits(['1997-07-01', '1998-11-08'], ['1926-11-06', '1969-07-01']))

    def test_brief_overlap_insufficient(self):
        self.assertFalse(h.career_fits(['1968-01-01', '1970-01-01'], ['1926-01-01', '1969-01-01']))

    def test_modern_only_profiles_need_other_evidence(self):
        self.assertFalse(h.career_fits(['1980-01-01', '1990-01-01'], ['1975-01-01', '2000-01-01']))


if __name__ == '__main__':
    unittest.main()
