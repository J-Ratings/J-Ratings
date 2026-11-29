import importlib.util
from pathlib import Path
import unittest

spec=importlib.util.spec_from_file_location('name_quality',Path(__file__).resolve().parents[1]/'investigate_name_quality.py')
q=importlib.util.module_from_spec(spec);spec.loader.exec_module(q)


class NameQuality(unittest.TestCase):
    def test_missing_characters_match_spelling_without_losing_letters(self):
        self.assertIsNotNone(q.pattern_for('Hrá?ek, Zbyn?k').fullmatch(q.folded('Hracek, Zbynek')))
        self.assertIsNone(q.pattern_for('Hrá?ek, Zbyn?k').fullmatch(q.folded('Hracek, Jan')))

    def test_multibyte_damage_can_be_one_or_two_letters(self):
        self.assertIsNotNone(q.pattern_for('Istr??escu, Andrei').fullmatch(q.folded('Istratescu, Andrei')))

    def test_digits_removed_only_as_trailing_name_markers(self):
        self.assertEqual(q.strip_markers('Sokolov, Andrei1'),'Sokolov, Andrei')
        self.assertEqual(q.strip_markers('Model 123'),'Model 123')

    def test_valid_diacritics_not_reported_as_damage(self):
        self.assertFalse(q.damaged('Hráček, Zbyněk'))
        self.assertTrue(q.damaged('Hrá?ek, Zbyn?k'))

    def test_long_rating_consensus_tolerates_single_annotation_outlier(self):
        a={str(1980+i):[2600]*3 for i in range(26)}
        b={str(1980+i):[2602]*3 for i in range(26)}
        b['1980']=[2735]*3
        self.assertTrue(q.rating_support(a,b)['supported'])
        self.assertFalse(q.rating_support(a,{year:[2400]*3 for year in a})['supported'])
        self.assertFalse(q.rating_support(dict(list(a.items())[:2]),dict(list(b.items())[:2]))['supported'])


if __name__=='__main__':unittest.main()
