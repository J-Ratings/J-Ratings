import importlib.util
from pathlib import Path
import unittest

spec=importlib.util.spec_from_file_location('authority',Path(__file__).resolve().parents[1]/'build_authority_identity_draft.py')
a=importlib.util.module_from_spec(spec);spec.loader.exec_module(a)


class AuthorityIdentity(unittest.TestCase):
    def test_whitespace_and_name_order_normalised(self):
        self.assertEqual(a.name_key('Nimzowitsch, Aaron '),a.name_key('Aaron Nimzowitsch'))

    def test_given_names_not_globally_equated(self):
        self.assertNotEqual(a.name_key('Steinitz, William'),a.name_key('Steinitz, Wilhelm'))

    def test_numeric_namesakes_and_consultation_players_not_matched(self):
        self.assertIsNone(a.name_key('Botvinnik, Mikhail2'))
        self.assertIsNone(a.name_key('Steinitz/Blackburne'))

    def test_preferred_birth_statement_used(self):
        item=dict(claims=dict(P569=[dict(rank=rank,mainsnak=dict(datavalue=dict(value=dict(time=f'+{year}-01-01T00:00:00Z')))) for rank,year in [('normal',1837),('preferred',1836)]]))
        self.assertEqual(a.preferred_years(item,'P569'),{1836})
        self.assertTrue(a.career_valid(1882,1899,item))
        self.assertFalse(a.career_valid(1830,1899,item))


if __name__=='__main__':unittest.main()
