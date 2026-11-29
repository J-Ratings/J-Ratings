import sys
from pathlib import Path
import unittest
import json
import tempfile

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from export_birth_years import choose_birth, apply_reviewed_genders


class BirthYears(unittest.TestCase):
    def test_reviewed_gender_fills_only_missing_fields_and_survives_reexport(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder=Path(tmp)
            rows=[dict(name='Known',gender='female',rating=2500,flag='gb'),
                  dict(name='Missing',gender='',rating=2600,flag='us')]
            (folder/'players.json').write_text(json.dumps(rows),encoding='utf-8')
            reviewed={name:dict(gender='male',source='https://example.org/biography')
                      for name in ('Known','Missing')}
            self.assertEqual(apply_reviewed_genders(folder,reviewed),1)
            result=json.loads((folder/'players.json').read_text(encoding='utf-8'))
            self.assertEqual(result[0],rows[0])
            self.assertEqual(result[1]['gender'],'male')
            self.assertEqual(result[1]['rating'],2600)
            self.assertEqual(result[1]['flag'],'us')
            self.assertEqual(apply_reviewed_genders(folder,reviewed),0)

    def test_matching_sources_and_missing_sources(self):
        self.assertEqual(choose_birth([1951,1951],1968,2010),1951)
        self.assertIsNone(choose_birth([],1968,2010))

    def test_conflicts_and_wrong_namesake_lifetimes_are_held(self):
        self.assertIsNone(choose_birth([1951,1952],1968,2010))
        self.assertIsNone(choose_birth([2002],1968,2010))
        self.assertIsNone(choose_birth([1800],1968,2010))


if __name__=='__main__':unittest.main()
