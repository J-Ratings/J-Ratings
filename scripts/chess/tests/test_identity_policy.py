import importlib.util
from pathlib import Path
import unittest
import json
import tempfile
import contextlib
import io

ROOT = Path(__file__).resolve().parents[3]
spec = importlib.util.spec_from_file_location('policy',ROOT/'scripts/chess/08_freeze_identity_policy.py')
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)


class Policy(unittest.TestCase):
    def test_valid_alias_and_metadata(self):
        rows=[dict(name='Anand, V',canonical_name='Anand, Viswanathan',fide_id='5000017',status='accepted_proposal',source_ids='')]
        meta=[dict(name='Anand, V',canonical_name='Anand, Viswanathan',fide_id='5000017',gender='male',federation='IND',flag='in')]
        p=module.build_policy(rows,meta)
        self.assertEqual(len(p['policy_id']),64)
        self.assertEqual(p['identities'][0]['canonical_name'],'Anand, Viswanathan')

    def test_unresolved_target_and_inconsistent_metadata_blocked(self):
        rows=[dict(name='A',canonical_name='B',fide_id='1',status='accepted_proposal',source_ids=''),
              dict(name='B',canonical_name='',fide_id='',status='unresolved',source_ids='')]
        meta=[dict(name='A',canonical_name='B',fide_id='1',gender='')]
        with self.assertRaises(ValueError):module.build_policy(rows,meta)
        with self.assertRaises(ValueError):module.build_policy(rows[:1],[dict(meta[0],fide_id='2')])

    def test_metadata_follows_alias_and_canonical_name(self):
        spec=importlib.util.spec_from_file_location('metadata',ROOT/'scripts/chess/05_fide_metadata.py')
        metadata=importlib.util.module_from_spec(spec);spec.loader.exec_module(metadata)
        with tempfile.TemporaryDirectory() as temp:
            metadata.ROOT=Path(temp);metadata.BASE=Path(temp)/'Chess/pipeline_data'
            metadata.REFERENCE=metadata.BASE/'reference/fide'
            active=metadata.BASE/'reference/identity_resolution/active_policy.json'
            active.parent.mkdir(parents=True)
            row=dict(name='Anand, V',canonical_name='Anand, Viswanathan',fide_id='5000017',gender='male',federation='IND',flag='in')
            active.write_text(json.dumps(dict(identities=[row])),encoding='utf-8')
            site=Path(temp)/'Chess/data/classical';site.mkdir(parents=True)
            (site/'players.json').write_text(json.dumps([dict(name=n) for n in ['Anand, V','Anand, Viswanathan','Unknown']]))
            (site/'meta.json').write_text('{}')
            with contextlib.redirect_stdout(io.StringIO()):metadata.enrich_website()
            players=json.loads((site/'players.json').read_text())
            self.assertEqual(players[0]['fide_id'],players[1]['fide_id'])
            self.assertEqual(players[1]['gender'],'male')
            self.assertEqual(players[2]['gender'],'')


if __name__=='__main__':unittest.main()
