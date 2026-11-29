import importlib.util
from pathlib import Path
import unittest
import csv
import contextlib
import io
import sqlite3
import tempfile

spec = importlib.util.spec_from_file_location('resolver', Path(__file__).resolve().parents[1] / '07_resolve_identities.py')
resolver = importlib.util.module_from_spec(spec)
spec.loader.exec_module(resolver)


class Names(unittest.TestCase):
    def test_accents_order_and_country_suffix(self):
        self.assertEqual(resolver.token_key('Polgár, Judit'), resolver.token_key('Judit Polgar'))
        self.assertEqual(resolver.token_key('Anand, Viswanathan IND'), resolver.token_key('Viswanathan Anand'))
        self.assertEqual(resolver.token_key('Duda, Jan-Krzysztof'), resolver.token_key('Jan Krzysztof Duda'))
        self.assertEqual(resolver.token_key('LEE, MIN'), resolver.token_key('Lee, Min'))

    def test_full_names_do_not_expand_initials_or_missing_letters(self):
        self.assertFalse(resolver.full_name('Anand, V'))
        self.assertFalse(resolver.full_name('Polg\ufffdr, Sofia'))
        self.assertTrue(resolver.full_name('So, Wesley'))
        self.assertNotEqual(resolver.token_key('Anand, V'), resolver.token_key('Anand, Viswanathan'))

    def test_initial_order_is_explicit(self):
        self.assertEqual(resolver.family_initials('Anand, V'), ('anand', 'v'))
        self.assertEqual(resolver.family_initials('Duda J'), ('duda', 'j'))
        self.assertEqual(resolver.family_initials('V Anand'), ('anand', 'v'))
        self.assertEqual(resolver.family_initials('Sethuraman, SP'), ('sethuraman', 'sp'))
        self.assertIsNone(resolver.family_initials('Wei Yi'))
        self.assertIsNone(resolver.family_initials('Praggnanandhaa Rameshbabu'))

    def test_distinct_names_stay_distinct(self):
        self.assertNotEqual(resolver.token_key('Polgar, Judit'), resolver.token_key('Polgar, Susan'))
        self.assertNotEqual(resolver.token_key('Petrosian, Tigran V'), resolver.token_key('Petrosian, Tigran L'))


class Resolution(unittest.TestCase):
    def test_complete_offline_audit_guards(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            for part in ['Elo', 'reference/fide']:
                (root / part).mkdir(parents=True)
            db = sqlite3.connect(':memory:')
            db.row_factory = sqlite3.Row
            db.execute('CREATE TABLE players (id TEXT, name TEXT, federation TEXT, gender TEXT, birth INTEGER, tokens TEXT, family TEXT, initials TEXT)')
            officials = [('1','Alpha, Alice',1970),('2','Beta, Bob',1970),('3','Gamma, Gina',1970),
                ('4','Gamma, Gavin',1970),('5','Young, Yvonne',2010),('6','Delta, Dan',1970),('7','Epsilon, Eve',1970)]
            for fid, name, born in officials:
                family, given = name.split(',', 1)
                db.execute('INSERT INTO players VALUES (?,?,?,?,?,?,?,?)', (fid,name,'ENG','female',born,
                    resolver.token_key(name),resolver.normalized(family),''.join(t[0] for t in resolver.normalized(given).split())))
            names = ['Alpha, Alice','Alice Alpha','Alpha, A','Beta, Bob','Beta, B','Gamma, G',
                     'Young, Yvonne','Delta, Dan','Dan Delta','Epsilon, Eve','Eve Epsilon']
            resolver.write(root/'Elo/final_ratings_classical.csv',
                [dict(name=n,games=10,rating=2500,category='Classical') for n in names],['name','games','rating','category'])
            proof = []
            for name, fid in [('Alpha, Alice','1'),('Alpha, A','1'),('Alpha, A','2'),('Epsilon, Eve','7'),('Epsilon, Eve','9')]:
                proof.append(dict(name=name,fide_id=fid,observations=3,source_file='one.pgn'))
            resolver.write(root/'reference/fide/player_fide_evidence.csv',proof,['name','fide_id','observations','source_file'])
            resolver.write(root/'reference/fide/player_metadata.csv',[],['name'])
            games = []
            for name in names:
                for year in ['2000','2001']:
                    for day in ['01','02']:
                        games.append(dict(Date=f'{year}-01-{day}',White=name,Black='Other, Oscar',WhiteElo=2500,BlackElo=2500,Event='Fixture'))
            games.append(dict(Date='2001-03-01',White='Delta, Dan',Black='Dan Delta',WhiteElo=2500,BlackElo=2500,Event='Collision'))
            resolver.write(root/'Elo/game_history_classical.csv',games,['Date','White','Black','WhiteElo','BlackElo','Event'])
            original = resolver.BASE,resolver.OUT,resolver.INPUTS,resolver.official_index
            resolver.BASE, resolver.OUT, resolver.INPUTS, resolver.official_index = root,root/'audit',root/'Elo',lambda:(db,'fixture')
            try:
                with contextlib.redirect_stdout(io.StringIO()):
                    resolver.main()
                rows = {r['name']:r for r in resolver.read(root/'audit/resolved_identities.csv')}
                self.assertEqual(rows['Alice Alpha']['fide_id'],'1')
                self.assertEqual(rows['Beta, B']['fide_id'],'2')
                for name in ['Alpha, A','Gamma, G','Young, Yvonne','Delta, Dan','Dan Delta','Epsilon, Eve','Eve Epsilon']:
                    self.assertEqual(rows[name]['status'],'unresolved',name)
                self.assertIn('birth',rows['Young, Yvonne']['reason'])
                self.assertIn('opponents',rows['Dan Delta']['reason'])
                self.assertIn('canonical target',rows['Eve Epsilon']['reason'])
                self.assertEqual(len(list(resolver.read(root/'audit/opponent_conflicts.csv'))),1)
            finally:
                resolver.BASE,resolver.OUT,resolver.INPUTS,resolver.official_index = original


if __name__ == '__main__':
    unittest.main()
