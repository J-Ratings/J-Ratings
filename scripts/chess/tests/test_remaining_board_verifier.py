import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location('verify', Path(__file__).parents[1] / '11_verify_remaining_games.py')
v = importlib.util.module_from_spec(spec)
spec.loader.exec_module(v)

class Verification(unittest.TestCase):
    def test_legal_replay(self):
        self.assertTrue(v.replay({'EvidenceMoves':'e4 e5 Nf3 Nc6'})['legal'])
        self.assertFalse(v.replay({'EvidenceMoves':'e4 e4'})['legal'])
        self.assertFalse(v.replay({'EvidenceMoves':'e4', 'EvidenceSetup':'1'})['legal'])

    def test_decisions(self):
        records=[dict(EvidenceLookupGroup='a',CleanupInputRow='1'),dict(EvidenceLookupGroup='b',CleanupInputRow='2')]
        def source(key,hash,round='1',legal=True):
            return dict(EvidenceLookupGroup=key,EvidenceRound=round,_proof=dict(legal=legal,hash=hash,plies=30))
        sources=[source('a','x','?'),source('b','x')]
        status,_,removed=v.decide(records,sources)
        self.assertEqual(status,'verified_duplicate')
        self.assertEqual(removed[0]['EvidenceKeptRow'],'2')
        self.assertEqual(v.decide(records,[source('a','x'),source('b','y')])[0],'retained_distinct_legal_records')
        self.assertEqual(v.decide(records,[source('a','x','1'),source('b','x','2')])[0],'retained_distinct_legal_records')
        ambiguous=[source(k,h) for k in ('a','b') for h in ('x','y')]
        self.assertEqual(v.decide(records,ambiguous)[0],'retained_ambiguous_source_subset')
        self.assertEqual(v.decide(records,[])[0],'NEEDS_CHECKS')
        self.assertEqual(v.decide(records,[source('a','x',legal=False),source('b','y')])[0],'NEEDS_CHECKS')

if __name__=='__main__': unittest.main()
