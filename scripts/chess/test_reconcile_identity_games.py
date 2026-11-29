import importlib.util
from pathlib import Path
import unittest

spec = importlib.util.spec_from_file_location('reconcile', Path(__file__).with_name('reconcile_identity_games.py'))
r = importlib.util.module_from_spec(spec)
spec.loader.exec_module(r)


def record(number, source='Ajedrez Data - OTB.pgn'):
    return dict(CleanupInputRow=str(number), EvidenceLookupGroup=str(number), SourceFile=source)


def evidence(number, trajectory='a', round_number='1', legal=True, plies=40):
    return dict(EvidenceLookupGroup=str(number), EvidenceRound=round_number,
                _proof=dict(legal=legal, hash=trajectory, plies=plies))


class DuplicateReconciliation(unittest.TestCase):
    def test_prefers_mentor_even_with_later_input_row(self):
        status, _, removed = r.decide([record(1), record(2,'pgnmentor__test.pgn')], [evidence(1), evidence(2)])
        self.assertEqual(status, 'PASS')
        self.assertEqual([(x['CleanupInputRow'], x['EvidenceKeptRow']) for x in removed], [('1','2')])

    def test_removes_copy_among_other_distinct_games(self):
        _, _, removed = r.decide([record(1), record(2), record(3)], [evidence(1), evidence(2), evidence(3,'b')])
        self.assertEqual([x['CleanupInputRow'] for x in removed], ['2'])

    def test_conflicting_rounds_preserved(self):
        _, _, removed = r.decide([record(1),record(2)], [evidence(1),evidence(2,round_number='2')])
        self.assertEqual(removed, [])

    def test_unknown_round_not_guessed_between_distinct_rounds(self):
        status, _, removed = r.decide([record(1),record(2),record(3)],
                                      [evidence(1),evidence(2,round_number='2'),evidence(3,round_number='')])
        self.assertEqual(status,'PASS_WITH_RETAINED_RECORDS')
        self.assertEqual(removed, [])

    def test_source_subset_not_assigned_arbitrarily(self):
        status, _, removed = r.decide([record(1),record(2)], [evidence(1),evidence(1,'b'),evidence(2)])
        self.assertEqual(status,'PASS_WITH_RETAINED_RECORDS')
        self.assertEqual(removed, [])

    def test_missing_or_illegal_support_blocks_group(self):
        for source in ([],[evidence(1,legal=False)]):
            self.assertEqual(r.decide([record(1)],source)[0],'NEEDS_CHECKS')

    def test_short_identical_openings_not_deduplicated(self):
        self.assertEqual(r.decide([record(1),record(2)],[evidence(1,plies=10),evidence(2,plies=10)])[2],[])

    def test_legal_move_replay(self):
        result=r.b.replay(dict(EvidenceVariant='Standard',EvidenceFEN='',EvidenceSetup='',
                              EvidenceMoves='e4 e5 Nf3 Nc6 Bb5 a6 Ba4 Nf6 O-O Be7 Re1 b5 Bb3 d6 c3 O-O h3 Nb8 d4 Nbd7'))
        self.assertTrue(result['legal'])
        self.assertEqual(result['plies'],20)


if __name__ == '__main__':
    unittest.main()
