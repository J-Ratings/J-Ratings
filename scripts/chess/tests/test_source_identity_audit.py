import importlib.util
from pathlib import Path
import tempfile
import unittest

spec=importlib.util.spec_from_file_location('audit',Path(__file__).resolve().parents[1]/'09_audit_flagged_pgns.py')
audit=importlib.util.module_from_spec(spec);spec.loader.exec_module(audit)
spec2=importlib.util.spec_from_file_location('analysis',Path(__file__).resolve().parents[1]/'10_analyze_source_audit.py')
analysis=importlib.util.module_from_spec(spec2);spec2.loader.exec_module(analysis)


class Audit(unittest.TestCase):
    def test_duplicate_classification_requires_rounds_and_moves(self):
        row=dict(Round='1',Variant='Standard',FEN='',mainline_sha256='abc')
        self.assertEqual(analysis.classify_duplicates([row,row],2),'same_round_setup_and_moves')
        self.assertEqual(analysis.classify_duplicates([row,dict(row,Round='2')],2),'different_rounds')
        self.assertEqual(analysis.classify_duplicates([row,dict(row,mainline_sha256='different')],2),'mixed_or_conflicting_rounds_and_moves')
        self.assertEqual(analysis.classify_duplicates([row],2),'source_count_mismatch')
        self.assertEqual(analysis.classify_duplicates([dict(row,Round='')],1),'insufficient_round_or_moves')
        self.assertEqual(analysis.date_value('1985.??.??'),'1985-07-01')

    def test_mainline_comments_and_variations(self):
        a='1. e4 {clock} e5 (1... c5 (2. Nf3)) 2. Nf3 $1 Nc6 1-0'
        self.assertEqual(audit.mainline(a),['e4','e5','Nf3','Nc6'])
        self.assertEqual(audit.mainline('1.e4 e5; comment\n2.Nf3 Nc6 *'),audit.mainline(a))
        self.assertEqual(audit.mainline('1. e4! e5?! 2. 0-0-0+ O-O# *'),['e4','e5','O-O-O','O-O'])

    def test_targeted_records_preserve_raw_names_rounds_and_source_order(self):
        with tempfile.TemporaryDirectory() as temp:
            path=Path(temp)/'fixture.pgn'
            path.write_text('[Event "Skip"]\n[White "X"]\n\n1. d4 d5 *\n\n'
                '[Event "Target"]\n[White "A raw"]\n[Black "B raw"]\n[Round "3.2"]\n\n1. e4 e5 2. Nf3 Nc6 1-0\n',encoding='utf-8')
            rows=list(audit.records(path,{'Target'}))
            self.assertEqual(len(rows),1)
            self.assertEqual(rows[0]['source_game_number'],2)
            self.assertEqual(rows[0]['White'],'A raw')
            self.assertEqual(rows[0]['Round'],'3.2')
            self.assertEqual(rows[0]['mainline_plies'],4)
            self.assertEqual(len(rows[0]['mainline_sha256']),64)


if __name__=='__main__':unittest.main()
