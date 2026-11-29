import sys
from pathlib import Path
import unittest

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from compact_website_data import compact_row


class CompactWebsiteData(unittest.TestCase):
    def test_game_display_and_rating_values_preserved(self):
        row=dict(seq=5,era='1900',season=1900,date='1900-01-01',white='A',black='B',whiteElo=2500,
                 blackElo=2400,result='1-0',delta='5',new=2505,event='Event',tournament='Event')
        compact=compact_row(row,'games')
        for key in ('date','white','black','whiteElo','blackElo','result','delta','event'):
            self.assertEqual(compact[key],row[key])
        self.assertEqual(row['seq'],5)

    def test_distinct_event_fallback_is_kept(self):
        row=dict(date='1900-01-01',rating=2500,tournament='Event')
        self.assertEqual(compact_row(row,'history'),row)


if __name__=='__main__':unittest.main()
