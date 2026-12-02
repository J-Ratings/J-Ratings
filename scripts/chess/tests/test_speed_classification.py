import sys, unittest
from pathlib import Path
sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
from speed_classification import time_control_category, evidence

class SpeedClassification(unittest.TestCase):
    def test_pgn_seconds_and_boundaries(self):
        for tc,expected in [('180+2','Blitz'),('599','Blitz'),('600','Rapid'),('900+10','Rapid'),('1800','Rapid'),('1801','Classical'),('2700+30','Classical'),('40/7200:3600+30','Classical'),('?',''),('-',''),('45 mins',''),('0','')]:
            with self.subTest(tc=tc):self.assertEqual(time_control_category(tc),expected)
    def test_time_control_precedes_clocks(self):
        self.assertEqual(evidence({'TimeControl':'2700+30'},'1. e4 {[%clk 0:03:00]}')[0:2],('Classical',''))
    def test_exclusions(self):
        self.assertTrue(evidence({'Termination':'Unplayed','TimeControl':'2700+30'},'')[2])
        self.assertTrue(evidence({'BroadcastURL':'https://lichess.org/broadcast/event/armageddon/id'},'')[2])
    def test_missing_control_uses_opening_clocks(self):
        moves='e4 e5 Nf3 Nc6 Bb5 a6 Ba4 Nf6 O-O Be7'.split()
        text=' '.join((f'{i//2+1}. ' if i%2==0 else '')+move+' {[%clk 0:03:00]}' for i,move in enumerate(moves))
        self.assertEqual(evidence({},text)[0:2],('','Blitz'))
        self.assertEqual(evidence({},'1. e4 *')[0:2],('',''))
if __name__=='__main__':unittest.main()
