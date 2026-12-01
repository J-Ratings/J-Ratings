"""Opening clocks: strict units, complete first five moves, and safe fallback."""
import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('opening_clocks',Path(__file__).resolve().parents[1]/'opening_clock_categories.py')
c=importlib.util.module_from_spec(spec);spec.loader.exec_module(c)
MOVES='e4 e5 Nf3 Nc6 Bb5 a6 Ba4 Nf6 O-O Be7'.split()
def pgn(values):
 return ' '.join((f'{i//2+1}. ' if i%2==0 else '')+san+' {[%clk '+values[i]+']}' for i,san in enumerate(MOVES))+' *'
class OpeningClocks(unittest.TestCase):
 def test_units_and_boundaries(self):
  for value,expected in [('0:02:00','Blitz'),('0:09:59','Blitz'),('0:10:00','Rapid'),('0:30:00','Rapid'),('0:30:01','Classical'),('1:30:00','Classical'),('0:03:00.5','Blitz'),('0:01:59',''),('180',''),('03:00',''),('0:60:00','')]:
   with self.subTest(value=value):self.assertEqual(c.classify({},pgn([value]*10))[0],expected)
 def test_missing_mixed_late_and_setup(self):
  self.assertFalse(c.classify({},pgn(['0:03:00']*9+['0:15:00']))[0])
  self.assertFalse(c.classify({},pgn(['0:03:00']*10).replace('{[%clk 0:03:00]}','',1))[0])
  self.assertFalse(c.classify({},'21. '+pgn(['0:03:00']*10))[0])
  self.assertFalse(c.classify({'SetUp':'1'},pgn(['0:03:00']*10))[0])
 def test_variation_clocks_do_not_count(self):
  text=pgn(['0:03:00']*10).replace('2. Nf3','(1... c5 {[%clk 1:30:00]}) 2. Nf3')
  self.assertEqual(c.classify({},text)[0],'Blitz')
if __name__=='__main__':unittest.main()
