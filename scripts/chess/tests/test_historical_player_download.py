import importlib.util
from pathlib import Path
import unittest
spec=importlib.util.spec_from_file_location('players',Path(__file__).parents[1]/'download_historical_players.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
class Historical(unittest.TestCase):
    def test_filter(self):
        data=''.join('[Event "X"]\n[Date "'+date+'"]\n[White "A"]\n[Black "B"]\n[Result "1-0"]\n\n1.e4 1-0\n\n' for date in ['1859.??.??','1900.01.01','????.??.??']).encode()
        filtered,n,later,unknown=m.filter_historical(data)
        self.assertEqual((n,later,unknown),(1,1,1))
        self.assertIn(b'1859',filtered);self.assertNotIn(b'1900.',filtered)
    def test_catalogue(self):
        page='<tr><td><a href="players/Morphy.zip">Download</a></td><td>Paul Morphy, 211 games</td></tr><tr><a href="players/Carlsen.zip">Download</a></tr>'
        self.assertEqual([x['collection'] for x in m.collections(page)],['Morphy'])
if __name__=='__main__':unittest.main()
