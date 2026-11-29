import importlib.util
import io
from pathlib import Path
import unittest
import zipfile
spec=importlib.util.spec_from_file_location('download',Path(__file__).parents[1]/'download_pgnmentor.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
PGN=b'[Event "London"]\n[White "A"]\n[Black "B"]\n[Result "1-0"]\n\n1. e4 e5 1-0\n'
class Downloader(unittest.TestCase):
    def test_selection(self):
        html=''.join(f'<a href="{u}">Download</a>' for u in ['events/London1851.pgn','events/London1851.pgn','events/Hastings1949.pgn','events/Event1950.pgn','players/Morphy.pgn','https://other.test/events/Paris1867.pgn','events/Test1949-1950.pgn'])
        self.assertEqual(m.event_urls(html),['https://www.pgnmentor.com/events/Hastings1949.pgn','https://www.pgnmentor.com/events/London1851.pgn'])
    def test_payload(self):
        self.assertEqual(m.pgn_payload(PGN),PGN)
        data=io.BytesIO()
        with zipfile.ZipFile(data,'w') as z:z.writestr('../../game.pgn',PGN)
        self.assertEqual(m.pgn_payload(data.getvalue()),PGN)
        with self.assertRaises(ValueError):m.pgn_payload(b'<html>Error</html>')
if __name__=='__main__':unittest.main()
