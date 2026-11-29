import sys
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
import historical_player_metadata as h


class AtomicWrite(unittest.TestCase):
    def test_binary_compaction_write_is_atomic_and_retried(self):
        with tempfile.TemporaryDirectory() as folder:
            path=Path(folder)/'game.json';path.write_bytes(b'original')
            replace=Path.replace;calls=[]
            def locked(part,target):
                calls.append(part)
                self.assertEqual(path.read_bytes(),b'original')
                if len(calls)==1:raise OSError(22,'Invalid argument')
                return replace(part,target)
            with patch.object(Path,'replace',locked),patch.object(h.time,'sleep'):
                h.write_bytes(path,b'new complete game data')
            self.assertEqual(path.read_bytes(),b'new complete game data')

    def test_invalid_argument_during_open_is_retried(self):
        with tempfile.TemporaryDirectory() as folder:
            path=Path(folder)/'data.json';write_text=Path.write_text;calls=[]
            def unavailable(part,*args,**kwargs):
                calls.append(part)
                if len(calls)==1:raise OSError(22,'Invalid argument')
                return write_text(part,*args,**kwargs)
            with patch.object(Path,'write_text',unavailable),patch.object(h.time,'sleep'):
                h.write(path,dict(new=True))
            self.assertEqual(h.read(path),dict(new=True))

    def test_transient_windows_lock_retried(self):
        with tempfile.TemporaryDirectory() as folder:
            path=Path(folder)/'data.json';path.write_text('{"old":true}')
            replace=Path.replace;calls=[]
            def locked(part,target):
                calls.append(part)
                if len(calls)<3:raise PermissionError('sharing violation')
                return replace(part,target)
            with patch.object(Path,'replace',locked),patch.object(h.time,'sleep') as sleep:
                h.write(path,dict(new=True))
                self.assertEqual(sleep.call_count,2)
            self.assertEqual(h.read(path),dict(new=True))

    def test_persistent_lock_preserves_original_file(self):
        with tempfile.TemporaryDirectory() as folder:
            path=Path(folder)/'data.json';path.write_text('{"old":true}')
            with patch.object(Path,'replace',side_effect=PermissionError('locked')),patch.object(h.time,'sleep'):
                with self.assertRaises(PermissionError):h.write(path,dict(new=True))
            self.assertEqual(h.read(path),dict(old=True))


if __name__=='__main__':unittest.main()
