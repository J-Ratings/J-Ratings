"""Offline, disposable rollover rehearsal with the saved 14 December R outputs."""
from datetime import datetime
from pathlib import Path
import shutil
import tempfile

from monthly import catch_up, next_month
from run import BASE, DATA, ROOT, WORK, POOLS, SAVED, prepare, compare, digest, read, export


def main():
    assert next_month("2026-12")=="2027-01"
    trial = ROOT/BASE/"daily_trials"/SAVED
    saved = WORK/"calculate-4girpk5s"
    now = datetime(2027,1,2)
    with tempfile.TemporaryDirectory(dir=WORK) as folder:
        seed = Path(folder)/"seed"
        shutil.copytree(WORK/"seed",seed)
        def fetch(month,run):
            return trial/BASE/"source"/f"lichess_db_broadcast_{month}.pgn"

        def replay(run):
            for file in (saved/BASE/"Elo").iterdir():
                if file.is_file():
                    shutil.copyfile(file,run/BASE/"Elo"/file.name)

        def fail(*args):
            raise AssertionError("Unexpected calculation or download")

        assert catch_up(seed,now,prepare,fail,lambda *args:None) is None
        try:
            catch_up(seed,now,prepare,lambda run:None,fetch)
        except ValueError as exc:
            assert "did not advance" in str(exc)
        else:
            raise AssertionError("Accepted stale checkpoint")
        new = catch_up(seed,now,prepare,replay,fetch)
        assert catch_up(seed,now,prepare,fail,fail)==new
        compare(trial,new)
        summary = read(new/"baseline.json")
        assert sum(summary["pools"][p]["rows"]-read(seed/"baseline.json")["pools"][p]["rows"] for p in POOLS)==624
        assert digest(new/BASE/"Elo/checkpoint_latest_chess.rds")==digest(saved/BASE/"Elo/checkpoint_latest_chess.rds")
        january = Path(folder)/"january"
        shutil.copytree(new/BASE,january/BASE)
        summary["next"]="2027-01"
        export(january,new,summary)
        for pool in POOLS:
            assert read(january/DATA/pool/"players.json")==read(new/DATA/pool/"players.json")
        print("Monthly rehearsal passed. No real baseline changed.")


if __name__=="__main__":
    main()
