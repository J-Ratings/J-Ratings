"""Four-game regression against the first rated game per pool in December."""
import csv
from datetime import datetime, timezone
from pathlib import Path
import os
import re
import shutil
import subprocess
import tempfile

from run import BASE, ROOT, POOLS, SAVED, WORK, daily_trial, prepare, read, export


def main():
    run=Path(tempfile.mkdtemp(dir=WORK,prefix="sample-"))
    print(run,flush=True)
    seed=WORK/"seed"
    shutil.copytree(seed/BASE,run/BASE)
    summary=read(seed/"baseline.json")
    trial=ROOT/BASE/"daily_trials"/SAVED
    pgn=prepare(run,datetime(2026,12,14,tzinfo=timezone.utc),trial/"raw",summary)
    games=re.split(rb'(?m)(?=^\[Event ")',pgn.read_bytes())
    expected={}
    selected=[]
    for pool in POOLS:
        path=BASE/f"Elo/game_history_{pool}.csv"
        with (trial/path).open("rb") as f:
            f.seek((ROOT/path).stat().st_size)
            record=next(csv.reader([f.readline().decode("utf8")]))
        selected.append(games[int(record[-1].split(":")[-1])])
        expected[path]=record[:-1]  # Record IDs differ in the four-game excerpt.
    pgn.write_bytes(b"".join(selected))
    env=os.environ.copy()
    if os.name=="nt":
        env.update(LC_ALL="English_United Kingdom.utf8",LANG="en")
    with (run/"sample.log").open("w") as log:
        subprocess.run([daily_trial.R,"--vanilla","scripts/chess/01_calculate_elo.R"],
                       cwd=run,env=env,timeout=54,stdout=log,stderr=subprocess.STDOUT,check=True)
    for path,record in expected.items():
        with (run/path).open(encoding="utf8",newline="") as f:
            reader=csv.reader(f)
            next(reader)
            actual,=reader
            if actual[:-1]!=record:
                raise ValueError((path,[(a,b) for a,b in zip(record,actual) if a!=b]))
    print("All four Elo calculations match.")
    export(run,seed,summary)


if __name__=="__main__":
    main()
