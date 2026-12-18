"""Verified official month input and isolated compact checkpoint promotion."""
import csv
from datetime import datetime, timedelta
import gzip
import json
from pathlib import Path
import re
import shutil
import sys
import tempfile

import requests

from update import BASE, DATA, POOLS, WORK, digest, excluded, export, player_state, read, rows, write

URL = "https://database.lichess.org/broadcast/"


def next_month(month):
    return (datetime.strptime(month,"%Y-%m")+timedelta(days=32)).strftime("%Y-%m")


def download_month(month, folder, get=requests.get):
    name = f"lichess_db_broadcast_{month}.pgn"
    response = get(URL+"sha256sums.txt", timeout=30)
    response.raise_for_status()
    checks = dict((filename,sha) for sha,filename in re.findall(
        r"(?m)^([0-9a-f]{64})[ \t]+\*?(lichess_db_broadcast_\d{4}-\d\d\.pgn\.zst)\s*$",response.text))
    if not checks:
        raise ValueError("Invalid Lichess checksum list")
    compressed = folder/(name+".zst")
    if compressed.name not in checks:
        print("Awaiting official",month,"archive. Confirmed checkpoint unchanged.")
        return None
    sys.path.append(str(WORK/"packages"))
    import zstandard
    with get(URL+compressed.name,stream=True,timeout=90) as result:
        result.raise_for_status()
        with compressed.open("xb") as f:
            for block in result.iter_content(1024*1024):
                f.write(block)
    if digest(compressed)!=checks[compressed.name]:
        raise ValueError("Official PGN checksum mismatch")
    with compressed.open("rb") as source, (folder/name).open("xb") as target:
        zstandard.ZstdDecompressor().copy_stream(source,target)
    return folder/name


def promote(run, seed, summary, dest):
    """Stage the new seed in a private directory. The caller commits it by rename."""
    month = summary["next"]
    name = f"lichess_db_broadcast_{month}.pgn"
    stage = run/BASE
    elo = stage/"Elo"
    with (elo/"processed_source_manifest.csv").open(encoding="utf-8-sig",newline="") as f:
        names = [r["SourceFile"] for r in csv.DictReader(f)]
    checkpoint = Path("Elo/checkpoint_latest_chess.rds")
    if names.count(name)!=1 or digest(stage/checkpoint)==digest(seed/BASE/checkpoint):
        raise ValueError("Calculation did not advance the checkpoint")
    with (stage/"source"/name).open("rb") as f:
        ids = {line.strip().split(b"/")[-1] for line in f if line.startswith(b'[GameURL "')}
    if not ids:
        raise ValueError("Empty official archive")
    export(run,seed,summary)
    if (seed/DATA).exists():
        shutil.copytree(seed/DATA,dest/DATA)
    shutil.copytree(run/DATA,dest/DATA,dirs_exist_ok=True)
    target = dest/BASE
    for pattern in ("Elo/checkpoint_latest_chess.rds","Elo/processed_source_manifest.csv",
                    "Elo/final_ratings_*.csv","cache/*.csv","reference/*/*.csv",
                    "reference/identity_resolution/active_policy.json"):
        for source in stage.glob(pattern):
            out = target/source.relative_to(stage)
            out.parent.mkdir(parents=True,exist_ok=True)
            shutil.copyfile(source,out)
    (target/"source").mkdir()
    (target/"source"/name).write_bytes(b"".join(b'[GameURL "/'+i+b'\n' for i in sorted(ids)))
    new = {"month":month,"pools":{},"parent":digest(seed/"baseline.json"),
           "official_pgn_sha256":digest(stage/"source"/name)}
    total = 0
    for pool in POOLS:
        players = dest/DATA/pool/"players.json"
        visible = {p["name"]:p for p in read(players)}
        peaks,hidden = player_state(seed,pool,visible)
        history = Path(f"Elo/game_history_{pool}.csv")
        with (stage/history).open("rb") as f:
            (target/history).write_bytes(f.readline())
        n = summary["pools"][pool]["rows"]
        for row in rows(stage/history):
            n += 1
            total += 1
            if any(excluded(p) for p in row[3:5]):
                continue
            for i,player in enumerate(row[3:5]):
                if player in visible:
                    for old in hidden.pop(player,[]):
                        after = float(old[8 if old[3]==player else 9])
                        peaks[player] = max(peaks.get(player,0),after)
                    peaks[player] = max(peaks.get(player,0),float(row[8+i]))
                elif player!="NN":
                    hidden.setdefault(player,[]).append(row)
        for player,p in visible.items():
            if round(peaks[player])!=p["peak"]:
                raise ValueError(f"Peak mismatch in {pool}: {player}")
        with gzip.open(dest/f"{pool}.json.gz","wt",encoding="utf8",compresslevel=3) as f:
            json.dump([peaks,hidden],f,ensure_ascii=False,separators=(",",":"))
        new["pools"][pool] = {"players":digest(players),"rows":n}
    if not total:
        raise ValueError("No rated games in official archive")
    write(dest/"baseline.json",new)


def catch_up(seed, now, prepare, calculate, fetch=download_month):
    """Only advance completed months, in order. Never replace a known-good seed."""
    cutoff = now.strftime("%Y-%m")
    root = seed.parent/"monthly"/digest(seed/"baseline.json")
    root.mkdir(parents=True,exist_ok=True)
    summary = read(seed/"baseline.json")
    if summary["month"]>=cutoff:
        raise ValueError("Confirmed seed must precede current month")
    while next_month(summary["month"]) < cutoff:
        month = next_month(summary["month"])
        dest = root/month
        if not dest.exists():
            print("Checking official archive for",month,flush=True)
            with tempfile.TemporaryDirectory(dir=root) as tmp:
                run = Path(tmp)
                official = fetch(month,run)
                if official is None:
                    return None
                shutil.copytree(seed/BASE,run/BASE)
                date = datetime.strptime(month,"%Y-%m")
                prepare(run,date,run/"unused",summary,official=official)
                calculate(run)
                staged = run/"next-seed"
                promote(run,seed,summary,staged)
                staged.rename(dest)
        summary = read(dest/"baseline.json")
        if summary["month"]!=month or summary["parent"]!=digest(seed/"baseline.json"):
            raise ValueError("Monthly seed chain mismatch")
        seed = dest
    print("Confirmed through",summary["month"],flush=True)
    return seed
