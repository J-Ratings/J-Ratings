"""Create or restore a private starting checkpoint. No network access."""
from pathlib import Path
import re
import subprocess
import sys
import tempfile
from zipfile import ZipFile, ZIP_DEFLATED

from update import WORK, BASE, POOLS, DATA, ROOT, read, digest

HERE = Path(__file__).resolve().parent
BUNDLE = HERE/"chess-seed.enc"


def validate(seed):
    info = read(seed/"baseline.json")
    month = info["month"]
    if not re.fullmatch(r"\d{4}-(0[1-9]|1[0-2])",month):
        raise ValueError("Invalid seed month")
    required = {"baseline.json", *(pool+".json.gz" for pool in POOLS)}
    names = ["reference/fide/player_metadata.csv","reference/identity_resolution/active_policy.json",
             "Elo/checkpoint_latest_chess.rds","Elo/processed_source_manifest.csv",
             "cache/alias_map_cache.csv","cache/broadcast_schedule_dates.csv",
             "cache/broadcast_tc_cache.csv",f"source/lichess_db_broadcast_{month}.pgn"]
    for pool in POOLS:
        if digest(ROOT/DATA/pool/"players.json")!=info["pools"][pool]["players"]:
            raise ValueError(f"Unmatched {pool} website baseline")
        names.extend([f"Elo/final_ratings_{pool}.csv",f"Elo/game_history_{pool}.csv"])
    required.update((BASE/n).as_posix() for n in names)
    for key in required:
        path = seed/key
        if not path.is_file() or not path.stat().st_size or not path.resolve().is_relative_to(seed.resolve()):
            raise ValueError(f"Missing or invalid seed input: {key}")
    return sorted(required)


def crypt(mode,source,target):
    subprocess.run(["node",HERE/"seal.cjs",mode,source,target],check=True)


def restore(bundle,seed):
    if seed.exists():
        raise FileExistsError("Refusing to overwrite an existing seed")
    with tempfile.TemporaryDirectory(dir=seed.parent) as tmp:
        archive = Path(tmp)/"seed.zip"
        crypt("restore",bundle,archive)
        stage = Path(tmp)/"restored"
        with ZipFile(archive) as z:
            for name in z.namelist():
                if not re.fullmatch(r"[a-zA-Z0-9_./-]+",name) or ".." in name or name.startswith("/"):
                    raise ValueError("Unexpected checkpoint path")
            z.extractall(stage)
            if sorted(z.namelist())!=validate(stage):
                raise ValueError("Unexpected seed contents")
        stage.rename(seed)
        print("Verified checkpoint through",read(seed/"baseline.json")["month"])


def pack(seed,bundle):
    if bundle.exists():
        raise FileExistsError("An encrypted bundle already exists")
    with tempfile.TemporaryDirectory(dir=seed.parent) as tmp:
        tmp = Path(tmp)
        files = validate(seed)
        with ZipFile(tmp/"seed.zip","x",ZIP_DEFLATED,compresslevel=3) as z:
            for name in files:
                z.write(seed/name,name)
        crypt("pack",tmp/"seed.zip",tmp/"sealed")
        restore(tmp/"sealed",tmp/"check")
        if any(digest(seed/name)!=digest(tmp/"check"/name) for name in files):
            raise ValueError("Seed round trip failed")
        (tmp/"sealed").rename(bundle)
        print(len(files),"files verified,",bundle.stat().st_size,"encrypted bytes")


if __name__=="__main__":
    WORK.mkdir(exist_ok=True,parents=True)
    if sys.argv[1:]==["pack"]:
        pack(WORK/"seed",BUNDLE)
    elif sys.argv[1:]==["restore"]:
        restore(BUNDLE,WORK/"seed")
    else:
        raise SystemExit("Choose pack or restore")
