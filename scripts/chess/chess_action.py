"""Package a local baseline or run the isolated daily calculation on Actions."""
from datetime import datetime, timezone, timedelta
from pathlib import Path
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import zipfile

BASE = Path("Chess/pipeline_data")
STATE = BASE / "confirmed.zip"
SOURCE = BASE / "source"
POOLS = ("blitz", "classical", "rapid", "freestyle")
PREFIX = "lichess_db_broadcast_"


def latest():
    manifest = (BASE / "Elo/processed_source_manifest.csv").read_text(encoding="utf8")
    return max(re.findall(r"lichess_db_broadcast_(\d{4}-\d{2})\.pgn", manifest))


def package():
    # Explicit allowlist. Never include trials, raw archives or rebuild backups.
    month = latest()
    paths = [SOURCE / f"{PREFIX}{month}.pgn", *sorted((BASE/"cache").glob("*.csv"))]
    for name in ("Elo", "reference", "cache/fide_ids", "cache/historical_metadata"):
        paths.extend(p for p in (BASE/name).rglob("*") if p.is_file())
    if not (BASE/"Elo/checkpoint_latest_chess.rds").is_file():
        raise RuntimeError("Missing confirmed checkpoint")
    tmp = STATE.with_suffix(".partial")
    with zipfile.ZipFile(tmp, "w", zipfile.ZIP_DEFLATED, compresslevel=3) as archive:
        for path in paths:
            archive.write(path, path.relative_to(BASE))
    tmp.replace(STATE)
    print(f"Private baseline through {month} saved to {STATE}.")


def advance(month):
    import requests
    import zstandard
    root = "https://database.lichess.org/broadcast/"
    name = f"{PREFIX}{month}.pgn"
    sums = requests.get(root+"sha256sums.txt", timeout=60)
    sums.raise_for_status()
    checks = {Path(f.lstrip("*")).name: h for h, f in
              (line.split(maxsplit=1) for line in sums.text.splitlines() if line.strip())}
    if name+".zst" not in checks:
        if not any(k.startswith(PREFIX) for k in checks):
            raise ValueError("Invalid Lichess checksum list")
        print(f"Awaiting official {month} dump. No publication.")
        return False
    compressed = BASE / (name+".zst")
    digest = hashlib.sha256()
    with requests.get(root+compressed.name, stream=True, timeout=120) as result:
        result.raise_for_status()
        with compressed.open("wb") as out:
            for block in result.iter_content(1024*1024):
                out.write(block)
                digest.update(block)
    if digest.hexdigest() != checks[compressed.name]:
        raise ValueError("Official PGN checksum mismatch")
    # This is the disposable runner copy. Keep only the new file in source,
    # since unpacking a zip changes the previous PGN's manifest timestamp.
    previous = SOURCE / f"{PREFIX}{latest()}.pgn"
    previous.rename(BASE/previous.name)
    with compressed.open("rb") as src, (SOURCE/name).open("xb") as out:
        zstandard.ZstdDecompressor().copy_stream(src, out)
    calculate = "scripts/chess/01_calculate_elo.R"
    with (BASE/f"{month}.log").open("w") as out:
        subprocess.run(["Rscript", "--vanilla", calculate], stdout=out,
                       stderr=subprocess.STDOUT, check=True)
    if latest() != month:
        raise RuntimeError("Monthly checkpoint did not advance")
    return True


def validate(run):
    for pool in POOLS:
        folder = run/"Chess/data"/pool
        live = Path("Chess/data")/pool/"meta.json"
        if live.exists() and json.loads((folder/"meta.json").read_bytes())["updated_to"] < json.loads(live.read_bytes())["updated_to"]:
            raise ValueError(f"Refusing to move {pool} backwards. Review source coverage.")
        for filename in ("players.json", "meta.json", "era_starts.json"):
            value = json.loads((folder/filename).read_bytes())
            if filename != "era_starts.json" and not value:
                raise ValueError(f"Empty {pool}/{filename}")
        for kind in ("games", "history"):
            files = list((folder/kind).glob("*.json"))
            if not files:
                raise ValueError(f"No {pool}/{kind} files")
            for path in files:
                if not isinstance(json.loads(path.read_bytes()), list):
                    raise ValueError(f"Invalid {pool}/{kind} data")
    if not (run/"Chess/chess-name-labels.js").stat().st_size:
        raise ValueError("Empty name labels")


def action():
    import boto3
    if os.getenv("GITHUB_ACTIONS") != "true" or os.getenv("GITHUB_REF") != "refs/heads/main":
        raise RuntimeError("Run on main in Actions only")
    if (BASE/"Elo").exists() or SOURCE.exists():
        raise RuntimeError("Expected a clean hosted runner without local chess state")
    BASE.mkdir(exist_ok=True, parents=True)
    bucket = os.environ["CHESS_BUCKET"]
    key = "chess/confirmed.zip"
    s3 = boto3.client("s3", endpoint_url=os.getenv("CHESS_ENDPOINT") or None)
    s3.download_file(bucket, key, str(STATE))
    with zipfile.ZipFile(STATE) as archive:
        archive.extractall(BASE)
    now = datetime.now(timezone.utc)
    required = (now.replace(day=1)-timedelta(days=1)).strftime("%Y-%m")
    original = latest()
    if original > required:
        raise ValueError("Checkpoint already contains the current month")
    while latest() < required:
        month = (datetime.strptime(latest(), "%Y-%m")+timedelta(days=32)).strftime("%Y-%m")
        if not advance(month):
            return
    if original != required:
        package()
    # The trial writes to a different tree. Its provisional checkpoint must
    # never become the next day's confirmed starting point.
    subprocess.run([sys.executable, "-u", "scripts/chess/daily_trial.py", "--ci"], check=True)
    run, = (BASE/"daily_trials").glob("20*T*")
    if not (run/"02_write_json.log").exists():
        if original != required and os.getenv("CHESS_PUBLISH") == "true":
            s3.upload_file(str(STATE), bucket, key)
        return
    validate(run)
    if os.getenv("CHESS_PUBLISH") != "true":
        print("Dry run validated. Checkpoint and website unchanged.")
        return
    for pool in POOLS:
        shutil.copytree(run/"Chess/data"/pool, Path("Chess/data")/pool,
                        ignore=shutil.ignore_patterns("snapshots"), dirs_exist_ok=True)
    for path in ("Chess/data/.gitignore", "Chess/chess-name-labels.js"):
        shutil.copy2(run/path, path)
    shutil.copy2(run/"export.sha256", ".github/chess-export.sha256")
    if original != required:
        s3.upload_file(str(STATE), bucket, key)
    with open(os.environ["GITHUB_OUTPUT"], "a") as out:
        print("ready=true", file=out)


if __name__ == "__main__":
    if sys.argv[1:] == ["package"]:
        package()
    elif sys.argv[1:] == ["action"]:
        action()
    else:
        raise SystemExit("Expected package or action")
