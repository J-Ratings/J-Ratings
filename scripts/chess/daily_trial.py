"""Run from the project root with python scripts/chess/daily_trial.py."""
import argparse
import hashlib
from collections import Counter
from datetime import datetime, timezone, timedelta
from pathlib import Path
import os
import re
import shutil
import subprocess
import time
from trial_download import download

BASE = Path("Chess/pipeline_data")
RUNS = BASE / "daily_trials"
R = shutil.which("Rscript") or "C:/Program Files/R/R-4.4.2/bin/Rscript.exe"


def export_signature(run):
    digest = hashlib.sha256()
    paths = list((run/BASE/"Elo").glob("game_history_*.csv"))
    if len(paths) != 4:
        raise RuntimeError("Expected four rating histories")
    paths += list((run/BASE/"Elo").glob("final_ratings_*.csv"))
    paths.extend(p for p in (run/"scripts/chess").rglob("*")
                 if p.suffix.lower() in {".py", ".r", ".cjs", ".json"})
    paths.append(run/"Chess/chess-names.js")
    for path in sorted(paths):
        digest.update(path.relative_to(run).as_posix().encode())
        with path.open("rb") as stream:
            digest.update(hashlib.file_digest(stream, "sha256").digest())
    return digest.hexdigest()


def combine(raw, dest, now, log, *, allow_empty=False):
    seen = set()
    counts = Counter()
    previous = now.replace(day=1) - timedelta(days=1)
    prior = f"lichess_db_broadcast_{previous:%Y-%m}.pgn"
    manifest = (BASE / "Elo/processed_source_manifest.csv").read_text(encoding="utf8")
    if prior not in manifest or dest.name in manifest:
        raise ValueError("Trial requires a checkpoint through the previous month")
    with (BASE / "source" / prior).open("rb") as history:
        for line in history:
            if line.startswith(b'[GameURL "'):
                seen.add(line.strip().split(b"/")[-1])
    with dest.open("wb") as output:
        for path in sorted(raw.glob("*.pgn")):
            for game in re.split(rb'(?m)(?=^\[Event ")', path.read_bytes()):
                if not game.strip():
                    continue
                tags = dict(re.findall(rb'(?m)^\[(\w+) "([^"\n]*)"\]', game))
                date = tags.get(b"Date", b"")
                key = tags.get(b"GameURL", b"").split(b"/")[-1]
                if tags.get(b"Result") not in (b"1-0", b"0-1", b"1/2-1/2"):
                    counts["unfinished"] += 1
                elif not now.strftime("%Y.%m.01").encode() <= date <= now.strftime("%Y.%m.%d").encode():
                    counts["outside dates"] += 1
                elif not key:
                    counts["missing ID"] += 1
                elif key + b'"]' in seen:
                    counts["duplicate"] += 1
                else:
                    seen.add(key + b'"]')
                    counts["finished"] += 1
                    output.write(game.strip() + b"\n\n")
    log(str(counts))
    if not counts["finished"] and not allow_empty:
        raise RuntimeError("No completed games for this trial")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--rscript", default=R)
    parser.add_argument("--ci", action="store_true")
    parser.add_argument("reuse", nargs="?", help="Today's completed download timestamp")
    args = parser.parse_args()
    started = time.monotonic()
    now = datetime.now(timezone.utc)
    run = RUNS / now.strftime("%Y%m%dT%H%M%S")
    run.mkdir(parents=True)
    print(run, flush=True)

    def log(msg):
        print(msg, flush=True)
        with (run / "timings.txt").open("a", encoding="utf8") as out:
            print(msg, file=out)

    def stage(name, fn):
        start = time.monotonic()
        fn()
        log(f"{name}: {time.monotonic()-start:.2f}s")

    if args.reuse:
        stamp = datetime.strptime(args.reuse, "%Y%m%dT%H%M%S")
        if stamp.date() != now.date():
            raise ValueError("Reuse only today's download")
        raw = RUNS / args.reuse / "raw"
        report = (raw.parent / "download.log").read_text()
        if "PGN downloads:" not in report:
            raise RuntimeError("Download incomplete")
        log(f"Using {raw}")
        log(report)
    else:
        raw = run / "raw"
        raw.mkdir()
        with (run / "download.log").open("w") as stream:
            download(raw, now, lambda msg: (log(msg), print(msg, file=stream, flush=True)))

    def prepare():
        for path in [Path("scripts/chess"), Path("flags"), BASE/"Elo", BASE/"reference",
                     BASE/"cache/fide_ids", BASE/"cache/historical_metadata"]:
            shutil.copytree(path, run/path)
        for path in (BASE/"cache").glob("*.csv"):
            shutil.copy2(path, run/path)
        (run/BASE/"source").mkdir()
        (run/"Chess/data").mkdir()
        shutil.copy2("Chess/chess-names.js", run/"Chess/chess-names.js")
        # Only the private copy uses retries and defers the success sound.
        calc = run/"scripts/chess/legacy/Chess Ratings - Calculation.R"
        code = calc.read_text(encoding="utf8").replace("resp <- req_perform(req)",
            "resp <- req_perform(req_retry(req, max_tries=4, backoff=function(n) 65))")
        # Reuse the round lists and time controls already fetched for discovery.
        if (raw/"tours.json").exists():
            shutil.copy2(raw/"tours.json", run/"tours.json")
            marker = "fetch_broadcast_round_meta <- function(round_id) {"
            code = code.replace(marker, '''
trial_tours <- jsonlite::fromJSON("tours.json", simplifyVector=FALSE)
trial_rounds <- new.env(parent=emptyenv())
for (item in trial_tours) {
  for (round_info in item$rounds) trial_rounds[[round_info$id]] <- item
}
''' + marker + '''
  if (!is.null(trial_rounds[[round_id]])) return(trial_rounds[[round_id]])
''')
            marker = "fetch_broadcast_tour_meta <- function(tour_id) {"
            code = code.replace(marker, marker + '''
  if (!is.null(trial_tours[[tour_id]])) return(trial_tours[[tour_id]])
''')
        calc.write_text(code.replace("beepr::beep(sound = 1)", "invisible(NULL)"), encoding="utf8")
        export = run/"scripts/chess/02_write_json.R"
        export.write_text(export.read_text(encoding="utf8").replace("beepr::beep(1)", "invisible(NULL)"), encoding="utf8")

    stage("Copy checkpoint and dependencies", prepare)
    dest = run/BASE/"source"/f"lichess_db_broadcast_{now:%Y-%m}.pgn"
    stage("Filter and deduplicate", lambda: combine(raw, dest, now, log, allow_empty=args.ci))
    for script in ("01_calculate_elo", "02_write_json"):
        if args.ci and script == "02_write_json":
            signature = export_signature(run)
            (run/"export.sha256").write_text(signature)
            previous = Path(".github/chess-export.sha256")
            if (os.getenv("GITHUB_EVENT_NAME") == "schedule" and previous.exists()
                    and previous.read_text().strip() == signature):
                log("Rating histories and export code unchanged. Skipping website export.")
                return
        if args.ci and script == "01_calculate_elo" and not dest.stat().st_size:
            log("No completed games yet. Using confirmed ratings.")
            continue
        log(f"Starting {script} (see {script}.log)")
        with (run/(script+".log")).open("w") as out:
            stage(script, lambda: subprocess.run([args.rscript, "--vanilla", "scripts/chess/"+script+".R"],
                  cwd=run, stdout=out, stderr=subprocess.STDOUT, check=True))
        for line in (run/(script+".log")).read_text(errors="replace").splitlines():
            if "sec elapsed" in line or "metadata/export finished" in line:
                log(line.strip())
    log(f"Total this invocation: {time.monotonic()-started:.2f}s")
    if not args.ci:
        import winsound
        winsound.PlaySound(os.path.join(os.environ["WINDIR"], "Media", "ding.wav"), winsound.SND_FILENAME)


if __name__ == "__main__":
    main()
