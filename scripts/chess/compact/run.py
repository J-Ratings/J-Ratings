"""Run from the project root. All generated files stay under compact_trials."""
import argparse
import os
from datetime import datetime, timedelta, timezone
from pathlib import Path
import shutil
import subprocess
import tempfile

from update import BASE, DATA, POOLS, ROOT, SCRIPTS, WORK, daily_trial, digest, export, read, seed

SAVED = "20261214T205547"


def saved_delta(trial, run, replay):
    # Only the test oracle reads the full historical trial CSVs.
    for pool in POOLS:
        rel = BASE / f"Elo/game_history_{pool}.csv"
        with (trial/rel).open("rb") as src, (ROOT/rel).open("rb") as baseline:
            while chunk := baseline.read(1024*1024):
                if src.read(len(chunk)) != chunk:
                    raise ValueError(f"{pool} baseline differs from original trial")
            tail = src.read()
            if replay:
                with (run/rel).open("ab") as target:
                    target.write(tail)
            with (run/rel).open("rb") as actual:
                actual.readline()
                if actual.read().splitlines()!=tail.splitlines():
                    raise ValueError(f"{pool} incremental Elo history differs from full trial")
        final = BASE/f"Elo/final_ratings_{pool}.csv"
        if replay:
            shutil.copyfile(trial/final,run/final)
        if (run/final).read_bytes().splitlines()!=(trial/final).read_bytes().splitlines():
            raise ValueError(f"{pool} final ratings differ from full trial")


def prepare(run, now, raw, summary, official=None):
    stage = run / BASE
    daily_trial.BASE = stage
    month = now.strftime("%Y-%m")
    summary["next"] = month
    if (now.replace(day=1)-timedelta(days=1)).strftime("%Y-%m") != summary["month"]:
        raise ValueError("Refresh the local monthly checkpoint and generate a new seed first.")
    dest = stage/"source"/f"lichess_db_broadcast_{month}.pgn"
    if official is None:
        daily_trial.combine(raw,dest,now,print,allow_empty=True)
    else:
        if official.name != dest.name:
            raise ValueError("Wrong official archive month")
        shutil.copyfile(official,dest)
    # Keep only the provisional PGN in the isolated calculation input.
    (stage/"source"/f"lichess_db_broadcast_{summary['month']}.pgn").rename(run/"prior.ids")
    shutil.copytree(SCRIPTS,run/"scripts/chess")
    calc = run/"scripts/chess/legacy/Chess Ratings - Calculation.R"
    code = calc.read_text(encoding="utf8")
    counts = ",".join(f'{k.title()}={v["rows"]}L' for k,v in summary["pools"].items())
    replacements = {
        "old_n <- history_info[[catg]]$rows":f"old_n <- c({counts})[[catg]]",
        "DO_PEAK_OUTPUT <- TRUE":"DO_PEAK_OUTPUT <- FALSE",
        "beepr::beep(sound = 1)":"invisible(NULL)",
        "resp <- req_perform(req)":"resp <- req_perform(req_retry(req, max_tries=4, backoff=function(n) 65))",
    }
    if (raw/"tours.json").exists():
        shutil.copyfile(raw/"tours.json",run/"tours.json")
        marker = "fetch_broadcast_round_meta <- function(round_id) {"
        replacements[marker] = """
trial_tours <- jsonlite::fromJSON("tours.json", simplifyVector=FALSE)
trial_rounds <- new.env(parent=emptyenv())
for (item in trial_tours) {
  for (round_info in item$rounds) trial_rounds[[round_info$id]] <- item
}
fetch_broadcast_round_meta <- function(round_id) {
  if (!is.null(trial_rounds[[round_id]])) return(trial_rounds[[round_id]])
"""
        marker = "fetch_broadcast_tour_meta <- function(tour_id) {"
        replacements[marker] = marker+'\n  if (!is.null(trial_tours[[tour_id]])) return(trial_tours[[tour_id]])'
    for before,after in replacements.items():
        if before not in code:
            raise ValueError(f"Review updated calculation script: missing {before}")
        code = code.replace(before,after)
    calc.write_text(code,encoding="utf8")
    return dest


def compare(trial,run):
    errors = []
    checked = 0
    for pool in POOLS:
        ref = trial/DATA/pool
        out = run/DATA/pool
        left,right = [{p["id"]:p for p in read(d/"players.json")} for d in (out,ref)]
        if list(left)!=list(right):
            errors.append((pool,"ranking order"))
        for ident in left.keys() | right.keys():
            a,b = left.get(ident,{}),right.get(ident,{})
            if a!=b:
                errors.append((pool,ident,{k:(a.get(k),b.get(k)) for k in a.keys()|b.keys() if a.get(k)!=b.get(k)}))
        if read(out/"meta.json") != read(ref/"meta.json"):
            errors.append((pool,"meta"))
        for kind in ("games","history"):
            for path in (out/kind).glob("*.json"):
                checked+=1
                a,b = read(path),read(ref/kind/path.name)
                if a!=b:
                    errors.append((pool,path.name,kind,len(a),len(b),next(((i,x,y) for i,(x,y) in enumerate(zip(a,b)) if x!=y),None)))
    print(checked,"profile files checked,",len(errors),"differences")
    for error in errors[:5]:
        print(str(error)[:600])
    if errors:
        raise ValueError("Trial comparison failed")


def calculate(run):
    env=os.environ.copy()
    if os.name=="nt":
        env.update(LC_ALL="English_United Kingdom.utf8",LANG="en")
    subprocess.run([daily_trial.R,"--vanilla","scripts/chess/01_calculate_elo.R"],cwd=run,check=True,env=env)


def validate_preview(run):
    preview = read(run/"preview.json")
    if digest(run/"confirmed.zip")!=preview["backup"]:
        raise ValueError("Invalid confirmed profile backup")
    for key,expected in preview["changed"].items():
        if digest(run/DATA/key)!=expected:
            raise ValueError("Preview digest mismatch")
    for pool in POOLS:
        folder = run/DATA/pool
        players = read(folder/"players.json")
        by_id = {p["id"]:p for p in players}
        if not players or len(by_id)!=len(players):
            raise ValueError(f"Invalid {pool} rankings")
        if read(folder/"meta.json")["asof"] < read(ROOT/DATA/pool/"meta.json")["asof"]:
            raise ValueError(f"{pool} would move backwards")
        files = {kind:{path.stem for path in (folder/kind).glob("*.json")}
                 for kind in ("games","history")}
        if files["games"]!=files["history"]:
            raise ValueError(f"Missing {pool} profile files")
        for ident in files["games"]:
            p = by_id[ident]
            games,points = [read(folder/kind/(ident+".json")) for kind in ("games","history")]
            if (not games or not points or len(games)!=p["games"] or
                games[0]["date"]!=p["last_game"] or points[-1]["date"]!=p["last_game"] or
                any(a["date"]>=b["date"] for a,b in zip(points,points[1:]))):
                raise ValueError(f"Invalid {pool} profile: {ident}")


def main():
    cli = argparse.ArgumentParser()
    cli.add_argument("mode",choices=("seed","replay","calculate","live","rollover"))
    cli.add_argument("--previous",type=Path,help="Previous successful local preview to simulate as yesterday's site")
    cli.add_argument("--require-preview",action="store_true",help="Fail if no completed preview was generated")
    cli.add_argument("--stage-public",action="store_true")
    args=cli.parse_args()
    if args.stage_public and (args.mode!="live" or args.previous or not args.require_preview):
        cli.error("Staging requires live --require-preview without --previous")
    WORK.mkdir(parents=True,exist_ok=True)
    if args.mode=="seed":
        seed()
        return
    baseline = WORK/"seed"
    if args.mode in ("live","rollover"):
        from monthly import catch_up
        now = datetime.now(timezone.utc)
        baseline = catch_up(baseline,now,prepare,calculate)
        if baseline is None and args.require_preview:
            raise RuntimeError("Awaiting the previous official archive. Validation pending.")
        if baseline is None or args.mode=="rollover":
            return
        if args.previous:
            prior = read(args.previous/"preview.json")["baseline"]
            if prior == read(baseline/"baseline.json").get("parent"):
                print("Starting a new month from confirmed data.")
                args.previous = None
    summary = read(baseline/"baseline.json")
    run = Path(tempfile.mkdtemp(dir=WORK,prefix=args.mode+"-"))
    print("Isolated run:",run,flush=True)
    shutil.copytree(baseline/BASE,run/BASE)
    trial = ROOT/BASE/"daily_trials"/SAVED
    if args.mode=="live":
        raw=run/"raw"
        raw.mkdir()
        daily_trial.download(raw,now,print)
    else:
        now=datetime.strptime(SAVED,"%Y%m%dT%H%M%S").replace(tzinfo=timezone.utc)
        raw=trial/"raw"
    pgn=prepare(run,now,raw,summary)
    if args.mode!="live" and digest(pgn)!=digest(trial/BASE/"source"/pgn.name):
        raise ValueError("Different PGN from original trial")
    if not pgn.stat().st_size:
        if args.require_preview:
            raise RuntimeError("No completed games yet. Validation pending.")
        print("No completed games yet. No provisional changes.")
        return
    if args.mode!="replay":
        calculate(run)
    if args.mode!="live":
        saved_delta(trial,run,args.mode=="replay")
    site = None
    if args.previous:
        # Only the previous provisional files differ from the confirmed site.
        # Use a read-only lookup rather than cloning the entire website.
        site = args.previous/DATA
    export(run,baseline,summary,previous=args.previous,site=site)
    validate_preview(run)
    if args.mode!="live":
        compare(trial,run)
    if args.stage_public:
        from public_overlay import stage
        stage(baseline,run,WORK/"public-overlay",Path(__file__).with_name("chess-seed.enc"))
    print("Local preview only. No website files changed.")


if __name__=="__main__":
    main()
