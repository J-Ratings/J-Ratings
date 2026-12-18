"""Compare saved Lichess exports with the confirmed November 2026 PGN."""
import csv
from collections import Counter
from datetime import datetime, timezone
from pathlib import Path
import re
import sys

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import daily_trial

BASE = Path(__file__).resolve().parents[3] / "Chess/pipeline_data"
OUT = BASE / "compact_trials/november_audit"
RAW = OUT / "run/raw"
MONTH = "lichess_db_broadcast_2026-11.pgn"
FIELDS = "Date Result White Black WhiteElo BlackElo WhiteFideId BlackFideId Event Round TimeControl Variant BroadcastURL Clocks".split()
RESULTS = {"1-0", "0-1", "1/2-1/2"}


def records(path):
    with path.open("rb") as stream:
        tags = {}
        for line in stream:
            if line.startswith(b"[Event ") and tags:
                yield tags
                tags = {}
            if line.startswith(b"["):
                key, _, value = line[1:].partition(b" ")
                tags[key.decode()] = value.strip()[1:-2].decode()
            elif b"[%clk " in line:
                tags["Clocks"] = re.findall(rb"\[%clk ([^\]]+)",line)[:10]
        if tags:
            yield tags


def index(files):
    result = {}
    for path in files:
        for row in records(path):
            key = row["GameURL"].split("/")[-1]
            if key in result and result[key]["Result"] != row["Result"]:
                raise ValueError(f"Conflicting results for {key}")
            result[key] = row
    return result


def rated_games(official):
    def normal(name):
        return re.sub(r"[.\s]", "",name)
    keys = list(official)
    rated = {}
    unmatched = 0
    for path in (BASE/"Elo").glob("game_history_*.csv"):
        with path.open("rb") as stream:
            header = next(csv.reader([next(stream).decode("utf-8-sig")]))
            for line in stream:
                if MONTH.encode() not in line:
                    continue
                row = next(csv.DictReader([line.decode()], fieldnames=header))
                if "|record:" in row["GameKey"]:
                    number = int(row["GameKey"].split("|record:")[-1].split("|")[0])
                    key = keys[number-1]
                else:
                    matches = [k for k,g in official.items() if g.get("Event")==row["Event"]
                               and g.get("Result")==row["Result"]
                               and all(normal(g.get(field,""))==normal(row[field]) for field in ("White","Black"))]
                    if len(matches)!=1:
                        print(row["White"],row["Black"],row["Date"],len(matches))
                        unmatched+=1
                        continue
                    key=matches[0]
                assert official[key]["Result"] == row["Result"] and key not in rated, key
                rated[key] = row["Category"]
    print("Unresolved history rows:",unmatched)
    return rated


def main():
    official = index([BASE/"source"/MONTH])
    rated = rated_games(official)
    print("Confirmed ratings:",Counter(rated.values()))
    print("Rated PGN dates:",Counter(official[k]["Date"][:7] for k in rated))
    print("Status:", "complete" if (RAW/"tours.json").exists() else "PARTIAL")
    raw = index(sorted(RAW.glob("*.pgn")))
    daily_trial.BASE = OUT/"october"
    for sub in ("source","Elo"):
        (daily_trial.BASE/sub).mkdir(exist_ok=True,parents=True)
    prior = "lichess_db_broadcast_2026-10.pgn"
    (daily_trial.BASE/"Elo/processed_source_manifest.csv").write_text(prior)
    with (BASE/"source"/prior).open("rb") as f:
        previous = [line for line in f if line.startswith(b'[GameURL "')]
        (daily_trial.BASE/"source"/prior).write_bytes(b"".join(previous))
    prior_ids = {line.decode().split("/")[-1].split('"')[0] for line in previous}
    print("Rated dates outside November also in October archive:",
          sum(k in prior_ids for k in rated if not official[k]["Date"].startswith("2026.11")))
    clean = OUT/MONTH
    daily_trial.combine(RAW,clean,datetime(2026,11,30,23,59,59,tzinfo=timezone.utc),print,allow_empty=True)
    daily = index([clean])
    print("Official, raw API, daily:",len(official),len(raw),len(daily))
    print("Shared raw games:",len(raw.keys() & official.keys()))
    print("Daily games absent from dump:",len(daily.keys()-official.keys()))
    counts, affected, changes = Counter(),Counter(),Counter()
    with (OUT/"comparison.csv").open("w",encoding="utf8",newline="") as f:
        writer = csv.writer(f)
        writer.writerow(["ID","Pool","Status","Changed fields","Official date","API date","Official result","API result","Broadcast","URL"])
        for key in sorted(official.keys() | daily.keys()):
            old,new = official.get(key,{}),raw.get(key,{})
            if not old:
                status = "API only"
            elif old["Result"] not in RESULTS:
                status = "Nonstandard or unfinished in dump"
            elif not new:
                status = "Absent from API download"
            elif key in daily:
                status = "Included"
            elif new["Result"] not in RESULTS:
                status = "No completed result"
            elif not new["Date"].startswith("2026.11"):
                status = "Date filter"
            else:
                status = "Prior month or invalid day"
            diff = [k for k in FIELDS if old.get(k)!=new.get(k)] if old and new else []
            counts[status]+=1
            if key in rated:
                affected[status]+=1
                changes.update(diff)
            if diff or status!="Included":
                writer.writerow([key,rated.get(key),status," ".join(diff),old.get("Date"),new.get("Date"),old.get("Result"),new.get("Result"),(old or new).get("BroadcastName"),(old or new)["GameURL"]])
    print(counts,affected,changes,sep="\n")


if __name__=="__main__":
    main()
