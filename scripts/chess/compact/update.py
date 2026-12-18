"""Offline-first, isolated monthly replay. No deployment or writes to the website."""
from collections import defaultdict
import csv
from datetime import datetime
import gzip
import hashlib
import json
from pathlib import Path
import re
import shutil
import sys
import unicodedata
from zipfile import ZipFile, ZipInfo, ZIP_DEFLATED

ROOT = Path(__file__).resolve().parents[3]
SCRIPTS = ROOT / "scripts/chess"
BASE = Path("Chess/pipeline_data")
WORK = ROOT / BASE / "compact_trials"
DATA = Path("Chess/data")
POOLS = ("blitz", "rapid", "freestyle", "classical")
FIELDS = "Date Event Round White Black Result Rw_Before Rb_Before Rw_After Rb_After".split()
sys.path.insert(0, str(SCRIPTS))
import daily_trial


def read(path):
    return json.loads(path.read_bytes())


def write(path, obj):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(obj, ensure_ascii=False, separators=(",", ":"), allow_nan=False), encoding="utf8")


def digest(path):
    with path.open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def rows(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        reader = csv.reader(f)
        header = next(reader)
        indices = [header.index(k) for k in FIELDS]
        for row in reader:
            yield [row[i].strip() for i in indices]


def player_state(seed,pool,visible):
    with gzip.open(seed/f"{pool}.json.gz","rt",encoding="utf8") as f:
        peaks,hidden = json.load(f)
    # Older local seeds retained trailing spaces that the R exporter trims.
    for name in list(hidden):
        if name == name.strip():
            continue
        games = hidden.pop(name)
        name = name.strip()
        for row in games:
            row[3:5] = [s.strip() for s in row[3:5]]
            if name in visible:
                peaks[name] = max(peaks.get(name,0),float(row[8 if row[3]==name else 9]))
        if name not in visible:
            hidden.setdefault(name,[]).extend(games)
            hidden[name].sort(key=lambda row:row[0])
    return peaks,hidden


def excluded(name):
    return "".join(c for c in name.lower() if c.isalpha()) in ("eichbornlouis", "louiseichborn")


def seed():
    source = ROOT / BASE
    dest = WORK / "seed"
    dest.mkdir()
    month = max(re.findall(r"lichess_db_broadcast_(\d{4}-\d\d)\.pgn",
                           (source/"Elo/processed_source_manifest.csv").read_text()))
    state = dest / BASE
    for pattern in ("reference/fide/player_metadata.csv", "Elo/checkpoint_latest_chess.rds", "Elo/processed_source_manifest.csv",
                    "Elo/final_ratings_*.csv", "reference/identity_resolution/active_policy.json",
                    "cache/alias_map_cache.csv", "cache/broadcast*.csv"):
        for f in source.glob(pattern):
            target = state / f.relative_to(source)
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(f, target)
    prior = f"source/lichess_db_broadcast_{month}.pgn"
    # combine() only reads GameURL suffixes from the previous month.
    (state/"source").mkdir()
    with (source/prior).open("rb") as f:
        ids = {line.strip().split(b"/")[-1] for line in f if line.startswith(b'[GameURL "')}
    if not ids:
        raise ValueError("Previous PGN has no game IDs")
    (state/prior).write_bytes(b"".join(b'[GameURL "/'+i+b'\n' for i in sorted(ids)))
    summary = {"month":month,"pools":{}}
    for pool in POOLS:
        players = ROOT / DATA / pool / "players.json"
        visible = {p["name"] for p in read(players)}
        history = Path(f"Elo/game_history_{pool}.csv")
        with (source/history).open("rb") as f:
            (state/history).write_bytes(f.readline())
        peaks, hidden = {}, defaultdict(list)
        n = 0
        for n,row in enumerate(rows(source/history),1):
            if any(excluded(name) for name in row[3:5]):
                continue
            for i,name in enumerate(row[3:5]):
                if name in visible:
                    peaks[name] = max(peaks.get(name,0),float(row[8+i]))
                elif name != "NN":
                    hidden[name].append(row)
        with gzip.open(dest/f"{pool}.json.gz","wt",encoding="utf8",compresslevel=3) as f:
            json.dump([peaks,hidden],f,ensure_ascii=False,separators=(",",":"))
        summary["pools"][pool] = {"rows":n,"players":digest(players)}
        print(pool,n,"games,",len(hidden),"unlisted players",flush=True)
    write(dest/"baseline.json",summary)
    print("Seed MiB:",round(sum(f.stat().st_size for f in dest.rglob("*") if f.is_file())/2**20,2))


def profile(old_games, old_points, games, name):
    points = {p["date"]:p for p in old_points}
    added = []
    for row in games:
        day,event,rnd,w,b,result = row[:6]
        event = event.strip() or "Chess"
        wb,bb,wa,ba = map(float,row[6:])
        after,before = (wa,wb) if name==w else (ba,bb)
        game = dict(date=day,event=event,white=w,whiteElo=round(wb),black=b,blackElo=round(bb),
                    result="½-½" if result=="1/2-1/2" else result,delta=f"{after-before:+.1f}")
        if rnd and rnd!="NA":
            game["round"] = rnd
        added.append(game)
        points[day] = dict(date=day,rating=round(after),event=event)
    return list(reversed(added))+old_games,[points[d] for d in sorted(points)]


def slug(name):
    ascii_name = unicodedata.normalize("NFKD",name).encode("ascii","ignore").decode()
    return re.sub("[^a-z0-9]+","-",ascii_name.lower()).strip("-")


def export(run,seed,summary,previous=None,site=None):
    """Rebuild the whole provisional month. Never edit the supplied site."""
    site = site or ROOT/DATA
    prior = {}
    restored = run/"confirmed"
    if previous:
        manifest = read(previous/"preview.json")
        if manifest["baseline"] != digest(seed/"baseline.json"):
            raise ValueError("Previous preview belongs to another baseline")
        if manifest["backup"] != digest(previous/"confirmed.zip"):
            raise ValueError("Previous confirmed archive has changed")
        with ZipFile(previous/"confirmed.zip") as archive:
            for key,expected in manifest["changed"].items():
                if not re.fullmatch(r"(blitz|rapid|classical|freestyle)/(players|meta|(games|history)/[a-z0-9-]+)\.json",key):
                    raise ValueError("Unexpected preview path")
                path = site/key
                if not path.is_file() or digest(path)!=expected:
                    raise ValueError(f"Previous preview differs from site: {key}")
                prior[key] = None
                if key in archive.namelist():
                    saved = restored/key
                    saved.parent.mkdir(parents=True,exist_ok=True)
                    saved.write_bytes(archive.read(key))
                    prior[key] = saved

    def confirmed(path):
        key = path.relative_to(site).as_posix()
        saved = seed/DATA/key
        fallback = ROOT/DATA/key if previous and site==previous/DATA else path
        return prior.get(key,saved if saved.exists() else fallback)

    build_profiles(run,seed,summary,site,confirmed)
    changed = {}
    remove = []
    with ZipFile(run/"confirmed.zip","x",ZIP_DEFLATED,compresslevel=2) as archive:
        for path in sorted((run/DATA).rglob("*.json")):
            key = path.relative_to(run/DATA).as_posix()
            original = confirmed(site/key)
            if original and original.exists():
                info = ZipInfo(key)
                archive.writestr(info,original.read_bytes(),compress_type=ZIP_DEFLATED,compresslevel=2)
            changed[key] = digest(path)
    # A corrected feed can leave a player with no provisional games, or
    # below the listing threshold. Stage restorations and record removals.
    for key in prior.keys()-changed.keys():
        if prior[key] is None:
            remove.append(key)
        else:
            target = run/DATA/key
            target.parent.mkdir(parents=True,exist_ok=True)
            shutil.copyfile(prior[key],target)
    write(run/"preview.json",dict(baseline=digest(seed/"baseline.json"),backup=digest(run/"confirmed.zip"),
                                  changed=changed,remove=sorted(remove)))


def build_profiles(run,seed,summary,site,confirmed):
    metadata = {}
    with (seed/BASE/"reference/fide/player_metadata.csv").open(encoding="utf-8-sig",newline="") as f:
        for row in csv.DictReader(f):
            if row["status"]=="verified":
                metadata[row["name"]] = {k:row[k] for k in ("fide_id","flag","federation","gender")}
    for pool in POOLS:
        for p in read(confirmed(site/pool/"players.json")):
            metadata[p["name"]] = {k:p.get(k,"") for k in ("fide_id","flag","federation","gender")}
    for pool in POOLS:
        base = site/pool
        out = run/DATA/pool
        if digest(confirmed(base/"players.json")) != summary["pools"][pool]["players"]:
            raise ValueError("Website baseline changed. Build a fresh seed.")
        players = {p["name"]:p for p in read(confirmed(base/"players.json"))}
        ids = {p["id"] for p in players.values()}
        peaks,hidden = player_state(seed,pool,players)
        elo = run/BASE/"Elo"
        with (elo/f"final_ratings_{pool}.csv").open(encoding="utf-8-sig",newline="") as f:
            ratings = {r["name"]:round(float(r["rating"])) for r in csv.DictReader(f)}
        meta = read(confirmed(base/"meta.json"))
        grouped = defaultdict(list)
        delta = list(rows(elo/f"game_history_{pool}.csv"))
        for row in delta:
            if row[0][:7] != summary["next"]:
                raise ValueError("Game outside provisional month")
            if any(excluded(name) for name in row[3:5]):
                continue
            for name in row[3:5]:
                if re.sub(r"[.\s]","",name).upper()!="NN":
                    grouped[name].append(row)
            meta["updated_to"] = meta["asof"] = max(row[0],meta["asof"])
        changed = 0
        for name,games in grouped.items():
            if name in players:
                p = players[name]
                ident = p["id"]
                old = [read(confirmed(base/kind/(ident+".json"))) for kind in ("games","history")]
                if len(old[0]) != p["games"] or old[0][0]["date"] >= summary["next"]:
                    raise ValueError(f"Expected confirmed profile for {name}")
            else:
                games = hidden.get(name,[])+games
                if len(games)<50:
                    continue
                ident = slug(name)
                if not ident or ident in ids:
                    raise ValueError(f"New ID requires review: {name}")
                ids.add(ident)
                old = [[],[]]
                p = players[name] = dict(id=ident,name=name,games=0,**metadata.get(name,dict.fromkeys(
                    ("fide_id","flag","federation","gender"),"")))
            for row in games:
                rating = float(row[8 if name==row[3] else 9])
                if rating>peaks.get(name,0):
                    peaks[name]=rating
                    p.update(peak=round(rating),peak_date=row[0])
            p.update(rating=ratings[name],games=p["games"]+len(games),
                     last_game=games[-1][0],last_date=games[-1][0])
            for kind,items in zip(("games","history"),profile(*old,games,name)):
                write(out/kind/(ident+".json"),items)
            changed+=1
        date = datetime.fromisoformat(meta["asof"])
        try:
            cutoff = date.replace(year=date.year-3)
        except ValueError:
            cutoff = date.replace(year=date.year-3,day=28)
        for p in players.values():
            p["active"] = p["last_game"]>=cutoff.date().isoformat()
        write(out/"players.json",sorted(players.values(),key=lambda p:(-p["rating"],p["name"])))
        write(out/"meta.json",meta)
        print(pool,len(delta),"rated games,",changed,"updated profiles",flush=True)
