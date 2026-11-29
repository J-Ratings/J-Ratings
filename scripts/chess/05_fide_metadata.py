"""Attach official FIDE metadata only to the conservative, accepted ID map.

--download fetches the official list and rebuilds the local metadata cache.
Without that flag, this only enriches existing website JSON from the saved cache.
No rating files or identities are changed.
"""
import argparse
from collections import defaultdict
import csv
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import sqlite3
import unicodedata
import urllib.request
import xml.etree.ElementTree as ET
import zipfile

ROOT = Path(__file__).resolve().parents[2]
_io_spec=importlib.util.spec_from_file_location('chess_metadata_io',Path(__file__).with_name('historical_player_metadata.py'))
_metadata_io=importlib.util.module_from_spec(_io_spec)
_io_spec.loader.exec_module(_metadata_io)
BASE = ROOT / "Chess/pipeline_data"
REFERENCE = BASE / "reference/fide"
CACHE = BASE / "cache/fide_ids"
URL = "https://ratings.fide.com/download/players_list_xml.zip"
# Explicit FIDE federation -> existing ISO flag asset mapping. Unknown codes
# remain blank; federation is not inferred from player names or FIDE ID prefixes.
FEDERATIONS = dict(pair.split(":") for pair in """
AFG:af ALB:al ALG:dz AND:ad ANG:ao ANT:ag ARG:ar ARM:am ARU:aw AUS:au AUT:at
AZE:az BAH:bs BRN:bh BAN:bd BAR:bb BLR:by BEL:be BIZ:bz BEN:bj BER:bm BHU:bt
BOL:bo BIH:ba BOT:bw BRA:br IVB:vg BRU:bn BUL:bg BUR:bf BDI:bi CAM:kh CMR:cm
CAN:ca CPV:cv CAY:ky CAF:cf CHA:td CHI:cl CHN:cn COL:co COM:km CGO:cg COD:cd
CRC:cr CRO:hr CUB:cu CYP:cy CZE:cz DEN:dk DJI:dj DMA:dm DOM:do ECU:ec EGY:eg
ESA:sv ENG:gb-eng GEQ:gq ERI:er EST:ee SWZ:sz ETH:et FAI:fo FIJ:fj FIN:fi
FRA:fr GAB:ga GAM:gm GEO:ge GER:de GHA:gh GRE:gr GRN:gd GUA:gt GUI:gn GBS:gw
GUY:gy HAI:ht HON:hn HKG:hk HUN:hu ISL:is IND:in INA:id IRI:ir IRQ:iq IRL:ie
ISR:il ITA:it CIV:ci JAM:jm JPN:jp JOR:jo KAZ:kz KEN:ke KOR:kr KOS:xk KUW:kw
KGZ:kg LAO:la LAT:lv LBN:lb LES:ls LBR:lr LBA:ly LIE:li LTU:lt LUX:lu MAC:mo
MAD:mg MAW:mw MAS:my MDV:mv MLI:ml MLT:mt MTN:mr MRI:mu MEX:mx MDA:md
MNC:mc MGL:mn MNE:me MAR:ma MOZ:mz MYA:mm NAM:na NEP:np NED:nl NZL:nz
NCA:ni NIG:ne NGR:ng MKD:mk NOR:no OMA:om PAK:pk PLE:ps PAN:pa PNG:pg
PAR:py PER:pe PHI:ph POL:pl POR:pt PUR:pr QAT:qa ROU:ro RUS:ru RWA:rw
SKN:kn LCA:lc VIN:vc SAM:ws SMR:sm STP:st KSA:sa SCO:gb-sct SEN:sn SRB:rs
SEY:sc SLE:sl SGP:sg SIN:sg SVK:sk SLO:si SOL:sb SOM:so RSA:za SSD:ss ESP:es
SRI:lk SUD:sd SUR:sr SWE:se SUI:ch SYR:sy TPE:tw TJK:tj TAN:tz THA:th TLS:tl
TOG:tg TGA:to TTO:tt TUN:tn TUR:tr TKM:tm UGA:ug UKR:ua UAE:ae USA:us
URU:uy UZB:uz VAN:vu VEN:ve VIE:vn WLS:gb-wls YEM:ye ZAM:zm ZIM:zw
JCI:je GCI:gg IOM:im ISV:vi NIR:gb-nir
CUR:cw PLW:pw
""".split())


def name_tokens(name):
    text = unicodedata.normalize("NFKD", name).encode("ascii", "ignore").decode().lower()
    return tuple(sorted(re.findall(r"[a-z]+", text)))


def read_csv(path):
    with path.open(encoding="utf-8-sig", newline="") as stream:
        return list(csv.DictReader(stream))


def write_csv(path, rows, fields):
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields)
        writer.writeheader()
        writer.writerows(rows)


def build_metadata(download=True):
    accepted = read_csv(REFERENCE / "player_fide_map.csv")
    # A shared ID may expose multiple existing rating aliases. Their metadata
    # can still be confirmed independently by the official name; do not merge
    # those rating identities or admit names that have conflicting IDs.
    accepted += [row for row in read_csv(REFERENCE / "player_fide_review.csv")
                 if row["status"] == "id_shared_by_rated_names" and int(row["observations"]) >= 2]
    targets = defaultdict(list)
    forms = {}
    for row in accepted:
        targets[row["fide_id"]].append(row["name"])
        forms[row["name"]] = {name_tokens(row["name"])}
    # Aliases already accepted by the rating pipeline can corroborate the name
    # on the official FIDE record, but never create an additional player match.
    for row in read_csv(REFERENCE / "player_fide_evidence.csv"):
        fide_id = row["fide_id"]
        if fide_id in targets and row["name"] in targets[fide_id]:
            forms[row["name"]].add(name_tokens(row["raw_name"]))
    CACHE.mkdir(parents=True, exist_ok=True)
    archive = CACHE / "official_players.zip"
    part = archive.with_suffix(".zip.part")
    if download:
        print("Downloading official FIDE player list...", flush=True)
        request = urllib.request.Request(URL, headers={"User-Agent": "J-Ratings metadata lookup"})
        with urllib.request.urlopen(request, timeout=120) as response, part.open("wb") as stream:
            while chunk := response.read(1024 * 1024):
                stream.write(chunk)
        if not zipfile.is_zipfile(part):
            raise RuntimeError("FIDE did not return a ZIP archive")
        part.replace(archive)
    rows = {}
    duplicates = set()
    observed_codes = set()
    fetched_at = datetime.now(timezone.utc).isoformat()
    print("Reading official records by FIDE ID...", flush=True)
    with zipfile.ZipFile(archive) as zipped:
        xml_files = [name for name in zipped.namelist() if name.lower().endswith(".xml")]
        if len(xml_files) != 1:
            raise RuntimeError("Unexpected FIDE archive layout")
        with zipped.open(xml_files[0]) as stream:
            context = ET.iterparse(stream, events=("start", "end"))
            _, document = next(context)
            for event, element in context:
                if event != "end" or element.tag.lower() != "player":
                    continue
                fide_id = (element.findtext("fideid") or "").strip()
                if fide_id in targets:
                    official_name = (element.findtext("name") or "").strip()
                    federation = (element.findtext("country") or "").strip().upper()
                    sex = (element.findtext("sex") or "").strip().upper()
                    for name in targets[fide_id]:
                        agrees = bool(official_name) and name_tokens(official_name) in forms[name]
                        flag = FEDERATIONS.get(federation, "") if agrees else ""
                        if flag and not (ROOT / "flags" / f"{flag}.svg").exists():
                            flag = ""
                        row = {"name": name, "fide_id": fide_id, "official_name": official_name,
                               "federation": federation if agrees else "", "flag": flag,
                               "gender": {"M": "male", "F": "female"}.get(sex, "") if agrees else "",
                               "status": "verified" if agrees else "official_name_review", "fetched_at": fetched_at}
                        if name in rows and rows[name] != row:
                            duplicates.add(name)
                        rows[name] = row
                        if agrees and not flag:
                            observed_codes.add(federation)
                element.clear()
                document.clear()
    for name in duplicates:
        rows[name].update(flag="", gender="", federation="", status="duplicate_official_id_review")
    fields = ["name", "fide_id", "official_name", "federation", "flag", "gender", "status", "fetched_at"]
    values = sorted(rows.values(), key=lambda row: row["name"])
    write_csv(REFERENCE / "player_metadata.csv", values, fields)
    write_csv(REFERENCE / "metadata_review.csv", [row for row in values if row["status"] != "verified"], fields)
    receipt = {"source": URL, "fetched_at": fetched_at, "accepted_id_targets": len(targets),
               "official_records_found": len(rows), "verified_records": sum(row["status"] == "verified" for row in values),
               "unmapped_federations": sorted(observed_codes), "archive_sha256": hashlib.sha256(archive.read_bytes()).hexdigest()}
    (REFERENCE / "metadata_source.json").write_text(json.dumps(receipt, indent=2), encoding="utf-8")
    print(json.dumps(receipt, indent=2), flush=True)


def enrich_website():
    path = REFERENCE / "player_metadata.csv"
    metadata = {row["name"]: row for row in read_csv(path) if row["status"] == "verified"} if path.exists() else {}
    policy_path = BASE / 'reference/identity_resolution/active_policy.json'
    if policy_path.exists():
        # A frozen, validated identity policy supplies the same metadata to
        # both historical aliases and their canonical rating name.
        policy = json.loads(policy_path.read_text(encoding='utf-8'))
        canonical_ids = {}
        for row in policy['identities']:
            name, fid = row['canonical_name'], row['fide_id']
            if name in canonical_ids and canonical_ids[name] != fid:
                raise RuntimeError('Conflicting canonical metadata in identity policy')
            canonical_ids[name] = fid
            metadata[row['name']] = row
            metadata[name] = row
    # Metadata is keyed by an already assigned ID, independent of name order or
    # initials. Do not mutate the frozen identity policy or rating checkpoints.
    index = CACHE / 'identity_index.sqlite'
    if index.exists():
        with sqlite3.connect(f'file:{index.as_posix()}?mode=ro', uri=True) as db:
            official = {}
            for row in metadata.values():
                fid = row.get('fide_id', '')
                if not fid or fid in official:
                    continue
                record = db.execute('SELECT federation, gender FROM players WHERE id=?', (fid,)).fetchone()
                if record:
                    official[fid] = record
            metadata = {name: dict(row) for name, row in metadata.items()}
            for row in metadata.values():
                record = official.get(row.get('fide_id', ''))
                if record:
                    federation, gender = record
                    row.update(federation=federation, flag=FEDERATIONS.get(federation, ''), gender=gender)
    for pool in ("classical", "rapid", "blitz", "freestyle"):
        folder = ROOT / "Chess/data" / pool
        if not (folder / "players.json").exists():
            continue
        files = [folder / "players.json", folder / "era_starts.json"]
        files += list((folder / "snapshots").glob("*.json"))
        enriched = 0
        for file in files:
            if not file.exists():
                continue
            payload = json.loads(file.read_text(encoding="utf-8"))
            records = payload if isinstance(payload, list) else payload.get("players", [])
            for player in records:
                if not isinstance(player, dict) or "name" not in player:
                    continue
                row = metadata.get(player["name"], {})
                player.update({key: row.get(key, "") for key in ("fide_id", "federation", "flag", "gender")})
                if file.name == "players.json" and row:
                    enriched += 1
            _metadata_io.write(file,payload)
        meta_path = folder / "meta.json"
        meta = json.loads(meta_path.read_text(encoding="utf-8"))
        meta["flag_basis"] = "Latest available FIDE federation; not historical nationality"
        meta["metadata_source"] = "https://ratings.fide.com/download_lists.phtml"
        _metadata_io.write(meta_path,meta)
        print(pool, ":", enriched, "verified player metadata records; uncertain fields blank.", flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--download", action="store_true")
    parser.add_argument("--rebuild", action="store_true", help="Rebuild using the cached official ZIP; no requests")
    args = parser.parse_args()
    if args.download or args.rebuild:
        build_metadata(download=args.download)
    enrich_website()
