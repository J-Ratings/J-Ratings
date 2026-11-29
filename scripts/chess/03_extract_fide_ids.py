"""Read player/ID pairs from local PGN headers without recalculating ratings."""
from collections import Counter
import csv
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "Chess/pipeline_data/source"
CACHE = ROOT / "Chess/pipeline_data/cache/fide_ids"
CACHE.mkdir(parents=True, exist_ok=True)
TAG = re.compile(r'^\[(\w+)\s+"(.*)"\]\s*$')
FIELDS = ["source_file", "raw_name", "fide_id", "observations"]
manifest_path = CACHE / "scan_manifest.json"
manifest = json.loads(manifest_path.read_text()) if manifest_path.exists() else {}
summaries = []
for path in sorted(SOURCE.glob("*.pgn")):
    stat = path.stat()
    signature = {"bytes": stat.st_size, "mtime_ns": stat.st_mtime_ns, "scanner_version": 1}
    output = CACHE / (path.stem + ".csv")
    previous = manifest.get(path.name, {})
    if previous.get("signature") == signature and output.exists():
        summaries.append(previous["summary"])
        print("Cached FIDE IDs:", path.name, flush=True)
        continue
    print("Scanning FIDE IDs:", path.name, flush=True)
    counts = Counter()
    game = {}
    games = identified = 0

    def finish():
        global games, identified
        if not game:
            return
        games += 1
        for colour in ("white", "black"):
            name = game.get(colour, "").strip()
            fide_id = game.get(colour + "fideid", game.get(colour + "fide", "")).strip()
            if name and name != "?" and fide_id.isdigit() and int(fide_id) > 0:
                counts[(name, str(int(fide_id)))] += 1
                identified += 1

    with path.open("r", encoding="utf-8-sig", errors="replace") as stream:
        for line in stream:
            if not line.startswith("["):
                continue
            match = TAG.match(line)
            if not match:
                continue
            tag, value = match.groups()
            tag = tag.lower()
            if tag == "event":
                finish()
                game = {}
            if tag in ("event", "white", "black", "whitefideid", "blackfideid", "whitefide", "blackfide"):
                game[tag] = value.replace('\\"', '"').replace('\\\\', '\\')
        finish()
    temporary = output.with_suffix(".csv.part")
    with temporary.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.writer(stream)
        writer.writerow(FIELDS)
        for (name, fide_id), count in sorted(counts.items()):
            writer.writerow([path.name, name, fide_id, count])
    temporary.replace(output)
    summary = {"source_file": path.name, "games": games, "player_observations_with_id": identified,
               "distinct_name_id_pairs": len(counts)}
    manifest[path.name] = {"signature": signature, "summary": summary}
    manifest_path.write_text(json.dumps(manifest, indent=2), encoding="utf-8")
    summaries.append(summary)
    print("Found", len(counts), "name/ID pairs in", games, "games", flush=True)

with (CACHE / "source_coverage.csv").open("w", newline="", encoding="utf-8") as stream:
    writer = csv.DictWriter(stream, fieldnames=list(summaries[0]))
    writer.writeheader()
    writer.writerows(summaries)
print("Header scan complete. No ratings were changed.", flush=True)
