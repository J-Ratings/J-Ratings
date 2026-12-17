"""Fetch official broadcasts into a private trial directory."""
from datetime import datetime, timezone
from pathlib import Path
import re
import json
import shutil
import tempfile
import time
import requests


def download(folder, now, log):
    session = requests.Session()
    session.headers["User-Agent"] = "J-Ratings local chess timing trial"
    cache = folder.parents[1] / "broadcast_cache" / now.strftime("%Y-%m")
    cache.mkdir(parents=True, exist_ok=True)
    waits = requests_sent = 0

    def save(path, data):
        with tempfile.NamedTemporaryFile(dir=cache, delete=False) as tmp:
            tmp.write(data)
        Path(tmp.name).replace(path)

    def get(path):
        nonlocal waits, requests_sent
        for attempt in range(5):
            try:
                time.sleep(2)
                requests_sent += 1
                response = session.get("https://lichess.org/" + path, timeout=90)
                response.raise_for_status()
                return response.content
            except requests.RequestException as error:
                if attempt == 4:
                    raise
                delay = 5 * (attempt + 1)
                if getattr(error.response, "status_code", None) == 429:
                    if waits >= 2:
                        log(f"Stopped after {requests_sent} requests and two rate-limit waits. Progress cached. Retry later.")
                        raise
                    waits += 1
                    retry = error.response.headers.get("Retry-After", "0")
                    if not retry.isdigit() or int(retry) > 65:
                        log("Lichess requested a longer pause. Progress cached. Retry later.")
                        raise
                    delay = 65
                log(f"{error}, retrying in {delay}s")
                time.sleep(delay)

    start = time.monotonic()
    html = get(f"broadcast/calendar/{now.year}/{now.month}").decode()
    cards = re.findall(r'<a href="/broadcast/[^"]*/(\w{8})" class="relay-card[^"]*".*?relay-card__info"><span>([^<]+)', html, re.S)
    if not cards:
        raise ValueError("No calendar entries found")
    recent = [json.loads(line) for line in get("api/broadcast?nb=100").splitlines() if line]
    # A tournament can start in the previous calendar month. Include any
    # current rounds listed by the API even if its calendar card is missing.
    start_ms = now.replace(day=1, hour=0, minute=0, second=0, microsecond=0).timestamp()*1000
    end_ms = now.timestamp()*1000
    listed = {rid for rid, _ in cards}
    for tour in recent:
        for r in tour["rounds"]:
            if any(start_ms <= (r.get(k) or 0) <= end_ms for k in ("startsAt", "finishedAt")):
                if r["id"] not in listed and re.fullmatch(r"[A-Za-z0-9]{8}", r["id"]):
                    cards.append((r["id"], now.strftime("%d %b %Y")))
                break
    by_round = {r["id"]: item for item in recent for r in item["rounds"]}
    tours = {}
    reused = 0
    pgn_seconds = 0.0
    def finished(item):
        return bool(item["rounds"]) and all(r.get("finished") for r in item["rounds"])

    for rid, date in cards:
        if datetime.strptime(date, "%d %b %Y").date() > now.date():
            continue
        item = by_round.get(rid)
        mapping = cache / (rid + ".json")
        saved = json.loads(mapping.read_bytes()) if mapping.exists() else None
        if not item and saved and finished(saved) and (cache / (saved["tour"]["id"] + ".pgn")).exists():
            item = saved
        if not item:
            tid = saved["tour"]["id"] if saved else json.loads(get("api/broadcast/-/-/" + rid))["tour"]["id"]
            if not re.fullmatch(r"\w{8}", tid):
                raise ValueError("Invalid broadcast ID")
            save(mapping, json.dumps({"tour":{"id":tid},"rounds":[]}).encode())
            item = json.loads(get("api/broadcast/" + tid))
            by_round.update({r["id"]: item for r in item["rounds"]})
        tid = item["tour"]["id"]
        if not re.fullmatch(r"\w{8}", tid):
            raise ValueError("Invalid broadcast ID")
        save(mapping, json.dumps(item).encode())
        tours[tid] = item
        # Save each completed export immediately so a later 429 cannot lose it.
        cached = cache / (tid + ".pgn")
        target = folder / (tid + ".pgn")
        if target.exists():
            continue
        if finished(item) and cached.exists() and (not saved or saved["rounds"] == item["rounds"]):
            shutil.copyfile(cached, target)
            reused += 1
            log(f"{tid} reused completed tournament")
            continue
        before = time.monotonic()
        data = get(f"api/broadcast/{tid}.pgn")
        pgn_seconds += time.monotonic() - before
        if data.strip() and b'[Event "' not in data:
            raise ValueError(f"Unexpected response for {tid}")
        target.write_bytes(data)
        if finished(item) and data.strip():
            save(cached, data)
        log(f"{tid} {len(data)} bytes")
    (folder / "tours.json").write_text(json.dumps(tours), encoding="utf8")
    log(f"Discovery and file handling: {len(tours)} tournaments in {time.monotonic()-start-pgn_seconds:.2f}s")
    log(f"{requests_sent} requests, {waits} rate-limit waits, {reused} completed tournaments reused")
    log(f"PGN downloads: {pgn_seconds:.2f}s")


if __name__ == "__main__":
    now = datetime.now(timezone.utc)
    folder = Path("Chess/pipeline_data/daily_trials") / now.strftime("%Y%m%dT%H%M%S") / "raw"
    folder.mkdir(parents=True)
    print(folder, flush=True)
    with (folder.parent / "download.log").open("w") as stream:
        download(folder, now, lambda msg: print(msg, file=stream, flush=True))
