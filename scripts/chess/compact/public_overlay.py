"""Stage only public Chess JSON and apply it to a disposable Pages checkout."""
from hashlib import sha256
import json
import os
from pathlib import Path
import re
import shutil

POOLS = ("blitz", "rapid", "classical", "freestyle")
PUBLIC = re.compile(r"(blitz|rapid|classical|freestyle)/(players|meta|(games|history)/[a-z0-9-]+)\.json")


class CheckpointChanged(ValueError):
    """A previously generated export belongs to another baseline."""


def fingerprint(path):
    return sha256(path.read_bytes()).hexdigest()


def stage(seed, run, output, bundle):
    output.mkdir(parents=True)
    files = {}
    for source in (seed/"Chess/data", run/"Chess/data"):
        for path in source.rglob("*.json"):
            key = path.relative_to(source).as_posix()
            if path.is_symlink() or not PUBLIC.fullmatch(key):
                raise ValueError("Unexpected Chess export path")
            target = output/key
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(path, target)
            files[key] = fingerprint(target)
    for pool in POOLS:
        print(pool, "updated through", json.loads((output/pool/"meta.json").read_bytes())["updated_to"])
    (output/"manifest.json").write_text(json.dumps({"seed":fingerprint(bundle),"files":files}),encoding="utf8")


def apply(source, data, bundle):
    manifest = json.loads((source/"manifest.json").read_bytes())
    if not re.fullmatch(r"[0-9a-f]{64}", manifest["seed"]):
        raise ValueError("Invalid Chess checkpoint fingerprint")
    if manifest["seed"] != fingerprint(bundle):
        raise CheckpointChanged("Checkpoint changed. Run the compact Chess update again.")
    files = manifest["files"]
    for key,expected in files.items():
        if not PUBLIC.fullmatch(key) or (source/key).is_symlink() or fingerprint(source/key)!=expected:
            raise ValueError("Invalid public Chess overlay")
        if not (data/key).resolve().is_relative_to(data.resolve()):
            raise ValueError("Unexpected output path")
    for pool in POOLS:
        for filename in ("players.json","meta.json"):
            if f"{pool}/{filename}" not in files:
                raise ValueError("Missing Chess index")
        date = json.loads((source/pool/"meta.json").read_bytes())["updated_to"]
        if date < json.loads((data/pool/"meta.json").read_bytes())["updated_to"]:
            raise ValueError("Older Chess data than the current checkout")
        players = json.loads((source/pool/"players.json").read_bytes())
        if not players:
            raise ValueError("Empty Chess rankings")
        for p in players:
            for kind in ("games","history"):
                key = f"{pool}/{kind}/{p['id']}.json"
                if not PUBLIC.fullmatch(key) or (key not in files and not (data/key).is_file()):
                    raise ValueError(f"Missing Chess profile {key}")
        print(pool, date, len(players), "players")
    for key in files:
        (data/key).parent.mkdir(parents=True,exist_ok=True)
        shutil.copyfile(source/key, data/key)


def apply_hosted(source, data, bundle):
    try:
        apply(source, data, bundle)
    except CheckpointChanged:
        # A push can replace the seed before the next scheduled export. Never
        # deploy the checkout alone, since it can be older than the live site.
        if os.environ.get("GITHUB_EVENT_NAME") != "push":
            raise
        message = ("The latest Chess export uses a different checkpoint. "
                   "The live site is unchanged. Run **Validate compact Chess update** "
                   "on main or wait for the next scheduled update. A successful "
                   "matching export will trigger a new deployment for all sports.")
        with open(os.environ["GITHUB_OUTPUT"], "a", encoding="utf8") as output:
            print("deferred=true", file=output)
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a", encoding="utf8") as summary:
            print("### Site deployment deferred\n\n" + message, file=summary)
        print("::notice title=Site deployment deferred::" + message)


if __name__=="__main__":
    if os.environ.get("GITHUB_ACTIONS")!="true" or os.environ.get("GITHUB_REF")!="refs/heads/main":
        raise SystemExit("Apply only in the hosted main Pages build")
    apply_hosted(Path(os.environ["RUNNER_TEMP"])/"chess-public",Path("Chess/data"),
                 Path(__file__).with_name("chess-seed.enc"))
