"""Exercise consecutive previews against saved December Elo outputs, without R or network."""
import csv
import shutil
import tempfile
from pathlib import Path

from run import BASE, DATA, POOLS, ROOT, WORK, SAVED, compare, digest, export, read, saved_delta
from update import write


def earlier_day(full, earlier, seed):
    """Reconstruct the 13th from the saved trial's post-game ratings."""
    elo = earlier/BASE/"Elo"
    shutil.copytree(seed/BASE/"Elo",elo)
    for pool in POOLS:
        path = elo/f"game_history_{pool}.csv"
        ratings = {}
        with (full/BASE/"Elo"/path.name).open(encoding="utf8",newline="") as f, path.open("a",encoding="utf8",newline="") as out:
            reader = csv.DictReader(f)
            writer = csv.DictWriter(out,reader.fieldnames)
            for game in reader:
                if game["Date"] < "2026-12-14":
                    writer.writerow(game)
                    ratings[game["White"]] = game["Rw_After"]
                    ratings[game["Black"]] = game["Rb_After"]
        with (elo/f"final_ratings_{pool}.csv").open("w",encoding="utf8",newline="") as f:
            writer = csv.writer(f)
            writer.writerow(["name","rating"])
            writer.writerows(ratings.items())


def main():
    seed = WORK/"seed"
    summary = dict(read(seed/"baseline.json"), next="2026-12")
    trial = ROOT/BASE/"daily_trials"/SAVED
    with tempfile.TemporaryDirectory(dir=WORK) as folder:
        temp = Path(folder)
        full = temp/"full"
        shutil.copytree(seed/BASE/"Elo",full/BASE/"Elo")
        saved_delta(trial,full,True)
        export(full,seed,summary)
        compare(trial,full)
        manifest = read(full/"preview.json")
        assert len(manifest["changed"])==408
        earlier = temp/"earlier"
        earlier_day(full,earlier,seed)
        export(earlier,seed,summary)
        assert read(earlier/"preview.json")["changed"]!=manifest["changed"]
        next_day = temp/"next"
        shutil.copytree(full/BASE,next_day/BASE)
        export(next_day,seed,summary,earlier,earlier/DATA)
        assert read(next_day/"preview.json")==manifest
        print("13 to 14 December matches a fresh run.")
        # Simulate an already updated website, separate from the project.
        site = temp/"site"
        shutil.copytree(full/DATA,site)
        repeat = temp/"repeat"
        shutil.copytree(full/BASE,repeat/BASE)
        export(repeat,seed,summary,full,site)
        assert read(repeat/"preview.json")==manifest
        print("Identical second run, no duplicated games.")

        # Simulate an incorrect provisional result in a previously exported
        # profile. Its replacement must come entirely from the new Elo rows.
        key = next(k for k in manifest["changed"] if "/games/" in k)
        games = read(site/key)
        games[0]["result"] = "0-1" if games[0]["result"]!="0-1" else "1-0"
        write(site/key,games)
        try:
            export(temp/"bad",seed,summary,repeat,site)
        except ValueError as error:
            assert "differs from site" in str(error)
        else:
            raise AssertionError("Did not detect unexpected site edit")
        incorrect = read(repeat/"preview.json")
        incorrect["changed"][key] = digest(site/key)
        write(repeat/"preview.json",incorrect)
        corrected = temp/"corrected"
        shutil.copytree(full/BASE,corrected/BASE)
        export(corrected,seed,summary,repeat,site)
        assert read(corrected/"preview.json")==manifest
        print("Correction replaced previous result. Unexpected edits rejected.")
        shutil.copyfile(corrected/DATA/key,site/key)

        # Withdraw the entire provisional month, including five new players.
        empty = temp/"withdrawn"
        shutil.copytree(seed/BASE/"Elo",empty/BASE/"Elo")
        export(empty,seed,summary,corrected,site)
        withdrawn = read(empty/"preview.json")
        assert len(withdrawn["remove"])==10
        for key in manifest["changed"]:
            original = ROOT/DATA/key
            if key in withdrawn["remove"]:
                assert not original.exists()
            else:
                assert read(empty/DATA/key)==read(original)
        print("All confirmed profiles restored. Five provisional listings withdrawn.")


if __name__=="__main__":
    main()
