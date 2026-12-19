# Compact Chess preview

Run from the J-Ratings folder using Python 3.12 and the existing Chess R installation.
Local runs never publish or modify the confirmed baseline.

## Hosted preview and Pages publishing

The read-only calculation workflow is `.github/workflows/chess-preview.yml`.
The original template predates Pages integration. Do not copy it over the workflow.
Keep the old publisher disabled. Include the compact scripts,
`seal.cjs` and `chess-seed.enc` with the existing Chess code and confirmed
website files. Only the encrypted bundle belongs with the code. Never
upload the private trial directory, key, plain archive or unencrypted seed.

From PowerShell in the project folder on the original Windows account, run
`& .\scripts\chess\compact\prepare_seed.ps1 -CopyKey`. This copies the
secret to the clipboard. Paste it into an Actions repository secret named
`CHESS_SEED_KEY`. Clear the clipboard and clipboard history afterwards.
Keep the protected local key file in compact_trials. It is tied to this
Windows account. Do not share the key, include it in logs, or send it in chat.

Manually run **Validate compact Chess update** on main. An initial API
download can take a long time. Only public tournament downloads are cached.
The runner starts from the bundled month on each run and replays any newer
official months. Refresh the bundle periodically to limit repeated work.
This draft does not persist newly advanced seeds between hosted runs.
Leave CHESS_DAILY_PREVIEW unset unless you want a daily validation run
at 04:00 London time. Hosted runs may consume billable runner minutes.
No scheduled run is needed for the initial test.

After the preview passes, push the calculation and deployment workflow changes
and compact Python files together. Wait for the ordinary site deployment to
finish. Set the repository Actions variable `CHESS_DAILY_PUBLISH` to `true`
and manually run **Validate compact Chess update** on main. This variable
also enables the daily 04:00 London run. Leave the legacy
`CHESS_PUBLISH_ENABLED` unset. The calculation uploads only the staged public
JSON and manifest. The separate **Deploy filtered public site** workflow
applies that artifact before filtering the website. It never commits data.
Subsequent pushes check the most recent available export against the encrypted
seed. After a checkpoint replacement, a push with an older export defers the
whole deployment and leaves the live site unchanged. The build summary records
the deferral. Run **Validate compact Chess update** on main after pushing the
rebuilt data and seed together, or wait for the scheduled run. The next
successful matching Chess export automatically triggers a new deployment.
Missing or expired exports (seven days), malformed manifests and mismatches
on manual or Chess-triggered deployments still fail the build.
Disabling CHESS_DAILY_PUBLISH makes the next
deployment use the checked-in Chess files again, which may be older.

## December regression

The November seed is already built on this computer. Run the complete test with

```powershell
python -B scripts/chess/compact/run.py calculate
```

This can take several minutes. It uses the 14 December 2026 trial's saved broadcasts,
rebuilds the PGN, runs the existing R calculation against a copy of the seed and
compares the incremental CSV rows, final ratings, rankings, meta and changed
profiles to that trial. R may request missing broadcast metadata. A nonzero
exit means the preview has not passed validation. Keep the output and run path.

## Other commands

- `python -B scripts/chess/compact/run.py seed` creates a new private seed from
  local confirmed monthly data. It refuses to replace an existing seed. Use a
  fresh seed after any baseline change. Keep the previous seed separately.
- `python -B scripts/chess/compact/sample.py` compares the first December game
  in each pool. The four-game R subprocess has a 54-second timeout.
- `python -B scripts/chess/compact/run.py replay` tests PGN generation and export
  against saved December results without running R. It does not test Elo calculation.
- `python -B scripts/chess/compact/run.py live` downloads this month's broadcasts
  and calculates a new preview after checking for missing official months.
  This also may take several minutes. It has no independent reference comparison.

## Official months

Run `source("scripts/chess/compact/rollover.R")` in RStudio to check for
completed months without starting a daily API download. Both rollover and
live check the local seed chain. A missing official archive pauses the update.
The next invocation retries. An archive requires Python zstandard, installed
locally in compact_trials/packages on this machine. Its SHA-256 is checked
before decompression. The R calculation can take several minutes.

The original seed remains intact. Each confirmed month is staged in isolation,
then renamed under compact_trials/monthly/<seed hash>/<month>. Each includes
the cumulative confirmed website changes since the original seed. Keep those
private folders separate from the website. A preview contains only changes
relative to its confirmed month. No publication or scheduling occurs here.

Run `python -B scripts/chess/compact/test_monthly.py` for the offline
rehearsal using the saved local calculate-4girpk5s output. This fixture covers
part of December and never becomes a real checkpoint.

## Boundaries

All generated files are private under Chess/pipeline_data/compact_trials.
Each run uses a new directory. Its Chess/data contains an overlay, not a whole
website. Never replace the live data directory with it. The copied R script
disables the full-history peak report, offsets sequence numbers, and reuses
broadcast metadata. History CSVs in a run contain only new rows. Prior-month
GameURL suffixes filter overlap. Historical GameKeys include source filenames,
so only a fresh provisional month is accepted. The export reads existing
confirmed profiles for listed players and retained older games for unlisted
players. It keeps full precision peak comparisons and uses the existing player
metadata plus a verified FIDE lookup. New slugs and metadata require review.

Run `python -B scripts/chess/compact/test_repeat.py` for offline export
regressions using the saved December calculation. No R or API calls are made.
To simulate yesterday's published overlay, add `--previous PATH` to replay,
calculate or live, where PATH is the prior successful preview directory.
Keep its private confirmed.zip and preview.json together. The archive backs
up only overwritten confirmed profiles and indexes. Each run replaces the
provisional month from the same seed. The remove list records obsolete files
for future deployment logic. No files are removed from the site.

The preview requires a confirmed website for files outside the previous overlay.
The compact exporter does not refresh yearly
snapshots, era starts, display-name labels or birth-year indexes. Keep using
the normal local workflow for official monthly updates and historical changes.
The trial comparison only covers the generated overlay. Do not upload the seed.
