# Daily chess ratings

The workflow is dormant until enabled. It runs on a clean Windows runner on
main. It never reads files from your PC. The existing local RStudio trial
remains independent.

## One-time setup

1. Start with the normal monthly checkpoint, never a daily trial folder.
   In RStudio from the J-Ratings root, run
   `source("scripts/chess/package_chess_state.R", encoding = "UTF-8")`.
   Check the month printed in the console. It should be the latest official
   month you processed. The helper replaces the local private archive only.
2. Use a private S3-compatible bucket. Keep public access off and enable
   object versioning to allow rollback. Upload
   `Chess/pipeline_data/confirmed.zip` as `chess/confirmed.zip`.
   The archive includes histories, player references, caches and the last
   official PGN. Never commit it or put it in the public website.
3. Create credentials restricted to reading and writing that object.
   Allow multipart upload and abort for large archives. Only trusted
   maintainers should be able to replace this calculation input.
4. In the repository Actions settings, configure these names.

| Kind | Name | Value |
|---|---|---|
| Secret | CHESS_ACCESS_KEY | Storage access key ID |
| Secret | CHESS_SECRET_KEY | Storage secret key |
| Variable | CHESS_BUCKET | Bucket name without path |
| Variable | CHESS_REGION | AWS region, or the provider's signing region |
| Variable | CHESS_ENDPOINT | HTTPS service endpoint for non-AWS storage. Omit for AWS |
| Variable | CHESS_PUBLISH_ENABLED | Leave unset until the dry run succeeds |

5. Include the chess scripts, flags, Chess/chess-names.js, existing website
   data and both update-chess.yml and deploy_public_site.yml workflows on
   main. The repository must allow Actions to write contents and dispatch
   the Pages workflow. A branch rule requiring pull requests can block direct
   publication. Check the existing Pages environment before enabling writes.
6. Manually run **Update chess ratings** on main with Publish unchecked.
   Check that the job says **Dry run validated** and review the game counts
   and stage times. A message about awaiting a dump means validation is
   still pending. Dry runs populate the public broadcast cache only.
7. Set CHESS_PUBLISH_ENABLED to true for 04:00 Europe/London daily runs.
   For immediate publication also select Publish on a manual run.
   Remove the variable to pause scheduled runs. Manual dry runs remain available.

## Operations

- Publication updates Chess/data, Chess/chess-name-labels.js and the export
  fingerprint on main. The workflow explicitly dispatches the existing Pages
  workflow after pushing. Check that separate deployment for success.
  If dispatch fails after a push, rerun the Pages workflow manually.
- Each run starts from the confirmed month and replays the current month.
  The Actions cache stores public broadcast files only. Cache eviction makes
  discovery slower. A manual run always regenerates the website. Use one
  after changing private reference data or flags.
- At rollover the job waits for Lichess's official checksum listing, verifies
  each missing archive and applies the normal incremental calculation.
  A publishing run saves the advanced monthly state separately from the
  provisional calculation. The private checkpoint can advance even if the
  subsequent push or deployment fails. Restore an earlier object version if
  the confirmed data itself needs correction.
- A missing dump leaves the site unchanged until the next run. Check Actions
  failure notifications and compare the first rollover with a local monthly
  calculation. Calendar coverage and cached results are provisional. Late
  edits to completed events may appear only at reconciliation.
- Local monthly updates and edits to identity policies do not sync back
  automatically. To reseed, pause publication and replace the private object
  with a newly packaged confirmed checkpoint, then repeat the dry run.
