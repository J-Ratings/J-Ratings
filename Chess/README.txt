Chess checkpoint continuation - 26 November 2026

Run from the J-Ratings repository root in RStudio:
  setwd("C:/Users/stjuk/Documents/GitHub/J-Ratings")
  source("scripts/chess/legacy/Chess Ratings - Calculation.R", encoding="UTF-8")

The main calculation and JSON exporter now use J-Ratings paths.
FULL_REBUILD remains FALSE. FORCE_REEXTRACT remains FALSE.
Existing historical ratings are fixed; do not enable a rebuild unless intended.
The main script stops if checkpoint state, required outputs or method settings
are missing/incompatible instead of silently rebuilding.
No new PGNs means a quick successful exit without recalculating ratings.
New PGNs go in Chess/pipeline_data/source/. Changed source files or games older
than the checkpoint remain unsupported for append-only updates.

Folders:
  pipeline_data/source/ - PGNs
  pipeline_data/cache/ - alias and broadcast caches
  pipeline_data/cache/extracted_pgn_rds_v2/ - extracted game caches
  pipeline_data/Elo/ - checkpoint, histories, final ratings and peaks

Validation completed:
- All 77 PGNs match the original manifest sizes/timestamps.
- All four checkpoint pools match their complete game histories and final tables.
- Checkpoint updated through 2026-04-30.
- No-new-files run exited successfully; no ratings or histories were rewritten.
- Source manifest paths now point to J-Ratings; previous manifest saved in migration/.
- Timestamp comparison handles fractional seconds and daylight-saving parsing.

Only the main Calculation.R and Write json.R have been adapted.
Other legacy scripts are reference copies and still use old paths: do not run them.
The website exporter reads these saved ratings without recalculating Elo.
The original OneDrive folder remains untouched.

Read-only state verification:
  source("Chess/migration/validate_copied_state.R", encoding="UTF-8")

The initial transfer_manifest.csv is an inventory taken when files were copied;
its pending statuses predate the subsequent manual transfer.

Local website:
  Double-click bat/Chess_Preview.bat to view the already exported website.
  Double-click bat/Chess_Website_Preview.bat to export JSON and open Chess.
  Keep its console window open while browsing; Ctrl+C stops the preview server.
  Home, Peak, Compare and player histories/results share Go's styling and controls.
  Use the Pool selector for Classical, Rapid, Blitz and Freestyle.
  Federation/gender filters use verified FIDE ID and official-name matches.
  Uncertain matches have blank flags and gender. Flags represent the latest
  available FIDE federation, not historical nationality or citizenship.
  Display-name ordering is handled in Chess/chess-names.js using explicit cultural
  exceptions. Stored names, IDs and rating identities are not changed by formatting.
  Freestyle retains its own latest-game date if no newer games exist.
  Runtime Chess/data/ JSON is versioned for the public website. Redundant
  snapshots, raw PGNs, caches, checkpoints and rebuilds remain local/ignored.
  The filtered GitHub Pages build includes Chess and excludes pipeline_data.
  The final export compacts unused game/history fields without removing games
  or rating points. No raw PGN files are required to serve the website.
  Public deployment losslessly gzips game/history JSON across sports to stay
  within GitHub Pages' 1 GB published-site limit. public-data.js reads those
  files using the bundled MIT-licensed fflate decoder. Local source previews
  continue using plain JSON. Raw sources are never compressed or deleted.

Future monthly updates:
  Add a new broadcast PGN to pipeline_data/source/, then run bat/Chess_Update.bat.
  It continues the saved checkpoint and exports website JSON; it does not download PGNs.

FIDE ID lookup:
  source("scripts/chess/04_build_fide_player_map.R", encoding="UTF-8")
  Scans local PGN headers once, then reuses per-file caches on later runs.
  Outputs are in Chess/pipeline_data/reference/fide/: accepted player_fide_map.csv,
  player_fide_review.csv, players_without_verified_fide_id.csv, and full evidence.
  Mapping uses stored rating names and existing aliases, not website display names.
  Conflicting IDs, shared IDs, and single observations are held for review.
  Ambiguous date-dependent Petrosian names are not assigned automatically.
  This metadata step does not run Elo, merge players, or fetch FIDE profiles.
  The main PGN extractor now also retains FIDE ID fields for newly extracted files;
  the separate header scanner supplies IDs for existing caches without rebuilding.

Official FIDE metadata:
  python scripts/chess/05_fide_metadata.py --download
  Downloads the official FIDE XML list, confirms names against accepted ID evidence,
  and enriches generated website JSON. Shared-ID aliases can receive metadata only
  when their own name evidence agrees with the official record; identities stay separate.
  Use --rebuild to recheck the saved ZIP without downloading it again.
  Normal website exports reapply the cached metadata without making FIDE requests.

Read-only duplicate audit:
  python scripts/chess/06_duplicate_report.py
  Uses saved ratings, histories and FIDE evidence; no downloads or Elo calculation.
  Open pipeline_data/reference/duplicates/review.html for searchable suggestions.
  candidate_pairs.csv includes evidence and blank decision/canonical_name/review_notes.
  Save reviewed decisions separately: rerunning overwrites the generated report.
  Shared IDs, initials and similar spellings are suggestions, not approved merges.
  Conflicting IDs and candidate names appearing as opponents are flagged for review.

Automatic identity resolver (offline proposals; not yet applied to calculations):
  python scripts/chess/07_resolve_identities.py
  Uses the cached official FIDE archive, refreshed FIDE evidence and all saved histories.
  After source/name changes, first refresh 04_build_fide_player_map.R (cached header scan).
  Outputs: pipeline_data/reference/identity_resolution/summary.json, audit.html,
  resolved_identities.csv, alias_proposals.csv, metadata_proposals.csv,
  merge_groups.csv, unresolved_identities.csv and opponent_conflicts.csv.
  Official records are indexed once in cache/fide_ids/identity_index.sqlite.
  Full official names must be unique and birth-year compatible. Repeated source IDs
  require compatible names; conflicting source IDs remain unresolved. Initials need
  exactly one viable official candidate plus recorded FIDE-rating agreement across
  at least two years. It never expands initials merely from surname similarity.
  Whole-group opponent collisions, duplicate canonical targets and occupied unresolved
  targets are blocked. Accents/order are normalized; missing letters are not guessed.
  The audit records matching reasons, excluded birth-year candidates and input provenance.
  The generated files remain proposals until the preparation command below validates
  and freezes them. The resolver itself performs no Elo rebuild or website export.

Prepare the accepted identity rebuild BEFORE running ratings:
  source("scripts/chess/prepare_identity_rebuild.R", encoding = "UTF-8")
  Reuses rebuilds/unmerged_identity_inputs_v1/prepared_games.rds and the recovered
  identity audit, NOT the old incorrectly merged histories. The long derivation,
  date alignment and classification are not repeated. Refuses stale resolver
  evidence, changed PGNs or changed original classification/alias caches.
  New work is under pipeline_data/rebuilds/full_two_pass_identities_v2/.
  Freezes accepted identities and metadata into identity_policy.json, applies names
  after the existing eligibility/player-window rules. A targeted source scan is
  run automatically for duplicate candidate events; completed per-file scans are
  cached. It retains round, setup, move tokens and source game numbers. It can take
  minutes but does not calculate ratings or rerun the long prepared-data stage.
  Saves validation/summary.json, pool_counts.csv, self_opponents.csv and duplicate
  candidate reports. Unrateable named self-records go to quarantined_records.csv;
  NN-v-NN stays. Duplicate copies require matching canonical players, date/event,
  numeric round, setup, result and full mainline. A >=20-ply exact prefix can be
  excluded only when all records in that round form one prefix chain; the longest
  complete record stays. Every excluded row points to a retained row in the ledger.
  Different rounds stay. Unknown rounds, unsupported source matches or conflicting
  moves are not deleted; unresolved introduced groups prevent activation.
  All count changes must balance exactly against the quarantine/exclusion ledgers.
  No rating calculations or website exports run at this stage.
  On PASS, saves the mapped prepared dataset and active_policy.json. Normal monthly
  updates then refuse the old checkpoint until the matching rebuild is installed.
  The full two-pass runner reuses this validated preparation and uses a fresh rebuild
  folder, leaving full_two_pass_v1 and earlier identity-audit results intact. The
  identity_cleanup.csv ledger is checksummed, staged with final outputs and recorded
  in the checkpoint so later monthly updates retain its provenance.
  Website exports use the frozen metadata for aliases and canonical names alike;
  unresolved names remain separate. FIDE evidence refresh follows the policy only
  after a corresponding identity-aware checkpoint has been installed.

If identity validation needs source evidence:
  source("scripts/chess/audit_identity_sources.R", encoding = "UTF-8")
  Scans only source files/events flagged by the self-opponent and introduced
  duplicate reports. Retains original names, dates, rounds, FIDE IDs, setup/FEN
  and exact/mainline move hashes for systematic analysis. Reports are under
  rebuilds/full_two_pass_identities_v1/source_audit/. Completed files are cached.
  Does not deduplicate records, change aliases, activate policy or calculate Elo.

Recover identities after confirmed unsafe legacy merges:
  source("scripts/chess/prepare_unmerged_identity_inputs.R", encoding = "UTF-8")
  Uses extraction caches to prepare names without the old manual/fuzzy alias maps.
  Does not try to reverse already merged rating histories. Original cache/maps and
  live ratings remain intact. Whitespace/punctuation normalization and explicit
  date-dependent Petrosian handling remain; verified merges are proposed separately.
  Writes reusable inputs under rebuilds/unmerged_identity_inputs_v1/ and resolver
  output under reference/identity_resolution_unmerged/. Context CSV rating=0 fields
  are placeholders for the audit, not calculated ratings or website data.
  No rating passes or output installation occur. Source errors/duplicate decisions
  still need validation before these recovered inputs become a rating rebuild.
  The verified-identity calculation path no longer consults legacy manual/fuzzy maps.

Calculation performance:
  Repeated dates, Elo strings and category-input combinations are evaluated once
  per distinct value within a run, using the same existing parsing/classification rules.
  Incremental history keys and row counts are read once during preflight and reused.
  Peak calculations read only five needed history columns and reduce each colour
  before combining, preserving the original first-maximum and White-before-Black ties.
  Opponent credibility weights use a lookup table with the same formula.
  No rating method or checkpoint version change is needed for these optimisations.
  Read-only equivalence check (requires a saved pre-change calculation script):
    Rscript scripts/chess/tests/check_performance_equivalence.R <baseline-script.R>

Full two-pass historical rebuild:
  source("scripts/chess/run_two_pass_rebuild.R", encoding = "UTF-8")
  Or double-click bat/Chess_Rebuild_Two_Pass.bat (also prevents overlapping BAT updates).
  Processes all available PGNs within the configured 1840-2026 window, using the
  current eligibility/category/name rules. Duplicate report suggestions are NOT merged.
  Prepares and sorts once. Pass 1 starts everyone at 2500 independently in each pool.
  Pass 2 uses performance against pass-1 pre-game opponent ratings, drawn from the
  first 50 games, restricted to dates before the third anniversary of the first
  recorded game in that pool. Opponents need 50 prior games; at least 25 qualifying results are
  required, otherwise the entry remains 2500. Draws count as 0.5. Estimates use the
  same 0-6000 bounds and all-win/all-loss +/-800 convention as the Go implementation.
  Own game counters determine first-50 eligibility in exact calculation order.
  Debut dates come from the complete pool, not individual processing chunks.
  The three-year policy uses a separate start_window_3y_v1 checkpoint directory;
  validated preparation is reused only when sources, identities, cleanup code,
  classification caches and import checksums still match.
  Original work/logs/retro-start audits: pipeline_data/rebuilds/full_two_pass_v1/.
  The recovered-identity/cleanup rebuild uses full_two_pass_identities_v2/ instead.
  Numbered checkpoints every 50,000 games per pass/pool allow rerunning the same
  command after interruption. Prepared data and completed chunks are reused.
  Resume refuses changed PGNs, calculation scripts or classification/alias caches.
  New live outputs are installed only after both passes/all pools finish, with a
  backup under previous_live_outputs/. A surviving install marker blocks monthly
  updates until the rebuild runner recovers an interrupted installation.
  Website export runs after installation. Rerunning a completed rebuild retries
  only export; it does not reset ratings or overwrite the original backup.
  Subsequent monthly updates continue the two-pass checkpoint incrementally.
  Existing entry estimates stay fixed; entirely new identities start at 2500 until
  a later historical rebuild. This does not retroactively reseed monthly newcomers.
  Website eligibility is 25 recorded games if the player's last recorded game in
  that pool was before 1950-01-01; otherwise 50. This does not change the two-pass
  first-50 window or the requirement for 25 qualifying performance results.
  NN, N.N. and whitespace/case variants represent unnamed opponents, not one person.
  They stay fixed at 2000 in both passes (zero own K), treated as a fixed reference
  rather than accumulating opponent credibility across unrelated anonymous people.
  NN games stay in results; NN is excluded from website/peak rankings and from both
  sides of performance-start evidence. NN-v-NN is not a named-player self-collision.
  Fixed-NN metadata is stored in checkpoints; old checkpoints cannot be incrementally
  continued under the changed method without the planned historical rebuild.
  To start a different rebuild after changing aliases/settings, use a fresh work
  folder instead of deleting or reusing committed chunks from a different method.
