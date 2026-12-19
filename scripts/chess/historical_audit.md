# Historical classical Chess audit

From the project root in R, run

    source("scripts/chess/historical_audit.R")
    report <- audit_history()

The default includes rated classical games through 1999. Use
`audit_history(last_year=2025L)` to extend the period. Modern broadcast event
titles often describe individual boards, so these groupings work best for
historical events. Set `use_cache=FALSE` to skip the large Ajedrez RDS if
memory is limited. The original PGNs are never downloaded or rewritten.

Each run creates a separate local folder in
`Chess/pipeline_data/reports/historical_audit`. Start with summary, annual,
source_coverage and research_queue. first_batch contains the full rated rows
for the first ten queue entries. The script never applies corrections.

## Interpreting leads

- A bucket is an event label within one calendar year. Split events sharing
  a city name and check both years of winter events before drawing conclusions.
  Normal removes punctuation and case for spotting spelling variants.
- Source matches require a unique year, event, players in colour order,
  result and file on both sides. Name changes can prevent a match. A partial
  source date means missing components in that record, not that the game
  could not have happened on 1 July. Check the PGN before changing anything.
- Duplicate counts are rows, not games to delete. Move hashes only cover
  linked PGN Mentor games with at least 20 plies and no custom starting FEN.
  Repeated pairings, tiebreaks and adjournments can all be legitimate.
  See ambiguous_repeats for lower-confidence matches.
- possible_pair_gaps assumes dense fields of 4–24 players resemble single
  or double round robins. Verify format, withdrawals, byes, exclusions and
  forfeits against a crosstable. A missing player or entire tournament cannot
  be inferred reliably. The history covers rated games only.
- Check round_order, same_day_events and long_careers manually. Rapid rounds,
  event aliases and genuinely long careers can explain flags. Priority favours
  large date batches, conflicts, high pre-game ratings and title events.
  It does not measure the actual change to ratings.

## Research process

Keep one durable research ledger outside timestamped reports. Copy the
header from historical_research_template.csv into a local file in
Chess/pipeline_data/reference. Give each correction its own ID and keep
the original value, evidence and status. For missing games record players,
colours, result and round in Notes. Record a known month even if the day
is unresolved. A tournament-wide change needs a verified event roster.
Seq is specific to a history build, and GameKey can repeat. Recheck against
the original source, game number and moves before applying any change.

Historical corrections will require a separate rebuild and validation of
ratings, exports and the compact checkpoint. The daily updater cannot
replay old corrections. Leave production data in place until that is tested.

Run the small regression fixture with
`source("scripts/chess/tests/historical_audit_test.R")`.
