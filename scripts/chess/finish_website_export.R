# Resume metadata/compaction after raw website JSON was successfully written.
# No PGN extraction, rating passes, or raw JSON regeneration.
local({
  started <- proc.time()[["elapsed"]]
  run <- function(program, script, args = character()) {
    status <- system2(program, c(shQuote(script), args))
    if (status != 0) stop("Website metadata step failed: ", script)
  }
  run("python", "scripts/chess/05_fide_metadata.py")
  run("python", "scripts/chess/historical_player_metadata.py")
  run("python", "scripts/chess/extend_historical_activity.py")
  run("python", "scripts/chess/yearly_player_countries.py", "--cached-apply")
  run("python", "scripts/chess/apply_german_flag_display.py")
  run("python", "scripts/chess/export_birth_years.py")
  run("node", "scripts/chess/build_display_names.cjs")
  run("python", "scripts/chess/compact_website_data.py")
  cat(sprintf("Website metadata/export finished in %.1fs. Ratings unchanged.\n", proc.time()[["elapsed"]] - started))
})
