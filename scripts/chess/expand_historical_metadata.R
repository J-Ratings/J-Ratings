# Cover every player who reached a historical year-start top ten before 1971.
# Reuse previous matches/downloads; fill website metadata only, never run Elo.
local({
  started <- proc.time()[['elapsed']]
  run <- function(script,args=character()) {
    status <- system2('python',c(shQuote(paste0('scripts/chess/',script)),args))
    if (status!=0L) stop('Expanded historical metadata stopped in ',script,'. Cached work is saved; rerun to resume. Ratings unchanged.')
  }
  run('historical_player_metadata.py',c('--expand','--top-per-year','10','--fetch'))
  run('resolve_historical_countries.py','--fetch')
  run('apply_cached_nationalities.py')
  cat(sprintf('Expanded historical metadata completed: %.1f seconds\n',proc.time()[['elapsed']]-started))
  try(beepr::beep(1),silent=TRUE)
})
