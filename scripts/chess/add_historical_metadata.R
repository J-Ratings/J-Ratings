# Wikidata acquisition and metadata-only export. No rating recalculation.
local({
  started <- proc.time()[['elapsed']]
  status <- system2('python', c(shQuote('scripts/chess/historical_player_metadata.py'),'--fetch'))
  if (status != 0L) stop('Historical metadata stopped. Cached requests are saved; rerun to resume. Ratings unchanged.')
  cat(sprintf('Historical metadata: %.1f seconds\n', proc.time()[['elapsed']]-started))
  try(beepr::beep(1),silent=TRUE)
})
