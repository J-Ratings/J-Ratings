# Reuse cached biographies; fetch remaining Wikipedia pages in batches of 50.
# Countries and flag images are local lookups. Never runs a rating pass.
local({
  started <- proc.time()[['elapsed']]
  status <- system2('python',c(shQuote('scripts/chess/yearly_player_countries.py'),'--fetch','--apply','--top','20'))
  if (status!=0L) stop('Year-specific flags stopped. Completed requests are cached; rerun to resume. Ratings unchanged.')
  cat(sprintf('Year-specific top-20 flag update completed: %.1fs\n',proc.time()[['elapsed']]-started))
  try(beepr::beep(1),silent=TRUE)
})
