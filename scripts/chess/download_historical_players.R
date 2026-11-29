# Download dedicated historical collections; no import, rating or website writes.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/download_historical_players.py'))
    if (status!=0L) stop('Historical player download stopped. Completed files saved; rerun to resume.')
    cat(sprintf('Historical player downloads: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
