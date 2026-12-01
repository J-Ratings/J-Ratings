# Read-only wider move-score comparison; stages likely additions separately.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/confirm_pre1920_candidates.py'))
    if (status != 0L) stop('Historical game check stopped; existing ratings unchanged.')
    cat(sprintf('\nTOTAL TIME: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
