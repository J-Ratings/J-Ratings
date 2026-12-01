# Read-only archive comparison. No rating passes or public exports.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python', shQuote('scripts/chess/compare_pre1920_sources.py'))
    if (status != 0L) stop('Archive comparison failed. Existing data unchanged.')
    cat(sprintf('\nTOTAL TIME: %.1f seconds\n', proc.time()[['elapsed']] - started))
    try(beepr::beep(1), silent=TRUE)
  }
  withCallingHandlers(run(), error=function(e) try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e) try(beepr::beep('sword'),silent=TRUE))
})
