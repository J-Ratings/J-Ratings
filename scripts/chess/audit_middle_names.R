# Read-only middle-name/patronymic proposals. No recalculation or policy changes.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/audit_middle_names.py'))
    if (status!=0L) stop('Middle-name audit failed. Ratings and mappings unchanged.')
    cat(sprintf('Middle-name audit: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
