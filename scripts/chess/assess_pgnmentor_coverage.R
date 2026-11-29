# Download complete player collections and assess pre-2020 foundation coverage.
# No calculation inputs, aliases, ratings or website files are changed.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/assess_pgnmentor_coverage.py'))
    if (status!=0L) stop('Coverage assessment stopped. Completed downloads saved; rerun to resume.')
    cat(sprintf('PGN Mentor coverage assessment: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
