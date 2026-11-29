# Standalone comparison. Run after the current ratings build has finished.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/compare_spassky.py'))
    if (status!=0L) stop('Spassky comparison failed. No ratings or aliases changed.')
    cat(sprintf('Spassky comparison: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
