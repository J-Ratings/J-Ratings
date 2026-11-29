# Read-only four-player source comparison. Run after the current build finishes.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/compare_player_names.py'))
    if (status!=0L) stop('Name comparison stopped. No ratings or aliases changed.')
    cat(sprintf('Player-name comparison: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
