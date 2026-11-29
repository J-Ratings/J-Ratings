# Download historical event PGNs to imports only. Never runs the rating pipeline.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/download_pgnmentor.py'))
    if (status != 0L) stop('Some downloads failed. Completed files are saved; rerun to resume.')
    cat(sprintf('Historical PGN downloads: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
