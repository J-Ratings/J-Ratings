# Stage names and identify overlap. No source, identity policy or Elo writes.
local({
  started <- proc.time()[['elapsed']]
  run <- function() {
    status <- system2('python',shQuote('scripts/chess/audit_pgnmentor_import.py'))
    if (status != 0L) stop('PGN Mentor import audit failed; live ratings unchanged.')
    cat(sprintf('PGN Mentor import audit: %.1f seconds\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
