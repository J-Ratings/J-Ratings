# Export only: uses saved ratings; never runs PGN processing or Elo.
local({
  library(tictoc)
  # Legacy exports execute in this environment. Protect any bare timer calls
  # from incompatible functions left by another sport in the RStudio session.
  tic <- tictoc::tic
  toc <- tictoc::toc
  tictoc::tic.clearlog()
  tictoc::tic("Chess website export")
  withCallingHandlers({
    source("scripts/chess/legacy/Chess Ratings - Write json.R", local = TRUE, encoding = "UTF-8")
    source("scripts/chess/finish_website_export.R", local = TRUE, encoding = "UTF-8")
    tictoc::toc(log = TRUE)
    beepr::beep(1)
  }, error = function(e) {
    cat("\nCHESS WEBSITE EXPORT STOPPED: ", conditionMessage(e), "\n", sep = "")
    try(beepr::beep("sword"), silent = TRUE)
  })
})
