local({
  library(tictoc)
  tic("Targeted identity source audit")
  withCallingHandlers({
    status <- system2("python", shQuote("scripts/chess/09_audit_flagged_pgns.py"))
    if (status != 0L) stop("Source audit failed; completed per-file results are retained.")
    toc()
    beepr::beep(1)
  }, error = function(e) {
    cat("SOURCE AUDIT STOPPED:", conditionMessage(e), "\n")
    try(beepr::beep("sword"), silent = TRUE)
  }, interrupt = function(e) try(beepr::beep("sword"), silent = TRUE))
})
