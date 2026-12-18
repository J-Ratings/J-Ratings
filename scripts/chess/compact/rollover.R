# Local only. A new official month may require several minutes of R processing.
local({
  runner <- "scripts/chess/compact/run.py"
  if (!file.exists(runner)) stop("Set the working directory to the J-Ratings folder first.")
  python <- Sys.which("python")
  if (!nzchar(python)) stop("RStudio cannot find Python on PATH.")
  status <- system2(python, c("-B", "-u", shQuote(runner), "rollover"))
  if (status != 0L) stop("Monthly check failed. See the output above.")
})
