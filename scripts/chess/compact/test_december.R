# Run from the J-Ratings project root in RStudio.
local({
  runner <- "scripts/chess/compact/run.py"
  if (!file.exists(runner)) stop("Set the working directory to the J-Ratings folder first.")
  python <- Sys.which("python")
  if (!nzchar(python)) stop("RStudio cannot find Python on PATH.")
  message("Running the isolated December Chess comparison. This may take several minutes.")
  status <- system2(python, c("-B", "-u", shQuote(runner), "calculate"))
  if (status != 0L) stop("December comparison failed. See the output above.")
  message("December comparison passed. No website files changed.")
})
