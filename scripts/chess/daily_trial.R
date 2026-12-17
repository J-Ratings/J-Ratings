# From the J-Ratings root in RStudio:
# source("scripts/chess/daily_trial.R", encoding = "UTF-8")
local({
  runner <- "scripts/chess/daily_trial.py"
  if (!file.exists(runner) || !dir.exists("Chess/pipeline_data")) {
    stop("Set the RStudio working directory to the J-Ratings folder first.")
  }
  python <- Sys.which("python")
  if (!nzchar(python)) stop("Python is missing from the RStudio PATH.")
  rscript <- file.path(R.home("bin"), "Rscript.exe")
  if (!file.exists(rscript)) stop("Cannot find Rscript for this R session.")
  cat("Starting isolated chess trial. Live ratings and website files stay unchanged.\n")
  flush.console()
  status <- system2(python, c("-u", shQuote(runner), "--rscript", shQuote(rscript)))
  if (status != 0L) stop("Chess trial stopped. Check the console and the trial folder printed above.")
  cat("Chess trial complete. See timings.txt in the trial folder.\n")
})
