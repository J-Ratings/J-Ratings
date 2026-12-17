# Resume only the final two export steps of the interrupted December trial.
local({
  run <- "Chess/pipeline_data/daily_trials/20261214T202700"
  log <- file.path(run, "02_write_json.log")
  if (!file.exists(log) || !any(grepl("Cannot find module '../../Chess/chess-names.js'",
      readLines(log, warn = FALSE), fixed = TRUE))) stop("Expected interrupted trial not found.")
  if (!file.copy("Chess/chess-names.js", file.path(run, "Chess"), overwrite = TRUE))
    stop("Could not copy the display name helper.")
  resume <- function() {
    previous <- setwd(run)
    on.exit(setwd(previous))
    for (script in c("build_display_names.cjs", "compact_website_data.py")) {
      program <- if (endsWith(script, ".cjs")) "node" else "python"
      cat("Running", script, "\n")
      start <- proc.time()[["elapsed"]]
      status <- system2(program, file.path("scripts/chess", script))
      if (status != 0L) stop("Trial export failed at ", script)
      line <- sprintf("%s took %.2f seconds\n", script, proc.time()[["elapsed"]] - start)
      cat(line)
      cat(line, file = "timings.txt", append = TRUE)
    }
    cat("Trial export complete. Live data unchanged.\n")
    beepr::beep(1)
  }
  resume()
})
