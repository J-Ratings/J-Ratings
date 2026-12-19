snooker_timed <- function(label, expr) {
  started <- proc.time()[["elapsed"]]
  timed <- requireNamespace("tictoc", quietly=TRUE)
  if (timed) tictoc::tic(label)
  success <- FALSE
  on.exit({
    if (timed) tictoc::toc() else
      message(sprintf("%s: %.2f seconds elapsed", label, proc.time()[["elapsed"]] - started))
    sound <- if (success) "Windows Ding.wav" else "Windows Exclamation.wav"
    played <- FALSE
    if (requireNamespace("beepr", quietly=TRUE)) {
      played <- tryCatch({
        warning_file <- file.path(Sys.getenv("WINDIR"), "Media", sound)
        beepr::beep(if (success) "ping" else if (file.exists(warning_file)) warning_file else "ready")
        TRUE
      }, warning=function(w) FALSE, error=function(e) FALSE)
    }
    if (!played && .Platform$OS.type == "windows") {
      cmd <- sprintf("(New-Object System.Media.SoundPlayer (Join-Path $env:WINDIR 'Media/%s')).PlaySync()",sound)
      played <- tryCatch(isTRUE(suppressWarnings(system2("powershell.exe",
        c("-NoProfile","-NonInteractive","-WindowStyle","Hidden","-Command",shQuote(cmd)),
        stdout=FALSE,stderr=FALSE)) == 0L), error=function(e) FALSE)
    }
    if (!played) {
      message("Sound playback unavailable. Trying the console bell.")
      cat(if (success) "\a" else "\a\a")
    }
  })
  value <- force(expr)
  success <- TRUE
  invisible(value)
}
