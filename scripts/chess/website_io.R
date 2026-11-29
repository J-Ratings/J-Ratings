# Website output only: write a complete sibling file, then replace atomically.
chess_write_json_atomic <- function(obj, path, attempts = 6L,
                                    write_fun = jsonlite::write_json,
                                    rename_fun = file.rename, sleep_fun = Sys.sleep) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(pattern = paste0(basename(path), "."), tmpdir = dirname(path), fileext = ".part")
  written <- FALSE
  last_error <- NULL
  for (attempt in seq_len(attempts)) {
    succeeded <- tryCatch(withCallingHandlers({
      if (!written) {
        write_fun(obj, temporary, auto_unbox = TRUE, pretty = FALSE)
        written <- TRUE
      }
      if (!rename_fun(temporary, path)) stop("Atomic file replacement was denied.")
      TRUE
    }, warning = function(w) invokeRestart("muffleWarning")), error = function(e) {
      last_error <<- e
      FALSE
    })
    if (succeeded) return(invisible(path))
    if (attempt < attempts) sleep_fun(min(0.2 * 2^(attempt - 1L), 2))
  }
  stop("Cannot write website JSON ", path, ": ", conditionMessage(last_error),
       ". Previous complete file retained; temporary output: ", temporary, call. = FALSE)
}
