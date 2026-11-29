# Two-pass rebuild helpers. These do not scrape or modify live files on loading.
source("scripts/chess/rating_policy.R", local = TRUE, encoding = "UTF-8")

chess_rebuild_fingerprint <- function(base, policy_path = NULL) {
  files <- sort(list.files(file.path(base, "source"), pattern = "\\.pgn$", full.names = TRUE))
  info <- file.info(files)
  code <- c("scripts/chess/legacy/Chess Ratings - Calculation.R", "scripts/chess/broadcast_dates.R",
    "scripts/chess/performance_helpers.R", "scripts/chess/two_pass_helpers.R",
    "scripts/chess/run_two_pass_rebuild.R", "scripts/chess/identity_helpers.R", "scripts/chess/rating_policy.R",
    "scripts/chess/source_cleanup.R", "scripts/chess/09_audit_flagged_pgns.py", "scripts/chess/prepare_identity_rebuild.R",
    "scripts/chess/11_verify_remaining_games.py",
    "scripts/chess/16_freeze_registry_policy.py", "scripts/chess/prepare_registry_rebuild.R",
    "scripts/chess/career_gap_policy.R", "scripts/chess/prepare_career_gap_rebuild.R",
    "scripts/chess/compile_pgnmentor_import.py", "scripts/chess/prepare_pgnmentor_rebuild.R",
    "scripts/chess/prepare_player_exclusions.R",
    "scripts/chess/build_historical_identity_draft.py", "scripts/chess/consolidate_identity_profiles.py",
    "scripts/chess/prepare_consolidated_identity_rebuild.R", "scripts/chess/scan_consolidated_sources.py",
    "scripts/chess/reconcile_identity_games.py", "scripts/chess/build_authority_identity_draft.py",
    "scripts/chess/prepare_authority_identity_rebuild.R", "scripts/chess/investigate_name_quality.py")
  caches <- file.path(base, "cache", c("alias_map_cache.csv", "broadcast_tc_cache.csv"))
  imports <- NULL
  if (!is.null(policy_path) && file.exists(policy_path)) {
    policy <- jsonlite::fromJSON(policy_path)
    if (length(policy$import_inputs)) {
      names <- sort(policy$import_inputs)
      if (any(!grepl('^imports/pgnmentor/(player_collections/raw/)?[^/\\\\]+\\.pgn$',names)) || any(grepl('..',names,fixed=TRUE))) stop('Invalid import paths in frozen policy.')
      paths <- file.path(base,names)
      if (!all(file.exists(paths))) stop('Frozen historical import files are missing.')
      imports <- data.frame(file=names,md5=unname(tools::md5sum(paths)))
    }
  }
  list(sources = data.frame(file = basename(files), size = info$size, mtime = as.numeric(info$mtime)),
    code = tools::md5sum(code), caches = tools::md5sum(caches),
    identity_policy = if (is.null(policy_path)) NULL else unname(tools::md5sum(policy_path)), imports=imports)
}

chess_performance_rating <- function(opponents, scores, fallback = 2500) {
  ok <- is.finite(opponents) & is.finite(scores)
  opponents <- opponents[ok]; scores <- scores[ok]
  n <- length(scores)
  if (!n) return(fallback)
  total <- sum(scores)
  if (total <= 0) return(max(0, min(6000, min(opponents) - 800)))
  if (total >= n) return(max(0, min(6000, max(opponents) + 800)))
  f <- function(r) sum(1 / (1 + 10 ^ ((opponents - r) / 400))) - total
  if (f(0) * f(6000) <= 0) return(uniroot(f, c(0, 6000), tol = 1e-8)$root)
  p <- min(.999, max(.001, total / n))
  max(0, min(6000, mean(opponents) + 400 * log10(p / (1 - p))))
}

chess_first_games_evidence <- function(history, n_games = 50L, min_opp_games = 50L) {
  h <- data.table::as.data.table(history)
  data.table::rbindlist(list(
    h[Gw_Before < n_games & Gb_Before >= min_opp_games & !chess_is_nn(White) & !chess_is_nn(Black),
      .(name = White, opponent_rating = Rb_Before, score = WhiteScore)],
    h[Gb_Before < n_games & Gw_Before >= min_opp_games & !chess_is_nn(White) & !chess_is_nn(Black),
      .(name = Black, opponent_rating = Rw_Before, score = BlackScore)]
  ))
}

chess_retro_starts <- function(evidence, players, min_valid = 25L, fallback = 2500) {
  evidence <- data.table::as.data.table(evidence)
  evidence <- evidence[is.finite(opponent_rating) & is.finite(score) & !chess_is_nn(name)]
  estimates <- evidence[, .(qualifying_results = .N,
    performance_rating = if (.N >= min_valid) chess_performance_rating(opponent_rating, score, fallback) else fallback), by = name]
  audit <- data.table::data.table(name = players)
  audit <- merge(audit, estimates, by = "name", all.x = TRUE, sort = FALSE)
  audit[is.na(qualifying_results), qualifying_results := 0L]
  audit[is.na(performance_rating), performance_rating := fallback]
  audit[, start_basis := ifelse(qualifying_results >= min_valid, "first_50_performance", "2500_fallback")]
  audit[chess_is_nn(name), `:=`(performance_rating = 2000, start_basis = "fixed_anonymous_2000")]
  list(map = setNames(audit$performance_rating, audit$name), audit = audit)
}

chess_save_new_rds <- function(value, path) {
  # A numbered chunk is committed only after its complete temporary file exists.
  if (file.exists(path)) stop("Refusing to overwrite a committed rebuild checkpoint: ", path)
  tmp <- paste0(path, ".tmp")
  saveRDS(value, tmp, compress = FALSE)
  if (!file.rename(tmp, path)) stop("Could not commit rebuild checkpoint: ", path)
}

chess_run_pass <- function(games, category, directory, engine, start_map = NULL, chunk_size = 50000L) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  files <- sort(list.files(directory, pattern = "^chunk_[0-9]{5}\\.rds$", full.names = TRUE))
  if (length(files) && !identical(basename(files), sprintf("chunk_%05d.rds", seq_along(files)))) {
    stop("Missing rebuild chunk in ", directory)
  }
  n <- nrow(games)
  if (!n) stop("No games in rebuild pool: ", category)
  state <- NULL; history_rows <- 0L; offset <- 0L; final <- NULL
  if (length(files)) {
    last <- readRDS(tail(files, 1))
    offset <- last$end
    if (offset != min(n, length(files) * chunk_size)) stop("Rebuild chunk boundary differs.")
    state <- last$state; history_rows <- last$history_rows; final <- last$final
    rm(last)
    cat("Resuming", category, "after", offset, "of", n, "games.\n")
  }
  while (offset < n) {
    end <- min(n, offset + chunk_size)
    started <- proc.time()[["elapsed"]]
    result <- engine(games[offset + seq_len(end - offset), ], category,
                     state_cat = state, start_map = start_map)
    result$history$Seq <- history_rows + seq_len(nrow(result$history))
    history_rows <- history_rows + nrow(result$history)
    path <- file.path(directory, sprintf("chunk_%05d.rds", length(files) + 1L))
    chess_save_new_rds(list(end = end, history_rows = history_rows,
      history = result$history, state = result$state, final = result$final), path)
    files <- c(files, path); state <- result$state; final <- result$final; offset <- end
    cat(sprintf("%s: %d/%d games; chunk saved (%.1fs)\n", category, end, n,
                proc.time()[["elapsed"]] - started))
    flush.console()
  }
  stopifnot(history_rows == n)
  list(files = files, state = state, final = final, history_rows = history_rows)
}

chess_install_rebuild <- function(staged, live, backup) {
  dir.create(backup, recursive = TRUE, showWarnings = FALSE)
  marker <- file.path(live, "two_pass_install_in_progress.rds")
  # Recovery also works after a process kill: the marker survives until commit.
  if (file.exists(marker)) {
    receipt <- readRDS(marker)
    for (name in receipt$files) {
      if (name %in% receipt$existing) {
        if (!file.copy(file.path(receipt$backup, name), file.path(live, name), overwrite = TRUE)) stop("Recovery failed: ", name)
      } else if (file.exists(file.path(live, name))) {
        unlink(file.path(live, name))
      }
    }
    unlink(marker)
    cat("Recovered the previous live outputs from an interrupted installation.\n")
  }
  files <- list.files(staged, pattern = "\\.(csv|rds)$")
  checkpoint <- "checkpoint_latest_chess.rds"
  if (!(checkpoint %in% files)) stop("Staged checkpoint is missing.")
  # Checkpoint is installed last; a marker blocks normal updates until finished.
  files <- c(setdiff(files, checkpoint), checkpoint)
  existing <- files[file.exists(file.path(live, files))]
  if (length(existing) && !all(file.copy(file.path(live, existing), backup, overwrite = TRUE))) stop("Could not back up live outputs.")
  if (length(existing) && !identical(unname(tools::md5sum(file.path(live, existing))),
                                   unname(tools::md5sum(file.path(backup, existing))))) stop("Backup checksum mismatch.")
  saveRDS(list(files = files, existing = existing, backup = backup), marker)
  committed <- FALSE
  on.exit({
    if (!committed) cat("Installation interrupted. Live updates are blocked; rerun the two-pass runner to recover.\n")
  }, add = TRUE)
  for (name in files) {
    if (!file.copy(file.path(staged, name), file.path(live, name), overwrite = TRUE)) stop("Install failed: ", name)
    if (!identical(unname(tools::md5sum(file.path(staged, name))), unname(tools::md5sum(file.path(live, name))))) stop("Install checksum mismatch: ", name)
  }
  unlink(marker)
  committed <- TRUE
  cat("Two-pass outputs installed. Previous ratings backed up at:", backup, "\n")
}
