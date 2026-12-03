# Two-pass rebuild helpers. These do not scrape or modify live files on loading.
source("scripts/chess/rating_policy.R", local = TRUE, encoding = "UTF-8")

chess_rebuild_fingerprint <- function(base, policy_path = NULL) {
  files <- sort(list.files(file.path(base, "source"), pattern = "\\.pgn$", full.names = TRUE))
  info <- file.info(files)
  code <- c("scripts/chess/legacy/Chess Ratings - Calculation.R", "scripts/chess/broadcast_dates.R",
    "scripts/chess/performance_helpers.R", "scripts/chess/two_pass_helpers.R",
    "scripts/chess/run_two_pass_rebuild.R", "scripts/chess/identity_helpers.R", "scripts/chess/rating_policy.R",
    "scripts/chess/speed_classification.R", "scripts/chess/speed_classification.py",
    "scripts/chess/prepare_speed_classification.R",
    "scripts/chess/compact_speed_evidence.py",
    "scripts/chess/round_schedule_dates.R", "scripts/chess/audit_schedule_dates.R",
    "scripts/chess/prepare_schedule_dates.R",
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
      names <- sort(policy$import_inputs, method = "radix")
      if (any(!grepl('^imports/pgnmentor/(player_collections/raw/)?[^/\\\\]+\\.pgn$',names)) || any(grepl('..',names,fixed=TRUE))) stop('Invalid import paths in frozen policy.')
      paths <- file.path(base,names)
      if (!all(file.exists(paths))) stop('Frozen historical import files are missing.')
      imports <- data.frame(file=names,md5=unname(tools::md5sum(paths)))
    }
  }
  list(sources = data.frame(file = basename(files), size = info$size, mtime = as.numeric(info$mtime)),
    code = tools::md5sum(code), caches = tools::md5sum(caches),
    identity_policy = if (is.null(policy_path)) NULL else unname(tools::md5sum(policy_path)), imports=imports,
    schedules=if(file.exists(file.path(base,'cache/broadcast_schedule_dates.csv'))) unname(tools::md5sum(file.path(base,'cache/broadcast_schedule_dates.csv'))) else NULL,
    opening_clocks=if (file.exists(file.path(base,"cache/opening_clocks/manifest.json"))) unname(tools::md5sum(file.path(base,"cache/opening_clocks/manifest.json"))) else NULL)
}

chess_performance_rating <- function(opponents, scores, fallback = 2450) {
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

chess_first_play_dates <- function(games) {
  h <- data.table::as.data.table(games)
  if (anyNA(as.Date(h$Date))) stop("Starting-rating evidence requires valid game dates.")
  first <- data.table::rbindlist(list(
    h[, .(first_date = min(as.Date(Date))), by = .(name = White)],
    h[, .(first_date = min(as.Date(Date))), by = .(name = Black)]))
  first <- first[, .(first_date = min(first_date)), by = name]
  setNames(first$first_date, first$name)
}

chess_start_window_end <- function(first_dates, years = 3L) {
  as.Date(lubridate::add_with_rollback(as.Date(first_dates), lubridate::years(years)))
}

chess_start_window_preparation_matches <- function(saved, current) {
  # Only the rating-start method changed. All source preparation/identity code
  # and inputs must still match before reusing already validated games.
  method_files <- c("scripts/chess/two_pass_helpers.R", "scripts/chess/run_two_pass_rebuild.R")
  # Only approved rating defaults and checkpoint-version acceptance changed.
  # Reconstruct exact earlier calculation hashes; other calculation/parser edits
  # must still invalidate prepared games. Preparation and rating passes have
  # separate receipts: no old rating pass is reused for the new model.
  calculation <- "scripts/chess/legacy/Chess Ratings - Calculation.R"
  if (!identical(unname(saved$code[calculation]),unname(current$code[calculation]))) {
    raw <- readBin(calculation,'raw',n=file.info(calculation)$size)
    text <- rawToChar(raw)
    if (grepl('K_NEW    <- 20',text,fixed=TRUE)) {
      previous <- sub('START_R  <- 2450','START_R  <- 2500',text,fixed=TRUE)
      previous <- sub('chess_one_pass_opp_weight_start2450_nn2000_v1','chess_one_pass_opp_weight_start2500_nn2000_v1',previous,fixed=TRUE)
      previous <- sub(', "chess_two_pass_perf40_start2450_nn2000_v1", "chess_two_pass_perf40_start2450_identities_nn2000_cleanup_v1"','',previous,fixed=TRUE)
      temp <- tempfile(fileext='.R');on.exit(unlink(temp),add=TRUE)
      writeBin(charToRaw(previous),temp)
      hashes <- unname(tools::md5sum(temp))
      previous <- sub('K_NEW    <- 20','K_NEW    <- 40',previous,fixed=TRUE)
      writeBin(charToRaw(previous),temp)
      hashes <- c(hashes,unname(tools::md5sum(temp)))
      if (unname(saved$code[calculation]) %in% hashes) method_files <- c(method_files,calculation)
    }
  }
  # Older receipts sorted import filenames using the R session's locale.
  # Compare the exact file/hash pairs in a locale-independent order.
  for (which in c('saved','current')) {
    receipt <- get(which)
    if (!is.null(receipt$imports)) {
      if (anyDuplicated(receipt$imports$file)) return(FALSE)
      receipt$imports <- receipt$imports[order(receipt$imports$file,method='radix'),,drop=FALSE]
      rownames(receipt$imports) <- NULL
    }
    assign(which,receipt)
  }
  if (!identical(names(saved$code), names(current$code))) return(FALSE)
  keep <- !names(current$code) %in% method_files
  saved$code <- saved$code[keep]; current$code <- current$code[keep]
  identical(saved, current)
}

chess_first_games_evidence <- function(history, n_games = 40L, min_opp_games = 50L, first_dates = NULL, max_years = 3L) {
  h <- data.table::as.data.table(history)
  if (is.null(first_dates)) first_dates <- chess_first_play_dates(h)
  evidence <- data.table::rbindlist(list(
    h[Gw_Before < n_games & Gb_Before >= min_opp_games & !chess_is_nn(White) & !chess_is_nn(Black),
      .(name = White, opponent_rating = Rb_Before, score = WhiteScore, game_date = as.Date(Date))],
    h[Gb_Before < n_games & Gw_Before >= min_opp_games & !chess_is_nn(White) & !chess_is_nn(Black),
      .(name = Black, opponent_rating = Rw_Before, score = BlackScore, game_date = as.Date(Date))]
  ))
  evidence[, first_date := as.Date(unname(first_dates[name]))]
  if (anyNA(evidence$first_date)) stop("Missing global debut dates for starting-rating evidence.")
  if (is.null(max_years)) return(evidence)
  evidence[, window_end := chess_start_window_end(first_date, max_years)]
  evidence[game_date >= first_date & game_date < window_end]
}

chess_retro_starts <- function(evidence, players, min_valid = 25L, fallback = 2450) {
  evidence <- data.table::as.data.table(evidence)
  evidence <- evidence[is.finite(opponent_rating) & is.finite(score) & !chess_is_nn(name)]
  estimates <- evidence[, .(qualifying_results = .N,
    performance_rating = if (.N >= min_valid) chess_performance_rating(opponent_rating, score, fallback) else fallback), by = name]
  audit <- data.table::data.table(name = players)
  audit <- merge(audit, estimates, by = "name", all.x = TRUE, sort = FALSE)
  audit[is.na(qualifying_results), qualifying_results := 0L]
  audit[is.na(performance_rating), performance_rating := fallback]
  audit[, start_basis := ifelse(qualifying_results >= min_valid, "first_40_within_3_years_performance", paste0(fallback,"_fallback"))]
  audit[chess_is_nn(name), `:=`(performance_rating = 2000, start_basis = "fixed_anonymous_2000")]
  list(map = setNames(audit$performance_rating, audit$name), audit = audit)
}

# Rank debuts against the frozen original two-pass year-start rankings, using
# the same listing eligibility and pre-1900 activity rule as the website.
chess_top20_debuts <- function(history) {
  h <- data.table::as.data.table(history)
  h[, Date := as.Date(Date)]
  sides <- lapply(c("White", "Black"), function(side) {
    pre <- if (side == "White") "Rw_Before" else "Rb_Before"
    post <- if (side == "White") "Rw_After" else "Rb_After"
    z <- h[, .(name = get(side), date = Date, seq = Seq,
      before = get(pre), after = get(post))]
    data.table::setorder(z, name, date, seq)
    list(counts = z[, .(games = .N, debut = min(date), last = max(date)), by = name],
      years = z[, .(date = date[1], seq = seq[1], elo = before[1],
        last_date = tail(date, 1), last_seq = tail(seq, 1), last_elo = tail(after, 1)),
        by = .(name, year = as.integer(format(date, "%Y")))])
  })
  counts <- data.table::rbindlist(lapply(sides, `[[`, "counts"))[,
    .(games = sum(games), debut = min(debut), last = max(last)), by = name]
  eligible <- counts[games >= chess_listing_minimum(last) & !chess_is_nn(name) & !chess_is_excluded_player(name)]
  years <- data.table::rbindlist(lapply(sides, `[[`, "years"))[name %in% eligible$name]
  data.table::setorder(years, name, year, date, seq)
  starts <- years[, .(elo = round(elo[1])), by = .(name, year)]
  data.table::setorder(years, name, year, last_date, last_seq)
  ends <- years[, .(last_date = tail(last_date, 1), last_elo = tail(last_elo, 1)), by = .(name, year)]
  early <- starts[year < 1900L]
  if (nrow(early)) for (y in seq.int(min(early$year), 1899L)) {
    prior <- ends[year < y][, .SD[.N], by = name]
    as_of <- as.Date(sprintf("%d-01-01", y))
    prior <- prior[!name %in% starts[year == y, name] &
      last_date <= as_of & as_of < chess_start_window_end(last_date, 5L)]
    starts <- data.table::rbindlist(list(starts, prior[, .(name, year = y, elo = round(last_elo))]))
  }
  starts[, debut_rank := data.table::frank(-elo, ties.method = "min"), by = year]
  result <- merge(starts, eligible[, .(name, debut_year = as.integer(format(debut, "%Y")))], by = "name")
  result[year == debut_year & debut_rank <= 20L, .(name, debut_rank, debut_year, baseline_elo = elo)]
}

chess_targeted_starts <- function(original, window, top20) {
  audit <- data.table::copy(original$audit)
  audit[, original_performance_rating := performance_rating]
  audit[, window_performance_rating := unname(window$map[name])]
  audit[, top20_debut := name %in% top20$name]
  audit[, debut_rank := top20$debut_rank[match(name, top20$name)]]
  audit[, safeguard_applied := top20_debut & window_performance_rating < performance_rating & !chess_is_nn(name)]
  audit[safeguard_applied == TRUE, `:=`(performance_rating = window_performance_rating,
    start_basis = "top20_debut_3_year_downward_safeguard")]
  audit[!safeguard_applied & qualifying_results >= 25L & !chess_is_nn(name),
    start_basis := "original_first_40_performance"]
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

# Broadcast metadata and opening-clock evidence can be acquired during source
# preparation. All actual inputs, identity/alias rules and code remain fixed.
chess_expected_preparation_cache_refresh <- function(before,after) {
  for(which in c('before','after')) {
    value<-get(which)
    value$caches<-value$caches[basename(names(value$caches))!='broadcast_tc_cache.csv']
    value$opening_clocks<-NULL
    value$schedules<-NULL
    assign(which,value)
  }
  identical(before,after)
}
