# Full historical rebuild, resumable in 50,000-game chunks. No scraping of PGNs.
local({
  suppressPackageStartupMessages({
    library(data.table); library(dplyr); library(readr); library(lubridate); library(tictoc)
  })
  source("scripts/chess/performance_helpers.R", local = TRUE, encoding = "UTF-8")
  source("scripts/chess/two_pass_helpers.R", local = TRUE, encoding = "UTF-8")
  source("scripts/chess/identity_helpers.R", local = TRUE, encoding = "UTF-8")
  parsed <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R", encoding = "UTF-8")
  for (expr in parsed) {
    if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
        as.character(expr[[2]]) %in% c("run_chess_calculation", "chess_failure_sound")) eval(expr)
  }
  execute <- function() {
    if (.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
      previous_ctype <- Sys.getlocale('LC_CTYPE')
      if (!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8'))) stop('A UTF-8 locale is required for accented player names.')
      on.exit(Sys.setlocale('LC_CTYPE',previous_ctype),add=TRUE)
    }
    overall_started <- proc.time()[["elapsed"]]
    repo <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
    base <- file.path(repo, "Chess/pipeline_data")
    policy_path <- file.path(base, "reference/identity_resolution/active_policy.json")
    identity_policy <- chess_load_identity_policy(base, policy_path)
    if (isTRUE(identity_policy$shared_fide_id_merge_rule)) {
      ids <- as.data.table(identity_policy$identities)
      collisions <- ids[nzchar(fide_id),.(people=uniqueN(player_id)),by=fide_id][people>1L]
      if (nrow(collisions)) stop('Shared FIDE IDs must be consolidated first. Run scripts/chess/prepare_shared_fide_rebuild.R.')
    }
    if (is.null(identity_policy) && file.exists(file.path(base, "reference/identity_resolution/alias_proposals.csv"))) {
      stop("Run scripts/chess/prepare_identity_rebuild.R first. Identity proposals have not passed full-data validation.")
    }
    work <- file.path(base, if (is.null(identity_policy)) "rebuilds/full_two_pass_v1" else "rebuilds/full_two_pass_identities_v2")
    if (!is.null(identity_policy$rebuild_work)) {
      if (!grepl("^[a-zA-Z0-9_]+$", identity_policy$rebuild_work)) stop("Invalid registry rebuild directory.")
      work <- file.path(base, "rebuilds", identity_policy$rebuild_work)
    }
    preparation_work <- work
    work <- file.path(preparation_work, "top20_start_window_3y_k20_start2450_perf40_v1")
    staged <- file.path(work, "outputs")
    dir.create(staged, recursive = TRUE, showWarnings = FALSE)
    log <- file.path(work, paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
    sink(log, split = TRUE)
    on.exit(sink(), add = TRUE)
    cat("Full Chess two-pass rebuild. Log:", log, "\n")
    cat("All source PGNs; existing name/eligibility rules; pass 1 starts at 2450.\n")
    cat("Base K is 20 from debut in BOTH passes; opponent credibility weighting is unchanged.\n")
    cat("Pass 2: first-40 estimates; three-year check only for original top-20 debuts, downward only.\n")
    cat("Opponents need 50 prior games; at least 25 qualifying results, otherwise start at 2450.\n")
    cat("Unqualified players retain 2450. Each pool has independent starting estimates.\n")
    cat("NN is fixed at 2000 in both passes and is excluded from performance estimation.\n")
    baseline_work <- preparation_work
    if (!is.null(identity_policy$start_rank_baseline_work)) {
      if (!grepl("^[a-zA-Z0-9_]+$",identity_policy$start_rank_baseline_work)) stop("Invalid starting-rank baseline directory.")
      baseline_work <- file.path(base,"rebuilds",identity_policy$start_rank_baseline_work)
    }
    baseline_paths <- file.path(baseline_work, "outputs", paste0("game_history_", c("blitz", "rapid", "classical", "freestyle"), ".csv"))
    if (!all(file.exists(baseline_paths))) stop("Frozen original two-pass histories are required; no rating passes were started.")
    baseline_md5 <- tools::md5sum(baseline_paths)
    fingerprint <- function() {
      receipt <- chess_rebuild_fingerprint(base, if (is.null(identity_policy)) NULL else policy_path)
      receipt
    }
    receipt_path <- file.path(preparation_work, "preparation_receipt.rds")
    prepared_path <- file.path(preparation_work, "prepared_games.rds")
    if (!is.null(identity_policy)) {
      validation <- jsonlite::fromJSON(file.path(preparation_work, "validation/summary.json"))
      if (!validation$status %in% c("PASS", "PASS_WITH_RETAINED_RECORDS") || validation$policy_id != identity_policy$policy_id ||
          !file.exists(prepared_path) || !file.exists(receipt_path)) {
        stop("Identity preparation is not validated. Run prepare_identity_rebuild.R; no rating passes were started.")
      }
    }
    if (file.exists(receipt_path) && file.exists(prepared_path)) {
      if (!chess_start_window_preparation_matches(readRDS(receipt_path), fingerprint())) {
        stop("Source files, calculation code or classification/alias caches changed since preparation. Do not resume this rebuild with different inputs.")
      }
      cat("Reusing checkpointed preparation.\n")
    } else {
      cat("Preparing all games once; live rating outputs remain untouched.\n")
      run_chess_calculation(prepare_only_dir = preparation_work)
      chess_save_new_rds(fingerprint(), receipt_path)
    }
    baseline_receipt <- file.path(work, "baseline_receipt.rds")
    if (file.exists(baseline_receipt)) {
      if (!identical(readRDS(baseline_receipt), baseline_md5)) stop("Frozen debut-ranking baseline changed; do not resume these passes.")
    } else chess_save_new_rds(baseline_md5, baseline_receipt)
    method_receipt <- file.path(work, "rating_input_receipt.rds")
    if (file.exists(method_receipt)) {
      if (!identical(readRDS(method_receipt), fingerprint())) stop("Inputs or code changed since these rating passes started. Do not reuse their checkpoints.")
    } else chess_save_new_rds(fingerprint(), method_receipt)
    installed <- file.path(work, "installed.rds")
    if (file.exists(installed)) {
      cat("This full rebuild is already installed. Refreshing website export only.\n")
      source("scripts/chess/02_write_json.R", local = TRUE, encoding = "UTF-8")
      return(invisible(NULL))
    }
    prepared <- readRDS(prepared_path)
    # Cached game preparation may contain earlier rating defaults; reuse it
    # only after the exact rating-default compatibility check above passes.
    if (!identical(as.numeric(prepared$settings$K_NORMAL),20)) stop("Expected normal base K=20.")
    prepared$settings$K_NEW <- 20
    prepared$settings$START_R <- 2450
    expected_policy <- if (is.null(identity_policy)) NULL else list(id = identity_policy$policy_id, checksum = identity_policy$checksum)
    if (!identical(prepared$identity_policy, expected_policy)) stop("Prepared data uses a different identity policy.")
    if (!is.null(identity_policy)) {
      ledger <- file.path(preparation_work, "identity_cleanup.csv")
      if (is.null(prepared$cleanup_policy) || !file.exists(ledger) ||
          !identical(prepared$cleanup_policy$ledger_md5, unname(tools::md5sum(ledger)))) stop("Cleanup exclusion ledger is missing or changed.")
    }
    games <- as.data.table(prepared$games)
    if (!is.null(identity_policy) && identity_policy$version == 2L) {
      missing_names <- setdiff(unique(c(games$White,games$Black)),identity_policy$identities$canonical_name)
      if (length(missing_names)) stop(length(missing_names),
        ' prepared player names are missing from the registry. Run prepare_new_player_registry.R before calculating ratings.')
    }
    if (any(chess_is_excluded_player(games$White) | chess_is_excluded_player(games$Black))) {
      stop("Prepared data contains excluded players. Run scripts/chess/prepare_player_exclusions.R before recalculating.")
    }
    engine_env <- new.env(parent = environment())
    for (name in names(prepared$settings)) assign(name, prepared$settings[[name]], envir = engine_env)
    wanted <- c("expected_score", "opponent_weight", "run_elo_checkpoint_category", "elo_gate_by_date", "parse_history_date")
    for (expr in as.list(body(run_chess_calculation))[-1]) {
      if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
          as.character(expr[[2]]) %in% wanted) eval(expr, engine_env)
    }
    categories <- c("Blitz", "Rapid", "Classical", "Freestyle")
    states <- list(); audits <- list()
    total_started <- proc.time()[["elapsed"]]
    for (catg in categories) {
      cat("\n==========", catg, "==========\n")
      g <- games[Category == catg]
      started <- proc.time()[["elapsed"]]
      pass1 <- chess_run_pass(g, catg, file.path(work, "pass1", tolower(catg)), engine_env$run_elo_checkpoint_category)
      cat(sprintf("%s PASS 1: %.1fs elapsed in this invocation\n", catg, proc.time()[["elapsed"]] - started))
      first_dates <- chess_first_play_dates(g)
      evidence <- rbindlist(lapply(pass1$files, function(path) chess_first_games_evidence(readRDS(path)$history, first_dates = first_dates, max_years = NULL)))
      players <- unique(c(g$White, g$Black))
      original <- chess_retro_starts(evidence, players)
      window <- chess_retro_starts(evidence[game_date < chess_start_window_end(first_date)], players)
      baseline_path <- file.path(baseline_work, "outputs", paste0("game_history_", tolower(catg), ".csv"))
      if (!file.exists(baseline_path)) stop("Frozen original two-pass history is required for top-20 debut selection: ", baseline_path)
      top20 <- chess_top20_debuts(fread(baseline_path,
        select = c("Seq", "Date", "White", "Black", "Rw_Before", "Rb_Before", "Rw_After", "Rb_After")))
      if (!is.null(identity_policy)) {
        aliases <- setNames(identity_policy$identities$canonical_name,trimws(identity_policy$identities$name))
        mapped <- unname(aliases[trimws(top20$name)])
        top20[!is.na(mapped),name:=mapped[!is.na(mapped)]]
        setorder(top20,debut_rank)
        top20 <- unique(top20,by='name')
      }
      starts <- chess_targeted_starts(original, window, top20)
      fwrite(top20, file.path(work, paste0("top20_debut_baseline_", tolower(catg), ".csv")))
      cat("Top-20 debut safeguard lowered", sum(starts$audit$safeguard_applied), "of", length(players), "starting estimates; no increases.\n")
      starts$audit[, first_recorded_game := as.Date(unname(first_dates[name]))]
      starts$audit[, evidence_window_end_exclusive := chess_start_window_end(first_recorded_game)]
      starts$audit[, max_evidence_years := 3L]
      starts$audit[, category := catg]
      audits[[catg]] <- starts$audit
      fwrite(starts$audit, file.path(work, paste0("retro_starts_", tolower(catg), ".csv")))
      cat("Performance starts:", sum(starts$audit$qualifying_results >= 25L), "of", length(players), "players.\n")
      rm(evidence)
      started <- proc.time()[["elapsed"]]
      pass2 <- chess_run_pass(g, catg, file.path(work, "pass2", tolower(catg)),
                              engine_env$run_elo_checkpoint_category, start_map = starts$map)
      if (!is.null(identity_policy) && identity_policy$version == 2L) {
        if (!all(pass2$final$name %in% identity_policy$identities$canonical_name)) {
          stop("Rating output contains a noncanonical alias; nothing installed.")
        }
        expected_names <- unique(c(g$White, g$Black))
        if (!setequal(pass2$final$name, expected_names)) stop("Rating output lost or added player identities; nothing installed.")
      }
      cat(sprintf("%s PASS 2: %.1fs elapsed in this invocation\n", catg, proc.time()[["elapsed"]] - started))
      history_path <- file.path(staged, paste0("game_history_", tolower(catg), ".csv"))
      for (i in seq_along(pass2$files)) {
        h <- readRDS(pass2$files[[i]])$history
        fwrite(h, history_path, append = i > 1L, col.names = i == 1L)
      }
      fwrite(pass2$final, file.path(staged, paste0("final_ratings_", tolower(catg), ".csv")))
      state <- pass2$state
      state$last_game_key <- tail(g$GameKey, 1)
      state$last_date <- max(as.Date(g$Date))
      states[[catg]] <- state
      # Same eligibility, rounding and peak-date tie rules as the normal pipeline.
      h <- read_csv(history_path, show_col_types = FALSE,
        col_select = c("Date", "White", "Black", "Rw_After", "Rb_After")) %>%
        mutate(Date = engine_env$parse_history_date(Date)) %>% filter(!is.na(Date))
      peak <- chess_peak_table(h) %>% filter(!chess_is_nn(Player))
      final <- pass2$final %>% rename(Player = name, final_rating = rating)
      if (tolower(catg) == "freestyle") {
        peak <- peak %>% left_join(final, by = "Player") %>% filter(!is.na(games) & games >= 10)
      } else {
        peak <- peak %>% mutate(req = chess_map_unique(peak_date, function(d) {
          gate <- engine_env$elo_gate_by_date(d); if (is.na(gate)) 0 else gate
        }, numeric(1))) %>% left_join(final, by = "Player") %>% filter(peak_rating >= req)
      }
      peak <- peak %>% select(Player, games, final_rating, peak_rating, peak_date) %>% arrange(desc(peak_rating), Player)
      fwrite(peak, file.path(staged, paste0("peak_ratings_", tolower(catg), ".csv")))
      rm(h, pass1, pass2, starts, g)
      gc(verbose = FALSE)
    }
    checkpoint <- list(method_version = if (is.null(identity_policy)) "chess_two_pass_perf40_start2450_nn2000_v1" else "chess_two_pass_perf40_start2450_identities_nn2000_cleanup_v1",
      saved_at = Sys.time(), updated_to = max(as.Date(games$Date)),
      run_start_date = prepared$run_start_date, run_end_date = prepared$run_end_date,
      settings = prepared$settings, categories = states,
      retro_start_settings = list(first_games = 40L, min_opponent_games = 50L, min_qualifying_results = 25L,
        max_elapsed_years = 3L, window_end_exclusive = TRUE, start_policy_version = "perf40_start2450_top20_debut_within3y_downward_v1",
        target = "original_two_pass_top20_debut_including_ties", downward_only = TRUE,
        fallback = 2450, performance_bounds = c(0, 6000), incremental_new_players = "2450 until next historical rebuild"))
    if (!is.null(expected_policy)) checkpoint$identity_policy <- expected_policy
    if (!is.null(prepared$cleanup_policy)) {
      checkpoint$cleanup_policy <- prepared$cleanup_policy
      if (!file.copy(file.path(preparation_work, "identity_cleanup.csv"), file.path(staged, "identity_cleanup.csv"), overwrite = TRUE)) stop("Could not stage the cleanup ledger.")
    }
    if (!is.null(prepared$career_gap_settings)) {
      checkpoint$career_gap_settings <- prepared$career_gap_settings
      checkpoint$career_windows <- prepared$career_windows
    }
    checkpoint$opening_clock_version <- "opening_clocks_five_moves_v1"
    checkpoint$import_filter_version <- "published_elo_from_197107_v1"
    checkpoint$fixed_opponents <- list(NN = 2000)
    saveRDS(checkpoint, file.path(staged, "checkpoint_latest_chess.rds"))
    fwrite(prepared$manifest, file.path(staged, "processed_source_manifest.csv"))
    fwrite(rbindlist(audits), file.path(staged, "retro_start_ratings.csv"))
    if (!identical(readRDS(method_receipt), fingerprint())) stop("Inputs changed while rebuilding; live outputs were not installed.")
    if (!identical(baseline_md5, tools::md5sum(baseline_paths))) stop("Frozen debut-ranking baseline changed; outputs were not installed.")
    backup <- file.path(work, "previous_live_outputs")
    chess_install_rebuild(staged, file.path(base, "Elo"), backup)
    chess_save_new_rds(list(installed_at = Sys.time(), updated_to = checkpoint$updated_to), installed)
    cat(sprintf("ALL POOLS / BOTH PASSES: %.1fs in this invocation (excludes preparation/export).\n", proc.time()[["elapsed"]] - total_started))
    cat("Exporting the completed two-pass ratings for the website.\n")
    source("scripts/chess/02_write_json.R", local = TRUE, encoding = "UTF-8")
    cat(sprintf("TOTAL FULL REBUILD (preparation + passes + export): %.1fs\n", proc.time()[["elapsed"]] - overall_started))
    cat("FULL TWO-PASS REBUILD COMPLETE.\n")
  }
  withCallingHandlers(execute(), error = chess_failure_sound, interrupt = chess_failure_sound)
})
