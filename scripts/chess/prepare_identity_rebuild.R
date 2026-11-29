# Apply recovered identities and audited source cleanup. NO rating passes.
local({
  suppressPackageStartupMessages({library(data.table); library(jsonlite); library(stringr)})
  source("scripts/chess/identity_helpers.R", local = TRUE, encoding = "UTF-8")
  source("scripts/chess/performance_helpers.R", local = TRUE, encoding = "UTF-8")
  source("scripts/chess/two_pass_helpers.R", local = TRUE, encoding = "UTF-8")
  source("scripts/chess/source_cleanup.R", local = TRUE, encoding = "UTF-8")
  source("scripts/chess/broadcast_dates.R", local = TRUE, encoding = "UTF-8")
  execute <- function() {
    base <- file.path(normalizePath(getwd(), winslash = "/", mustWork = TRUE), "Chess/pipeline_data")
    work <- file.path(base, "rebuilds/full_two_pass_identities_v2")
    dir.create(work, recursive = TRUE, showWarnings = FALSE)
    if (length(list.files(work, pattern = "^pass[12]$"))) stop("Rating passes already exist here; do not replace their preparation.")
    log <- file.path(work, paste0("prepare_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
    sink(log, split = TRUE); on.exit(sink(), add = TRUE)
    started <- proc.time()[["elapsed"]]
    cat("IDENTITY CLEANUP / VALIDATION ONLY. No rating passes or website export.\n")
    status <- system2("python", c(shQuote("scripts/chess/08_freeze_identity_policy.py"),
      "--audit", shQuote(file.path(base, "reference/identity_resolution_unmerged")), "--work", shQuote(work)))
    if (status != 0L) stop("Identity policy freeze failed.")
    policy_path <- file.path(work, "identity_policy.json")
    policy <- chess_load_identity_policy(base, policy_path)
    previous <- file.path(base, "rebuilds/unmerged_identity_inputs_v1")
    old_receipt <- readRDS(file.path(previous, "input_receipt.rds"))
    current <- chess_rebuild_fingerprint(base, policy_path)
    if (!identical(old_receipt$sources, current$sources) || !identical(old_receipt$caches, current$caches)) {
      stop("Source PGNs or original classification/alias caches changed. Do not reuse stale preparation.")
    }
    cat("[1/5] Loading recovered inputs; the 52-minute preparation is NOT repeated.\n")
    prepared <- readRDS(file.path(previous, "prepared_games.rds"))
    if (!isTRUE(prepared$legacy_name_merges_disabled) || !is.null(prepared$identity_policy)) stop("Expected unmerged inputs.")
    original <- as.data.table(prepared$games)
    original[, CleanupInputRow := seq_len(.N)]
    mapped <- chess_apply_identity_policy(original, policy)
    cat("[2/5] Selecting source evidence for repeated games.\n")
    candidate_rows <- chess_source_targets(mapped, file.path(work, "source_targets"))
    status <- system2("python", c(shQuote("scripts/chess/09_audit_flagged_pgns.py"),
      "--validation-dir", shQuote(file.path(work, "source_targets")),
      "--output", shQuote(file.path(work, "source_audit"))))
    if (status != 0L) stop("Source scan failed; completed files remain saved.")
    cat("[3/5] Reconciling original rounds and moves with the recovered input records.\n")
    parsed <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R", encoding = "UTF-8")
    helpers <- new.env(parent = environment()); eval(parsed[[1]], helpers)
    for (expr in as.list(body(helpers$run_chess_calculation))[-1]) {
      if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
          as.character(expr[[2]]) == "parse_pgn_date") eval(expr, helpers)
    }
    files <- list.files(file.path(work, "source_audit"), pattern = "\\.csv$", full.names = TRUE)
    raw <- if (length(files)) rbindlist(lapply(files, fread, colClasses = "character", encoding = "UTF-8"), fill = TRUE) else data.table()
    if (nrow(raw)) raw <- chess_prepare_source_evidence(raw, unique(c(original$White, original$Black)),
      helpers$parse_pgn_date, normalise_broadcast_dates)
    candidate <- chess_attach_source_evidence(mapped[candidate_rows], raw)
    lookup <- c("IdentityOriginalGameKey", "Date", "Event", "SourceFile", "IdentityOriginalWhite", "IdentityOriginalBlack", "Result")
    assignments <- unique(candidate[, c(lookup, "WhiteElo", "BlackElo", "EvidenceLookupGroup"), with = FALSE])
    source_lookup <- raw[assignments, on = c(lookup, "WhiteElo", "BlackElo"), nomatch = 0L, allow.cartesian = TRUE]
    source_lookup[, SourceSupportMatch := "exact_metadata"]
    missing <- assignments[!EvidenceLookupGroup %in% source_lookup$EvidenceLookupGroup]
    if (nrow(missing)) {
      fallback <- raw[missing, on = lookup, nomatch = 0L, allow.cartesian = TRUE]
      fallback[, SourceSupportMatch := "same source/context/names; Elo annotation differs"]
      source_lookup <- rbindlist(list(source_lookup, fallback), use.names = TRUE, fill = TRUE)
    }
    source_fields <- c("EvidenceLookupGroup", "SourceFile", "EvidenceSourceGame", "EvidenceRound", "EvidenceVariant",
                       "EvidenceFEN", "EvidenceMoves", "EvidencePlies", "EvidenceSetup", "SourceSupportMatch")
    source_lookup <- unique(source_lookup[, ..source_fields])
    evidence_columns <- grep("^Evidence", names(candidate), value = TRUE)
    for (column in evidence_columns) {
      value <- if (is.logical(candidate[[column]])) rep(FALSE, nrow(mapped)) else
        if (is.integer(candidate[[column]])) rep(NA_integer_, nrow(mapped)) else rep(NA_character_, nrow(mapped))
      value[candidate_rows] <- candidate[[column]]
      set(mapped, j = column, value = value)
    }
    rm(raw, candidate); gc(verbose = FALSE)
    cat("[4/5] Cleaning supported duplicate copies and quarantining unrateable named self-records.\n")
    cleaned <- chess_cleanup_identity_records(mapped)
    summary <- chess_validate_clean_identity_records(original, cleaned, policy, file.path(work, "validation"))
    if (summary$introduced_duplicate_candidate_groups > 0L) {
      cat("[4b/5] Replaying only the remaining cached move records; no PGN scan.\n")
      held <- fread(file.path(work, "validation/introduced_duplicate_candidates.csv"), encoding = "UTF-8")
      board_directory <- file.path(work, "board_verification")
      board_groups <- chess_write_board_inputs(cleaned, source_lookup, held, board_directory)
      status <- system2("python", c(shQuote("scripts/chess/11_verify_remaining_games.py"),
        "--inputs", shQuote(file.path(board_directory, "inputs.csv")),
        "--sources", shQuote(file.path(board_directory, "sources.csv")), "--output", shQuote(board_directory)))
      if (status != 0L) stop("Targeted board verification failed; ratings remain untouched.")
      cleaned <- chess_apply_board_decisions(cleaned, board_groups, board_directory)
      summary <- chess_validate_clean_identity_records(original, cleaned, policy, file.path(work, "validation"))
    }
    print(summary)
    if (!summary$status %in% c("PASS", "PASS_WITH_RETAINED_RECORDS")) {
      cat("NEEDS_CHECKS: nothing activated; no ratings calculated. Reports:", file.path(work, "validation"), "\n")
      return(invisible(NULL))
    }
    if (!identical(current, chess_rebuild_fingerprint(base, policy_path))) stop("Inputs changed during validation.")
    cat("[5/5] Saving validated preparation for the two rating passes.\n")
    g <- cleaned$games
    setorder(g, Category, Date, Event, White, Black, ResultCode, SourceFile, GameKey)
    prepared$games <- g
    prepared$identity_policy <- list(id = policy$policy_id, checksum = policy$checksum)
    exclusions <- rbindlist(list(cleaned$quarantined, cleaned$duplicates), use.names = TRUE, fill = TRUE)
    fwrite(exclusions, file.path(work, "identity_cleanup.csv"))
    prepared$cleanup_policy <- list(version = 1L, ledger_md5 = unname(tools::md5sum(file.path(work, "identity_cleanup.csv"))))
    saveRDS(prepared, file.path(work, "prepared_games.rds.tmp"), compress = FALSE)
    if (!file.copy(file.path(work, "prepared_games.rds.tmp"), file.path(work, "prepared_games.rds"), overwrite = TRUE)) stop("Could not save prepared data.")
    unlink(file.path(work, "prepared_games.rds.tmp"))
    saveRDS(current, file.path(work, "preparation_receipt.rds"))
    active <- file.path(base, "reference/identity_resolution/active_policy.json")
    dir.create(dirname(active), recursive = TRUE, showWarnings = FALSE)
    if (file.exists(active)) {
      if (!identical(unname(tools::md5sum(policy_path)), unname(tools::md5sum(active)))) {
        stop("A different identity policy is active. Validated preparation was saved, but activation needs review.")
      }
    } else if (!file.copy(policy_path, paste0(active, ".tmp"), overwrite = TRUE) ||
               !file.rename(paste0(active, ".tmp"), active)) stop("Could not activate validated identity policy.")
    cat(sprintf("PREPARATION AND VALIDATION PASSED: %.1fs. No ratings calculated.\n", proc.time()[["elapsed"]] - started))
    cat("The full two-pass runner can now reuse this saved dataset.\n")
    beepr::beep(1)
  }
  withCallingHandlers(execute(), error = function(e) {
    cat("IDENTITY PREPARATION STOPPED:", conditionMessage(e), "\n")
    try(beepr::beep("sword"), silent = TRUE)
  }, interrupt = function(e) try(beepr::beep("sword"), silent = TRUE))
})
