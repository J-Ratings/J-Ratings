# Source evidence is attached only when it can be reconciled with cached input.
# No source PGNs or extraction caches are edited by these functions.
chess_source_targets <- function(mapped, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  semantic <- c("Category", "Date", "Event", "White", "Black", "Result")
  counts <- mapped[, .N, by = semantic][N > 1L]
  counts <- counts[!chess_is_nn(White) & !chess_is_nn(Black)]
  candidate <- mapped[counts, on = semantic, nomatch = 0L]
  groups <- candidate[, .(games = .N, sources = paste(sort(unique(SourceFile)), collapse = "; ")),
                      by = semantic]
  data.table::fwrite(groups, file.path(directory, "introduced_duplicate_candidates.csv"))
  data.table::fwrite(mapped[White == Black & !chess_is_nn(White)], file.path(directory, "self_opponents.csv"))
  candidate[, unique(CleanupInputRow)]
}

chess_prepare_source_evidence <- function(raw, original_names, parse_date, align_dates) {
  raw <- data.table::copy(data.table::as.data.table(raw))
  raw[, DateRaw := ifelse(!is.na(Date) & nzchar(Date), Date, UTCDate)]
  raw[, Date := as.Date(chess_map_unique(DateRaw, function(x) as.character(parse_date(x)), character(1)))]
  raw[, SourceFile := source_file]
  raw[, White := chess_normalise_names_vector(White)]
  raw[, Black := chess_normalise_names_vector(Black)]
  raw <- align_dates(raw)
  for (column in c("White", "Black")) {
    value <- raw[[column]]
    base <- sub("\\s+\\((wh|bl)\\)$", "", value, ignore.case = TRUE)
    strip <- !(value %in% original_names) & base %in% original_names
    value[strip] <- base[strip]
    petro <- grepl("^Petrosian,\\s*(T\\.?|Tigran\\.?)$", value)
    value[petro] <- ifelse(raw$Date[petro] < as.Date("1990-01-01"), "Petrosian, Tigran V", "Petrosian, Tigran L")
    data.table::set(raw, j = column, value = value)
  }
  raw[, IdentityOriginalGameKey := paste(Date, Event, ifelse(is.na(StudyName), "", StudyName),
                                        White, Black, Result, SourceFile, sep = "|")]
  raw[, `:=`(IdentityOriginalWhite = White, IdentityOriginalBlack = Black)]
  raw[, WhiteElo := suppressWarnings(as.numeric(stringr::str_trim(WhiteElo)))]
  raw[, BlackElo := suppressWarnings(as.numeric(stringr::str_trim(BlackElo)))]
  raw[, `:=`(EvidenceRound = trimws(Round), EvidenceVariant = ifelse(is.na(Variant) | Variant == "", "Standard", Variant),
    EvidenceFEN = ifelse(is.na(FEN), "", FEN), EvidenceHash = mainline_sha256,
    EvidenceMoves = mainline_tokens, EvidencePlies = as.integer(mainline_plies),
    EvidenceSetup = ifelse(is.na(SetUp), "", SetUp), EvidenceSourceGame = as.integer(source_game_number))]
  raw
}

chess_attach_source_evidence <- function(candidate, evidence) {
  g <- data.table::copy(candidate)
  lookup <- c("IdentityOriginalGameKey", "Date", "Event", "SourceFile", "IdentityOriginalWhite",
              "IdentityOriginalBlack", "Result", "WhiteElo", "BlackElo")
  fields <- c("EvidenceRound", "EvidenceVariant", "EvidenceFEN", "EvidenceHash", "EvidenceMoves",
              "EvidencePlies", "EvidenceSetup", "EvidenceSourceGame")
  g[, EvidenceLookupGroup := .GRP, by = lookup]
  for (column in fields) g[, (column) := if (column %in% c("EvidencePlies", "EvidenceSourceGame")) NA_integer_ else NA_character_]
  g[, EvidenceSupported := FALSE]
  if (!nrow(evidence) || !nrow(g)) return(g)
  e <- evidence[g[, ..lookup], on = lookup, nomatch = 0L, allow.cartesian = TRUE]
  # Remove copies caused by several computationally identical input records
  # matching the same source record. Source game number identifies raw records.
  e <- unique(e[, c(lookup, fields), with = FALSE])
  raw_counts <- e[, .(raw_count = .N), by = lookup]
  input_counts <- g[, .(input_count = .N, category_count = data.table::uniqueN(Category)), by = lookup]
  counts <- merge(raw_counts, input_counts, by = lookup)
  profile <- setdiff(fields, "EvidenceSourceGame")
  profiles <- unique(e[, c(lookup, profile), with = FALSE])[, .(profiles = .N), by = lookup]
  counts <- merge(counts, profiles, by = lookup)
  # A single source profile is unambiguous. Several profiles can be reconciled
  # as a multiset only when the cached input has exactly the same multiplicity
  # and one pool: all rating inputs in this lookup group are otherwise identical.
  allowed <- counts[profiles == 1L | (raw_count == input_count & category_count == 1L)]
  if (!nrow(allowed)) return(g)
  ev <- e[allowed, on = lookup, nomatch = 0L]
  single <- ev[profiles == 1L]
  single <- single[!duplicated(single, by = lookup)]
  if (nrow(single)) {
    idx <- single[g, on = lookup, which = TRUE, mult = "first"]
    matched <- which(!is.na(idx))
    for (column in fields) data.table::set(g, i = matched, j = column, value = single[[column]][idx[matched]])
  }
  multi <- ev[profiles > 1L]
  if (nrow(multi)) {
    data.table::setorderv(multi, c(lookup, "EvidenceSourceGame"))
    multi[, EvidenceOccurrence := seq_len(.N), by = lookup]
    g[, EvidenceOccurrence := seq_len(.N), by = lookup]
    join <- c(lookup, "EvidenceOccurrence")
    idx <- multi[g, on = join, which = TRUE, mult = "first"]
    matched <- which(!is.na(idx))
    for (column in fields) data.table::set(g, i = matched, j = column, value = multi[[column]][idx[matched]])
    g[, EvidenceOccurrence := NULL]
  }
  g[, EvidenceSupported := !is.na(EvidenceRound) & nzchar(EvidenceRound) &
      grepl("^[0-9]+(\\.[0-9]+)*[a-zA-Z]?$", EvidenceRound) & grepl("[1-9]", EvidenceRound) &
      !is.na(EvidenceHash) & nzchar(EvidenceHash) & !is.na(EvidenceMoves) & nzchar(EvidenceMoves) &
      !is.na(EvidencePlies) & EvidencePlies >= 4L & !(EvidenceSetup == "1" & EvidenceFEN == "") &
      !(Category == "Freestyle" & EvidenceFEN == "")]
  g[is.na(EvidenceSupported), EvidenceSupported := FALSE]
  g
}

chess_cleanup_identity_records <- function(mapped) {
  g <- data.table::copy(mapped)
  quarantine <- g[IdentityOriginalWhite == IdentityOriginalBlack & !chess_is_nn(IdentityOriginalWhite)]
  quarantine[, CleanupReason := "Unrateable same-name opponents in recovered input; correct opponent is not guessed"]
  g <- g[!CleanupInputRow %in% quarantine$CleanupInputRow]
  eligible <- g[EvidenceSupported %in% TRUE & !chess_is_nn(White) & !chess_is_nn(Black)]
  context <- c("Category", "Date", "Event", "White", "Black", "Result", "SourceFile",
               "EvidenceRound", "EvidenceVariant", "EvidenceFEN")
  exact <- c(context, "EvidenceHash")
  eligible[, EvidenceKeptRow := CleanupInputRow[1L], by = exact]
  copies <- eligible[duplicated(eligible, by = exact)]
  copies[, CleanupReason := "Same canonical players/date/event/round/setup/result and complete mainline"]
  remaining <- eligible[!CleanupInputRow %in% copies$CleanupInputRow]
  multi <- remaining[, .N, by = context][N > 1L]
  prefixes <- remaining[multi, on = context, nomatch = 0L]
  partial <- if (nrow(prefixes)) prefixes[, {
    longest <- which.max(EvidencePlies)
    full <- EvidenceMoves[longest]
    chain <- EvidenceMoves == full | startsWith(full, paste0(EvidenceMoves, " "))
    short <- which(EvidenceMoves != full & EvidencePlies >= 20L)
    if (all(chain) && length(short)) {
      .(CleanupInputRow = CleanupInputRow[short], EvidenceKeptRow = CleanupInputRow[longest])
    } else .(CleanupInputRow = integer(), EvidenceKeptRow = integer())
  }, by = context] else data.table::data.table(CleanupInputRow = integer(), EvidenceKeptRow = integer())
  partial_rows <- g[partial, on = "CleanupInputRow", nomatch = 0L]
  partial_rows[, CleanupReason := "Same round/setup/result; >=20-ply record is an exact prefix of the retained complete record"]
  copies <- data.table::rbindlist(list(copies, partial_rows), use.names = TRUE, fill = TRUE)
  # A duplicate of a truncated record may initially point to another excluded
  # row. Resolve that short chain to the complete record actually retained.
  if (nrow(copies)) {
    links <- setNames(copies$EvidenceKeptRow, copies$CleanupInputRow)
    target <- copies$EvidenceKeptRow
    for (i in seq_len(nrow(copies) + 1L)) {
      next_target <- unname(links[as.character(target)])
      replace <- !is.na(next_target)
      if (!any(replace)) break
      target[replace] <- next_target[replace]
    }
    if (any(target %in% copies$CleanupInputRow)) stop("Duplicate exclusion reference cycle.")
    copies[, EvidenceKeptRow := target]
  }
  removed <- c(quarantine$CleanupInputRow, copies$CleanupInputRow)
  if (nrow(copies) && any(copies$EvidenceKeptRow %in% removed)) stop("Duplicate reference does not point to a retained record.")
  list(games = g[!CleanupInputRow %in% removed], quarantined = quarantine, duplicates = copies)
}

chess_validate_clean_identity_records <- function(original, cleaned, policy, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  g <- cleaned$games
  removed <- c(cleaned$quarantined$CleanupInputRow, cleaned$duplicates$CleanupInputRow)
  stopifnot(!anyDuplicated(removed), !anyDuplicated(g$CleanupInputRow),
    identical(sort(c(g$CleanupInputRow, removed)), seq_len(nrow(original))))
  stable <- c("Date", "Event", "Result", "WhiteElo", "BlackElo", "SourceFile", "Category")
  for (column in stable) stopifnot(identical(original[[column]][g$CleanupInputRow], g[[column]]))
  stopifnot(identical(original$GameKey[g$CleanupInputRow], g$IdentityOriginalGameKey))
  self <- g[White == Black & !chess_is_nn(White)]
  semantic <- c("Category", "Date", "Event", "White", "Black", "Result")
  repeated <- g[, .N, by = semantic][N > 1L]
  candidates <- g[repeated, on = semantic, nomatch = 0L]
  decisions <- candidates[, .(games = .N,
    original_pairs = data.table::uniqueN(paste(IdentityOriginalWhite, IdentityOriginalBlack, sep = "\r")),
    anonymous = any(chess_is_nn(White) | chess_is_nn(Black)),
    verified_different_rounds = all(EvidenceSupported %in% TRUE) && data.table::uniqueN(EvidenceRound) == .N,
    sources = paste(sort(unique(SourceFile)), collapse = "; ")), by = semantic]
  held <- decisions[original_pairs > 1L & !anonymous & !verified_different_rounds]
  board_retained <- data.table::data.table()
  board_uncertain <- data.table::data.table()
  if (!is.null(cleaned$board_groups) && nrow(cleaned$board_groups)) {
    board_retained <- cleaned$board_groups[status %in% c("retained_distinct_legal_records", "retained_ambiguous_source_subset")]
    board_uncertain <- board_retained[status == "retained_ambiguous_source_subset"]
    if (nrow(board_retained)) held <- held[!board_retained, on = semantic]
  }
  counts <- merge(original[, .(games_before = .N), by = Category], g[, .(games_after = .N), by = Category], by = "Category", all = TRUE)
  removed_counts <- data.table::rbindlist(list(cleaned$quarantined, cleaned$duplicates), use.names = TRUE, fill = TRUE)[, .(audited_removals = .N), by = Category]
  counts <- merge(counts, removed_counts, by = "Category", all.x = TRUE)
  counts[is.na(audited_removals), audited_removals := 0L]
  balanced <- !anyNA(counts) && all(counts$games_before - counts$games_after == counts$audited_removals)
  for (pair in list(list(cleaned$quarantined, "quarantined_records.csv"), list(cleaned$duplicates, "duplicate_exclusions.csv"),
                    list(self, "self_opponents.csv"), list(held, "introduced_duplicate_candidates.csv"),
                    list(decisions, "duplicate_candidates.csv"), list(counts, "pool_counts.csv"),
                    list(board_retained, "board_verified_retained.csv"), list(board_uncertain, "retained_source_ambiguities.csv"))) {
    data.table::fwrite(pair[[1]], file.path(directory, pair[[2]]))
  }
  summary <- list(status = if (balanced && !nrow(self) && !nrow(held)) "PASS" else "NEEDS_CHECKS",
    policy_id = policy$policy_id, games_before = nrow(original), games_after = nrow(g),
    quarantined_unrateable_records = nrow(cleaned$quarantined), duplicate_copies_excluded = nrow(cleaned$duplicates),
    all_count_changes_accounted_for = balanced, self_opponent_games = nrow(self),
    introduced_duplicate_candidate_groups = nrow(held),
    board_verified_distinct_groups_retained = if (nrow(board_retained)) sum(board_retained$status == "retained_distinct_legal_records") else 0L,
    ambiguous_source_groups_retained = nrow(board_uncertain),
    verified_distinct_round_groups_retained = sum(decisions$verified_different_rounds),
    unchanged_candidate_groups_retained = nrow(decisions[original_pairs == 1L]), ratings_calculated = FALSE)
  if (summary$status == "PASS" && nrow(board_uncertain)) summary$status <- "PASS_WITH_RETAINED_RECORDS"
  summary$retention_policy <- "Uncertain source subsets are retained and reported, never guessed or deleted. Missing/illegal source support still blocks."
  jsonlite::write_json(summary, file.path(directory, "summary.json"), auto_unbox = TRUE, pretty = TRUE)
  summary
}

chess_write_board_inputs <- function(cleaned, source_lookup, held, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  semantic <- c("Category", "Date", "Event", "White", "Black", "Result")
  held <- data.table::copy(held)
  held[, Date := as.Date(Date)]
  held[, BoardGroup := seq_len(.N)]
  inputs <- cleaned$games[held, on = semantic, nomatch = 0L]
  lookup_groups <- unique(inputs[, .(BoardGroup, EvidenceLookupGroup)])
  sources <- source_lookup[lookup_groups, on = "EvidenceLookupGroup", nomatch = 0L, allow.cartesian = TRUE]
  sources <- unique(sources, by = c("BoardGroup", "EvidenceLookupGroup", "SourceFile", "EvidenceSourceGame"))
  data.table::fwrite(inputs[, .(BoardGroup, EvidenceLookupGroup, CleanupInputRow, Category, Date, Event, White, Black, Result)], file.path(directory, "inputs.csv"))
  data.table::fwrite(sources, file.path(directory, "sources.csv"))
  held
}

chess_apply_board_decisions <- function(cleaned, groups, directory) {
  decisions <- data.table::fread(file.path(directory, "decisions.csv"), encoding = "UTF-8")
  exclusions <- data.table::fread(file.path(directory, "exclusions.csv"), encoding = "UTF-8",
    colClasses = c(CleanupInputRow = "integer", EvidenceKeptRow = "integer", BoardProofHash = "character"))
  if (!setequal(groups$BoardGroup, decisions$BoardGroup) || anyDuplicated(decisions$BoardGroup)) stop("Board verification groups are incomplete.")
  known <- c("verified_duplicate", "retained_distinct_legal_records", "retained_ambiguous_source_subset", "NEEDS_CHECKS")
  if (any(!decisions$status %in% known)) stop("Unknown board verification decision.")
  cleaned$board_groups <- merge(groups, decisions, by = "BoardGroup", all.x = TRUE)
  if (nrow(exclusions)) {
    stopifnot(!anyDuplicated(exclusions$CleanupInputRow),
      all(exclusions$CleanupInputRow %in% cleaned$games$CleanupInputRow),
      all(exclusions$EvidenceKeptRow %in% cleaned$games$CleanupInputRow),
      !any(exclusions$EvidenceKeptRow %in% exclusions$CleanupInputRow))
    allowed_groups <- cleaned$board_groups[status == "verified_duplicate", BoardGroup]
    if (!all(exclusions$BoardGroup %in% allowed_groups)) stop("Exclusion lacks verified duplicate proof.")
    removed <- cleaned$games[exclusions, on = "CleanupInputRow", nomatch = 0L]
    removed[, EvidenceKeptRow := exclusions$EvidenceKeptRow]
    removed[, CleanupReason := exclusions$CleanupReason]
    removed[, BoardProofHash := exclusions$BoardProofHash]
    cleaned$games <- cleaned$games[!CleanupInputRow %in% exclusions$CleanupInputRow]
    cleaned$duplicates <- data.table::rbindlist(list(cleaned$duplicates, removed), use.names = TRUE, fill = TRUE)
    links <- setNames(cleaned$duplicates$EvidenceKeptRow, cleaned$duplicates$CleanupInputRow)
    target <- cleaned$duplicates$EvidenceKeptRow
    for (i in seq_len(nrow(cleaned$duplicates) + 1L)) {
      next_target <- unname(links[as.character(target)])
      replace <- !is.na(next_target)
      if (!any(replace)) break
      target[replace] <- next_target[replace]
    }
    if (!all(target %in% cleaned$games$CleanupInputRow)) stop("Board exclusion reference does not point to a retained record.")
    cleaned$duplicates[, EvidenceKeptRow := target]
  }
  cleaned
}
