source("scripts/chess/rating_policy.R", local = TRUE, encoding = "UTF-8")

chess_load_identity_policy <- function(base, path = file.path(base, "reference/identity_resolution/active_policy.json")) {
  if (!file.exists(path)) return(NULL)
  policy <- jsonlite::fromJSON(path)
  policy$checksum <- unname(tools::md5sum(path))
  stopifnot(policy$version %in% c(1L, 2L), nzchar(policy$policy_id))
  rows <- policy$identities
  stopifnot(!anyDuplicated(rows$name), all(nzchar(rows$canonical_name)))
  if (policy$version == 1L) stopifnot(all(nzchar(rows$fide_id)))
  if (policy$version == 2L) {
    stopifnot(all(nzchar(rows$player_id)))
    groups <- data.table::as.data.table(rows)[, .(n = data.table::uniqueN(player_id)), by = canonical_name]
    stopifnot(all(groups$n == 1L))
  }
  id_counts <- data.table::as.data.table(rows)[nzchar(fide_id), .(n = data.table::uniqueN(fide_id)), by = canonical_name]
  if (any(id_counts$n != 1L)) stop("Conflicting canonical identity IDs.")
  policy
}

chess_apply_identity_policy <- function(games, policy) {
  if (is.null(policy)) return(games)
  dt <- data.table::copy(data.table::as.data.table(games))
  map <- setNames(policy$identities$canonical_name, policy$identities$name)
  if (!("IdentityOriginalWhite" %in% names(dt))) dt[, IdentityOriginalWhite := White]
  if (!("IdentityOriginalBlack" %in% names(dt))) dt[, IdentityOriginalBlack := Black]
  if (!("IdentityOriginalGameKey" %in% names(dt))) dt[, IdentityOriginalGameKey := GameKey]
  for (column in c("White", "Black")) {
    original <- dt[[paste0("IdentityOriginal", column)]]
    replacement <- unname(map[original])
    replacement[is.na(replacement)] <- original[is.na(replacement)]
    data.table::set(dt, j = column, value = replacement)
  }
  # Preserve every input key and its multiplicity. Do not deduplicate games
  # merely because canonical names now agree (multiple games may be legitimate).
  dt[, GameKey := paste0(IdentityOriginalGameKey, "|identity:", policy$policy_id)]
  dt
}

chess_validate_identity_games <- function(original, mapped, policy, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  original <- data.table::as.data.table(original)
  mapped <- data.table::as.data.table(mapped)
  if (nrow(original) != nrow(mapped)) stop("Identity mapping changed the number of games.")
  if (!identical(original$GameKey, mapped$IdentityOriginalGameKey)) stop("Original game order or keys changed during mapping.")
  counts_before <- original[, .(games_before = .N), by = Category]
  counts_after <- mapped[, .(games_after = .N), by = Category]
  counts <- merge(counts_before, counts_after, by = "Category", all = TRUE)
  data.table::fwrite(counts, file.path(directory, "pool_counts.csv"))
  same_counts <- !anyNA(counts) && all(counts$games_before == counts$games_after)
  self <- mapped[White == Black & !chess_is_nn(White)]
  anonymous_pairs <- mapped[chess_is_nn(White) & chess_is_nn(Black)]
  data.table::fwrite(anonymous_pairs, file.path(directory, "anonymous_pairs.csv"))
  data.table::fwrite(self, file.path(directory, "self_opponents.csv"))
  semantic <- c("Category", "Date", "Event", "White", "Black", "Result")
  # Count with data.table's fast aggregation first. Only the small candidate
  # subset needs string construction and distinct original-name comparisons.
  duplicate_counts <- mapped[, .(games = .N), by = semantic][games > 1L]
  candidates <- mapped[duplicate_counts, on = semantic, nomatch = 0L]
  duplicates <- candidates[, .(games = .N,
    original_pairs = data.table::uniqueN(paste(IdentityOriginalWhite, IdentityOriginalBlack, sep = "\r")),
    sources = paste(sort(unique(SourceFile)), collapse = "; ")), by = semantic]
  introduced <- duplicates[original_pairs > 1L]
  data.table::fwrite(duplicates, file.path(directory, "duplicate_candidates.csv"))
  data.table::fwrite(introduced, file.path(directory, "introduced_duplicate_candidates.csv"))
  # These are candidates, not proven duplicates: missing round/move evidence
  # cannot justify deleting any records. Stop before Elo until investigated.
  ready <- same_counts && nrow(self) == 0L && nrow(introduced) == 0L
  summary <- list(status = if (ready) "PASS" else "NEEDS_CHECKS", policy_id = policy$policy_id,
    games_before = nrow(original), games_after = nrow(mapped), pool_counts_unchanged = same_counts,
    self_opponent_games = nrow(self), duplicate_candidate_groups = nrow(duplicates),
    anonymous_pair_games = nrow(anonymous_pairs),
    introduced_duplicate_candidate_groups = nrow(introduced),
    records_removed = 0L, ratings_calculated = FALSE,
    note = "Duplicate candidates are not automatically deleted. No rating calculation occurs in preparation.")
  jsonlite::write_json(summary, file.path(directory, "summary.json"), auto_unbox = TRUE, pretty = TRUE)
  summary
}
