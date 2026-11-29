# Build a conservative metadata identity lookup. Does not run Elo or merge players.
local({
  library(data.table)
  library(readr)
  library(stringr)
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  base <- file.path(root, "Chess", "pipeline_data")
  if (!dir.exists(file.path(base, "source"))) stop("Run from the J-Ratings repository root.")
  status <- system2("python", shQuote(file.path(root, "scripts", "chess", "03_extract_fide_ids.py")))
  if (status != 0) stop("FIDE ID header scan failed.")
  output <- file.path(base, "reference", "fide")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  # Reuse the current calculation's exact name normalization and manual aliases,
  # loading only these definitions, never executing its calculation function.
  parsed <- parse(file = "scripts/chess/legacy/Chess Ratings - Calculation.R", encoding = "UTF-8")
  helpers <- new.env(parent = environment())
  eval(parsed[[1]], helpers)
  expressions <- as.list(body(helpers$run_chess_calculation))[-1]
  for (expr in expressions) {
    if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
        as.character(expr[[2]]) %in% c("normalise_player", "manual_alias_raw")) eval(expr, helpers)
  }
  aliases <- helpers$manual_alias_raw
  aliases <- aliases[!duplicated(names(aliases), fromLast = TRUE)]
  aliases <- aliases[!is.na(aliases) & nzchar(aliases)]
  rated <- unique(rbindlist(lapply(c("classical", "rapid", "blitz", "freestyle"), function(pool) {
    x <- read_csv(file.path(base, "Elo", paste0("final_ratings_", pool, ".csv")), show_col_types = FALSE)
    data.table(name = x$name, pool = pool)
  })))
  paths <- file.path(base, "cache", "fide_ids", paste0(tools::file_path_sans_ext(
    list.files(file.path(base, "source"), pattern = "\\.pgn$")), ".csv"))
  evidence <- rbindlist(lapply(paths, function(path) as.data.table(read_csv(path,
    col_types = cols(source_file = col_character(), raw_name = col_character(),
                     fide_id = col_character(), observations = col_integer())))))
  raw <- unique(evidence$raw_name)
  normalized <- vapply(raw, helpers$normalise_player, character(1))
  source("scripts/chess/identity_helpers.R", local = TRUE, encoding = "UTF-8")
  policy <- chess_load_identity_policy(base)
  checkpoint <- readRDS(file.path(base, "Elo/checkpoint_latest_chess.rds"))
  installed_policy <- !is.null(policy) && identical(checkpoint$identity_policy$id, policy$policy_id)
  mapped <- if (installed_policy) normalized else ifelse(normalized %in% names(aliases), unname(aliases[normalized]), normalized)
  cache_path <- file.path(base, "cache", "alias_map_cache.csv")
  if (!installed_policy && file.exists(cache_path)) {
    cache <- read_csv(cache_path, show_col_types = FALSE)
    index <- match(mapped, cache$raw)
    use <- !is.na(index) & cache$version[index] == "v1"
    mapped[use] <- cache$canonical[index[use]]
  }
  if (installed_policy) {
    identity_map <- setNames(policy$identities$canonical_name, policy$identities$name)
    use <- mapped %in% names(identity_map)
    mapped[use] <- unname(identity_map[mapped[use]])
  }
  map <- data.table(raw_name = raw, normalized_name = normalized, name = mapped)
  # Date-dependent Petrosian identities cannot safely be resolved by name alone.
  ambiguous <- grepl("^Petrosian, (T\\.?|Tigran\\.?)$", map$normalized_name)
  map[ambiguous | !(name %chin% rated$name), name := NA_character_]
  evidence <- merge(evidence, map, by = "raw_name", all.x = TRUE)
  candidates <- evidence[!is.na(name), .(observations = sum(observations),
    source_files = uniqueN(source_file), raw_names = uniqueN(raw_name)), by = .(name, fide_id)]
  candidates[, ids_for_name := uniqueN(fide_id), by = name]
  candidates[, names_for_id := uniqueN(name), by = fide_id]
  candidates[, status := fifelse(ids_for_name > 1L, "conflicting_ids_for_name",
    fifelse(names_for_id > 1L, "id_shared_by_rated_names",
      fifelse(observations < 2L, "single_observation_review", "matched")))]
  accepted <- candidates[status == "matched"]
  conflicts <- candidates[status != "matched"]
  unmatched <- unique(rated[!name %chin% accepted$name])
  unmatched[, reason := fifelse(name %chin% conflicts$name, "review_required", "no_unambiguous_id_evidence")]
  setorder(accepted, name)
  setorder(conflicts, status, name, fide_id)
  write_csv(accepted, file.path(output, "player_fide_map.csv"))
  write_csv(conflicts, file.path(output, "player_fide_review.csv"))
  write_csv(unmatched, file.path(output, "players_without_verified_fide_id.csv"))
  write_csv(evidence, file.path(output, "player_fide_evidence.csv"))
  cat("\nMatched rated identities:", nrow(accepted), "\nReview candidates:", nrow(conflicts),
      "\nUnmatched rated identities:", uniqueN(unmatched$name), "\nSaved to:", output,
      "\nNo ratings, aliases, or website data were changed.\n")
})
