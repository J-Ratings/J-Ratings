# ============================================================
# Export Chess ratings + history to JSON for website (4 categories)
#
# Inputs (per category, from sports/chess/outputs):
#   - final_ratings_<cat>.csv
#   - game_history_<cat>.csv
#
# Outputs (per category, under sports/chess/data/<cat>/):
#   - meta.json                      { updated_to: "YYYY-MM-DD" }
#   - players.json                   (includes active + last_game)
#   - snapshots/era_starts.json
#   - snapshots/years.json
#   - snapshots/<year>.json
#   - history/<player_id>.json       (includes event)
#   - games/<player_id>.json         (includes event)
#
# Notes:
#  - Eligibility is enforced at EXPORT time using game counts computed from
#    the DEDUPED history (NOT trusting final_ratings_<cat>.csv$games).
#  - active is TRUE only if last_game >= (updated_to - 3 years).
#  - event is included as an alias of tournament because your JS reads d.event/g.event
# ============================================================

library(data.table)
library(readr)
library(jsonlite)
library(stringi)
library(lubridate)
library(tictoc)

options(stringsAsFactors = FALSE)

# -----------------------------
# Settings
# -----------------------------
MIN_GAMES_EXPORT <- 50L
ACTIVE_YEARS_CUTOFF <- 3L

# -----------------------------
# Paths
# -----------------------------
repo_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(repo_dir, "scripts/chess/rating_policy.R"), local = TRUE, encoding = "UTF-8")
source(file.path(repo_dir, "scripts/chess/website_io.R"), local = TRUE, encoding = "UTF-8")
if (!dir.exists(file.path(repo_dir, "Chess", "pipeline_data"))) {
  stop("Run this script from the J-Ratings repository root.")
}

# Read rating CSVs from Go-Go-Ratings working folder
src_dir <- file.path(repo_dir, "Chess", "pipeline_data", "Elo")

# Write website JSON to GitHub repo
data_root <- file.path(repo_dir, "Chess", "data")

# -----------------------------
# Helpers
# -----------------------------
slug <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- tolower(trimws(x))
  x <- gsub("[^a-z0-9]+", "-", x)
  gsub("(^-+|-+$)", "", x)
}

parse_date_robust <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- as.character(x)
  
  out <- rep(as.Date(NA), length(x))
  
  # numeric day-count like "7851" or "-47116"
  is_num <- grepl("^-?\\d+$", x)
  if (any(is_num)) out[is_num] <- as.Date(as.integer(x[is_num]), origin = "1970-01-01")
  
  # ISO date like "2026-01-31"
  is_iso <- !is_num & grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  if (any(is_iso)) out[is_iso] <- as.Date(x[is_iso], format = "%Y-%m-%d")
  
  # fallbacks
  need <- is.na(out)
  if (any(need)) out[need] <- suppressWarnings(lubridate::ymd(x[need]))
  need2 <- is.na(out)
  if (any(need2)) out[need2] <- suppressWarnings(lubridate::dmy(x[need2]))
  
  out
}

era_label <- function(d) as.character(lubridate::year(d))

normalise_tournament <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x) | x == ""] <- "Chess"
  x
}

result_display <- function(res) {
  r <- trimws(as.character(res))
  ifelse(r == "1/2-1/2", "½-½", r)
}

safe_read_csv_dt <- function(path) {
  as.data.table(readr::read_csv(path, show_col_types = FALSE, locale = locale(encoding = "UTF-8")))
}

write_json_fast <- function(obj, path) {
  chess_write_json_atomic(obj, path)
}

count_games_from_history <- function(gh_dt) {
  cnt_w <- gh_dt[, .N, by = White]
  setnames(cnt_w, c("White","N"), c("name","Nw"))
  
  cnt_b <- gh_dt[, .N, by = Black]
  setnames(cnt_b, c("Black","N"), c("name","Nb"))
  
  cnt <- merge(cnt_w, cnt_b, by = "name", all = TRUE)
  cnt[is.na(Nw), Nw := 0L]
  cnt[is.na(Nb), Nb := 0L]
  cnt[, games := as.integer(Nw + Nb)]
  cnt[, .(name, games)]
}

last_game_from_history <- function(gh_dt) {
  long <- rbindlist(list(
    gh_dt[, .(name = White, date = Date)],
    gh_dt[, .(name = Black, date = Date)]
  ), use.names = TRUE)
  
  long <- long[!is.na(name) & nzchar(name) & !is.na(date)]
  long[, .(last_game = max(date, na.rm = TRUE)), by = name]
}

# -----------------------------
# Categories
# -----------------------------
cats <- data.table(
  Category = c("Blitz", "Rapid", "Classical", "Freestyle"),
  folder   = c("blitz", "rapid", "classical", "freestyle")
)
cats[, final_csv := file.path(src_dir, paste0("final_ratings_", folder, ".csv"))]
cats[, hist_csv  := file.path(src_dir, paste0("game_history_", folder, ".csv"))]
cats[, out_dir   := file.path(data_root, folder)]

# -----------------------------
# Export loop
# -----------------------------
for (k in seq_len(nrow(cats))) {
  catg      <- cats$Category[k]
  folder    <- cats$folder[k]
  final_csv <- cats$final_csv[k]
  hist_csv  <- cats$hist_csv[k]
  out_dir   <- cats$out_dir[k]
  
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("Category:", catg, "\n")
  cat("Inputs:\n  ", final_csv, "\n  ", hist_csv, "\n", sep = "")
  
  if (!file.exists(final_csv)) {
    cat("Missing final CSV, skipping.\n")
    next
  }
  if (!file.exists(hist_csv)) {
    cat("Missing history CSV, skipping.\n")
    next
  }
  
  tictoc::tic(paste("Website JSON:", catg))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  history_out   <- file.path(out_dir, "history")
  games_out     <- file.path(out_dir, "games")
  snapshots_out <- file.path(out_dir, "snapshots")
  dir.create(history_out,   recursive = TRUE, showWarnings = FALSE)
  dir.create(games_out,     recursive = TRUE, showWarnings = FALSE)
  dir.create(snapshots_out, recursive = TRUE, showWarnings = FALSE)
  
  final_raw <- safe_read_csv_dt(final_csv)
  gh_raw    <- safe_read_csv_dt(hist_csv)
  
  # Basic schema checks
  if (!all(c("name", "rating") %in% names(final_raw))) {
    stop("Final CSV missing required columns: name, rating (", folder, ")")
  }
  if (!all(c("Date","White","Black","Rw_Before","Rb_Before","Rw_After","Rb_After") %in% names(gh_raw))) {
    stop("History CSV missing required columns (", folder, ").")
  }
  
  # -----------------------------
  # Clean history (this is the history you will export from)
  # -----------------------------
  gh <- copy(gh_raw)
  
  gh[, Date := parse_date_robust(Date)]
  gh <- gh[!is.na(Date)]
  
  gh[, White := trimws(as.character(White))]
  gh[, Black := trimws(as.character(Black))]
  gh <- gh[nzchar(White) & nzchar(Black)]
  gh <- gh[!chess_is_excluded_player(White) & !chess_is_excluded_player(Black)]
  
  # Tournament / event field
  if ("Event" %in% names(gh)) {
    gh[, tournament := normalise_tournament(Event)]
  } else {
    gh[, tournament := "Chess"]
  }
  
  # Result display (kept for GameKey + games JSON)
  if ("Result" %in% names(gh)) {
    gh[, result := result_display(Result)]
  } else {
    gh[, result := NA_character_]
  }
  
  gh[, era := era_label(Date)]
  gh[, era_year := as.integer(era)]
  
  # Ensure GameKey exists
  if (!("GameKey" %in% names(gh))) {
    if (!("StudyName" %in% names(gh))) gh[, StudyName := ""]
    if (!("SourceFile" %in% names(gh))) gh[, SourceFile := ""]
    gh[, GameKey := paste(
      format(Date, "%Y-%m-%d"),
      as.character(tournament),
      as.character(StudyName),
      as.character(White),
      as.character(Black),
      as.character(result),
      as.character(SourceFile),
      .I,
      sep = "|"
    )]
  } else {
    gh[, GameKey := as.character(GameKey)]
  }
  
  if (nrow(gh) == 0L) {
    cat("No rows in history after cleaning, skipping.\n")
    next
  }

  # The saved Elo run is authoritative. Repeated same-day games can share an
  # old GameKey (e.g. several wins in a speed-chess match). Preserve every
  # calculated game and its order rather than collapsing legitimate games.
  gh[, seq := .I]
  gh[, GameKey := paste(GameKey, seq, sep = "|export-seq=")]
  
  # -----------------------------
  # Meta: updated_to (latest game date in this category)
  # -----------------------------
  as_of_date <- max(gh$Date, na.rm = TRUE)
  write_json_fast(
    list(updated_to = format(as_of_date, "%Y-%m-%d"), asof = format(as_of_date, "%Y-%m-%d"),
         category = catg, min_games_for_table = MIN_GAMES_EXPORT,
         historical_min_games = 10L, historical_cutoff = "1950-01-01",
         historical_rule = "last recorded game before cutoff"),
    file.path(out_dir, "meta.json")
  )
  cat("Wrote meta.json (updated_to =", format(as_of_date, "%Y-%m-%d"), ")\n")
  
  # -----------------------------
  # Determine eligible players using COUNTS FROM DEDUPED HISTORY
  # -----------------------------
  cnt <- count_games_from_history(gh)
  last_played <- last_game_from_history(gh)
  cnt <- merge(cnt, last_played, by = "name", all.x = TRUE)
  cnt[, minimum_games := chess_listing_minimum(last_game)]
  eligible_names <- cnt[games >= minimum_games & !chess_is_nn(name) & !chess_is_excluded_player(name), name]
  cnt[, c("last_game", "minimum_games") := NULL]
  
  if (!length(eligible_names)) {
    cat("No eligible players under the 10 historical / 50 general game rule. Skipping category.\n")
    next
  }
  
  # Pull ratings from final CSV for ordering; do not trust its game counts.
  final_dt <- copy(final_raw)
  final_dt[, name := trimws(as.character(name))]
  final_dt <- final_dt[nzchar(name)]
  final_dt[, rating := as.numeric(rating)]
  
  eligible <- merge(
    final_dt[, .(name, rating)],
    cnt,
    by = "name",
    all = FALSE
  )[name %in% eligible_names]
  setorder(eligible, -rating, name)
  
  if (nrow(eligible) == 0L) {
    cat("No eligible players after merge with final ratings. Skipping.\n")
    next
  }
  
  eligible_set <- eligible$name
  cat("Eligible players:", length(eligible_set), " (10 games if last played before 1950; otherwise 50; NN excluded)\n")
  
  # -----------------------------
  # Active flag: last game within ACTIVE_YEARS_CUTOFF years of as_of_date
  # -----------------------------
  cutoff_date <- as_of_date %m-% years(ACTIVE_YEARS_CUTOFF)
  
  last_played[, active := (last_game >= cutoff_date)]
  last_played <- last_played[name %in% eligible_set]
  
  # Keep only games involving eligible players (for exports below)
  gh_elig <- gh[White %in% eligible_set | Black %in% eligible_set]
  
  # -----------------------------
  # Build daily history (post-game) and keep last rating of each day
  # -----------------------------
  hW <- gh_elig[, .(name = White, date = Date, seq, rating = as.numeric(Rw_After),
                    era = era, era_year = era_year, tournament = tournament)]
  hB <- gh_elig[, .(name = Black, date = Date, seq, rating = as.numeric(Rb_After),
                    era = era, era_year = era_year, tournament = tournament)]
  hist_long <- rbindlist(list(hW, hB), use.names = TRUE, fill = TRUE)
  hist_long <- hist_long[name %in% eligible_set & is.finite(rating)]
  
  setorder(hist_long, name, date, seq)
  hist_daily <- hist_long[, .SD[.N], by = .(name, date)]
  setorder(hist_daily, name, date)
  
  # Peaks
  peaks <- hist_long[, .(
    peak = as.integer(round(max(rating, na.rm = TRUE))),
    peak_date = format(date[which.max(rating)][1], "%Y-%m-%d")
  ), by = name]
  
  # -----------------------------
  # players.json (eligible only) + active flag + last_game
  # -----------------------------
  players <- merge(eligible, peaks, by = "name", all.x = TRUE)
  players <- merge(players, last_played[, .(name, last_game, active)], by = "name", all.x = TRUE)
  
  players[, id_base := vapply(name, slug, character(1))]
  setorder(players, id_base, name)
  
  players[, idx := seq_len(.N), by = id_base]
  players[, id := ifelse(idx == 1L, id_base, paste0(id_base, "-", idx - 1L))]
  
  # belt and braces: de-dupe ids
  if (anyDuplicated(players$id)) {
    setorder(players, id, name)
    players[, idx2 := seq_len(.N), by = id]
    players[idx2 > 1L, id := paste0(id, "-", idx2 - 1L)]
    players[, idx2 := NULL]
  }
  
  name_to_id <- setNames(players$id, players$name)
  
  players_out <- players[, .(
    id        = as.character(id),
    name      = as.character(name),
    rating    = as.integer(round(rating)),
    games     = as.integer(games),
    peak      = as.integer(peak),
    peak_date = as.character(peak_date),
    last_game = ifelse(is.na(last_game), NA_character_, format(as.Date(last_game), "%Y-%m-%d")),
    last_date = ifelse(is.na(last_game), NA_character_, format(as.Date(last_game), "%Y-%m-%d")),
    active    = as.logical(active)
  )]
  players_out[is.na(active), active := FALSE]
  setorder(players_out, -rating, name)
  
  write_json_fast(as.data.frame(players_out), file.path(out_dir, "players.json"))
  cat("Wrote players.json (n =", nrow(players_out), ")\n")
  
  # -----------------------------
  # snapshots/era_starts.json
  # Elo at start of era = pre-game Elo from player's first game that year
  # -----------------------------
  sW <- gh_elig[, .(name = White, date = Date, seq, era = era, era_year = era_year,
                    elo = as.numeric(Rw_Before), tournament = tournament)]
  sB <- gh_elig[, .(name = Black, date = Date, seq, era = era, era_year = era_year,
                    elo = as.numeric(Rb_Before), tournament = tournament)]
  era_starts <- rbindlist(list(sW, sB), use.names = TRUE, fill = TRUE)
  era_starts <- era_starts[name %in% eligible_set & is.finite(elo)]
  
  setorder(era_starts, name, era_year, date, seq)
  era_starts <- era_starts[, .SD[1], by = .(name, era_year)]
  era_starts[, id := unname(name_to_id[name])]
  era_starts <- era_starts[!is.na(id)]
  
  era_starts_out <- era_starts[, .(
    era        = as.character(era),
    season     = as.integer(era_year),
    id         = as.character(id),
    name       = as.character(name),
    elo        = as.integer(round(elo)),
    tournament = as.character(tournament),
    event      = as.character(tournament)
  )]
  setorder(era_starts_out, -season, -elo, name)
  write_json_fast(as.data.frame(era_starts_out), file.path(snapshots_out, "era_starts.json"))
  write_json_fast(as.data.frame(era_starts_out), file.path(out_dir, "era_starts.json"))
  cat("Wrote snapshots/era_starts.json (rows =", nrow(era_starts_out), ")\n")
  
  # -----------------------------
  # snapshots/years.json + snapshots/<year>.json
  # Snapshot = end-of-year rating for players who played that year
  # -----------------------------
  hist_daily_use <- hist_daily[name %in% eligible_set]
  hist_daily_use[, year := lubridate::year(date)]
  setorder(hist_daily_use, name, year, date)
  
  snap_last <- hist_daily_use[, .SD[.N], by = .(name, year)]
  snap_last[, id := unname(name_to_id[name])]
  snap_last <- snap_last[!is.na(id)]
  
  years_vec <- sort(unique(snap_last$year), decreasing = TRUE)
  write_json_fast(as.integer(years_vec), file.path(snapshots_out, "years.json"))
  cat("Wrote snapshots/years.json (years =", length(years_vec), ")\n")
  
  for (yy in years_vec) {
    dt_y <- snap_last[year == yy]
    as_of <- format(max(dt_y$date, na.rm = TRUE), "%Y-%m-%d")
    
    players_y <- dt_y[, .(
      id     = as.character(id),
      name   = as.character(name),
      rating = as.integer(round(rating)),
      active = TRUE
    )]
    setorder(players_y, -rating, name)
    
    payload <- list(
      as_of = as_of,
      players = as.data.frame(players_y)
    )
    
    write_json_fast(payload, file.path(snapshots_out, paste0(yy, ".json")))
  }
  cat("Wrote per-year snapshot files:", length(years_vec), "\n")
  
  # -----------------------------
  # Per-player rating history JSON
  # Output: [{date, era, rating, event, tournament}]
  # -----------------------------
  setorder(hist_daily_use, name, date)
  idx_hist <- split(seq_len(nrow(hist_daily_use)), hist_daily_use$name)
  
  n_hist_written <- 0L
  for (nm in names(idx_hist)) {
    id   <- name_to_id[[nm]]
    rows <- idx_hist[[nm]]
    dtp  <- hist_daily_use[rows]
    
    out <- dtp[, .(
      date       = format(date, "%Y-%m-%d"),
      era        = as.character(era),
      rating     = as.integer(round(rating)),
      event      = as.character(tournament),
      tournament = as.character(tournament)
    )]
    
    write_json_fast(as.data.frame(out), file.path(history_out, paste0(id, ".json")))
    n_hist_written <- n_hist_written + 1L
  }
  cat("Wrote rating history files:", n_hist_written, "\n")
  
  # -----------------------------
  # Per-player games JSON
  # Output:
  # [{date, era, season, event, tournament, white, whiteElo, black, blackElo, result, delta}]
  # -----------------------------
  if (!"Round" %in% names(gh_elig)) gh_elig[,Round:=""]
  gbase <- gh_elig[, .(
    seq        = seq,                      # NEW
    date       = Date,
    era        = as.character(era),
    season     = as.integer(era_year),
    tournament = as.character(tournament),
    round = as.character(Round),
    white      = as.character(White),
    whiteElo   = as.numeric(Rw_Before),
    black      = as.character(Black),
    blackElo   = as.numeric(Rb_Before),
    result     = as.character(result),
    GameKey    = as.character(GameKey),
    
    whiteAfter = as.numeric(Rw_After),     # NEW
    blackAfter = as.numeric(Rb_After)      # NEW
  )]
  
  gW <- gbase[, .(
    name = white,
    seq, date, era, season, tournament, round,
    white, whiteElo, black, blackElo,
    result, GameKey,
    delta_num = whiteAfter - whiteElo,
    myAfter   = whiteAfter                 # NEW
  )]
  gB <- gbase[, .(
    name = black,
    seq, date, era, season, tournament, round,
    white, whiteElo, black, blackElo,
    result, GameKey,
    delta_num = blackAfter - blackElo,
    myAfter   = blackAfter                 # NEW
  )]
  
  gpl <- rbindlist(list(gW, gB), use.names = TRUE, fill = TRUE)
  gpl <- gpl[name %in% eligible_set]
  
  setorder(gpl, name, date)
  gpl <- gpl[!duplicated(paste(name, GameKey, sep = "||"))]
  
  # newest first per player, stable within same date
  setorder(gpl, name, -date, -seq)
  idx_games <- split(seq_len(nrow(gpl)), gpl$name)
  
  n_games_written <- 0L
  for (nm in names(idx_games)) {
    id <- name_to_id[[nm]]
    rows <- idx_games[[nm]]
    dtp <- gpl[rows]
    
    out <- dtp[, .(
      seq        = as.integer(seq),                                  # NEW
      date       = format(date, "%Y-%m-%d"),
      era        = as.character(era),
      season     = as.integer(season),
      event      = as.character(tournament),
      round      = as.character(round),
      tournament = as.character(tournament),
      white      = as.character(white),
      whiteElo   = as.integer(round(whiteElo)),
      black      = as.character(black),
      blackElo   = as.integer(round(blackElo)),
      result     = as.character(result),
      delta      = ifelse(is.finite(delta_num), sprintf("%+0.1f", round(delta_num, 1)), NA_character_),
      new        = ifelse(is.finite(myAfter), as.integer(round(myAfter)), NA_integer_)  # NEW
    )]
    
    write_json_fast(as.data.frame(out), file.path(games_out, paste0(id, ".json")))
    n_games_written <- n_games_written + 1L
  }
  cat("Wrote games files:", n_games_written, "\n")
  
  tictoc::toc(log = TRUE)
  cat("Done category:", catg, "\n")
}

cat("\nAll done.\n")
