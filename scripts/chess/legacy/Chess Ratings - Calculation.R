# ============================================================
# Chess Elo ratings (incremental with checkpoint + extracted CSV cache)
# - If games_extracted.csv does NOT exist:
#     * parse ALL PGNs in a folder
#     * extract tags we care about
#     * classify time control from Event
#     * apply filters
#     * write games_extracted.csv
# - Then ALWAYS read games_extracted.csv and run Elo incrementally
# - Separate Elo pools per category: Blitz / Rapid / Classical / Freestyle
# - Appends per-category history CSVs
# - Writes per-category final ratings CSVs
# - Saves checkpoint_latest_chess.rds
# ============================================================

run_chess_calculation <- function(prepare_only_dir = NULL, safe_names = FALSE) {
library(stringdist)
library(dplyr)
library(readr)
library(lubridate)
library(stringr)
library(purrr)
library(ggplot2)
library(data.table)
library(httr2)
library(jsonlite)
library(stringi)
library(tictoc)
library(beepr)


options(stringsAsFactors = FALSE)

# -----------------------------
# Timing
# -----------------------------
tictoc::tic.clearlog()
tictoc::tic("TOTAL SCRIPT")

# -----------------------------
# Date window (inclusive)+
# -----------------------------
RUN_START_DATE <- as.Date(getOption("chess.prepare.start", "1840-01-01"))
RUN_END_DATE   <- as.Date(getOption("chess.prepare.end", "2026-12-31"))
if (is.null(prepare_only_dir) && (!is.null(getOption("chess.prepare.start")) || !is.null(getOption("chess.prepare.end")))) stop("Preparation-only date options cannot be used for incremental ratings.")


# -----------------------------
# Settings
# -----------------------------
K_NORMAL <- 20
K_NEW    <- 20
K_NEW_GAMES <- 100L
START_R  <- 2450

# TRUE  = ignore checkpoint, rebuild all ratings from scratch, overwrite outputs
# FALSE = load checkpoint and process only new games
FULL_REBUILD <- !is.null(prepare_only_dir) # Dedicated two-pass runner prepares all games.

FORCE_REEXTRACT <- FALSE   # set TRUE when you change parser/extractor logic

# Go-style opponent credibility weighting
# A player's rating movement depends on how established their opponent is.
OPP_WEIGHT_GAMES <- 50L
OPP_WEIGHT_FLOOR <- 0.05
OPP_WEIGHT_MODE  <- "linear"  # "linear" recommended; "sqrt" is more forgiving

METHOD_VERSION <- "chess_one_pass_opp_weight_start2450_nn2000_v1"

# -----------------------------
# Paths
# -----------------------------
repo_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (!dir.exists(file.path(repo_dir, "Chess", "pipeline_data"))) {
  stop("Run this script from the J-Ratings repository root.")
}
base_dir <- file.path(repo_dir, "Chess", "pipeline_data")
source(file.path(repo_dir, "scripts", "chess", "broadcast_dates.R"), local = TRUE, encoding = "UTF-8")
source(file.path(repo_dir, "scripts", "chess", "performance_helpers.R"), local = TRUE, encoding = "UTF-8")
source(file.path(repo_dir, "scripts", "chess", "opening_clock_categories.R"), local = TRUE, encoding = "UTF-8")
source(file.path(repo_dir, "scripts", "chess", "pgn_rounds.R"), local = TRUE, encoding = "UTF-8")
source(file.path(repo_dir, "scripts", "chess", "rating_policy.R"), local = TRUE, encoding = "UTF-8")
source(file.path(repo_dir, "scripts", "chess", "identity_helpers.R"), local = TRUE, encoding = "UTF-8")
identity_policy <- chess_load_identity_policy(base_dir)
if (safe_names) identity_policy <- NULL
verified_names_only <- safe_names || !is.null(identity_policy)
pgn_dir  <- file.path(base_dir, "source")
cache_dir <- file.path(base_dir, "cache")

# Outputs stay with the PGNs / Go-Go-Ratings working folder
outputs_dir <- file.path(base_dir, "Elo")
if (!is.null(prepare_only_dir)) {
  prepare_only_dir <- normalizePath(prepare_only_dir, winslash = "/", mustWork = TRUE)
  allowed_root <- paste0(normalizePath(file.path(base_dir, "rebuilds"), winslash = "/", mustWork = TRUE), "/")
  if (!startsWith(tolower(prepare_only_dir), tolower(allowed_root))) stop("Invalid rebuild directory.")
  outputs_dir <- file.path(prepare_only_dir, "prepared_outputs")
}
dir.create(outputs_dir, recursive = TRUE, showWarnings = FALSE)
if (is.null(prepare_only_dir) && file.exists(file.path(outputs_dir, "two_pass_install_in_progress.rds"))) {
  stop("Two-pass installation was interrupted. Rerun scripts/chess/run_two_pass_rebuild.R to recover.")
}

# Checkpoint goes to outputs_dir
ckpt_file <- file.path(outputs_dir, "checkpoint_latest_chess.rds")

# All CSV outputs go to outputs_dir
history_file_for <- function(category) {
  file.path(outputs_dir, paste0("game_history_", tolower(category), ".csv"))
}

final_file_for <- function(category) {
  file.path(outputs_dir, paste0("final_ratings_", tolower(category), ".csv"))
}
# Caches stay where they were (PGN folder)
broadcast_cache_file <- file.path(cache_dir, "broadcast_tc_cache.csv")
alias_cache_file     <- file.path(cache_dir, "alias_map_cache.csv")

# Tracks which PGN source files have already been processed into the Elo checkpoint
source_manifest_file <- file.path(outputs_dir, "processed_source_manifest.csv")

# Extracted RDS cache stays where it already is (PGN folder)
extracted_dir_old <- file.path(cache_dir, "extracted_pgn_rds")
extracted_dir     <- file.path(cache_dir, "extracted_pgn_rds_v2")
dir.create(extracted_dir, recursive = TRUE, showWarnings = FALSE)


# -----------------------------
# Helpers
# -----------------------------
`%||%` <- function(a, b) if (!is.null(a) && !is.na(a) && nzchar(a)) a else b

update_elo <- function(Ra, Rb, score_a, k) {
  Ea <- 1 / (1 + 10^((Rb - Ra) / 400))
  Ra + k * (score_a - Ea)
}

expected_score <- function(Ra, Rb) {
  1 / (1 + 10^((Rb - Ra) / 400))
}

opponent_weight <- function(n,
                            cap = OPP_WEIGHT_GAMES,
                            floor = OPP_WEIGHT_FLOOR,
                            mode = OPP_WEIGHT_MODE) {
  x <- pmin(1, pmax(0, as.numeric(n) / cap))
  if (identical(mode, "sqrt")) x <- sqrt(x)
  floor + (1 - floor) * x
}

run_elo_checkpoint_category <- function(games_cat_dt,
                                        catg,
                                        state_cat = NULL,
                                        start_r = START_R,
                                        k_new_games = K_NEW_GAMES,
                                        k_new = K_NEW,
                                        k_normal = K_NORMAL,
                                        start_map = NULL) {
  
  nG <- nrow(games_cat_dt)
  
  if (is.null(state_cat)) {
    state_cat <- list(
      ratings = numeric(),
      gamesN = integer(),
      entry_rating = numeric()
    )
  }
  
  existing_ratings <- state_cat$ratings
  existing_gamesN  <- state_cat$gamesN
  existing_entry   <- state_cat$entry_rating
  
  if (is.null(existing_ratings)) existing_ratings <- numeric()
  if (is.null(existing_gamesN))  existing_gamesN  <- integer()
  if (is.null(existing_entry))   existing_entry   <- numeric()
  
  W <- games_cat_dt$White
  B <- games_cat_dt$Black
  
  players <- unique(c(names(existing_ratings), names(existing_gamesN), names(existing_entry), W, B))
  players <- players[!is.na(players) & nzchar(players)]
  
  if (!length(players)) {
    return(list(
      history = tibble(),
      final = tibble(),
      state = list(ratings = numeric(), gamesN = integer(), entry_rating = numeric())
    ))
  }
  
  rating <- rep(start_r, length(players))
  gamesN <- integer(length(players))
  entry_rating <- rep(start_r, length(players))
  
  names(rating) <- players
  names(gamesN) <- players
  names(entry_rating) <- players
  if (length(start_map)) {
    idx <- match(names(start_map), players)
    ok <- !is.na(idx) & is.finite(start_map)
    rating[idx[ok]] <- as.numeric(start_map[ok])
    entry_rating[idx[ok]] <- as.numeric(start_map[ok])
  }
  
  if (length(existing_ratings)) {
    idx <- match(names(existing_ratings), players)
    ok <- !is.na(idx)
    rating[idx[ok]] <- as.numeric(existing_ratings[ok])
  }
  
  if (length(existing_gamesN)) {
    idx <- match(names(existing_gamesN), players)
    ok <- !is.na(idx)
    gamesN[idx[ok]] <- as.integer(existing_gamesN[ok])
  }
  
  if (length(existing_entry)) {
    idx <- match(names(existing_entry), players)
    ok <- !is.na(idx)
    entry_rating[idx[ok]] <- as.numeric(existing_entry[ok])
  }
  fixed_nn <- chess_is_nn(players)
  rating[fixed_nn] <- 2000
  entry_rating[fixed_nn] <- 2000
  
  if (nG == 0) {
    final <- tibble(
      name = players,
      rating = as.integer(round(rating, 0)),
      games = as.integer(gamesN),
      entry_rating = as.integer(round(entry_rating, 0)),
      is_seed = as.integer(gamesN) >= 20L,
      category = catg
    ) %>%
      arrange(desc(rating), name)
    
    return(list(
      history = tibble(),
      final = final,
      state = list(ratings = rating, gamesN = gamesN, entry_rating = entry_rating)
    ))
  }
  
  Wi <- match(W, players)
  Bi <- match(B, players)
  
  SW <- games_cat_dt$WhiteScore
  SB <- games_cat_dt$BlackScore
  
  h_Date     <- games_cat_dt$Date
  h_Event    <- games_cat_dt$Event
  h_Category <- rep(catg, nG)
  h_White    <- W
  h_Black    <- B
  h_Result   <- games_cat_dt$Result
  h_WhiteElo <- games_cat_dt$WhiteElo
  h_BlackElo <- games_cat_dt$BlackElo
  h_GameKey  <- games_cat_dt$GameKey
  
  h_WhiteStart <- rep(NA_real_, nG)
  h_BlackStart <- rep(NA_real_, nG)
  
  h_Gw_Before <- rep(NA_integer_, nG)
  h_Gb_Before <- rep(NA_integer_, nG)
  h_Gw_After  <- rep(NA_integer_, nG)
  h_Gb_After  <- rep(NA_integer_, nG)
  
  h_Kw_Base <- rep(NA_real_, nG)
  h_Kb_Base <- rep(NA_real_, nG)
  h_WhiteOppWeight <- rep(NA_real_, nG)
  h_BlackOppWeight <- rep(NA_real_, nG)
  h_Kw_Eff <- rep(NA_real_, nG)
  h_Kb_Eff <- rep(NA_real_, nG)
  
  h_ExpectedWhite <- rep(NA_real_, nG)
  h_ExpectedBlack <- rep(NA_real_, nG)
  
  h_Rw_Before <- rep(NA_real_, nG)
  h_Rb_Before <- rep(NA_real_, nG)
  h_Rw_After  <- rep(NA_real_, nG)
  h_Rb_After  <- rep(NA_real_, nG)
  
  valid <- rep(FALSE, nG)
  # Counts are non-negative integers; values at/above the cap are identical.
  opp_weight_lookup <- opponent_weight(seq.int(0L, OPP_WEIGHT_GAMES))
  
  for (i in seq_len(nG)) {
    iw <- Wi[i]
    ib <- Bi[i]
    
    if (is.na(iw) || is.na(ib)) next
    if (is.na(SW[i]) || is.na(SB[i])) next
    
    Rw <- rating[iw]
    Rb <- rating[ib]
    gw <- gamesN[iw]
    gb <- gamesN[ib]
    
    Kw_base <- if (fixed_nn[iw]) 0 else if (gw < k_new_games) k_new else k_normal
    Kb_base <- if (fixed_nn[ib]) 0 else if (gb < k_new_games) k_new else k_normal
    
    # Go-style opponent credibility weighting:
    # White's movement depends on Black's prior games.
    # Black's movement depends on White's prior games.
    white_opp_weight <- if (fixed_nn[ib]) 1 else opp_weight_lookup[min(gb, OPP_WEIGHT_GAMES) + 1L]
    black_opp_weight <- if (fixed_nn[iw]) 1 else opp_weight_lookup[min(gw, OPP_WEIGHT_GAMES) + 1L]
    
    Kw_eff <- Kw_base * white_opp_weight
    Kb_eff <- Kb_base * black_opp_weight
    
    Ew <- expected_score(Rw, Rb)
    Eb <- 1 - Ew
    
    Rw_new <- Rw + Kw_eff * (SW[i] - Ew)
    Rb_new <- Rb + Kb_eff * (SB[i] - Eb)
    
    gw_new <- gw + 1L
    gb_new <- gb + 1L
    
    rating[iw] <- Rw_new
    rating[ib] <- Rb_new
    gamesN[iw] <- gw_new
    gamesN[ib] <- gb_new
    
    valid[i] <- TRUE
    
    h_WhiteStart[i] <- entry_rating[iw]
    h_BlackStart[i] <- entry_rating[ib]
    
    h_Gw_Before[i] <- gw
    h_Gb_Before[i] <- gb
    h_Gw_After[i]  <- gw_new
    h_Gb_After[i]  <- gb_new
    
    h_Kw_Base[i] <- Kw_base
    h_Kb_Base[i] <- Kb_base
    h_WhiteOppWeight[i] <- white_opp_weight
    h_BlackOppWeight[i] <- black_opp_weight
    h_Kw_Eff[i] <- Kw_eff
    h_Kb_Eff[i] <- Kb_eff
    
    h_ExpectedWhite[i] <- Ew
    h_ExpectedBlack[i] <- Eb
    
    h_Rw_Before[i] <- Rw
    h_Rb_Before[i] <- Rb
    h_Rw_After[i]  <- Rw_new
    h_Rb_After[i]  <- Rb_new
  }
  
  history <- tibble(
    Seq = NA_integer_,  # filled later after appending/reading history
    Date = format(as.Date(h_Date), "%Y-%m-%d"),
    Event = h_Event,
    Round = if ("Round" %in% names(games_cat_dt)) as.character(games_cat_dt$Round) else rep("",nG),
    Category = h_Category,
    White = h_White,
    Black = h_Black,
    Result = h_Result,
    WhiteElo = h_WhiteElo,
    BlackElo = h_BlackElo,
    
    WhiteScore = SW,
    BlackScore = SB,
    
    WhiteStartRating = h_WhiteStart,
    BlackStartRating = h_BlackStart,
    
    Gw_Before = h_Gw_Before,
    Gb_Before = h_Gb_Before,
    Kw_Base = h_Kw_Base,
    Kb_Base = h_Kb_Base,
    WhiteOppWeight = h_WhiteOppWeight,
    BlackOppWeight = h_BlackOppWeight,
    Kw = h_Kw_Eff,
    Kb = h_Kb_Eff,
    ExpectedWhite = h_ExpectedWhite,
    ExpectedBlack = h_ExpectedBlack,
    
    Rw_Before = h_Rw_Before,
    Rb_Before = h_Rb_Before,
    Rw_After = h_Rw_After,
    Rb_After = h_Rb_After,
    Gw_After = h_Gw_After,
    Gb_After = h_Gb_After,
    GameKey = h_GameKey
  ) %>%
    filter(valid)
  
  final <- tibble(
    name = players,
    rating = as.integer(round(rating, 0)),
    games = as.integer(gamesN),
    entry_rating = as.integer(round(entry_rating, 0)),
    is_seed = as.integer(gamesN) >= 20L,
    category = catg
  ) %>%
    arrange(desc(rating), name)
  
  list(
    history = history,
    final = final,
    state = list(
      ratings = rating,
      gamesN = gamesN,
      entry_rating = entry_rating
    )
  )
}
      

                                
                                      
# Provisional weighting (downweight games involving low-game players)

elo_gate_by_date <- function(d) {
  y <- year(d)
  
  if (as.Date(d) < as.Date("1971-07-01")) return(NA_real_) # Published FIDE lists begin July 1971.
  if (y <= 1989) return(2300)
  if (y <= 1994) return(2350)
  if (y <= 1999) return(2400)
  if (y <= 2004) return(2450)
  if (y <= 2009) return(2500)
  2550
}


log_line <- function(path, txt) {
  cat(txt, "\n", file = path, append = TRUE)
}

get_pgn_manifest <- function(pgn_dir) {
  pgn_files <- list.files(pgn_dir, pattern = "\\.pgn$", full.names = TRUE)
  
  tibble(
    SourceFile = basename(pgn_files),
    path = pgn_files,
    size = as.numeric(file.info(pgn_files)$size),
    mtime = format(file.info(pgn_files)$mtime, "%Y-%m-%d %H:%M:%OS6")
  ) %>%
    arrange(SourceFile)
}

select_pgns_for_run <- function(pgn_manifest, source_manifest_file, full_rebuild) {
  
  if (full_rebuild) {
    cat("[SOURCE MANIFEST] FULL_REBUILD = TRUE, processing all PGNs.\n")
    return(pgn_manifest)
  }
  
  if (!file.exists(source_manifest_file)) {
    stop(
      "No processed source manifest exists yet.\n",
      "Run once with FULL_REBUILD <- TRUE to create it, then use FULL_REBUILD <- FALSE for monthly updates."
    )
  }
  
  old_manifest <- read_csv(source_manifest_file, col_types = cols(mtime = col_character()), show_col_types = FALSE)
  
  changed_old_files <- pgn_manifest %>%
    inner_join(old_manifest, by = "SourceFile", suffix = c("_now", "_old")) %>%
    filter(
      size_now != size_old |
        is.na(as.POSIXct(mtime_now, tz = "UTC")) | is.na(as.POSIXct(mtime_old, tz = "UTC")) |
        abs(as.numeric(as.POSIXct(mtime_now, tz = "UTC")) - as.numeric(as.POSIXct(mtime_old, tz = "UTC"))) > 0.001
    )
  
  if (nrow(changed_old_files) > 0) {
    stop(
      "One or more already-processed PGNs changed. Incremental update is unsafe.\n",
      "Run with FULL_REBUILD <- TRUE.\nChanged files:\n",
      paste(changed_old_files$SourceFile, collapse = "\n")
    )
  }
  
  new_manifest <- pgn_manifest %>%
    anti_join(old_manifest, by = "SourceFile")
  
  cat("[SOURCE MANIFEST] New PGNs to process:", nrow(new_manifest), "\n")
  if (nrow(new_manifest) > 0) print(new_manifest$SourceFile)
  
  new_manifest
}

write_processed_source_manifest <- function(pgn_manifest, source_manifest_file, full_rebuild) {
  
  if (full_rebuild || !file.exists(source_manifest_file)) {
    write_csv(pgn_manifest, source_manifest_file)
    cat("[SOURCE MANIFEST] Wrote full manifest:", source_manifest_file, "\n")
    return(invisible(NULL))
  }
  
  old_manifest <- read_csv(source_manifest_file, col_types = cols(mtime = col_character()), show_col_types = FALSE)
  
  updated_manifest <- bind_rows(old_manifest, pgn_manifest) %>%
    distinct(SourceFile, .keep_all = TRUE) %>%
    arrange(SourceFile)
  
  write_csv(updated_manifest, source_manifest_file)
  cat("[SOURCE MANIFEST] Updated manifest:", source_manifest_file, "\n")
  
  invisible(NULL)
}

print_timing_summary <- function() {
  timing_log <- tictoc::tic.log(format = FALSE)
  
  if (!length(timing_log)) {
    cat("\nNo tictoc timings recorded.\n")
    return(invisible(NULL))
  }
  
  timing_tbl <- purrr::map_dfr(timing_log, function(x) {
    tibble::tibble(
      label = x$msg,
      seconds = as.numeric(x$toc - x$tic),
      minutes = seconds / 60
    )
  }) %>%
    mutate(
      seconds = round(seconds, 1),
      minutes = round(minutes, 2)
    ) %>%
    arrange(desc(seconds))
  
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("TIMING SUMMARY\n")
  cat(strrep("=", 70), "\n", sep = "")
  print(timing_tbl, n = Inf)
  
  invisible(timing_tbl)
}

prov_target_by_date <- function(d) {
  y <- year(d)
  if (y < 1850) return(10)
  if (y < 1900) return(20)
  50
}


# Pull year range from filenames like "..._0001-1899.pgn" or "..._2025.pgn"
pgn_filename_year_range <- function(path) {
  fn <- basename(path)
  
  # Match "YYYY-YYYY"
  m <- str_match(fn, "(\\d{4})-(\\d{4})")
  if (!is.na(m[1,1])) {
    return(c(start = as.integer(m[1,2]), end = as.integer(m[1,3])))
  }
  
  # Match single "YYYY" (e.g. 2025.pgn)
  m2 <- str_match(fn, "(\\d{4})")
  if (!is.na(m2[1,1])) {
    y <- as.integer(m2[1,2])
    return(c(start = y, end = y))
  }
  
  c(start = NA_integer_, end = NA_integer_)
}

extract_standalone_year <- function(x, max_year = 2049L) {
  x <- ifelse(is.na(x), "", as.character(x))
  
  # Standalone 4 digits: not preceded/followed by any letter/digit
  yrs_list <- stri_extract_all_regex(
    x,
    pattern = "(?<![[:alnum:]])\\d{4}(?![[:alnum:]])",
    simplify = FALSE
  )
  
  vapply(yrs_list, function(v) {
    if (!length(v)) return(NA_integer_)
    y <- suppressWarnings(as.integer(v))
    y <- y[!is.na(y) & y <= max_year]
    if (!length(y)) return(NA_integer_)
    tail(y, 1)  # prefer the last year mentioned
  }, integer(1))
}

years_overlap <- function(a_start, a_end, b_start, b_end) {
  !(a_end < b_start | a_start > b_end)
}

parse_timecontrol_lichess <- function(tc) {
  if (is.null(tc) || is.na(tc) || !nzchar(tc)) return(list(base_min = NA_real_, inc_sec = NA_real_))
  tc <- str_trim(as.character(tc))
  
  m <- str_match(tc, "^(\\d+)(?:\\+(\\d+))?$")
  if (is.na(m[1,2])) return(list(base_min = NA_real_, inc_sec = NA_real_))
  
  base <- as.numeric(m[1,2])
  inc  <- if (!is.na(m[1,3])) as.numeric(m[1,3]) else 0
  
  # Heuristic: lichess can be minutes+seconds or seconds+seconds
  is_seconds_style <- base > 180 || inc > 180
  
  if (is_seconds_style) {
    list(base_min = base / 60, inc_sec = inc)
  } else {
    list(base_min = base, inc_sec = inc)
  }
}

# helper: treat NULL/NA/"" as ""
na0 <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x
}
co1 <- function(x, default = NA_character_) {
  if (is.null(x) || length(x) == 0) return(default)
  x1 <- x[[1]]
  if (is.null(x1) || is.na(x1) || !nzchar(as.character(x1))) return(default)
  as.character(x1)
}

extract_round_id <- function(broadcast_url) {
  str_extract(as.character(broadcast_url), "[A-Za-z0-9]{8,12}$")
}

fetch_broadcast_round_meta <- function(round_id) {
  url <- paste0("https://lichess.org/api/broadcast/-/-/", round_id)
  
  req <- request(url) |>
    req_user_agent("chess-ratings/0.1") |>
    req_headers(Accept = "application/json")
  
  resp <- req_perform(req)
  
  if (resp_status(resp) == 429) stop("429 rate limit from Lichess; slow down.")
  if (resp_status(resp) >= 400) stop("HTTP ", resp_status(resp), " for round_id=", round_id)
  
  fromJSON(resp_body_string(resp), simplifyVector = FALSE)
}

fetch_broadcast_tour_meta <- function(tour_id) {
  url <- paste0("https://lichess.org/api/broadcast/", tour_id)
  
  req <- request(url) |>
    req_user_agent("chess-ratings/0.1") |>
    req_headers(Accept = "application/json")
  
  resp <- req_perform(req)
  
  if (resp_status(resp) == 429) stop("429 rate limit from Lichess; slow down.")
  if (resp_status(resp) >= 400) stop("HTTP ", resp_status(resp), " for tour_id=", tour_id)
  
  fromJSON(resp_body_string(resp), simplifyVector = TRUE)
}

classify_from_fide_tc <- function(fide_tc) {
  ft <- tolower(co1(fide_tc, ""))
  if (!nzchar(ft)) return(NA_character_)
  if (ft == "blitz")    return("Blitz")
  if (ft == "rapid")    return("Rapid")
  if (ft == "standard") return("Classical")
  NA_character_
}

classify_from_tc_raw <- function(tc_raw) {
  x <- tolower(co1(tc_raw, ""))
  x <- str_squish(x)
  if (!nzchar(x)) return(NA_character_)
  
  if (str_detect(x, "\\bblitz\\b")) return("Blitz")
  if (str_detect(x, "\\brapid\\b")) return("Rapid")
  if (str_detect(x, "\\bclassical\\b|\\bstandard\\b")) return("Classical")
  
  m <- str_match(x, "(\\d+(?:\\.\\d+)?)\\s*min")
  base_min <- suppressWarnings(as.numeric(m[, 2]))
  if (is.na(base_min)) return(NA_character_)
  
  if (base_min < 10) return("Blitz")
  if (base_min < 60) return("Rapid")
  "Classical"
}

# Update cache for a set of round_ids; returns a data.frame cache (all rows)
update_broadcast_cache <- function(round_ids, cache_path, sleep_sec = 0.5) {
  cache_cols <- c("round_id","tour_id","tour_name","fide_tc","tc_raw","category","fetched_at")
  
  # read/create cache
  if (file.exists(cache_path)) {
    cache <- fread(cache_path, showProgress = FALSE)
    missing <- setdiff(cache_cols, names(cache))
    if (length(missing)) for (nm in missing) cache[, (nm) := NA_character_]
    cache <- cache[, ..cache_cols]
    for (nm in cache_cols) set(cache, j = nm, value = as.character(cache[[nm]]))
  } else {
    cache <- data.table(
      round_id=character(), tour_id=character(), tour_name=character(),
      fide_tc=character(), tc_raw=character(), category=character(), fetched_at=character()
    )
  }
  
  round_ids <- unique(as.character(round_ids))
  round_ids <- round_ids[!is.na(round_ids) & nzchar(round_ids)]
  if (!length(round_ids)) return(cache)
  
  jitter_sleep <- function() {
    Sys.sleep(runif(1, sleep_sec, sleep_sec * 1.6))
  }
  
  # work queue: always remove anything already cached
  need <- setdiff(round_ids, cache$round_id)
  if (!length(need)) return(cache)
  
  i <- 1L
  while (i <= length(need)) {
    rid <- need[[i]]
    cat(sprintf("[BROADCAST] Fetch %d/%d: %s\n", i, length(need), rid))
    
    x <- tryCatch(fetch_broadcast_round_meta(rid), error = function(e) e)
    
    if (inherits(x, "error")) {
      # record the miss so we don't keep retrying this rid forever
      cache <- bind_rows(
        cache,
        tibble(
          round_id = rid, tour_id = NA_character_, tour_name = NA_character_,
          fide_tc = NA_character_, tc_raw = NA_character_, category = NA_character_,
          fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )
      ) |>
        distinct(round_id, .keep_all = TRUE)
      
      fwrite(cache, cache_path)
      
      # IMPORTANT: shrink queue after writing
      need <- setdiff(need, cache$round_id)
      i <- 1L
      
      jitter_sleep()
      next
    }
    
    tour_id   <- as.character(x$tour$id %||% NA_character_)
    tour_name <- as.character(x$tour$name %||% NA_character_)
    
    fide_tc <- NA_character_
    tc_raw  <- NA_character_
    if (!is.null(x$tour$info)) {
      fide_tc <- co1(x$tour$info$fideTc)
      tc_raw  <- co1(x$tour$info$tc)
    }
    
    cat_fide <- classify_from_fide_tc(fide_tc)
    cat_raw  <- classify_from_tc_raw(tc_raw)
    category <- if (!is.na(cat_fide)) cat_fide else cat_raw
    
    fetched_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    
    # expand to all rounds in tour (2nd request)
    all_round_ids <- rid
    if (!is.na(tour_id) && nzchar(tour_id)) {
      
      jitter_sleep()
      
      tx <- tryCatch(fetch_broadcast_tour_meta(tour_id), error = function(e) e)
      
      if (!inherits(tx, "error") && !is.null(tx$rounds)) {
        
        # Case 1: rounds is a data.frame
        if (is.data.frame(tx$rounds) && "id" %in% names(tx$rounds)) {
          all_round_ids <- unique(as.character(tx$rounds$id))
        }
        
        # Case 2: rounds is a list of lists
        if (is.list(tx$rounds) && !is.data.frame(tx$rounds)) {
          ids <- vapply(tx$rounds, function(r) as.character(r$id %||% ""), character(1))
          ids <- ids[nzchar(ids)]
          if (length(ids)) all_round_ids <- unique(ids)
        }
      }
    }
    
    new_rows <- tibble(
      round_id   = as.character(all_round_ids),
      tour_id    = as.character(tour_id),
      tour_name  = as.character(tour_name),
      fide_tc    = as.character(fide_tc),
      tc_raw     = as.character(tc_raw),
      category   = as.character(category),
      fetched_at = as.character(fetched_at)
    ) |>
      mutate(across(everything(), as.character))
    
    cache <- bind_rows(cache, new_rows) |>
      distinct(round_id, .keep_all = TRUE)
    
    fwrite(cache, cache_path)
    
    # IMPORTANT: after each tour fill, recompute the queue so we stop early
    need <- setdiff(need, cache$round_id)
    i <- 1L
    
    jitter_sleep()
  }
  
  cache
}

classify_category_lichess <- function(event_name, study_name, variant, time_control) {
  
  e <- str_to_lower(na0(event_name))
  s <- str_to_lower(na0(study_name))
  es <- str_squish(paste(e, s))
  v <- str_to_lower(na0(variant))
  
  if (is_exhibition_event(es)) return("Other")
  
  # Armageddon / odds / handicap => treat as "Other"
  if (str_detect(es, "\\barmageddon\\b|\\bodds\\b|\\bhandicap\\b")) return("Other")
  
  if (isTRUE(str_detect(v, "chess\\s*960|\\b960\\b|fischer\\s*random"))) return("Freestyle")
  if (str_detect(es, "freestyle|\\bchess\\s*960\\b|\\b960\\b")) return("Freestyle")
  
  if (str_detect(es, "(\\bblitz\\w*\\b|\\bblz\\b|\\blightning\\b|\\bbullet\\b)")) return("Blitz")
  if (str_detect(es, "(\\brapid\\w*\\b|\\brapidplay\\b|\\brpd\\b|\\brap\\b)")) return("Rapid")
  
  tc <- parse_timecontrol_lichess(time_control)
  bm <- tc$base_min
  incs <- tc$inc_sec
  
  if (!is.na(bm) && !is.na(incs)) {
    if (bm < 5 || (bm == 5 && incs <= 3)) return("Blitz")
    if (bm < 25 || (bm == 25 && incs <= 15)) return("Rapid")
  }
  
  "Classical"
}

is_engine_source <- function(site, event, study = NULL) {
  s <- str_to_lower(coalesce(as.character(site), ""))
  e <- str_to_lower(coalesce(as.character(event), ""))
  t <- str_to_lower(coalesce(as.character(study), ""))
  
  str_detect(s, "\\btcec\\b") |
    str_detect(e, "\\btcec\\b") |
    str_detect(t, "\\btcec\\b")
}

progress_every_5_years <- function(d, last_year) {
  y <- year(d)
  if (is.na(y)) return(last_year)
  
  # align to 5-year blocks (e.g. 1970, 1975, 1980, ...)
  y5 <- y - (y %% 5)
  
  if (is.na(last_year) || y5 > last_year) {
    cat(sprintf("  ... reached %d-%d\n", y5, y5 + 4))
    flush.console()
    return(y5)
  }
  
  last_year
}

normalise_player <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("")
  x <- as.character(x)
  
  # make whitespace sane (also kills weird NBSPs)
  x <- str_replace_all(x, "\\u00A0", " ")
  x <- str_squish(str_trim(x))
  
  # unify punctuation spacing
  x <- str_replace_all(x, "\\s*,\\s*", ", ")
  x <- str_replace_all(x, "\\s*\\.\\s*", ".")
  x <- str_replace_all(x, "\\s*'\\s*", "'")
  
  # drop trailing punctuation
  x <- str_replace_all(x, "[\\.,;:]+$", "")
  
  x
}

# ============================================================
# Merge rule: if BOTH "Name (wh)" and "Name (bl)" exist anywhere,
# rewrite both to the base "Name" (no tag).
# ============================================================
merge_wh_bl_pairs_in_games <- function(df, white_col = "White", black_col = "Black") {
  w <- trimws(as.character(df[[white_col]]))
  b <- trimws(as.character(df[[black_col]]))
  
  alln <- unique(c(w, b))
  alln <- alln[!is.na(alln) & nzchar(alln)]
  
  has_tag <- grepl("\\s+\\((wh|bl)\\)\\s*$", alln, ignore.case = TRUE)
  if (!any(has_tag)) return(df)
  
  base <- sub("\\s+\\((wh|bl)\\)\\s*$", "", alln, ignore.case = TRUE)
  tag  <- tolower(sub("^.*\\s+\\((wh|bl)\\)\\s*$", "\\1", alln, ignore.case = TRUE))
  
  base_tag <- data.frame(base = base[has_tag], tag = tag[has_tag], stringsAsFactors = FALSE)
  
  has_wh <- tapply(base_tag$tag == "wh", base_tag$base, any)
  has_bl <- tapply(base_tag$tag == "bl", base_tag$base, any)
  both_bases <- intersect(names(has_wh)[has_wh], names(has_bl)[has_bl])
  if (!length(both_bases)) return(df)
  
  # map tagged variants -> base
  keys <- c(paste0(both_bases, " (wh)"), paste0(both_bases, " (bl)"))
  vals <- rep(both_bases, times = 2)
  map <- setNames(vals, keys)
  
  w2 <- ifelse(w %in% names(map), unname(map[w]), w)
  b2 <- ifelse(b %in% names(map), unname(map[b]), b)
  
  df[[white_col]] <- w2
  df[[black_col]] <- b2
  df
}

parse_history_date <- function(x) {
  x <- as.character(x)
  out <- rep(as.Date(NA), length(x))
  
  # numeric day-count like "7851" or "-47116"
  is_num <- grepl("^-?\\d+$", x)
  out[is_num] <- as.Date(as.integer(x[is_num]), origin = "1970-01-01")
  
  # normal ISO date like "2026-01-31"
  is_iso <- !is_num & grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  out[is_iso] <- as.Date(x[is_iso], format = "%Y-%m-%d")
  
  out
}


ensure_rds_schema_v2 <- function(extracted_dir) {
  rds_files <- list.files(extracted_dir, pattern = "\\.rds$", full.names = TRUE)
  if (!length(rds_files)) stop("No RDS files in: ", extracted_dir)
  
  defaults <- list(
    Event         = NA_character_,
    Site          = NA_character_,
    StudyName     = NA_character_,
    DateRaw       = NA_character_,
    White         = NA_character_,
    Black         = NA_character_,
    Result        = NA_character_,
    WhiteElo      = NA_character_,   # keep as character here (your headers parser stores chars)
    BlackElo      = NA_character_,
    TimeControl   = NA_character_,
    Variant       = NA_character_,
    SourceFile    = NA_character_,
    BroadcastURL  = NA_character_,
    BroadcastName = NA_character_
  )
  
  touched <- 0L
  bad <- 0L
  
  for (f in rds_files) {
    fi <- file.info(f)
    if (is.na(fi$size) || fi$size == 0) {
      cat("[SCHEMA] BAD (0 bytes):", basename(f), "\n")
      bad <- bad + 1L
      next
    }
    
    x <- tryCatch(readRDS(f), error = function(e) e)
    if (inherits(x, "error")) {
      cat("[SCHEMA] BAD (unreadable):", basename(f), "|", conditionMessage(x), "\n")
      bad <- bad + 1L
      next
    }
    
    if (!is.data.frame(x)) next
    
    missing <- setdiff(names(defaults), names(x))
    if (!length(missing)) next
    
    for (col in missing) x[[col]] <- defaults[[col]]
    x <- x[, names(defaults), drop = FALSE]
    
    tmp <- paste0(f, ".tmp")
    saveRDS(x, tmp, compress = FALSE)
    file.rename(tmp, f)
    
    touched <- touched + 1L
    cat("[SCHEMA] updated:", basename(f), "added:", paste(missing, collapse = ", "), "\n")
  }
  
  cat("[SCHEMA] done. updated =", touched, "| bad_files =", bad, "| total =", length(rds_files), "\n")
}

make_block_key <- function(name) {
  # expects "Surname, Given..."
  parts <- str_split(name, ",", n = 2, simplify = TRUE)
  sur <- str_to_lower(str_squish(parts[,1]))
  giv <- str_to_lower(str_squish(parts[,2]))
  init <- ifelse(nchar(giv) > 0, substr(giv, 1, 1), "")
  paste0(sur, "|", init)
}

# keep only letters/spaces for fuzzy comparison
name_compare_key <- function(name) {
  name %>%
    str_to_lower() %>%
    str_replace_all("[^a-z ]", " ") %>%
    str_squish()
}


parse_numeric_elo <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_real_)
  x <- str_trim(as.character(x))
  if (x == "") return(NA_real_)
  suppressWarnings(as.numeric(x))
}

parse_pgn_date <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(as.Date(NA))
  x <- str_trim(as.character(x))
  if (x == "") return(as.Date(NA))
  
  # Pull the year if present
  m <- str_match(x, "^(\\d{4})\\.")
  if (is.na(m[1,2])) return(as.Date(NA))
  y <- as.integer(m[1,2])
  
  # Any ambiguity at all => mid-year
  if (str_detect(x, "\\?")) {
    return(as.Date(sprintf("%04d-07-01", y)))
  }
  
  # Also treat 00 month/day as ambiguous
  if (str_detect(x, "^\\d{4}\\.00\\.00$|^\\d{4}\\.\\d{2}\\.00$|^\\d{4}\\.00\\.\\d{2}$")) {
    return(as.Date(sprintf("%04d-07-01", y)))
  }
  
  suppressWarnings(as.Date(x, format = "%Y.%m.%d"))
}

is_exhibition_event <- function(event_name) {
  e <- str_to_lower(event_name %||% "")
  
  str_detect(
    e,
    "(\\bsimul\\w*\\b|\\bsimultan\\w*\\b|\\bsimultaneous\\b|\\bsim\\b|\\bblind\\w*\\b|\\bblindsim\\b)"
  )
}

classify_category_text <- function(event_name) {
  e <- str_to_lower(event_name %||% "")
  
  # Exhibition / non-standard first
  if (is_exhibition_event(e)) return("Other")
  
  # Freestyle/960 overrides everything else
  if (str_detect(e, "freestyle|\\bchess\\s*960\\b|\\b960\\b")) return("Freestyle")
  
  # Blitz variants
  if (str_detect(e,
                 "(\\bblitz\\w*\\b|\\bblz\\b|\\blightning\\b|\\bbullet\\b|\\b5\\s*\\+\\s*0\\b|\\b3\\s*\\+\\s*0\\b)"
  )) return("Blitz")
  
  # Rapid variants (rapidplay, rap, etc.)
  if (str_detect(e,
                 "(\\brapid\\w*\\b|\\brapidplay\\b|\\brpd\\b|\\brap\\b|\\b15\\s*\\+\\s*\\d+\\b|\\b25\\s*\\+\\s*\\d+\\b)"
  )) return("Rapid")
  
  "Classical"
}

upgrade_rds_cache <- function(old_dir, new_dir) {
  dir.create(new_dir, recursive = TRUE, showWarnings = FALSE)
  
  files_all <- list.files(old_dir, pattern = "\\.rds$", full.names = TRUE)
  
  # Reuse the same year-range logic on the RDS filename (it matches the PGN base name)
  run_y1 <- year(RUN_START_DATE)
  run_y2 <- year(RUN_END_DATE)
  
  yr <- map(files_all, pgn_filename_year_range)   # works because it uses basename + regex
  yr_df <- tibble(
    file = files_all,
    y1 = map_int(yr, 1),
    y2 = map_int(yr, 2)
  )
  
  files <- yr_df %>%
    filter(is.na(y1) | is.na(y2) | years_overlap(y1, y2, run_y1, run_y2)) %>%
    pull(file)
  
  if (!length(files_all)) stop("No .rds files found in: ", old_dir)
  if (!length(files)) {
    stop("No .rds files overlap RUN_START_DATE/RUN_END_DATE in: ", old_dir,
         "\n(Or filenames aren't parseable; in that case they should have been kept via NA logic.)")
  }
  
  cat("Upgrading RDS files:", length(files), "\n")
  
  for (f in files) {
    out <- file.path(new_dir, basename(f))
    
    # Skip if already upgraded and newer than source
    if (file.exists(out) && file.info(out)$mtime >= file.info(f)$mtime) next
    
    one <- readRDS(f)
    
    # Empty => just write it
    if (!nrow(one)) {
      saveRDS(one, out, compress = FALSE)
      next
    }
    
    # If already upgraded, just write it
    need_cols <- c("Date","White","Black","WhiteElo","BlackElo","CategoryText","WhiteScore","BlackScore","GameKey","DateExact")
    if (all(need_cols %in% names(one))) {
      saveRDS(one, out, compress = FALSE)
      next
    }
    
    one2 <- one %>%
      mutate(
        Date     = as.Date(vapply(DateRaw, function(z) as.character(parse_pgn_date(z)), character(1))),
        White    = vapply(White,    normalise_player,  character(1)),
        Black    = vapply(Black,    normalise_player,  character(1)),
        WhiteElo = vapply(WhiteElo, parse_numeric_elo, numeric(1)),
        BlackElo = vapply(BlackElo, parse_numeric_elo, numeric(1)),
        Result   = str_trim(Result),
        
        CategoryText = mapply(
          classify_category_lichess,
          event_name   = Event,
          study_name   = StudyName,
          variant      = Variant,
          time_control = TimeControl,
          SIMPLIFY = TRUE
        ),
        
        WhiteScore = case_when(
          Result == "1-0"     ~ 1,
          Result == "0-1"     ~ 0,
          Result == "1/2-1/2" ~ 0.5,
          TRUE                ~ NA_real_
        ),
        BlackScore = case_when(
          Result == "1-0"     ~ 0,
          Result == "0-1"     ~ 1,
          Result == "1/2-1/2" ~ 0.5,
          TRUE                ~ NA_real_
        ),
        
        GameKey = paste(Date, Event, StudyName %||% "", White, Black, Result, SourceFile, sep = "|"),
        
        DateExact = str_detect(DateRaw, "^\\d{4}\\.(0[1-9]|1[0-2])\\.(0[1-9]|[12]\\d|3[01])$") &
          !is.na(Date)
      ) %>%
      filter(!is.na(Date)) %>%
      filter(!is.na(WhiteScore), !is.na(BlackScore)) %>%
      filter(!is_engine_source(Site, Event, StudyName))
    
    saveRDS(one2, out, compress = FALSE)
  }
  
  cat("Upgrade complete:", new_dir, "\n")
}

# Only run cache upgrade if v2 is empty (or missing).
if (length(list.files(extracted_dir, pattern = "\\.rds$", full.names = TRUE)) == 0 &&
    length(list.files(extracted_dir_old, pattern = "\\.rds$", full.names = TRUE)) > 0) {
  upgrade_rds_cache(extracted_dir_old, extracted_dir)
}

result_to_scores <- function(res) {
  if (is.null(res) || length(res) == 0 || is.na(res)) return(c(white = NA_real_, black = NA_real_))
  res <- str_trim(as.character(res))
  
  if (res == "1-0") return(c(white = 1,   black = 0))
  if (res == "0-1") return(c(white = 0,   black = 1))
  if (res == "1/2-1/2") return(c(white = 0.5, black = 0.5))
  
  c(white = NA_real_, black = NA_real_)
}

# -----------------------------
# PGN parsing (tags only)
# -----------------------------
# ====== NEW: headers-only parser (drop Date/normalise/category/elo parsing here) ======
parse_pgn_headers_only <- function(path) {
  
  # Read whole file (you said this is fast for you)
  con <- file(path, open = "rt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  
  tag_lines <- character()
  repeat {
    x <- readLines(con, n = 500000, warn = FALSE)
    if (!length(x)) break
    tag_lines <- c(tag_lines, x[startsWith(x, "[")])
  }
  if (!length(tag_lines)) return(tibble())
  
  # Parse [Tag "Value"] safely (vectorised)
  m <- str_match(tag_lines, '^\\[(\\w+)\\s+"(.*)"\\]$')
  m <- m[!is.na(m[, 1]), , drop = FALSE]
  if (!nrow(m)) return(tibble())
  
  dt <- data.table(
    tag = m[, 2],
    val = m[, 3]
  )
  
  # If there is no Event tag at all, we can't segment games reliably
  if (!any(dt$tag == "Event")) return(tibble())
  
  # Game separator
  dt[, game_id := cumsum(tag == "Event")]
  
  # Tags we care about (some PGNs will miss many of these)
  keep <- c(
    "Event","Site","StudyName","Date","UTCDate",
    "White","Black","Result",
    "WhiteElo","BlackElo",
    "WhiteFideId","BlackFideId",
    "TimeControl","Variant",
    "BroadcastURL","BroadcastName"
  )
  dt <- dt[tag %in% keep]
  
  # If after filtering there are no rows, return empty
  if (nrow(dt) == 0) return(tibble())
  
  wide <- dcast(
    dt,
    game_id ~ tag,
    value.var = "val",
    fun.aggregate = function(z) z[1]
  )
  
  # Ensure columns exist even if tags are absent in this PGN
  required <- keep
  missing <- setdiff(required, names(wide))
  if (length(missing)) {
    for (nm in missing) wide[, (nm) := NA_character_]
  }
  
  # Date fallback: Date then UTCDate
  wide[, DateRaw := fifelse(!is.na(Date) & nzchar(Date), Date, UTCDate)]
  wide[, SourceFile := basename(path)]
  
  as_tibble(wide[, .(
    Event, Site, StudyName, DateRaw,
    White, Black, Result,
    WhiteElo, BlackElo,
    WhiteFideId, BlackFideId,
    TimeControl, Variant,
    BroadcastURL, BroadcastName,
    SourceFile
  )])
}


# -----------------------------
# Build extracted CSVs per PGN (cache) + load combined games_clean
# -----------------------------
build_extracted_per_pgn <- function(pgn_files_input, extracted_dir) {
  
  # Pull year range from filenames like "..._0001-1899.pgn" or "..._2025.pgn"
  pgn_filename_year_range <- function(path) {
    fn <- basename(path)
    
    m <- str_match(fn, "(\\d{4})-(\\d{4})")
    if (!is.na(m[1, 1])) {
      return(c(start = as.integer(m[1, 2]), end = as.integer(m[1, 3])))
    }
    
    m2 <- str_match(fn, "(\\d{4})")
    if (!is.na(m2[1, 1])) {
      y <- as.integer(m2[1, 2])
      return(c(start = y, end = y))
    }
    
    c(start = NA_integer_, end = NA_integer_)
  }
  
  years_overlap <- function(a_start, a_end, b_start, b_end) {
    !(a_end < b_start | a_start > b_end)
  }
  
  # -----------------------------
  # List PGNs
  # -----------------------------
  pgn_files_all <- pgn_files_input
  if (length(pgn_files_all) == 0) stop("No PGN files supplied to build_extracted_per_pgn().")
  
  # -----------------------------
  # Filter PGNs by filename range vs run window
  # -----------------------------
  run_y1 <- year(RUN_START_DATE)
  run_y2 <- year(RUN_END_DATE)
  
  yr <- map(pgn_files_all, pgn_filename_year_range)
  yr_df <- tibble(
    file = pgn_files_all,
    y1 = map_int(yr, 1),
    y2 = map_int(yr, 2)
  ) %>%
    # Keep only those that overlap the requested window (fail-safe on NA)
    filter(is.na(y1) | is.na(y2) | years_overlap(y1, y2, run_y1, run_y2)) %>%
    filter(chess_source_overlaps_window(file,RUN_START_DATE,RUN_END_DATE))
  
  # -----------------------------
  # NEW: drop Lumbras files that overlap 2020+
  # -----------------------------
  is_lichess_broadcast <- function(f) str_detect(tolower(basename(f)), "^lichess_db_broadcast_")
  yr_df <- yr_df %>%
    mutate(lichess = is_lichess_broadcast(file)) %>%
    filter((is.na(y2) | y2 < 2020) | lichess) %>%
    select(-lichess)
  
  # -----------------------------
  # Prefer *_tags.pgn if both exist for the same base range
  # -----------------------------
  base_key <- function(f) sub("_tags\\.pgn$|\\.pgn$", "", basename(f), ignore.case = TRUE)
  
  pgn_tbl <- yr_df %>%
    mutate(
      key = base_key(file),
      is_tags = str_detect(tolower(basename(file)), "_tags\\.pgn$")
    ) %>%
    arrange(key, desc(is_tags)) %>%
    group_by(key) %>%
    slice(1) %>%
    ungroup()
  
  pgn_files <- pgn_tbl$file
  
  
  cat("PGNs found (total):", length(pgn_files_all), "\n")
  log_path <- file.path(extracted_dir, sprintf("extract_log_%s.txt", format(Sys.time(), "%Y%m%d_%H%M%S")))
  cat("Logging extract progress to:", log_path, "\n")
  cat("PGNs relevant to date window:", length(pgn_files), "\n")
  
  if (length(pgn_files) == 0) {
    stop("No PGNs overlap RUN_START_DATE/RUN_END_DATE based on filename year ranges.")
  }
  
  
  # -----------------------------
  # Extract one PGN -> one RDS (helper)
  # -----------------------------
  # --- replace your extract_one_pgn() with this (NO GameKey, no White/BlackScore) ---
  # ====== NEW: minimal extract_one_pgn (NO Date parsing, NO name normalise, NO Category, NO scores, NO GameKey) ======
  extract_one_pgn <- function(f, extracted_dir) {
    out_rds <- file.path(
      extracted_dir,
      paste0(gsub("\\.pgn$", "", basename(f), ignore.case = TRUE), ".rds")
    )
    
    cat("extract_one_pgn:", basename(f),
        "->", basename(out_rds),
        "| force =", FORCE_REEXTRACT,
        "| rds_exists =", file.exists(out_rds), "\n")
    
    if (!FORCE_REEXTRACT &&
        file.exists(out_rds) &&
        file.info(out_rds)$mtime >= file.info(f)$mtime) {
      return(tibble(file = basename(f), status = "skipped", rows = NA_integer_))
    }
    
    one <- parse_pgn_headers_only(f)
    
    # minimal validity only
    one <- one %>%
      filter(DateRaw != "", White != "", Black != "") %>%
      filter(Result %in% c("1-0", "0-1", "1/2-1/2"))
    
    saveRDS(one, out_rds, compress = FALSE)
    tibble(file = basename(f), status = "extracted", rows = nrow(one))
  }
  
  # -----------------------------
  # Extract per PGN -> RDS cache (parallel) with log file
  # -----------------------------
  cat("Extracting PGNs (single core):", length(pgn_files), "\n")
  
  res <- lapply(seq_along(pgn_files), function(i) {
    f  <- pgn_files[i]
    fn <- basename(f)
    
    pid  <- Sys.getpid()
    host <- Sys.info()[["nodename"]] %||% "host"
    
    # write to log AND print to console immediately
    start_msg <- sprintf("[START %02d/%02d] %s (pid=%s, %s)",
                         i, length(pgn_files), fn, pid, host)
    cat(start_msg, "\n")
    flush.console()
    log_line(log_path, start_msg)
    
    t0 <- Sys.time()
    
    out <- tryCatch(
      extract_one_pgn(f, extracted_dir = extracted_dir),
      error = function(e) {
        err_msg <- sprintf("[ERROR %02d/%02d] %s (pid=%s): %s",
                           i, length(pgn_files), fn, pid, conditionMessage(e))
        cat(err_msg, "\n")
        flush.console()
        log_line(log_path, err_msg)
        stop(e)
      }
    )
    
    dt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    
    done_msg <- sprintf("[DONE  %02d/%02d] %s -> %s (rows=%s, %.1fs, pid=%s, %s)",
                        i, length(pgn_files), fn,
                        out$status[1],
                        ifelse(is.na(out$rows[1]), "NA", as.character(out$rows[1])),
                        dt, pid, host)
    cat(done_msg, "\n")
    flush.console()
    log_line(log_path, done_msg)
    
    out
  })
  
  res <- bind_rows(res)
  cat("\nExtraction summary:\n")
  print(res)
  
  
  
  # -----------------------------
  # Load combined (only RDS needed for this run)
  # -----------------------------
  needed_rds <- file.path(
    extracted_dir,
    paste0(gsub("\\.pgn$", "", basename(pgn_files), ignore.case = TRUE), ".rds")
  )
  
  rds_files <- needed_rds[file.exists(needed_rds)]
  
  # -----------------------------
  # Rehydrate ONLY the RDS files needed for this run
  # -----------------------------
  if (length(rds_files) == 0) stop("No extracted RDS files found for this window in: ", extracted_dir)
  
  cat("Loading extracted RDS files:", length(rds_files), "\n")
  t_load <- Sys.time()
  
  out <- map_dfr(rds_files, readRDS)
  
  cat("Loaded RDS rows:", nrow(out),
      "in", round(as.numeric(difftime(Sys.time(), t_load, units = "secs")), 1), "secs\n")
  
  out %>%
    filter(!is_engine_source(Site, Event, StudyName))  
  
}

rehydrate_one_rds <- function(f) {
  x <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0) return(invisible(NULL))
  
  # skip if already rehydrated
  need <- c("Date","CategoryText","WhiteScore","BlackScore","GameKey","DateExact")
  if (all(need %in% names(x))) return(invisible(NULL))
  
  # Ensure optional cols exist
  if (!("Site" %in% names(x))) x$Site <- NA_character_
  if (!("StudyName" %in% names(x))) x$StudyName <- NA_character_
  if (!("TimeControl" %in% names(x))) x$TimeControl <- NA_character_
  if (!("Variant" %in% names(x))) x$Variant <- NA_character_
  if (!("BroadcastURL" %in% names(x)))  x$BroadcastURL  <- NA_character_
  if (!("BroadcastName" %in% names(x))) x$BroadcastName <- NA_character_
  
  # Derived columns (base, then you can filter)
  Date <- as.Date(vapply(x$DateRaw, function(z) as.character(parse_pgn_date(z)), character(1)))
  
  all_players <- unique(c(x$White, x$Black))
  all_players <- all_players[!is.na(all_players) & nzchar(all_players)]
  
  norm_map <- setNames(chess_normalise_names_vector(all_players), all_players)
  
  White <- unname(norm_map[x$White])
  Black <- unname(norm_map[x$Black])  
  WhiteElo <- vapply(x$WhiteElo, parse_numeric_elo, numeric(1))
  BlackElo <- vapply(x$BlackElo, parse_numeric_elo, numeric(1))
  Result <- trimws(x$Result)
  
  # CategoryText (avoid mapply overhead)
  n <- nrow(x)
  CategoryText <- character(n)
  for (i in seq_len(n)) {
    CategoryText[i] <- classify_category_lichess(
      event_name   = x$Event[i],
      study_name   = x$StudyName[i],
      variant      = x$Variant[i],
      time_control = x$TimeControl[i]
    )
  }
  
  WhiteScore <- rep(NA_real_, n)
  BlackScore <- rep(NA_real_, n)
  WhiteScore[Result == "1-0"] <- 1
  BlackScore[Result == "1-0"] <- 0
  WhiteScore[Result == "0-1"] <- 0
  BlackScore[Result == "0-1"] <- 1
  WhiteScore[Result == "1/2-1/2"] <- 0.5
  BlackScore[Result == "1/2-1/2"] <- 0.5
  
  DateExact <- grepl("^\\d{4}\\.(0[1-9]|1[0-2])\\.(0[1-9]|[12]\\d|3[01])$", x$DateRaw) & !is.na(Date)
  
  GameKey <- paste(Date, x$Event, x$StudyName, White, Black, Result, x$SourceFile, sep = "|")
  
  
  # Filter mask once
  keep <- !is.na(Date) &
    !is.na(WhiteScore) & !is.na(BlackScore) &
    !is_engine_source(x$Site, x$Event, x$StudyName)
  
  x2 <- x[keep, , drop = FALSE]
  x2$Date <- Date[keep]
  x2$White <- White[keep]
  x2$Black <- Black[keep]
  x2$WhiteElo <- WhiteElo[keep]
  x2$BlackElo <- BlackElo[keep]
  x2$Result <- Result[keep]
  x2$CategoryText <- CategoryText[keep]
  x2$WhiteScore <- WhiteScore[keep]
  x2$BlackScore <- BlackScore[keep]
  x2$GameKey <- GameKey[keep]
  x2$DateExact <- DateExact[keep]
  
  # Keep a stable order (nice)
  want <- c("Event","Site","StudyName","DateRaw","White","Black","Result",
            "WhiteElo","BlackElo","TimeControl","Variant",
            "BroadcastURL","BroadcastName",
            "SourceFile",
            "Date","CategoryText","WhiteScore","BlackScore","GameKey","DateExact")
  
  for (nm in setdiff(want, names(x2))) x2[[nm]] <- NA
  x2 <- x2[, want, drop = FALSE]
  
  tmp <- paste0(f, ".tmp")
  saveRDS(x2, tmp, compress = FALSE)
  file.rename(tmp, f)
  
  invisible(NULL)
}

rehydrate_all_rds <- function(rds_files_or_dir) {
  
  if (length(rds_files_or_dir) == 1 && dir.exists(rds_files_or_dir)) {
    rds_files <- list.files(rds_files_or_dir, pattern = "\\.rds$", full.names = TRUE)
  } else {
    rds_files <- rds_files_or_dir
  }
  
  rds_files <- rds_files[file.exists(rds_files)]
  
  cat("[REHYDRATE] files:", length(rds_files), "\n")
  t0 <- Sys.time()
  
  checked <- 0L
  skipped <- 0L
  changed <- 0L
  
  for (i in seq_along(rds_files)) {
    f <- rds_files[i]
    marker <- paste0(f, ".ready")
    
    # If marker exists and is newer than the RDS, assume this file is already ready.
    if (file.exists(marker) && file.info(marker)$mtime >= file.info(f)$mtime) {
      skipped <- skipped + 1L
      next
    }
    
    cat(sprintf("[REHYDRATE %d/%d] %s\n", i, length(rds_files), basename(f)))
    
    before_time <- file.info(f)$mtime
    rehydrate_one_rds(f)
    after_time <- file.info(f)$mtime
    
    cat(
      paste0(
        "ready_checked_at=", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n",
        "rds_file=", basename(f), "\n",
        "rds_mtime=", format(file.info(f)$mtime, "%Y-%m-%d %H:%M:%S"), "\n"
      ),
      file = marker
    )
    
    checked <- checked + 1L
    if (!identical(before_time, after_time)) changed <- changed + 1L
  }
  
  cat("[REHYDRATE] checked:", checked,
      "| changed:", changed,
      "| skipped_ready:", skipped,
      "| done in",
      round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
      "mins\n")
}

# -----------------------------
# Select PGNs for this run
# -----------------------------
tictoc::tic("Select PGNs for run")

if (!FULL_REBUILD) {
  if (!file.exists(ckpt_file)) {
    stop("Incremental run requires the existing Chess checkpoint. No rebuild was started.")
  }
  existing_checkpoint <- readRDS(ckpt_file)
  if (!identical(existing_checkpoint$fixed_opponents, list(NN = 2000))) {
    stop("Saved ratings predate the fixed NN=2000 policy. Complete the validated two-pass rebuild before monthly updates.")
  }
  if (existing_checkpoint$method_version %in% c("chess_two_pass_perf50_nn2000_v1", "chess_two_pass_perf50_identities_nn2000_v1", "chess_two_pass_perf50_identities_nn2000_cleanup_v1", "chess_two_pass_perf40_start2450_nn2000_v1", "chess_two_pass_perf40_start2450_identities_nn2000_cleanup_v1")) {
    METHOD_VERSION <- existing_checkpoint$method_version
  }
  if (!identical(existing_checkpoint$opening_clock_version,"opening_clocks_five_moves_v1")) stop("Opening-clock categories require preparation and a full two-pass rebuild before incremental updates.")
  if (!identical(existing_checkpoint$import_filter_version, "published_elo_from_197107_v1")) stop("The published-Elo import cutoff changed. Run the historical recovery and full two-pass rebuild before incremental updates.")
  expected_policy <- if (is.null(identity_policy)) NULL else list(id = identity_policy$policy_id, checksum = identity_policy$checksum)
  if (!identical(existing_checkpoint$identity_policy, expected_policy)) {
    stop("Identity policy differs from the saved ratings. Use the prepared identity two-pass rebuild before monthly updates.")
  }
  if (!identical(existing_checkpoint$method_version, METHOD_VERSION)) {
    stop("Checkpoint method version differs. Existing ratings have not been changed.")
  }
  for (setting in names(existing_checkpoint$settings)) {
    if (!exists(setting) || !isTRUE(all.equal(existing_checkpoint$settings[[setting]], get(setting)))) {
      stop("Checkpoint setting differs: ", setting, ". Existing ratings have not been changed.")
    }
  }
  for (category in c("Blitz", "Rapid", "Classical", "Freestyle")) {
    if (is.null(existing_checkpoint$categories[[category]]) ||
        !file.exists(history_file_for(category)) || !file.exists(final_file_for(category))) {
      stop("Missing checkpoint state or existing outputs for ", category, ". No rebuild was started.")
    }
  }
  rm(existing_checkpoint)
}

pgn_manifest_all <- get_pgn_manifest(pgn_dir)

pgn_manifest_this_run <- select_pgns_for_run(
  pgn_manifest = pgn_manifest_all,
  source_manifest_file = source_manifest_file,
  full_rebuild = FULL_REBUILD
)

if (nrow(pgn_manifest_this_run) == 0) {
  cat("No new PGN files to process. Nothing to update.\n")
  tictoc::toc(log = TRUE)  # closes "Select PGNs for run"
  tictoc::toc(log = TRUE)  # closes "TOTAL SCRIPT"
  print_timing_summary()
  beepr::beep(sound = 1)
  return(invisible(NULL))
}

tictoc::toc(log = TRUE)

# -----------------------------
# Schema check
# Full rebuild checks all RDS.
# Incremental only checks RDS files for the selected PGNs.
# -----------------------------
tictoc::tic("Schema check")

if (FULL_REBUILD) {
  if (length(list.files(extracted_dir, pattern = "\\.rds$"))) ensure_rds_schema_v2(extracted_dir)
} else {
  cat("[SCHEMA] Incremental run: skipping full RDS schema scan.\n")
}

tictoc::toc(log = TRUE)

cat("\n[REHYDRATE] build_extracted_per_pgn() starting...\n")

tictoc::tic("Build/load extracted RDS")
games_clean <- build_extracted_per_pgn(pgn_manifest_this_run$path, extracted_dir)
tictoc::toc(log = TRUE)


# At this point RDS files should already contain:
# Date, CategoryText, WhiteScore, BlackScore, GameKey, DateExact
# because build_extracted_per_pgn() now calls rehydrate_all_rds() before loading.

tictoc::tic("Ready RDS filtering")

dt <- as.data.table(games_clean)

# Build derived columns in memory if loaded RDS files are tag-only.
needed_cols <- c("Date", "CategoryText", "WhiteScore", "BlackScore", "GameKey", "DateExact")
missing_cols <- setdiff(needed_cols, names(dt))

if (length(missing_cols)) {
  cat("[DERIVE] Loaded RDS files are tag-only. Building derived columns in memory...\n")
  t_derive <- Sys.time()
  
  # Ensure optional columns exist
  for (nm in c("Site", "StudyName", "TimeControl", "Variant", "BroadcastURL", "BroadcastName", "SourceFile")) {
    if (!(nm %in% names(dt))) dt[, (nm) := NA_character_]
  }
  
  dt[, Date := as.Date(chess_map_unique(DateRaw, function(z) as.character(parse_pgn_date(z)), character(1)))]
  
  all_players <- unique(c(dt$White, dt$Black))
  all_players <- all_players[!is.na(all_players) & nzchar(all_players)]
  norm_map <- setNames(vapply(all_players, normalise_player, character(1)), all_players)
  
  dt[, White := unname(norm_map[White])]
  dt[, Black := unname(norm_map[Black])]
  
  # Keep monthly archive records until month correction has run. A bad raw
  # date must not exclude an otherwise eligible game before normalization.
  monthly_source <- grepl("^lichess_db_broadcast_[0-9]{4}-[0-9]{2}\\.pgn$",dt$SourceFile)
  keep_monthly <- monthly_source & chess_source_overlaps_window(dt$SourceFile,RUN_START_DATE,RUN_END_DATE)
  dt <- dt[!is.na(Date) & (keep_monthly | (Date >= RUN_START_DATE & Date <= RUN_END_DATE))]
  dt[, WhiteElo := chess_map_unique(WhiteElo, parse_numeric_elo, numeric(1))]
  dt[, BlackElo := chess_map_unique(BlackElo, parse_numeric_elo, numeric(1))]
  dt[, Result := str_trim(Result)]
  
  dt[, WhiteScore := fifelse(Result == "1-0", 1,
                             fifelse(Result == "0-1", 0,
                                     fifelse(Result == "1/2-1/2", 0.5, NA_real_)))]
  
  dt[, BlackScore := fifelse(Result == "1-0", 0,
                             fifelse(Result == "0-1", 1,
                                     fifelse(Result == "1/2-1/2", 0.5, NA_real_)))]
  
  dt[, DateExact := grepl(
    "^\\d{4}\\.(0[1-9]|1[0-2])\\.(0[1-9]|[12]\\d|3[01])$",
    DateRaw
  ) & !is.na(Date)]
  
  # CategoryText still needs the existing classifier
  dt[, CategoryText := chess_classify_unique(
    .SD, c("Event", "StudyName", "Variant", "TimeControl"), classify_category_lichess
  )]
  
  dt[, StudyName0 := fifelse(is.na(StudyName), "", as.character(StudyName))]
  dt[, GameKey := paste(Date, Event, StudyName0, White, Black, Result, SourceFile, sep = "|")]
  dt[, StudyName0 := NULL]
  
  cat("[DERIVE] done in",
      round(as.numeric(difftime(Sys.time(), t_derive, units = "secs")), 1),
      "secs\n")
}

tictoc::tic("Align incoming broadcast dates to source month")
dt <- normalise_broadcast_dates(dt, file.path(cache_dir, "date_corrections"))
tictoc::toc(log = TRUE)

# Keep the cheap filters here
dt <- dt[!is.na(Date)]
dt <- dt[Date >= RUN_START_DATE & Date <= RUN_END_DATE]


# Force Ajedrez to stop at 2019 so 2020+ comes only from Lichess
dt <- dt[!(grepl("ajedrez", SourceFile, ignore.case = TRUE) &
             Date >= as.Date("2020-01-01"))]

dt[, Result := str_trim(Result)]
dt <- dt[Result %chin% c("1-0", "0-1", "1/2-1/2")]
dt <- dt[!is.na(WhiteScore) & !is.na(BlackScore)]
dt <- dt[!is_engine_source(Site, Event, StudyName)]

games_clean <- as_tibble(dt)
rm(dt)

cat("[LOAD READY RDS] rows =", nrow(games_clean),
    "| cols =", ncol(games_clean), "\n")

tictoc::toc(log = TRUE)

cutoff <- as.Date("1971-07-01")


cat("games_clean rows (pre-filters):", nrow(games_clean), "\n")
cat("Date range:", as.character(min(games_clean$Date, na.rm=TRUE)), "to",
    as.character(max(games_clean$Date, na.rm=TRUE)), "\n")


# ============================================================
# Category classification: text + date clustering override
# (Place this block AFTER GameKey/score creation, BEFORE cutoff/ELO filters)
# ============================================================


# 3) Date clustering override (only if DateExact == TRUE)

# 3) Date clustering override (only for pre-2020; Lichess-era should trust tags)

tictoc::tic("Category classification and broadcast cache")

dt <- as.data.table(games_clean)

# -----------------------------
# Lichess broadcast time-control enrichment (2020+)
# -----------------------------
LICHESS_CUTOFF <- as.Date("2020-01-01")

# Ensure columns exist (old cache rows / older PGNs)
if (!("BroadcastURL" %in% names(dt))) dt[, BroadcastURL := NA_character_]
if (!("BroadcastName" %in% names(dt))) dt[, BroadcastName := NA_character_]

if (!("BroadcastCategory" %in% names(dt))) dt[, BroadcastCategory := NA_character_]
if (!("BroadcastTcRaw" %in% names(dt)))    dt[, BroadcastTcRaw := NA_character_]
if (!("BroadcastFideTc" %in% names(dt)))   dt[, BroadcastFideTc := NA_character_]


dt[, BroadcastRoundId := extract_round_id(BroadcastURL)]

round_ids <- unique(dt[Date >= LICHESS_CUTOFF & !is.na(BroadcastRoundId) & nzchar(BroadcastRoundId), BroadcastRoundId])

# Extract tournament slug from BroadcastURL (one per tournament)
dt[, BroadcastSlug := str_extract(
  as.character(BroadcastURL),
  "(?<=/broadcast/)[^/]+"
)]

# Seed: one round per slug (not all rounds)
# Seed: one round per slug (not all rounds) + keep the slug mapping
seed_map <- dt[
  Date >= LICHESS_CUTOFF &
    !is.na(BroadcastRoundId) & nzchar(BroadcastRoundId) &
    !is.na(BroadcastSlug) & nzchar(BroadcastSlug),
  .SD[1],
  by = BroadcastSlug
][, .(BroadcastSlug, SeedRoundId = BroadcastRoundId)]


cat("Unique rounds in dataset:", length(unique(dt$BroadcastRoundId)), "\n")
cat("Unique tournaments (BroadcastSlug):", length(unique(dt$BroadcastSlug)), "\n")
cat("Seed round IDs to query:", nrow(seed_map), "\n")

# -----------------------------
# Manual category overrides
# Match against Event + StudyName + BroadcastName
# Use lower-case fragments; first matching bucket wins
# -----------------------------
force_blitz_patterns <- c(
  "speed chess championship"
)

force_rapid_patterns <- c(
)

force_classical_patterns <- c(
)

force_freestyle_patterns <- c(
)

manual_category_override <- function(event_name, study_name = NULL, broadcast_name = NULL) {
  txt <- str_to_lower(str_squish(paste(
    event_name %||% "",
    study_name %||% "",
    broadcast_name %||% ""
  )))
  
  if (!nzchar(txt)) return(NA_character_)
  
  if (length(force_freestyle_patterns) &&
      any(str_detect(txt, fixed(force_freestyle_patterns)))) return("Freestyle")
  
  if (length(force_classical_patterns) &&
      any(str_detect(txt, fixed(force_classical_patterns)))) return("Classical")
  
  if (length(force_rapid_patterns) &&
      any(str_detect(txt, fixed(force_rapid_patterns)))) return("Rapid")
  
  if (length(force_blitz_patterns) &&
      any(str_detect(txt, fixed(force_blitz_patterns)))) return("Blitz")
  
  NA_character_
}


# Use these seeds instead of all round_ids
round_ids <- unique(seed_map$SeedRoundId)

if (length(round_ids)) {
  bc <- update_broadcast_cache(round_ids, broadcast_cache_file, sleep_sec = 0.25)
  bc_dt <- as.data.table(bc)
  setnames(bc_dt, "round_id", "SeedRoundId")
  
  slug_tc <- merge(
    seed_map,
    bc_dt[, .(
      SeedRoundId,
      BroadcastCategory_new = category,
      BroadcastTcRaw_new = tc_raw,
      BroadcastFideTc_new = fide_tc
    )],
    by = "SeedRoundId",
    all.x = TRUE
  )
  
  dt <- merge(dt, slug_tc, by = "BroadcastSlug", all.x = TRUE)
  
  dt[!is.na(BroadcastCategory_new) & nzchar(BroadcastCategory_new),
     BroadcastCategory := BroadcastCategory_new]
  dt[!is.na(BroadcastTcRaw_new) & nzchar(BroadcastTcRaw_new),
     BroadcastTcRaw := BroadcastTcRaw_new]
  dt[!is.na(BroadcastFideTc_new) & nzchar(BroadcastFideTc_new),
     BroadcastFideTc := BroadcastFideTc_new]
  
  dt[, c("BroadcastCategory_new", "BroadcastTcRaw_new", "BroadcastFideTc_new") := NULL]
}


# Only allow clustering on older games (and only when DateExact TRUE)
dt[, AllowCluster := (DateExact == TRUE & !is.na(Date) & Date < LICHESS_CUTOFF)]

wd <- dt[AllowCluster == TRUE, .(Event, Date, Player = White)]
bd <- dt[AllowCluster == TRUE, .(Event, Date, Player = Black)]
pd <- rbind(wd, bd)

cnt <- pd[, .(games_that_day = .N), by = .(Event, Date, Player)]
eday <- cnt[, .(max_games_by_any_player = max(games_that_day)), by = .(Event, Date)]

dt[, max_games_by_any_player := NA_integer_]
setkey(eday, Event, Date)
setkey(dt, Event, Date)
dt[eday, max_games_by_any_player := i.max_games_by_any_player]

dt[, CategoryCluster :=
     fifelse(AllowCluster == TRUE & max_games_by_any_player >= 7, "Blitz",
             fifelse(AllowCluster == TRUE & max_games_by_any_player >= 3, "Rapid", NA_character_))]


dt[, ManualCategory := chess_classify_unique(
  .SD, c("Event", "StudyName", "BroadcastName"), manual_category_override
)]




# Priority:
# 1) Other always wins
# 2) Text says Blitz/Rapid/Freestyle wins
# 3) Otherwise only use clustering (but only pre-2020); else keep Classical
dt[, Category :=
     fifelse(
       CategoryText == "Other", "Other",
       fifelse(
         !is.na(ManualCategory) & nzchar(ManualCategory), ManualCategory,
         fifelse(
           CategoryText == "Freestyle", "Freestyle",
           fifelse(
             Date >= LICHESS_CUTOFF & !is.na(BroadcastCategory) & nzchar(BroadcastCategory),
             BroadcastCategory,
             fifelse(
               CategoryText != "Classical", CategoryText,
               fifelse(!is.na(CategoryCluster), CategoryCluster, "Classical")
             )
           )
         )
       )
     )]


dt <- chess_apply_opening_clocks(dt, base_dir, update=TRUE, audit_path=file.path(outputs_dir,"opening_clock_changes.csv"))
dt <- chess_apply_pgn_rounds(dt,base_dir)
dt[, c("AllowCluster", "ManualCategory") := NULL]
games_clean <- as_tibble(dt)

tictoc::toc(log = TRUE)


tictoc::tic("Post-category filters")

cutoff <- as.Date("1971-07-01")

games_clean <- games_clean %>%
  filter(Date >= RUN_START_DATE, Date <= RUN_END_DATE) %>%
  mutate(ELO_GATE = chess_map_unique(Date, elo_gate_by_date, numeric(1))) %>%
  filter(
    Date < cutoff |
      (
        !is.na(WhiteElo) & !is.na(BlackElo) &
          pmax(WhiteElo, BlackElo, na.rm = TRUE) >= ELO_GATE
      )
  ) %>%
  select(-ELO_GATE)

cat("games_clean rows (post-filters):", nrow(games_clean), "\n")
print(table(year(games_clean$Date)))
print(table(games_clean$Category))

games_clean <- games_clean %>%
  filter(Category %in% c("Blitz", "Rapid", "Classical", "Freestyle"))


cat("Combined extracted rows:", nrow(games_clean), "\n")

tictoc::toc(log = TRUE)

tictoc::tic("Name cleaning and aliasing")

# -----------------------------
# Manual name merges (apply before fuzzy aliasing)
# -----------------------------
# ============================================================
# Manual name merges / corrections
# (includes your rules + the extra fixes we discussed)
# ============================================================

manual_alias_raw <- c(
  # --- your existing rules ---
  "Aadvika Giri" = "Giri, Anish",
  "Abdusattorov Nodirbek" = "Abdusattorov, Nodirbek",
  "Abhimanyu Puranik" = "Puranik, Abhimanyu",
  "Adhiban, B" = "Adhiban B",
  "Alekhine" = "Alekhine, Alexander",
  "Alexandr Fier" = "Fier, Alexandr",
  "AlmÃ¡si, ZoltÃ¡n" = "Almasi, Zoltan",
  "Anand, Viswanathan" = "Viswanathan Anand",
  "Aravindh, Chithambaram VR" = "Aravindh Chithambaram",
  "Arseniy NESTEROV" = "Nesterov, Arseniy",
  "Banusz Tamas" = "Banusz, Tamas",
  "Bharath Subramaniyam H" = "Bharath, Subramaniyam H",
  "Borki Predojevic" = "Predojevic, Borki",
  "Capablanca" = "Capablanca, Jose",
  "Botvinnik, Mikhail URS" = "Botvinnik, Mikhail",
  "Carlos Daniel Albornoz Cabrera" = "Albornoz Cabrera, Carlos Daniel",
  "Carlsen Magnus (NOR)" = "Carlsen, Magnus",
  "Caruana Fabiano (USA)" = "Caruana, Fabiano",
  "Chithambaram Vr.Aravindh" = "Aravindh Chithambaram",
  "Christiansen, Larry" = "Christiansen, Larry",
  "Daniil Dubov" = "Dubov, Daniil",
  "Debashis Das" = "Debashis, Das",
  "De Athayde, Mauro" = "Athayde, Mauro de",
  "Dominguez Perez, Leinier" = "Dominguez, Leinier",
  "Dronavalli, Harika" = "Harika Dronavalli",
  "Harika, Dronavalli" = "Harika Dronavalli",
  "Duda, Jacob" = "Duda, Jacob",
  "Fier Alexandr" = "Fier, Alexandr",
  "Fischer, Bobby" = "Fischer, Robert J",
  "Fier, Alexandr" = "Fier, Alexandr",
  "Gukesh, D" = "Gukesh D",
  "Gukesh, D." = "Gukesh D",
  "D, Gukesh" = "Gukesh D",
  "Hans Moke NIEMANN" = "Niemann, Hans Moke",
  "Niemann Hans Moke" = "Niemann, Hans Moke",
  "Hikaru Nakamura" = "Nakamura, Hikaru",
  "Javokhir Sindarov" = "Sindarov, Javokhir",
  "Johan-Sebastian Christiansen" = "Christiansen, Johan-Sebastian",
  "Jorge Cori" = "Cori, Jorge",
  "Kirill Alekseenko" = "Alekseenko, Kirill",
  "Koneru, Humpy" = "Humpy Koneru",
  "Kunte, Abhijit" = "Abhijit Kunte",
  "Levon Aronian" = "Aronian, Levon",
  "MagnusCarlsen" = "Carlsen, Magnus",
  "Magnus Carlsen" = "Carlsen, Magnus",
  "Maksim Chigaev" = "Chigaev, Maksim",
  "Michael Adams" = "Adams, Michael",
  "Narayanan.S.L" = "Narayanan S L",
  "Narayanan S.L" = "Narayanan S L",
  "Narayanan S L" = "Narayanan S L",
  "S.L, Narayanan" = "Narayanan S L",
  "Nihal, Sarin" = "Nihal Sarin",
  "Sarin Nihal" = "Nihal Sarin",
  "Puranik Abhimanyu" = "Puranik, Abhimanyu",
  "Praggnanandhaa, R" = "Praggnanandhaa R",
  "Praggnanandhaa" = "Praggnanandhaa R",
  "Praggnanandhaa R" = "Praggnanandhaa R",
  "Raunak Sadhwani" = "Sadhwani, Raunak",
  "Sadhwani Raunak" = "Sadhwani, Raunak",
  "Sethuraman SP" =  "Sethuraman, S.P",
  "Sethuraman S.P" = "Sethuraman, S.P",
  "S.P.Sethuraman" = "Sethuraman, S.P",
  "S.p, Sethuraman" = "Sethuraman, S.P",
  "Srinivasan Sethuraman" = "Sethuraman, S.P",
  "Svidler Peter (RUS)" = "Svidler, Peter",
  "Xiong Jeffery (USA)" = "Xiong, Jeffery",
  "Nils Grandelius, Nils" = "Grandelius, Nils",
  "Sam Shankland, Sam" = "Shankland, Sam",
  
  # --- mojibake / encoding clean-ups ---
  "Sanguineti, RaÃƒÂºl Carlos" = "Sanguinetti, Raul",
  "DÃ…Â¯ras, OldÃ…â„¢ich" = "Duras, Oldrich",
  "MarÃƒÂ³czy, GÃƒÂ©za" = "Maroczy, Geza",
  "StÃƒÂ¥hlberg, Gideon" = "Stahlberg, Gideon",
  "PelikÃƒÂ¡n, JiÃ…â„¢ÃƒÂ\u00ad" = "Pelikan, Jiri",
  "RÃƒÂ©ti, Richard" = "Reti, Richard",
  "MariÃ„â€¡, Rudolf" = "Maric, Rudolf",
  "MariÄ‡, Rudolf" = "Maric, Rudolf",
  "KrÃ¤mer, Martin" = "Kraemer, Martin",
  "ZÃƒÂ\u00adta, FrantiÃ…Â¡ek" = "Zita, Frantisek",
  "PolÃ¡k, TomÃ¡s" = "Polak, Tomas",
  
  # --- (wh)/(bl) / country-tag / federation-tag normalisation ---
  "Wang Hao (wh)" = "Wang, Hao",
  
  "Le Quang Liem (wh)" = "Le, Quang Liem",
  "Le Quang Liem (bl)" = "Le, Quang Liem",
  
  "Ni Hua (wh)" = "Ni, Hua",
  "Ni Hua (bl)" = "Ni, Hua",
  
  "Yu Yangyi (wh)" = "Yu, Yangyi",
  "Yu Yangyi (bl)" = "Yu, Yangyi",
  
  "Hou Yifan (wh)" = "Hou, Yifan",
  "Hou Yifan (bl)" = "Hou, Yifan",
  
  "Li Chao2 (wh)" = "Li, Chao",
  "Li Chao2 (bl)" = "Li, Chao",
  "Li Chao2"      = "Li, Chao",
  "Li, Chao2"     = "Li, Chao",
  
  "Maroroa Jones, Gawain C B" = "Jones, Gawain C B",
  
  "Zhou Jianchao (wh)" = "Zhou, Jianchao",
  "Zhou Jianchao (bl)" = "Zhou, Jianchao",
  
  "Xu Jun (wh)" = "Xu, Jun",
  "Xu Yuhua (wh)" = "Xu, Yuhua",
  
  "Dao Thien Hai (wh)" = "Dao, Thien Hai",
  "Dao Thien Hai (bl)" = "Dao, Thien Hai",
  
  "Wen Yang (wh)" = "Wen, Yang",
  
  "Duda Jan-Krzysztof (POL)" = "Duda, Jan-Krzysztof",
  "Fedoseev Vladimir (RUS)" = "Fedoseev, Vladimir",
  "Esipenko Andrey (RUS)" = "Esipenko, Andrey",
  "Dubov Daniil (RUS)" = "Dubov, Daniil",
  "Artemiev Vladislav (RUS)" = "Artemiev, Vladislav",
  "Svidler Peter (RUS)" = "Svidler, Peter",
  "Gukesh D (IND)" = "Gukesh D",
  "Erigaisi Arjun (IND)" = "Erigaisi, Arjun",
  "Praggnanandhaa R (IND)" = "Praggnanandhaa R",
  "Karjakin Sergey (RUS)" = "Karjakin, Sergey",
  "Sevian Samuel (USA)" = "Sevian, Samuel",
  "Zhao Jun (CHN)" = "Zhao, Jun",
  
  # --- accent/diacritic variants -> ASCII canonical ---
  "Almási, Zoltán" = "Almasi, Zoltan",
  "Bacrot, Étienne" = "Bacrot, Etienne",
  "Lékó, Péter" = "Leko, Peter",
  "Polgár, Judit" = "Polgar, Judit",
  "Granda Zúñiga, Julio E" = "Granda Zuniga, Julio E",
  "Illescas Córdoba, Miguel" = "Illescas Cordoba, Miguel",
  "Ramírez Álvarez, Alejandro" = "Ramirez Alvarez, Alejandro",
  "Prohászka, Péter" = "Prohaszka, Peter",
  "Pârligras, Mircea-Emilian" = "Parligras, Mircea-Emilian",
  "Polák, Tomás" = "Polak, Tomas",
  
  # --- encoding-corruption variants ---
  "Nikoli?, Predrag" = "Nikolic, Predrag",
  "Miladinovi?, Igor" = "Miladinovic, Igor",
  
  # --- numeric suffix artefacts / ID artefacts ---
  "Bu Xiangzhi_16910" = "Bu, Xiangzhi",
  "Sokolov, Andrei1" = "Sokolov, Andrei",
  "Popov, Ivan RUS" = "Popov, Ivan",
  "Filippov, Anton UZB" = "Filippov, Anton",
  "Zubarev, Alexander1" = "Zubarev, Alexander",
  
  # ============================================================
  # EXTRA fixes from your latest list
  # ============================================================
  
  "Anand, V..." = "Viswanathan Anand",
  "Anand V"     = "Viswanathan Anand",
  
  "Duda, J..." = "Duda, Jan-Krzysztof",
  
  "DomÃ­nguez PÃ©rez, Leinier" = "Dominguez, Leinier",
  "Domínguez Pérez, Leinier"  = "Dominguez, Leinier",
  
  "Fedoseev, Vl3" = "Fedoseev, Vladimir",
  
  "Sethuraman, S.P.." = "Sethuraman, S.P",
  "Adhiban, B.." = "Adhiban B",
  "Aravindh, Chithambaram VR." = "Aravindh Chithambaram",
  
  "Bruzon, L. (wh)" = "Bruzon Batista, Lazaro",
  "Ye Jiangchuan (wh)" = "Ye, Jiangchuan",
  
  "Bu Xiangzhi (wh)" = "Bu, Xiangzhi",
  "Bu Xiangzhi (bl)" = "Bu, Xiangzhi",
  
  "So, W. (wh)" = "So, Wesley",
  "Kortchnoi, V." = "Korchnoi, Viktor",
  "Quesada PÃ©rez, Yuniesky" = "Quesada Perez, Yuniesky",
  "Quesada Pérez, Yuniesky"  = "Quesada Perez, Yuniesky",
  
  "LÃ¡zni?ka, Viktor" = "Laznicka, Viktor",
  "HrÃ¡?ek, Zbyn?k" = "Hracek, Zbynek",
  "Hrá?ek, Zbyn?k" = "Hracek, Zbynek",
  "HÃ¼bner, Robert" = "Huebner, Robert",
  "FtÃ¡?nik, ?ubomÃ­r" = "Ftacnik, Lubomir",
  "NybÃ¤ck, Tomi" = "Nyback, Tomi",
  
  "Sari?, Ivan" = "Saric, Ivan",
  "Ljubojevi?, Ljubomir" = "Ljubojevic, Ljubomir",
  "Leni?, Luka" = "Lenic, Luka",
  "Stevi?, Hrvoje" = "Stevic, Hrvoje",
  "Pavasovi?, Dusko" = "Pavasovic, Dusko",
  "Blagojevi?, Dragisa" = "Blagojevic, Dragisa",
  "Matulovi?, Milan" = "Matulovic, Milan",
  "Predojevi?, Borki" = "Predojevic, Borki",
  
  "Caruana Fabiano  (USA)" = "Caruana, Fabiano",
  "Erigaisi Arjun  (IND)" = "Erigaisi, Arjun",
  "Xiong Jeffery  (USA)" = "Xiong, Jeffery",
  "Vachier-Lagrave Maxime  (FRA)" = "Vachier-Lagrave, Maxime",
  
  "Zaitsev, Alexander3" = "Zaitsev, Alexander",
  
  # --- Plain name variants (no tag) you still have ---
  "Erigaisi Arjun" = "Erigaisi, Arjun",
  
  # --- Aravindh punctuation/case variants ---
  "Aravindh, Chithambaram Vr." = "Aravindh Chithambaram",
  "Aravindh, Chithambaram VR." = "Aravindh Chithambaram",
  
  # --- (wh)/(bl) initials -> full names present elsewhere in your data ---
  "Dorfman, J. (wh)"    = "Dorfman, Iossif",
  "Bareev, E. (bl)"     = "Bareev, Evgeny",
  "DeFirmian, N. (bl)"  = "De Firmian, Nick",
  "Illescas, M. (wh)"   = "Illescas Cordoba, Miguel",
  "Arencibia, W. (wh)"  = "Arencibia Rodriguez, Walter",
  
  # Kobalia/Kobalija (same player in your dataset)
  "Kobalija, M. (wh)" = "Kobalia, Mikhail",
  "Kobalija, Mikhail" = "Kobalia, Mikhail",
  
  # --- “(country)” with double spaces / different formatting ---
  "Aronian Levon  (ARM)"          = "Aronian, Levon",
  "Grandelius Nils  (SWE)"        = "Grandelius, Nils",
  "Sarana Alexey  (RUS)"          = "Sarana, Alexey",
  "Predke Alexandr  (RUS)"        = "Predke, Alexandr",
  "Dubov Daniil  (RUS)"           = "Dubov, Daniil",
  "Nihal Sarin  (IND)"            = "Nihal Sarin",
  "Howell David W L  (ENG)"       = "Howell, David W L",
  
  # --- Common mojibake / accent / encoding fixes seen in your list ---
  "BruzÃ³n Batista, LÃ¡zaro"       = "Bruzon Batista, Lazaro",
  "PÃ©tursson, Margeir"            = "Petursson, Margeir",
  "CÃ³rdova, Emilio"               = "Cordova, Emilio",
  "HÃ¼bner, Robert"                = "Huebner, Robert",
  "NybÃ¤ck, Tomi"                  = "Nyback, Tomi",
  
  # --- Character corruption / diacritic loss that shows up as '?' or odd chars ---
  "So?ko, Bartosz"                 = "Socko, Bartosz",
  "Erd?s, Viktor"                  = "Erdos, Viktor",
  "Ruzel?, Darius"                 = "Ruzele, Darius",
  "Mi?ta, Aleksander"              = "Mista, Aleksander",
  "Istr??escu, Andrei"             = "Istratescu, Andrei",
  "Kosi?, Dragan"                  = "Kosic, Dragan",
  "Brki?, Ante"                    = "Brkic, Ante",
  "BÃ¶nsch, Uwe"                   = "Boensch, Uwe",
  "KÃ¼laots, Kaido"                = "Kulaots, Kaido",
  "LikavskÃ½, TomÃ¡s"              = "Likavsky, Tomas",
  "Gda?ski, Jacek"                 = "Gdanski, Jacek",
  
  # --- Minor punctuation normalisation ---
  "Piket, J.."                     = "Piket, Jeroen",
  "Maurizzi, Marc`Andria"          = "Maurizzi, Marc'Andria"
)

# ============================================================
# Clean + stabilise: last-one-wins, remove empty targets
# ============================================================

manual_alias <- manual_alias_raw[!duplicated(names(manual_alias_raw), fromLast = TRUE)]
manual_alias <- manual_alias[manual_alias != ""]
rm(manual_alias_raw)

# ============================================================
# Optional: remove literal junk names upstream (recommended)
# ============================================================
games_clean <- games_clean |>
  dplyr::filter(White != "?", Black != "?")

# Legacy manual aliases are not authority for the verified-identity rebuild.
if (!verified_names_only) games_clean <- games_clean %>%
  mutate(
    White = ifelse(White %in% names(manual_alias), unname(manual_alias[White]), White),
    Black = ifelse(Black %in% names(manual_alias), unname(manual_alias[Black]), Black)
  )

games_clean <- merge_wh_bl_pairs_in_games(games_clean)

# -----------------------------
# Petrosian disambiguation (must run BEFORE fuzzy aliasing)
# -----------------------------
PETRO_SPLIT_DATE <- as.Date("1990-01-01")

is_petro_ambig <- function(x) {
  x <- stringr::str_squish(as.character(x))
  # matches: "Petrosian, T" / "Petrosian, T." / "Petrosian, Tigran" / "Petrosian, Tigran."
  # does NOT match: "... Tigran V" or "... Tigran L"
  stringr::str_detect(x, "^Petrosian,\\s*(T\\.?|Tigran\\.?){1}$")
}

games_clean <- games_clean %>%
  mutate(
    White = ifelse(
      is_petro_ambig(White),
      ifelse(Date < PETRO_SPLIT_DATE, "Petrosian, Tigran V", "Petrosian, Tigran L"),
      White
    ),
    Black = ifelse(
      is_petro_ambig(Black),
      ifelse(Date < PETRO_SPLIT_DATE, "Petrosian, Tigran V", "Petrosian, Tigran L"),
      Black
    )
  )

# -----------------------------
# Alias / deduplicate player names (fuzzy within surname+initial blocks) WITH CACHE
# -----------------------------

all_names <- unique(c(games_clean$White, games_clean$Black))

all_names <- all_names[!is.na(all_names) & nzchar(all_names)]

DIST_THRESHOLD <- 0.12  # keep identical

# 1) Try load cache (only if it matches our "version" and covers all names)
alias_map <- NULL
if (verified_names_only) {
  alias_map <- tibble(raw = all_names, canonical = all_names)
  cat("[IDENTITIES] Legacy manual/fuzzy name merges disabled; using verified identity policy only.\n")
}
ALIAS_VERSION <- "v1"

if (is.null(alias_map) && file.exists(alias_cache_file)) {
  cached <- read_csv(alias_cache_file, show_col_types = FALSE)
  
  if (all(c("raw", "canonical", "version") %in% names(cached))) {
    cached_v <- cached %>% filter(version == ALIAS_VERSION) %>%
      select(raw, canonical)
    
    if (nrow(cached_v) > 0 && all(all_names %in% cached_v$raw)) {
      alias_map <- cached_v
    }
  }
}

# 2) If cache miss, rebuild exactly as before, then write cache
if (is.null(alias_map)) {
  
  freq <- tibble(name = c(games_clean$White, games_clean$Black)) %>%
    filter(!is.na(name) & nzchar(name)) %>%
    count(name, sort = TRUE)
  
  games_clean <- games_clean %>%
    mutate(
      StudyName0 = dplyr::coalesce(as.character(StudyName), ""),
      GameKey = paste(Date, Event, StudyName0, White, Black, Result, SourceFile, sep = "|")
    ) %>%
    select(-StudyName0)
  

  name_df <- freq %>%
    mutate(
      raw   = name,
      block = make_block_key(raw),
      key   = name_compare_key(raw),
      n     = n
    ) %>%
    select(raw, block, key, n)
  
  alias_map <- name_df %>%
    group_by(block) %>%
    group_modify(\(.x, .y) {
      x <- .x
      if (nrow(x) == 1) return(tibble(raw = x$raw, canonical = x$raw))
      
      d <- stringdistmatrix(x$key, x$key, method = "jw", p = 0.1)
      
      # ---- Guard: do NOT merge names that only differ by a final single-letter token ----
      # Example: "petrosian tigran v" vs "petrosian tigran l"
      suffix <- stringr::str_extract(x$key, "\\b[a-z]\\b$")
      base2  <- stringr::str_remove(x$key, "\\s+[a-z]$")   # drop trailing single-letter token
      has_suf <- !is.na(suffix)
      
      if (sum(has_suf) >= 2) {
        idx <- which(has_suf)
        for (ii in idx) for (jj in idx) {
          if (ii < jj && base2[ii] == base2[jj] && suffix[ii] != suffix[jj]) {
            d[ii, jj] <- 1
            d[jj, ii] <- 1
          }
        }
      }
      # -------------------------------------------------------------------------------
      
      canonical <- character(nrow(x))
      for (i in seq_len(nrow(x))) {
        close <- which(d[i, ] <= DIST_THRESHOLD)
        cand <- x[close, ] %>% arrange(desc(n), desc(nchar(raw)))
        canonical[i] <- cand$raw[1]
      }
      
      tibble(raw = x$raw, canonical = canonical)
    }) %>%
    ungroup()
  
  # Write/overwrite cache for this version (simple + deterministic)
  out_cache <- alias_map %>% mutate(version = ALIAS_VERSION)
  write_csv(out_cache, alias_cache_file)
}

# 3) Apply map (unchanged behaviour)
games_clean <- games_clean %>%
  left_join(alias_map, by = c("White" = "raw")) %>%
  mutate(White = canonical) %>%
  select(-canonical) %>%
  left_join(alias_map, by = c("Black" = "raw")) %>%
  mutate(Black = canonical) %>%
  select(-canonical)

# Build stable GameKey AFTER name canonicalisation (manual + fuzzy)
games_clean <- games_clean %>%
  mutate(
    StudyName0 = dplyr::coalesce(as.character(StudyName), ""),
    GameKey = paste(Date, Event, StudyName0, White, Black, Result, SourceFile, sep = "|")
  ) %>%
  select(-StudyName0)

# -----------------------------
# Player-specific date windows (apply AFTER canonicalisation)
# -----------------------------
player_windows <- tibble::tribble(
  ~Player, ~Start,         ~End,
  "Kasparov, Garry",       "1977-01-01", "2005-12-31",
  "Viswanathan Anand",     "1984-01-01", NA_character_,
  "Fischer, Robert J",     "1955-01-01", "1995-12-31",
  "Karpov, Anatoly",       "1961-01-01", "2009-12-31",
  "Ding, Liren",           "2007-01-01", NA_character_,
  "Beliavsky, Alexander G","1968-01-01", NA_character_,
  "Gelfand, Boris",        "1983-01-01", NA_character_,
  "Walter, John",          "1900-01-01", NA_character_,
  "Timman, Jan H",         "1964-01-01", NA_character_,
  "Korchnoi, Viktor",      "1946-01-01", NA_character_,
  "Nikolic, Predrag",      "1980-01-01", NA_character_,
  "Tal, Mikhail",          "1949-01-01", NA_character_,
  "Larsen, Bent",          "1950-01-01", NA_character_,
  "Reshevsky, Samuel",     "1930-01-01", NA_character_,
  "Fine, Reuben",          "1930-01-01", NA_character_,
  "Smyslov, Vasily",       "1935-01-01", NA_character_,
  "Keres, Paul",           "1934-01-01", NA_character_,
  "Kotov, Alexander",      "1930-01-01", "1981-12-31",
  "Euwe, Max",             "1918-01-01", NA_character_,
  "Boleslavsky, Isaac",    "1938-01-01", NA_character_,
  "Eliskases, Erich",      "1930-01-01", NA_character_,
  "Botvinnik, Mikhail","1920-01-01", "1990-12-31",
  "Polugaevsky, Lev",      "1953-01-01", NA_character_,
  "Spassky, Boris V.",     "1945-01-01", NA_character_,
  "Alekhine, Alexander",   "1905-01-01", NA_character_,
  "Capablanca, Jose",      "1908-01-01", NA_character_,
  "Khalifman, Alexander",  "1984-01-01", NA_character_,
  "Wiersma, Eelke",        "1990-01-01", NA_character_,
  "Salov, Valery",         "1980-01-01", NA_character_,
  "Karjakin, Sergey",      "1998-01-01", NA_character_,
  "Radjabov, Teimour",     "1997-01-01", NA_character_,
  "Petrosian, Tigran V",   "1940-01-01","1990-01-01",
  "Petrosian, Tigran L",   "1995-01-01", NA_character_,
  "Maroczy, Geza",         "1890-01-01", NA_character_,
  "Kostic, Boris",         "1900-01-01", "1954-01-01",
  "Romanovsky, Pjotr",     "1912-01-01", NA_character_,
  "Rubinstein, Akiba",     "1900-01-01", "1935-12-31",
  "Teichmann, Richard",    "1892-01-01", "1925-01-01",
  "Berger, Johann",        NA_character_, "1909-01-01",
  "Tartakower, Savielly",  "1905-01-01", NA_character_,
  "Marco, Georg",          "1888-01-01", NA_character_,
  "Furman, Semyon",        "1945-01-01", NA_character_,
  "Cseshkovsky, Vitaly",   "1965-01-01", NA_character_,
  "Szabo, Laszlo",         NA_character_, "1993-01-01",
  "Lasker, Emanuel",       "1885-01-01", NA_character_,
  "Filip, Miroslav",       NA_character_, "1985-01-01",
  "Schlechter, Carl",      "1890-01-01", NA_character_,
  "Portisch, Lajos",       "1954-01-01", NA_character_,
  "Morphy, Paul",          "1857-01-01", NA_character_,
  "Richter, Kurt",         "1900-01-01", "1960-01-01",
  "Pillsbury, Harry",      "1893-01-01", NA_character_,
  "Chigorin, Mikhail",     "1875-01-01", NA_character_,
  "Tarrasch, Siegbert",    "1880-01-01", NA_character_,
  "Marshall, Frank",       "1895-01-01", NA_character_
) %>%
  mutate(
    Start = as.Date(Start),
    End   = as.Date(dplyr::coalesce(End, as.character(RUN_END_DATE)))
  )

apply_player_windows <- function(games_df, windows_df) {
  w <- windows_df %>%
    select(Player, Start, End)
  
  # Join twice (once for White, once for Black) and keep only games
  # that fall inside any applicable player's window.
  games_df %>%
    left_join(w, by = c("White" = "Player")) %>%
    rename(WhiteStart = Start, WhiteEnd = End) %>%
    left_join(w, by = c("Black" = "Player")) %>%
    rename(BlackStart = Start, BlackEnd = End) %>%
    filter(
      (is.na(WhiteStart) | (Date >= WhiteStart & Date <= WhiteEnd)) &
        (is.na(BlackStart) | (Date >= BlackStart & Date <= BlackEnd))
    ) %>%
    select(-WhiteStart, -WhiteEnd, -BlackStart, -BlackEnd)
}

n_before <- nrow(games_clean)
games_clean <- apply_player_windows(games_clean, player_windows)
cat("[PLAYER WINDOWS] kept", nrow(games_clean), "of", n_before, "games\n")

# Rebuild GameKey again (windows may have removed rows, but keys remain consistent either way)
games_clean <- games_clean %>%
  mutate(
    StudyName0 = dplyr::coalesce(as.character(StudyName), ""),
    GameKey = paste(Date, Event, StudyName0, White, Black, Result, SourceFile, sep = "|")
  ) %>%
  select(-StudyName0)

tictoc::toc(log = TRUE)

if (!is.null(identity_policy)) {
  games_clean <- chess_apply_identity_policy(games_clean, identity_policy)
  if (any(games_clean$White == games_clean$Black & !chess_is_nn(games_clean$White))) stop("Identity mapping contains self-opponents. No ratings were written.")
}

tictoc::tic("Checkpoint Elo calculation")

# -----------------------------
# One-pass checkpointable Elo rebuild/update
# -----------------------------

categories <- c("Blitz", "Rapid", "Classical", "Freestyle")

games_clean <- games_clean[!chess_is_excluded_player(games_clean$White) &
                           !chess_is_excluded_player(games_clean$Black), ]

setDTthreads(1)

dt_all <- data.table::as.data.table(games_clean)

# stable ordering
dt_all[, ResultCode := fifelse(Result == "1-0", 2L,
                               fifelse(Result == "1/2-1/2", 1L,
                                       fifelse(Result == "0-1", 0L, NA_integer_)))]

data.table::setorder(dt_all, Category, Date, Event, White, Black, ResultCode, SourceFile, GameKey)

if (!is.null(prepare_only_dir)) {
  keep <- c("Date", "Event", "Category", "White", "Black", "Result", "WhiteElo", "BlackElo",
            "WhiteScore", "BlackScore", "GameKey", "ResultCode", "SourceFile", "Round")
  keep <- c(keep, intersect(c("IdentityOriginalWhite", "IdentityOriginalBlack", "IdentityOriginalGameKey"), names(dt_all)))
  prepared <- list(games = dt_all[, ..keep], manifest = pgn_manifest_this_run,
    settings = list(K_NORMAL = K_NORMAL, K_NEW = K_NEW, K_NEW_GAMES = K_NEW_GAMES,
      START_R = START_R, OPP_WEIGHT_GAMES = OPP_WEIGHT_GAMES,
      OPP_WEIGHT_FLOOR = OPP_WEIGHT_FLOOR, OPP_WEIGHT_MODE = OPP_WEIGHT_MODE),
    run_start_date = RUN_START_DATE, run_end_date = RUN_END_DATE,
    identity_policy = if (is.null(identity_policy)) NULL else list(id = identity_policy$policy_id, checksum = identity_policy$checksum),
    legacy_name_merges_disabled = verified_names_only)
  saveRDS(prepared, file.path(prepare_only_dir, "prepared_games.rds"), compress = FALSE)
  tictoc::toc(log = TRUE)
  tictoc::toc(log = TRUE)
  print_timing_summary()
  cat("Prepared all games once. Live rating outputs have not been changed.\n")
  return(invisible(NULL))
}

# -----------------------------
# Load checkpoint, unless full rebuild
# -----------------------------
checkpoint <- NULL

if (!FULL_REBUILD && file.exists(ckpt_file)) {
  checkpoint <- readRDS(ckpt_file)
  
  if (!identical(checkpoint$method_version, METHOD_VERSION)) {
    stop(
      "Checkpoint method version does not match.\n",
      "Checkpoint: ", checkpoint$method_version, "\n",
      "Current: ", METHOD_VERSION, "\n",
      "Set FULL_REBUILD <- TRUE to rebuild from scratch."
    )
  }
  
  cat("Loaded checkpoint:", ckpt_file, "\n")
  cat("Checkpoint updated_to:", as.character(checkpoint$updated_to), "\n")
} else {
  cat("No checkpoint loaded. Running full rebuild.\n")
}

checkpoint_state <- list()

# Verified identities may return after any gap. Unverified separated records
# are held for review without blocking unrelated new games.
if (!FULL_REBUILD && !is.null(checkpoint$career_gap_settings)) {
  source("scripts/chess/career_gap_policy.R", local = TRUE, encoding = "UTF-8")
  if (!identical(checkpoint$career_gap_settings$version,"verified_returns_v1")) {
    stop("Prepare verified career returns and rebuild once before continuing this checkpoint.")
  }
  verified <- chess_verified_career_names(identity_policy)
  windows <- data.table::copy(data.table::as.data.table(checkpoint$career_windows))
  uncertain <- chess_uncertain_career_returns(dt_all,windows,verified)
  held_rows <- sort(unique(uncertain$row))
  if (length(held_rows)) {
    review <- data.table::copy(dt_all[held_rows])
    review[,ReviewReason:="Unverified identity returning outside the retained career segment; identity review required"]
    path <- file.path(outputs_dir,"incremental_career_gap_review.csv")
    old_review <- if(file.exists(path)) data.table::fread(path,encoding="UTF-8") else data.table::data.table()
    data.table::fwrite(unique(data.table::rbindlist(list(old_review,review),use.names=TRUE,fill=TRUE)),path)
    cat("[CAREER REVIEW] Held",length(held_rows),"games involving",data.table::uniqueN(uncertain$name),
        "unverified returning identities. Other games continue. Report:",path,"\n")
    dt_all <- dt_all[!seq_len(nrow(dt_all)) %in% held_rows]
  }
  if (!nrow(dt_all)) {
    cat("No eligible games remain after identity review holds. Ratings unchanged.\n")
    return(invisible(NULL))
  }
  incoming <- data.table::rbindlist(list(dt_all[,.(name=White,Date=as.Date(Date))],
                                       dt_all[,.(name=Black,Date=as.Date(Date))]))
  incoming <- incoming[!chess_is_nn(name)]
  latest <- incoming[,.(first=min(Date),last=max(Date),games=.N),by=name]
  windows[latest,on="name",`:=`(first=pmin(first,i.first),last=pmax(last,i.last),games=games+i.games)]
  windows <- data.table::rbindlist(list(windows,latest[!windows,on="name"]),use.names=TRUE,fill=TRUE)
  checkpoint$career_windows <- windows
}

# Validate every pool before appending any history or replacing final ratings.
tictoc::tic("Validate dates across all rating pools")
history_info <- list()
if (!FULL_REBUILD && !is.null(checkpoint)) {
  for (catg in categories) {
    state_cat <- checkpoint$categories[[catg]]
    keys <- readr::read_csv(history_file_for(catg), show_col_types = FALSE,
                            col_select = "GameKey")$GameKey
    history_info[[catg]] <- list(keys = keys, rows = length(keys))
    pending <- dt_all[Category == catg & !(GameKey %in% keys)]
    if (nrow(pending) && !is.null(state_cat$last_date) && !is.na(state_cat$last_date) &&
        min(as.Date(pending$Date)) < as.Date(state_cat$last_date)) {
      stop("New games in ", catg, " predate its checkpoint (earliest: ",
           min(as.Date(pending$Date)), "; checkpoint: ", state_cat$last_date,
           "). No rating outputs were changed. Historical games need review before continuation.")
    }
  }
}
tictoc::toc(log = TRUE)

for (catg in categories) {
  
  tictoc::tic(paste("Elo and history outputs:", catg))
  cat("\nCategory:", catg, "\n")
  
  games_cat <- dt_all[Category == catg]
  history_path <- history_file_for(catg)
  final_path <- final_file_for(catg)
  
  state_cat <- NULL
  already_done_keys <- character()
  
  if (!FULL_REBUILD && !is.null(checkpoint) && !is.null(checkpoint$categories[[catg]])) {
    state_cat <- checkpoint$categories[[catg]]
    
    if (file.exists(history_path)) {
      already_done_keys <- history_info[[catg]]$keys
    }
    
    games_todo <- games_cat[!(GameKey %in% already_done_keys)]
    
    if (nrow(games_todo) > 0 && !is.null(state_cat$last_date) && !is.na(state_cat$last_date)) {
      earliest_new <- min(as.Date(games_todo$Date), na.rm = TRUE)
      
      if (earliest_new < as.Date(state_cat$last_date)) {
        stop(
          "New games in ", catg, " are earlier than the checkpoint date.\n",
          "Earliest new game: ", as.character(earliest_new), "\n",
          "Checkpoint date: ", as.character(state_cat$last_date), "\n",
          "Set FULL_REBUILD <- TRUE and rebuild from scratch."
        )
      }
    }
    
  } else {
    games_todo <- games_cat
    
    # full rebuild means outputs must be overwritten, not appended
    if (file.exists(history_path)) file.remove(history_path)
    if (file.exists(final_path)) file.remove(final_path)
  }
  
  data.table::setorder(games_todo, Date, Event, White, Black, ResultCode, SourceFile, GameKey)
  
  cat("Total games in category:", nrow(games_cat), "\n")
  cat("Games to process:", nrow(games_todo), "\n")
  
  result <- run_elo_checkpoint_category(
    games_cat_dt = games_todo,
    catg = catg,
    state_cat = state_cat
  )
  
  # -----------------------------
  # Append or write history
  # -----------------------------
  if (nrow(result$history) > 0) {
    
    if (!FULL_REBUILD && file.exists(history_path)) {
      old_n <- history_info[[catg]]$rows
      result$history$Seq <- old_n + seq_len(nrow(result$history))
      
      data.table::fwrite(
        result$history,
        history_path,
        append = TRUE,
        col.names = FALSE
      )
      
      cat("Appended history rows:", nrow(result$history), "\n")
    } else {
      result$history$Seq <- seq_len(nrow(result$history))
      data.table::fwrite(result$history, history_path)
      
      cat("Wrote history rows:", nrow(result$history), "\n")
    }
  } else {
    cat("No new history rows.\n")
  }
  
  # -----------------------------
  # Write final ratings
  # -----------------------------
  data.table::fwrite(result$final, final_path)
  cat("Wrote final ratings:", basename(final_path), "players:", nrow(result$final), "\n")
  
  checkpoint_state[[catg]] <- result$state
  checkpoint_state[[catg]]$last_game_key <- if (nrow(games_cat) > 0) tail(games_cat$GameKey, 1) else state_cat$last_game_key
  checkpoint_state[[catg]]$last_date <- if (nrow(games_cat) > 0) max(as.Date(games_cat$Date), na.rm = TRUE) else state_cat$last_date
  tictoc::toc(log = TRUE)
}

# -----------------------------
# Save checkpoint
# -----------------------------
tictoc::tic("Save ratings checkpoint")
checkpoint_out <- list(
  method_version = METHOD_VERSION,
  saved_at = Sys.time(),
  updated_to = max(as.Date(dt_all$Date), na.rm = TRUE),
  run_start_date = RUN_START_DATE,
  run_end_date = RUN_END_DATE,
  settings = list(
    K_NORMAL = K_NORMAL,
    K_NEW = K_NEW,
    K_NEW_GAMES = K_NEW_GAMES,
    START_R = START_R,
    OPP_WEIGHT_GAMES = OPP_WEIGHT_GAMES,
    OPP_WEIGHT_FLOOR = OPP_WEIGHT_FLOOR,
    OPP_WEIGHT_MODE = OPP_WEIGHT_MODE
  ),
  categories = checkpoint_state
)
if (!is.null(checkpoint$retro_start_settings)) checkpoint_out$retro_start_settings <- checkpoint$retro_start_settings
if (!is.null(checkpoint$identity_policy)) checkpoint_out$identity_policy <- checkpoint$identity_policy
if (!is.null(checkpoint$cleanup_policy)) checkpoint_out$cleanup_policy <- checkpoint$cleanup_policy
if (!is.null(checkpoint$career_gap_settings)) {
  checkpoint_out$career_gap_settings <- checkpoint$career_gap_settings
  checkpoint_out$career_windows <- checkpoint$career_windows
}
checkpoint_out$opening_clock_version <- "opening_clocks_five_moves_v1"
checkpoint_out$import_filter_version <- "published_elo_from_197107_v1"
checkpoint_out$fixed_opponents <- list(NN = 2000)

saveRDS(checkpoint_out, ckpt_file)
tictoc::toc(log = TRUE)

cat("\nCheckpoint saved:", ckpt_file, "\n")
cat("Updated to:", as.character(checkpoint_out$updated_to), "\n")
cat("One-pass checkpointable Elo complete.\n")

# Only mark source PGNs as processed after the checkpoint was successfully saved.
tictoc::tic("Update source manifest")
write_processed_source_manifest(
  pgn_manifest = pgn_manifest_this_run,
  source_manifest_file = source_manifest_file,
  full_rebuild = FULL_REBUILD
)
tictoc::toc(log = TRUE)

tictoc::toc(log = TRUE)




tictoc::tic("Peak ratings output")

# =========================
# Peak ratings outputs (per category)
# =========================
DO_PEAK_OUTPUT <- TRUE

if (DO_PEAK_OUTPUT) {
  for (catg in categories) {
    
    history_path <- history_file_for(catg)
    final_path   <- final_file_for(catg)
    
    if (!file.exists(history_path) || !file.exists(final_path)) {
      cat("Peak ratings skipped (missing files) for:", catg, "\n")
      next
    }
    
    gh <- read_csv(history_path, show_col_types = FALSE,
                   col_select = c("Date", "White", "Black", "Rw_After", "Rb_After")) %>%
      mutate(Date = parse_history_date(Date)) %>%
      filter(!is.na(Date))
    
    peak_table <- chess_peak_table(gh) %>% filter(!chess_is_nn(Player))
    
    final_table <- read_csv(final_path, show_col_types = FALSE) %>%
      rename(Player = name, final_rating = rating, games = games)
    
    # eligibility rule for peak CSV
    if (tolower(catg) == "freestyle") {
      peak_plus_final <- peak_table %>%
        left_join(final_table, by = "Player") %>%
        filter(!is.na(games) & games >= 10) %>%   # <-- freestyle rule
        select(Player, games, final_rating, peak_rating, peak_date) %>%
        arrange(desc(peak_rating), Player)
    } else {
      peak_plus_final <- peak_table %>%
        mutate(req = vapply(peak_date, function(d) {
          g <- elo_gate_by_date(d)
          if (is.na(g)) 0 else g
        }, numeric(1))) %>%  # era-aware threshold; 0 means "no gate"
        left_join(final_table, by = "Player") %>%
        filter(peak_rating >= req) %>%
        select(Player, games, final_rating, peak_rating, peak_date) %>%
        arrange(desc(peak_rating), Player)
    }
    
    out_peak <- file.path(outputs_dir, paste0("peak_ratings_", tolower(catg), ".csv"))
    write_csv(peak_plus_final, out_peak)
    
    cat("Wrote", basename(out_peak), "(", nrow(peak_plus_final), "players )\n")
  }
}



tictoc::toc(log = TRUE)  # closes "Peak ratings output"

cat("Output dir:", outputs_dir, "\n")
cat("Extracted cache dir:", extracted_dir, "\n")
cat("Per-category outputs:\n")
cat("  - game_history_blitz.csv / final_ratings_blitz.csv\n")
cat("  - game_history_rapid.csv / final_ratings_rapid.csv\n")
cat("  - game_history_classical.csv / final_ratings_classical.csv\n")
cat("  - game_history_freestyle.csv / final_ratings_freestyle.csv\n")

tictoc::toc(log = TRUE)  # closes "TOTAL SCRIPT"

print_timing_summary()
beepr::beep(sound = 1)
invisible(NULL)
}

chess_failure_sound <- function(condition) {
  cat("\n*** CHESS STOPPED: ", conditionMessage(condition), " ***\n", sep = "")
  # beepr can report audio failures as warnings, so handle those as well.
  played <- FALSE
  tryCatch(
    {
      if (identical(Sys.getenv("BEEPR_ENABLED"), "false")) stop("beepr is disabled")
      for (i in seq_len(3L)) {
        beepr::beep(sound = "sword")
        Sys.sleep(0.2)
      }
      played <- TRUE
    },
    warning = function(e) cat("Audio warning: ", conditionMessage(e), "\n", sep = ""),
    error = function(e) cat("Audio error: ", conditionMessage(e), "\n", sep = "")
  )
  if (!played) {
    cat("\a")
    if (.Platform$OS.type == "windows") {
      tryCatch(system2("powershell.exe", c("-NoProfile", "-NonInteractive", "-Command",
        shQuote("[System.Media.SystemSounds]::Hand.Play(); Start-Sleep -Milliseconds 800")),
        stdout = FALSE, stderr = FALSE), error = function(e) invisible(NULL))
    }
  }
}

withCallingHandlers(
  run_chess_calculation(),
  error = chess_failure_sound,
  interrupt = chess_failure_sound
)



