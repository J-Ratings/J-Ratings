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

library(stringdist)
library(dplyr)
library(readr)
library(lubridate)
library(stringr)
library(purrr)
library(ggplot2)
library(data.table)


options(stringsAsFactors = FALSE)

# -----------------------------
# Date window (inclusive)+
# -----------------------------
RUN_START_DATE <- as.Date("1800-01-01")
RUN_END_DATE   <- as.Date("2026-12-31")

# -----------------------------
# Settings
# -----------------------------
K_NORMAL <- 20
K_NEW    <- 20
K_NEW_GAMES <- 100
START_R  <- 2500

FORCE_REEXTRACT <- FALSE   # set TRUE when you change parser/extractor logic


PROV_WEIGHT_GAMES <- 20      # weight reaches 1 once BOTH players have >= this many games
PROV_WEIGHT_MODE  <- "sqrt"  # "sqrt" (default) or "linear"


# -----------------------------
# Paths
# -----------------------------
base_dir <- "C:/Users/stjuk/OneDrive/Desktop/Baduk/Go-Go-Ratings/Chess"
pgn_dir  <- base_dir

# Put all outputs in the same folder as the PGNs
out_dir <- pgn_dir
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

ckpt_file      <- file.path(out_dir, "checkpoint_latest_chess.rds")

history_file_for <- function(category) file.path(out_dir, paste0("game_history_", tolower(category), ".csv"))
final_file_for   <- function(category) file.path(out_dir, paste0("final_ratings_", tolower(category), ".csv"))

extracted_dir_old <- file.path(out_dir, "extracted_pgn_rds")
extracted_dir     <- file.path(out_dir, "extracted_pgn_rds_v2")
dir.create(extracted_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------
# Caissabase paths (pre-2020 source)
# -----------------------------
caissabase_dir <- file.path(base_dir, "Casissabase")
if (!dir.exists(caissabase_dir)) {
  alt_dir <- file.path(base_dir, "Caissabase")
  if (dir.exists(alt_dir)) caissabase_dir <- alt_dir
}

if (!dir.exists(caissabase_dir)) {
  stop("Caissabase folder not found. Checked: ",
       file.path(base_dir, "Casissabase"), " and ",
       file.path(base_dir, "Caissabase"))
}

caissabase_rds_dir <- file.path(caissabase_dir, "extracted_caissabase_rds")
dir.create(caissabase_rds_dir, recursive = TRUE, showWarnings = FALSE)

# NEW: Ajedrez OTB source + cache dir
ajedrez_pgn_path <- file.path(caissabase_dir, "Ajedrez Data - OTB.pgn")
ajedrez_rds_dir  <- file.path(caissabase_dir, "extracted_ajedrez_rds")
dir.create(ajedrez_rds_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(ajedrez_pgn_path)) {
  stop("Ajedrez PGN not found: ", ajedrez_pgn_path)
}

FORCE_REEXTRACT_CAISSABASE <- FALSE
FORCE_REEXTRACT_AJEDREZ    <- FALSE   # NEW
CAISSABASE_CUTOFF_DATE <- as.Date("2019-12-31")
# -----------------------------
# Helpers
# -----------------------------
`%||%` <- function(a, b) if (!is.null(a)) a else b

update_elo <- function(Ra, Rb, score_a, k) {
  Ea <- 1 / (1 + 10^((Rb - Ra) / 400))
  Ra + k * (score_a - Ea)
}

# -----------------------------
# Provisional weighting (downweight games involving low-game players)
# -----------------------------

elo_gate_by_date <- function(d) {
  y <- year(d)
  
  if (y < 1970) return(NA_real_)   # no gate before 1970 (matches your existing logic)
  if (y <= 1989) return(2300)
  if (y <= 1994) return(2350)
  if (y <= 1999) return(2400)
  if (y <= 2004) return(2450)
  if (y <= 2009) return(2500)
  2550
}

provisional_weight <- function(games_a, games_b,
                               target_games = PROV_WEIGHT_GAMES,
                               mode = PROV_WEIGHT_MODE) {
  g <- pmin(as.numeric(games_a), as.numeric(games_b))  # conservative: weakest link
  x <- pmin(1, pmax(0, g / target_games))
  if (mode == "linear") return(x)
  sqrt(x)
}

log_line <- function(path, txt) {
  cat(txt, "\n", file = path, append = TRUE)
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

classify_category_lichess <- function(event_name, study_name, variant, time_control) {
  
  e <- str_to_lower(na0(event_name))
  s <- str_to_lower(na0(study_name))
  es <- str_squish(paste(e, s))
  v <- str_to_lower(na0(variant))
  
  if (is_exhibition_event(es)) return("Other")
  
  # Armageddon / odds / handicap => treat as "Other"
  if (str_detect(es, "\\barmageddon\\b|\\bodds\\b|\\bhandicap\\b")) return("Other")
  
  if (isTRUE(str_detect(v, "chess\\s*960|\\b960\\b|fischer\\s*random|fischerandom|chess960"))) return("Freestyle")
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
  y <- lubridate::year(d)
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
    Event        = NA_character_,
    Site         = NA_character_,
    StudyName    = NA_character_,
    DateRaw      = NA_character_,
    White        = NA_character_,
    Black        = NA_character_,
    Result       = NA_character_,
    WhiteElo     = NA_character_,   # keep as character here (your headers parser stores chars)
    BlackElo     = NA_character_,
    TimeControl  = NA_character_,
    Variant      = NA_character_,
    SourceFile   = NA_character_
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
    paste0(
      "(",
      "\\bsimul\\w*\\b|",         # simul, simultaneous, simuls, etc
      "\\bsimultan\\w*\\b|",      # simultan...
      "\\bsimultaneous\\b|",
      "\\bsim\\b|",
      "\\bblind\\w*\\b|",         # blind, blindfold, etc
      "\\bblindsim\\b|",
      "\\bexhib\\w*\\b",          # exhibition, exhib, exhibitions, etc
      ")"
    )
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
if (length(list.files(extracted_dir, pattern = "\\.rds$", full.names = TRUE)) == 0) {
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
# Caissabase streaming extractor (single huge PGN -> RDS shards by year range)
# -----------------------------
caissabase_bucket_for_date <- function(d) {
  if (is.na(d)) return(NA_character_)
  y <- year(d)
  if (is.na(y) || y > 2019) return(NA_character_)
  if (y <= 1899) return("0001-1899")
  if (y <= 1949) return("1900-1949")
  if (y <= 1999) return("1950-1999")
  "2000-2019"
}

extract_caissabase_to_rds <- function(caissabase_dir,
                                      out_dir,
                                      force = FALSE,
                                      chunk_lines = 200000L,
                                      flush_every_rows = 150000L,
                                      pgn_path = NULL,
                                      source_label = "CAISSABASE") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  if (is.null(pgn_path)) {
    pgn_files <- list.files(caissabase_dir, pattern = "\\.pgn$", full.names = TRUE)
    if (length(pgn_files) == 0) stop("No .pgn files found in folder: ", caissabase_dir)
    
    pick <- grep("caiss", tolower(basename(pgn_files)))
    pgn_path <- if (length(pick)) pgn_files[pick[1]] else pgn_files[1]
    
    if (length(pgn_files) > 1) {
      cat(sprintf("[%s] Multiple PGNs found. Using: %s\n", source_label, basename(pgn_path)))
    } else {
      cat(sprintf("[%s] Using: %s\n", source_label, basename(pgn_path)))
    }
  } else {
    if (!file.exists(pgn_path)) stop("PGN file not found: ", pgn_path)
    cat(sprintf("[%s] Using explicit PGN: %s\n", source_label, basename(pgn_path)))
  }
  
  existing_rds <- list.files(out_dir, pattern = "\\.rds$", full.names = TRUE)
  if (force && length(existing_rds)) {
    unlink(existing_rds)
    cat(sprintf("[%s] Cleared existing RDS cache in: %s\n", source_label, out_dir))
    }
  
  existing_rds <- list.files(out_dir, pattern = "\\.rds$", full.names = TRUE)
  if (!force && length(existing_rds) > 0) {
    cat("[CAISSABASE] RDS cache already exists (", length(existing_rds), " files). Skipping extraction.\n", sep = "")
    return(invisible(existing_rds))
  }
  
  keep_tags <- c(
    "Event", "Site", "StudyName", "Date", "UTCDate",
    "White", "Black", "Result",
    "WhiteElo", "BlackElo",
    "TimeControl", "Variant"
  )
  
  buckets <- c("0001-1899", "1900-1949", "1950-1999", "2000-2019")
  buffers <- setNames(vector("list", length(buckets)), buckets)
  buffer_n <- setNames(integer(length(buckets)), buckets)
  part_n   <- setNames(integer(length(buckets)), buckets)
  
  source_name <- basename(pgn_path)
  games_seen <- 0L
  games_kept <- 0L
  
  flush_bucket <- function(b, force_flush = FALSE) {
    if (buffer_n[[b]] == 0L) return(invisible(NULL))
    if (!force_flush && buffer_n[[b]] < flush_every_rows) return(invisible(NULL))
    
    part_n[[b]] <<- part_n[[b]] + 1L
    dt <- data.table::rbindlist(buffers[[b]], fill = TRUE)
    
    out_file <- file.path(out_dir, sprintf("caissabase_%s_part%04d.rds", b, part_n[[b]]))
    saveRDS(tibble::as_tibble(dt), out_file, compress = FALSE)
    
    cat(sprintf("[CAISSABASE] wrote %s (%d rows)\n", basename(out_file), nrow(dt)))
    flush.console()
    
    buffers[[b]] <<- list()
    buffer_n[[b]] <<- 0L
    invisible(NULL)
  }
  
  finalise_game <- function(tags_env) {
    if (is.null(tags_env$Event)) return(invisible(NULL))
    
    games_seen <<- games_seen + 1L
    
    date_raw <- tags_env$Date %||% tags_env$UTCDate %||% ""
    d <- parse_pgn_date(date_raw)
    if (is.na(d) || d > CAISSABASE_CUTOFF_DATE) return(invisible(NULL))
    
    b <- caissabase_bucket_for_date(d)
    if (is.na(b)) return(invisible(NULL))
    
    row <- list(
      Event       = tags_env$Event %||% NA_character_,
      Site        = tags_env$Site %||% NA_character_,
      StudyName   = tags_env$StudyName %||% NA_character_,
      DateRaw     = date_raw,
      White       = tags_env$White %||% NA_character_,
      Black       = tags_env$Black %||% NA_character_,
      Result      = tags_env$Result %||% NA_character_,
      WhiteElo    = tags_env$WhiteElo %||% NA_character_,
      BlackElo    = tags_env$BlackElo %||% NA_character_,
      TimeControl = tags_env$TimeControl %||% NA_character_,
      Variant     = tags_env$Variant %||% NA_character_,
      SourceFile  = source_name
    )
    
    buffers[[b]][[length(buffers[[b]]) + 1L]] <<- row
    buffer_n[[b]] <<- buffer_n[[b]] + 1L
    games_kept <<- games_kept + 1L
    
    if (games_kept %% 100000L == 0L) {
      cat(sprintf("[CAISSABASE] kept %d games (seen %d)\n", games_kept, games_seen))
      flush.console()
    }
    
    flush_bucket(b, force_flush = FALSE)
    invisible(NULL)
  }
  
  con <- file(pgn_path, open = "rb")
  on.exit(close(con), add = TRUE)
  
  tags <- list()
  
  repeat {
    lines <- readLines(con, n = chunk_lines, warn = FALSE)
    if (!length(lines)) break
    
    for (ln in lines) {
      if (!startsWith(ln, "[")) next
      
      m <- stringr::str_match(ln, '^\\[(\\w+)\\s+"(.*)"\\]$')
      if (is.na(m[1, 2])) next
      
      tag <- m[1, 2]
      val <- m[1, 3]
      
      if (identical(tag, "Event") && !is.null(tags$Event)) {
        finalise_game(tags)
        tags <- list()
      }
      
      if (tag %in% keep_tags && is.null(tags[[tag]])) {
        tags[[tag]] <- val
      }
    }
  }
  
  if (!is.null(tags$Event)) {
    finalise_game(tags)
  }
  
  for (b in buckets) flush_bucket(b, force_flush = TRUE)
  
  cat("[CAISSABASE] Extraction complete.\n")
  cat("[CAISSABASE] Games seen:", games_seen, "| kept (<=2019 with parsable year):", games_kept, "\n")
  
  invisible(list.files(out_dir, pattern = "\\.rds$", full.names = TRUE))
}

# -----------------------------
# PGN parsing (tags only)
# -----------------------------
# ====== NEW: headers-only parser (drop Date/normalise/category/elo parsing here) ======
parse_pgn_headers_only <- function(path) {
  
  # Read whole file (you said this is fast for you)
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  x <- readLines(con, warn = FALSE)
  if (!length(x)) return(tibble())
  
  # Keep only tag lines
  tag_lines <- x[startsWith(x, "[")]
  if (!length(tag_lines)) return(tibble())
  
  # Parse [Tag "Value"] safely (vectorised)
  m <- stringr::str_match(tag_lines, '^\\[(\\w+)\\s+"(.*)"\\]$')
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
    "TimeControl","Variant"
  )
  dt <- dt[tag %in% keep]
  
  # If after filtering there are no rows, return empty
  if (nrow(dt) == 0) return(tibble::tibble())
  
  wide <- data.table::dcast(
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
  wide[, DateRaw := data.table::fifelse(!is.na(Date) & nzchar(Date), Date, UTCDate)]
  wide[, SourceFile := basename(path)]
  
  tibble::as_tibble(wide[, .(
    Event, Site, StudyName, DateRaw,
    White, Black, Result,
    WhiteElo, BlackElo,
    TimeControl, Variant,
    SourceFile
  )])
}


# -----------------------------
# Build extracted CSVs per PGN (cache) + load combined games_clean
# -----------------------------
build_extracted_per_pgn <- function(pgn_dir, extracted_dir) {
  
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
  pgn_files_all <- list.files(pgn_dir, pattern = "\\.pgn$", full.names = TRUE)
  if (length(pgn_files_all) == 0) stop("No .pgn files found in: ", pgn_dir)
  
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
    filter(is.na(y1) | is.na(y2) | years_overlap(y1, y2, run_y1, run_y2))
  
  # -----------------------------
  # Keep ONLY lichess broadcast PGNs (2020+)
  # -----------------------------
  
  is_lichess_broadcast <- function(f) str_detect(tolower(basename(f)), "^lichess_db_broadcast_")
  yr_df <- yr_df %>%
    mutate(lichess = is_lichess_broadcast(file)) %>%
    filter(lichess) %>%
    filter(is.na(y2) | y2 >= 2020) %>%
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
  # Load combined (only RDS needed for this window)
  # -----------------------------
  needed_rds <- file.path(
    extracted_dir,
    paste0(gsub("\\.pgn$", "", basename(pgn_files), ignore.case = TRUE), ".rds")
  )
  rds_files <- needed_rds[file.exists(needed_rds)]
  
  if (length(rds_files) == 0) stop("No extracted RDS files found for this window in: ", extracted_dir)
  
  cat("Loading extracted RDS files:", length(rds_files), "\n")
  t_load <- Sys.time()
  
  out <- map_dfr(rds_files, readRDS)
  cat("Loaded RDS rows:", nrow(out),
      "in", round(as.numeric(difftime(Sys.time(), t_load, units = "secs")), 1), "secs\n")
  
  out %>%
    filter(!is_engine_source(Site, Event, StudyName))
  
  
}

# -----------------------------
# Load extracted RDS cache from a directory (filtered by RUN_START_DATE/RUN_END_DATE)
# -----------------------------
load_extracted_rds_dir <- function(extracted_dir) {
  rds_files_all <- list.files(extracted_dir, pattern = "\\.rds$", full.names = TRUE)
  if (length(rds_files_all) == 0) return(tibble())
  
  run_y1 <- year(RUN_START_DATE)
  run_y2 <- year(RUN_END_DATE)
  
  yr <- map(rds_files_all, pgn_filename_year_range)
  yr_df <- tibble(
    file = rds_files_all,
    y1 = map_int(yr, 1),
    y2 = map_int(yr, 2)
  )
  
  rds_files <- yr_df %>%
    filter(is.na(y1) | is.na(y2) | years_overlap(y1, y2, run_y1, run_y2)) %>%
    pull(file)
  
  if (length(rds_files) == 0) return(tibble())
  
  cat("Loading extracted RDS dir:", extracted_dir, "| files:", length(rds_files), "\n")
  map_dfr(rds_files, readRDS)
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
  
  # Derived columns (base, then you can filter)
  Date <- as.Date(vapply(x$DateRaw, function(z) as.character(parse_pgn_date(z)), character(1)))
  White <- vapply(x$White, normalise_player, character(1))
  Black <- vapply(x$Black, normalise_player, character(1))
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
            "WhiteElo","BlackElo","TimeControl","Variant","SourceFile",
            "Date","CategoryText","WhiteScore","BlackScore","GameKey","DateExact")
  for (nm in setdiff(want, names(x2))) x2[[nm]] <- NA
  x2 <- x2[, want, drop = FALSE]
  
  tmp <- paste0(f, ".tmp")
  saveRDS(x2, tmp, compress = FALSE)
  file.rename(tmp, f)
  
  invisible(NULL)
}

rehydrate_all_rds <- function(extracted_dir) {
  rds_files <- list.files(extracted_dir, pattern = "\\.rds$", full.names = TRUE)
  
  cat("[REHYDRATE] files:", length(rds_files), "\n")
  t0 <- Sys.time()
  
  for (i in seq_along(rds_files)) {
    f <- rds_files[i]
    cat(sprintf("[REHYDRATE %d/%d] %s\n", i, length(rds_files), basename(f)))
    rehydrate_one_rds(f)
  }
  
  
  cat("[REHYDRATE] done in",
      round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
      "mins\n")
}


# ====== NEW: "rehydrate" once after loading all RDS (do the expensive work here, not during extraction) ======
# ====== Build/load source caches: Caissabase (<=2019) + Lichess (2020+) ======
cat("\n[CAISSABASE] preparing cache...\n")
extract_caissabase_to_rds(
  caissabase_dir = caissabase_dir,
  out_dir = caissabase_rds_dir,
  force = FORCE_REEXTRACT_CAISSABASE,
  source_label = "CAISSABASE"
)

cat("\n[AJEDREZ] preparing cache...\n")
extract_caissabase_to_rds(
  caissabase_dir = caissabase_dir,
  out_dir = ajedrez_rds_dir,
  force = FORCE_REEXTRACT_AJEDREZ,
  pgn_path = ajedrez_pgn_path,
  source_label = "AJEDREZ"
)
# schema check on both cache dirs (safe and keeps columns aligned)
if (length(list.files(caissabase_rds_dir, pattern = "\\.rds$", full.names = TRUE)) > 0) {
  ensure_rds_schema_v2(caissabase_rds_dir)
}
if (length(list.files(ajedrez_rds_dir, pattern = "\\.rds$", full.names = TRUE)) > 0) {
  ensure_rds_schema_v2(ajedrez_rds_dir)
}
ensure_rds_schema_v2(extracted_dir)
cat("\n[REHYDRATE] loading extracted caches...\n")
t_rehydrate <- Sys.time()

games_caiss   <- load_extracted_rds_dir(caissabase_rds_dir)  # pre-2020 source 1
games_ajedrez <- load_extracted_rds_dir(ajedrez_rds_dir)     # pre-2020 source 2

if (RUN_END_DATE < as.Date("2020-01-01")) {
  cat("[LOAD] RUN_END_DATE is before 2020, skipping Lichess load\n")
  games_lichess <- tibble()
} else {
  games_lichess <- build_extracted_per_pgn(pgn_dir, extracted_dir)  # 2020+
}

games_clean <- data.table::rbindlist(list(games_caiss, games_ajedrez, games_lichess), fill = TRUE)
# optional:
# games_clean <- as_tibble(games_clean)

cat("[LOAD] Caissabase rows:", nrow(games_caiss), "\n")
cat("[LOAD] Ajedrez rows:", nrow(games_ajedrez), "\n")
cat("[LOAD] Lichess rows:", nrow(games_lichess), "\n")
cat("[LOAD] Combined rows:", nrow(games_clean), "\n")

# ---- Rehydrate in-memory (FAST) ----
dt <- as.data.table(games_clean)

# 1) Date + basic cleaning (fast)
dt[, Date := as.Date(vapply(DateRaw, function(z) as.character(parse_pgn_date(z)), character(1)))]
dt <- dt[!is.na(Date)]

dt[, Result := stringr::str_trim(Result)]
dt <- dt[Result %chin% c("1-0", "0-1", "1/2-1/2")]

# Fast name normalisation: normalise unique names once, then map back
normalise_player_vec <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  
  # same logic as normalise_player(), but vectorised
  x <- gsub("\u00A0", " ", x, fixed = TRUE)       # NBSP -> space
  x <- trimws(x)
  x <- gsub("[[:space:]]+", " ", x, perl = TRUE)  # squish spaces
  x <- gsub("\\s*,\\s*", ", ", x, perl = TRUE)
  x <- gsub("\\s*\\.\\s*", ".", x, perl = TRUE)
  x <- gsub("\\s*'\\s*", "'", x, perl = TRUE)
  x <- gsub("[\\.,;:]+$", "", x, perl = TRUE)     # trailing punctuation
  
  x
}

u_names <- unique(c(dt$White, dt$Black))
u_norm  <- normalise_player_vec(u_names)

set(dt, j = "White", value = u_norm[match(dt$White, u_names)])
set(dt, j = "Black", value = u_norm[match(dt$Black, u_names)])
dt[, WhiteElo := vapply(WhiteElo, parse_numeric_elo, numeric(1))]
dt[, BlackElo := vapply(BlackElo, parse_numeric_elo, numeric(1))]

# 2) Scores (cheap)
dt[, `:=`(
  WhiteScore = fifelse(Result == "1-0", 1,
                       fifelse(Result == "0-1", 0,
                               fifelse(Result == "1/2-1/2", 0.5, NA_real_))),
  BlackScore = fifelse(Result == "1-0", 0,
                       fifelse(Result == "0-1", 1,
                               fifelse(Result == "1/2-1/2", 0.5, NA_real_)))
)]
dt <- dt[!is.na(WhiteScore) & !is.na(BlackScore)]

# 3) Drop engine sources BEFORE category work
dt <- dt[!is_engine_source(Site, Event, StudyName)]

# 4) DateExact (cheap)
dt[, DateExact := stringr::str_detect(DateRaw, "^\\d{4}\\.(0[1-9]|1[0-2])\\.(0[1-9]|[12]\\d|3[01])$")]

# 5) CategoryText (still per-row, but on a smaller dt + less dplyr overhead)
# 5) CategoryText (FAST, vectorised)

# precompute lowercased combined strings once
dt[, e  := stringr::str_to_lower(fifelse(is.na(Event), "", Event))]
dt[, s  := stringr::str_to_lower(fifelse(is.na(StudyName), "", StudyName))]
dt[, v  := stringr::str_to_lower(fifelse(is.na(Variant), "", Variant))]
dt[, tc := stringr::str_trim(fifelse(is.na(TimeControl), "", TimeControl))]

dt[, es := stringr::str_squish(paste(e, s))]

# parse TimeControl like "3+2" / "300+0" (vectorised)
m <- stringr::str_match(dt$tc, "^(\\d+)(?:\\+(\\d+))?$")
base <- suppressWarnings(as.numeric(m[, 2]))
inc  <- suppressWarnings(as.numeric(m[, 3]))
inc[is.na(inc)] <- 0

# lichess heuristic: if looks like seconds-style, convert base to minutes
sec_style <- (!is.na(base) & base > 180) | (!is.na(inc) & inc > 180)
bm   <- base
bm[sec_style] <- bm[sec_style] / 60
incs <- inc

# build CategoryText with priority rules (Other > Freestyle > Blitz > Rapid > TC thresholds > Classical)
dt[, CategoryText := "Classical"]

# Exhibition
dt[stringr::str_detect(es, "(\\bsimul\\w*\\b|\\bsimultan\\w*\\b|\\bsimultaneous\\b|\\bsim\\b|\\bblind\\w*\\b|\\bblindsim\\b)"),
   CategoryText := "Other"]

# Armageddon / odds / handicap
dt[stringr::str_detect(es, "\\barmageddon\\b|\\bodds\\b|\\bhandicap\\b"),
   CategoryText := "Other"]

# Freestyle / 960 (variant or event/study text)
dt[CategoryText != "Other" & (
  stringr::str_detect(v,  "chess\\s*960|\\b960\\b|fischer\\s*random") |
    stringr::str_detect(es, "freestyle|\\bchess\\s*960\\b|\\b960\\b")
),
CategoryText := "Freestyle"
]

# Blitz keywords (incl bullet/lightning)
dt[CategoryText == "Classical" &
     stringr::str_detect(es, "(\\bblitz\\w*\\b|\\bblz\\b|\\blightning\\b|\\bbullet\\b)"),
   CategoryText := "Blitz"
]

# Rapid keywords
dt[CategoryText == "Classical" &
     stringr::str_detect(es, "(\\brapid\\w*\\b|\\brapidplay\\b|\\brpd\\b|\\brap\\b)"),
   CategoryText := "Rapid"
]

# TimeControl fallback thresholds (only when still Classical and bm/incs available)
dt[CategoryText == "Classical" & !is.na(bm) & !is.na(incs) &
     (bm < 5 | (bm == 5 & incs <= 3)),
   CategoryText := "Blitz"
]
dt[CategoryText == "Classical" & !is.na(bm) & !is.na(incs) &
     (bm < 25 | (bm == 25 & incs <= 15)),
   CategoryText := "Rapid"
]

# cleanup temp cols
dt[, c("e","s","es","v","tc") := NULL]
rm(m, base, inc, sec_style, bm, incs)

# 6) GameKey LAST (after filtering)
dt[, GameKey := paste(Date, Event, StudyName %||% "", White, Black, Result, SourceFile, sep = "|")]

dt <- unique(dt, by = "GameKey")

games_clean <- as_tibble(dt)
rm(dt)

cat("[REHYDRATE] done in",
    round(as.numeric(difftime(Sys.time(), t_rehydrate, units = "secs")), 1),
    "secs | rows =", nrow(games_clean),
    "| cols =", ncol(games_clean), "\n")

cutoff <- as.Date("1970-01-01")

cat("games_clean rows (pre-filters):", nrow(games_clean), "\n")
cat("Date range:", as.character(min(games_clean$Date, na.rm=TRUE)), "to",
    as.character(max(games_clean$Date, na.rm=TRUE)), "\n")


# ============================================================
# Category classification: text + date clustering override
# (Place this block AFTER GameKey/score creation, BEFORE cutoff/ELO filters)
# ============================================================


# 3) Date clustering override (only if DateExact == TRUE)

# 3) Date clustering override (only for pre-2020; Lichess-era should trust tags)

dt <- as.data.table(games_clean)

LICHESS_CUTOFF <- as.Date("2020-01-01")

# We already normalised names earlier in the main rehydrate block,
# so do NOT repeat name normalisation here.

# Define helper flags used by the clustering gate
# tc_blank  = no usable time control tag
# weak_text = text classification is only "Classical" (i.e. no strong blitz/rapid/freestyle signal)
dt[, tc_blank := is.na(TimeControl) | !nzchar(trimws(TimeControl))]
dt[, weak_text := is.na(CategoryText) | CategoryText == "Classical"]

# Only allow clustering when:
# - exact date is known, and
# - pre-2020 (Caissabase era), OR
# - 2020+ but tags/text are weak (rare fallback)
dt[, AllowCluster :=
     DateExact == TRUE & !is.na(Date) &
     (
       Date < LICHESS_CUTOFF |
         (Date >= LICHESS_CUTOFF & tc_blank & weak_text)
     )]

# Build per-event/per-day player activity counts on the subset where clustering is allowed
wd <- dt[AllowCluster == TRUE, .(Event, Date, Player = White)]
bd <- dt[AllowCluster == TRUE, .(Event, Date, Player = Black)]
pd <- rbind(wd, bd)

if (nrow(pd) > 0) {
  cnt  <- pd[, .(games_that_day = .N), by = .(Event, Date, Player)]
  eday <- cnt[, .(max_games_by_any_player = max(games_that_day)), by = .(Event, Date)]
  dt   <- merge(dt, eday, by = c("Event", "Date"), all.x = TRUE)
} else {
  dt[, max_games_by_any_player := NA_integer_]
}

# Cluster-based guess
dt[, CategoryCluster :=
     fifelse(AllowCluster == TRUE & max_games_by_any_player >= 7, "Blitz",
             fifelse(AllowCluster == TRUE & max_games_by_any_player >= 3, "Rapid", NA_character_))]

# Priority:
# 1) Other always wins
# 2) Text says Blitz/Rapid/Freestyle wins
# 3) Otherwise use clustering if available
# 4) Else Classical
dt[, Category :=
     fifelse(CategoryText == "Other", "Other",
             fifelse(CategoryText != "Classical", CategoryText,
                     fifelse(!is.na(CategoryCluster), CategoryCluster, "Classical")))]

# Clean up helper columns
dt[, c("AllowCluster", "tc_blank", "weak_text") := NULL]

games_clean <- as_tibble(dt)

cutoff <- as.Date("1970-01-01")

games_clean <- games_clean %>%
  filter(Date >= RUN_START_DATE, Date <= RUN_END_DATE) %>%
  mutate(ELO_GATE = vapply(Date, elo_gate_by_date, numeric(1))) %>%
  filter(
    Date < cutoff |
      (
        !is.na(WhiteElo) & !is.na(BlackElo) &
          pmax(WhiteElo, BlackElo, na.rm = TRUE) >= ELO_GATE
      )
  ) %>%
  select(-ELO_GATE)

cat("games_clean rows (post-filters):", nrow(games_clean), "\n")
print(table(lubridate::year(games_clean$Date)))
print(table(games_clean$Category))

games_clean <- games_clean %>%
  filter(Category %in% c("Blitz", "Rapid", "Classical", "Freestyle"))


cat("Combined extracted rows:", nrow(games_clean), "\n")

# -----------------------------
# Manual name merges (apply before fuzzy aliasing)
# -----------------------------
manual_alias <- c(
  "Aadvika Giri" = "Giri, Anish",
  "Abdusattorov Nodirbek" = "Abdusattorov, Nodirbek",
  "Abhimanyu Puranik" = "Puranik, Abhimanyu",
  "Adhiban, B" = "Adhiban B",
  "Alekhine" = "Alekhine, Alexander",
  "Alexandr Fier" = "Fier, Alexandr",
  "AlmÃ¡si, ZoltÃ¡n" = "Almasi, Zoltan",
  "Anand, Viswanathan" = "Viswanathan Anand",
  "Anish Giri" = "Giri, Anish",
  "Aravindh, Chithambaram VR" = "Aravindh Chithambaram",
  "Arseniy NESTEROV" = "Nesterov, Arseniy",
  "Arjun Erigaisi" = "Arjun Erigaisi",
  "Erigaisi Arjun" = "Arjun Erigaisi",
  "Erigaisi, Arjun" = "Arjun Erigaisi",
  "Banusz Tamas" = "Banusz, Tamas",
  "Bharath Subramaniyam H" = "Bharath, Subramaniyam H",
  "Borki Predojevic" = "Predojevic, Borki",
  "Capablanca" = "Capablanca, Jose",
  "Carlos Daniel Albornoz Cabrera" = "Albornoz Cabrera, Carlos Daniel",
  "Carlsen Magnus (NOR)" = "Carlsen, Magnus",
  "Caruana Fabiano (USA)" = "Caruana, Fabiano",
  "Chithambaram Vr.Aravindh" = "Aravindh Chithambaram",
  "Daniil Dubov" = "Dubov, Daniil",
  "Debashis Das" = "Debashis, Das",
  "De Athayde, Mauro" = "Athayde, Mauro de",
  "Dominguez Perez, Leinier" = "Dominguez, Leinier",
  "Dronavalli, Harika" = "Harika Dronavalli",
  "Harika, Dronavalli" = "Harika Dronavalli",
  "Fier Alexandr" = "Fier, Alexandr",
  "Fischer, Bobby" = "Fischer, Robert J",
  "Fischer, Raphael" = "Fischer, Robert J",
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
  "S.L, Narayanan" = "Narayanan S L",
  "Nihal, Sarin" = "Nihal Sarin",
  "Sarin Nihal" = "Nihal Sarin",
  "Puranik Abhimanyu" = "Puranik, Abhimanyu",
  "Praggnanandhaa, R" = "Praggnanandhaa R",
  "Praggnanandhaa" = "Praggnanandhaa R",
  "Raunak Sadhwani" = "Sadhwani, Raunak",
  "Sadhwani Raunak" = "Sadhwani, Raunak",
  "Sethuraman SP" = "Sethuraman, S.P",
  "Sethuraman S.P" = "Sethuraman, S.P",
  "S.P.Sethuraman" = "Sethuraman, S.P",
  "S.p, Sethuraman" = "Sethuraman, S.P",
  "Srinivasan Sethuraman" = "Sethuraman, S.P",
  "Svidler Peter (RUS)" = "Svidler, Peter",
  "Xiong Jeffery (USA)" = "Xiong, Jeffery",
  "Nils Grandelius, Nils" = "Grandelius, Nils",
  "Sam Shankland, Sam" = "Shankland, Sam",
  
  # extra common variants caught
  "Vidit Gujrathi" = "Vidit Gujrathi",
  "Gujrathi Vidit" = "Vidit Gujrathi",
  "Gujrathi, Vidit" = "Vidit Gujrathi",
  "Wei, Yi" = "Wei Yi",
  "Yi Wei" = "Wei Yi",
  "Vincent Keymer" = "Keymer, Vincent",
  "Keymer Vincent" = "Keymer, Vincent",
  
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
  
  # --- additional high-confidence merges / clean-ups ---
  "DomÃ­nguez PÃ©rez, Leinier" = "Dominguez, Leinier",
  "Bacrot, Ã‰tienne" = "Bacrot, Etienne",
  "LÃ©kÃ³, PÃ©ter" = "Leko, Peter",
  "PolgÃ¡r, Judit" = "Polgar, Judit",
  "BruzÃ³n Batista, LÃ¡zaro" = "Bruzon Batista, Lazaro",
  "LÃ¡zni?ka, Viktor" = "Laznicka, Viktor",
  "HÃ¼bner, Robert" = "Huebner, Robert",
  "Sari?, Ivan" = "Saric, Ivan",
  "So?ko, Bartosz" = "Socko, Bartosz",
  "Predojevi?, Borki" = "Predojevic, Borki",
  "Ljubojevi?, Ljubomir" = "Ljubojevic, Ljubomir",
  "Gligori?, Svetozar" = "Gligoric, Svetozar",
  "LeitÃ£o, Rafael" = "Leitao, Rafael",
  "PÃ¢rligras, Mircea-Emilian" = "Parligras, Mircea-Emilian",
  "Illescas CÃ³rdoba, Miguel" = "Illescas Cordoba, Miguel",
  "Quesada PÃ©rez, Yuniesky" = "Quesada Perez, Yuniesky",
  "Istr??escu, Andrei" = "Istratescu, Andrei",
  "Iord?chescu, Viorel" = "Iordachescu, Viorel",
  "Leni?, Luka" = "Lenic, Luka",
  "Mi?ta, Aleksander" = "Mista, Aleksander",
  "Kempi?ski, Robert" = "Kempinski, Robert",
  "Erd?s, Viktor" = "Erdos, Viktor",
  "BlÃ¼baum, Matthias" = "Bluebaum, Matthias",
  "KÃ¼laots, Kaido" = "Kulaots, Kaido",
  "ProhÃ¡szka, PÃ©ter" = "Prohaszka, Peter",
  "BÃ¶nsch, Uwe" = "Boensch, Uwe",
  "NybÃ¤ck, Tomi" = "Nyback, Tomi",
  "CÃ³rdova, Emilio" = "Cordova, Emilio",
  "Delgado RamÃ­rez, Neuris" = "Delgado Ramirez, Neuris",
  "FtÃ¡?nik, ?ubomÃ­r" = "Ftacnik, Lubomir",
  "Stevi?, Hrvoje" = "Stevic, Hrvoje",
  "Matulovi?, Milan" = "Matulovic, Milan",
  "Pavasovi?, Dusko" = "Pavasovic, Dusko",
  "HrÃ¡?ek, Zbyn?k" = "Hracek, Zbynek",
  "Hrà¸£à¸?ek, Zbyn?k" = "Hracek, Zbynek",
  
  # --- formatting / punctuation / split-identity merges ---
  "Wang Hao" = "Wang, Hao",
  "Yu Yangyi" = "Yu, Yangyi",
  "Ding Liren" = "Ding, Liren",
  "Le Quang Liem" = "Le, Quang Liem",
  "Aravindh, Chithambaram V R" = "Aravindh Chithambaram",
  "Vachier Lagrave, M" = "Vachier-Lagrave, Maxime",
  "Sunilduth Lyna, Narayanan" = "Narayanan S L",
  
  # --- initials -> existing full names (important for rating split) ---
  "Giri, A" = "Giri, Anish",
  "Anand, V" = "Viswanathan Anand",
  "Duda, J" = "Duda, Jan-Krzysztof",
  "Vidit, S" = "Vidit Gujrathi",
  "Lutz, C" = "Lutz, Christopher",
  "Ye, J" = "Ye, Jiangchuan",
  "Pinter, J" = "Pinter, Jozsef",
  
  # --- corrupted suffixes / junk tokens ---
  "Bu Xiangzhi_16910" = "Bu, Xiangzhi",
  "Li, Chao2" = "Li, Chao",
  "Fedoseev, Vl3" = "Fedoseev, Vladimir",
  "Sokolov, Andrei1" = "Sokolov, Andrei",
  "Kononenko, Dmitry1" = "Kononenko, Dmitry",
  "Karthikeyan, M2" = "Karthikeyan, Murali",
  "Popov, Ivan RUS" = "Popov, Ivan",
  "Barbosa, Oliver PHI" = "Barbosa, Oliver",
  "Maiorov, Nikita BLR" = "Maiorov, Nikita",
  
  # --- still-split names seen in latest output ---
  "Vidit, Santosh Gujrathi" = "Vidit Gujrathi",
  "Sethuraman, S P" = "Sethuraman, S.P",
  "Nikoli?, Predrag" = "Nikolic, P",
  "PintÃ©r, JÃ³zsef" = "Pinter, Jozsef",
  
  # optional but sensible canonical tidy-ups
  "Shankland, Sam" = "Shankland, Samuel L",
  
  # --- obvious abbreviations / famous players (safe expansions) ---
  "Karpov, A" = "Karpov, Anatoly",
  "Fischer, R" = "Fischer, Robert J",
  "Malakhov, V" = "Malakhov, Vladimir",
  "Petrosian, T" = "Petrosian, Tigran V",
  "Salov, V" = "Salov, Valery",
  "Sokolov, I" = "Sokolov, Ivan",
  "Lasker, E" = "Lasker, Emanuel",
  "Piket, J" = "Piket, Jeroen",
  "Smyslov, V" = "Smyslov, Vassily",
  "Larsen, B" = "Larsen, Bent",
  "Nikolic, P" = "Nikolic, Predrag",
  "Botvinnik, M" = "Botvinnik, Mikhail",
  "Aleksandrov, A" = "Aleksandrov, Aleksej",
  "Georgiev, Ki" = "Georgiev, Kiril",
  "Demchenko, A" = "Demchenko, Anton",
  "Fridman, D" = "Fridman, Daniel",
  "Dautov, R" = "Dautov, Rustem",
  "Hodgson, J" = "Hodgson, Julian",
  "Filippov, V" = "Filippov, Vadim",
  "Shabalov, A" = "Shabalov, Alexander",
  "Balogh, C" = "Balogh, Csaba",
  "Acs, P" = "Acs, Peter",
  "Christiansen, L" = "Christiansen, Larry"
)

# Apply map to both colours
setDT(games_clean)

manual_vec <- unname(manual_alias)
names(manual_vec) <- names(manual_alias)

tmp_w <- unname(manual_vec[games_clean$White])
games_clean[!is.na(tmp_w), White := tmp_w[!is.na(tmp_w)]]

tmp_b <- unname(manual_vec[games_clean$Black])
games_clean[!is.na(tmp_b), Black := tmp_b[!is.na(tmp_b)]]

# -----------------------------
# Alias / deduplicate player names (fuzzy within surname+initial blocks)
# -----------------------------
all_names <- unique(c(games_clean$White, games_clean$Black))
all_names <- all_names[all_names != ""]

setDT(games_clean)

freq <- data.table(name = c(games_clean$White, games_clean$Black))[
  name != "",
  .(n = .N),
  by = name
][order(-n)]

# if you want to keep the later dplyr join unchanged:
freq <- as_tibble(freq)
name_df <- tibble(raw = all_names) %>%
  mutate(
    block = make_block_key(raw),
    key   = name_compare_key(raw)
  ) %>%
  left_join(freq, by = c("raw" = "name")) %>%
  mutate(n = n %||% 0L)

DIST_THRESHOLD <- 0.12  # lower = safer, higher = more aggressive

setDT(name_df)
setorder(name_df, block)

blocks <- split(name_df, by = "block", keep.by = FALSE)
out_list <- vector("list", length(blocks))

k <- 1L
for (x in blocks) {
  if (nrow(x) == 1L) {
    out_list[[k]] <- data.table(raw = x$raw, canonical = x$raw)
    k <- k + 1L
    next
  }
  
  d <- stringdist::stringdistmatrix(x$key, x$key, method = "jw", p = 0.1)
  canonical <- character(nrow(x))
  
  for (i in seq_len(nrow(x))) {
    close <- which(d[i, ] <= DIST_THRESHOLD)
    
    # avoid dplyr::arrange() inside the hot loop
    cand_idx <- close[order(-x$n[close], -nchar(x$raw[close]))]
    canonical[i] <- x$raw[cand_idx[1]]
  }
  
  out_list[[k]] <- data.table(raw = x$raw, canonical = canonical)
  k <- k + 1L
}

alias_map <- rbindlist(out_list)
# optional if later code expects tibble:
# alias_map <- as_tibble(alias_map)
# Optional: inspect what would be merged
# print(alias_map %>% filter(raw != canonical) %>% head(50))

setDT(games_clean)

alias_vec <- setNames(alias_map$canonical, alias_map$raw)

tmp_w <- unname(alias_vec[games_clean$White])
games_clean[!is.na(tmp_w), White := tmp_w[!is.na(tmp_w)]]

tmp_b <- unname(alias_vec[games_clean$Black])
games_clean[!is.na(tmp_b), Black := tmp_b[!is.na(tmp_b)]]

# -----------------------------
# Checkpoint state (per category)
# -----------------------------
categories <- c("Blitz", "Rapid", "Classical", "Freestyle")

state <- list(
  ratings   = setNames(vector("list", length(categories)), categories),
  games_cnt = setNames(vector("list", length(categories)), categories),
  last_key  = setNames(vector("character", length(categories)), categories),
  last_date = setNames(vector("list", length(categories)), categories)  # NEW
)

for (catg in categories) {
  state$ratings[[catg]]   <- list()
  state$games_cnt[[catg]] <- list()
  state$last_key[[catg]]  <- NA_character_
  state$last_date[[catg]] <- as.Date(NA)  # NEW
}

if (file.exists(ckpt_file)) {
  ckpt <- readRDS(ckpt_file)
  
  for (catg in categories) {
    state$ratings[[catg]]   <- as.list((ckpt$ratings[[catg]] %||% numeric()))
    state$games_cnt[[catg]] <- as.list((ckpt$games_cnt[[catg]] %||% integer()))
    state$last_key[[catg]]  <- (ckpt$last_key[[catg]] %||% NA_character_)
    
    # NEW: prefer last_date in checkpoint if present
    ld <- ckpt$last_date[[catg]] %||% NA
    if (!is.na(ld)) {
      state$last_date[[catg]] <- as.Date(ld)
    } else {
      # Fallback: derive from existing history CSV (cheap one-off)
      hf <- history_file_for(catg)
      if (file.exists(hf)) {
        # data.table fread is fast; we only need the max date
        tmp <- suppressWarnings(data.table::fread(hf, select = "Date", showProgress = FALSE))
        if (nrow(tmp) > 0) state$last_date[[catg]] <- as.Date(max(as.Date(tmp$Date), na.rm = TRUE))
      }
    }
  }
  
  cat("Loaded checkpoint:", ckpt_file, "\n")
} else {
  cat("No checkpoint found: starting from scratch\n")
}

# -----------------------------
# Process per category (incremental)
# -----------------------------
# -----------------------------
# Process per category (incremental)
# -----------------------------

setDTthreads(1)

dt_all <- as.data.table(games_clean)

# precompute an integer result code (faster than strings in ordering)
dt_all[, ResultCode := fifelse(Result == "1-0", 2L,
                               fifelse(Result == "1/2-1/2", 1L,
                                       fifelse(Result == "0-1", 0L, NA_integer_)))]

# one global sort; later category slices keep order
setorder(dt_all, Category, Date, Event, White, Black, ResultCode, SourceFile)

for (catg in categories) {
  # dt_all is created/sorted ONCE outside the loop now (see next replacement)
  games_cat <- dt_all[Category == catg]
  cat("Games in category:", nrow(games_cat), "\n")
  
  # If no games in this category, write an empty final file and continue
  if (nrow(games_cat) == 0) {
    final_table <- tibble(
      name = character(),
      rating = integer(),
      games = integer(),
      is_seed = logical(),
      category = character()
    )
    fwrite(final_table, final_file_for(catg))
    cat("No games: wrote empty", basename(final_file_for(catg)), "\n")
    next
  }
  
  last_key  <- state$last_key[[catg]]
  last_date <- state$last_date[[catg]]
  
  OVERLAP_DAYS <- 7  # small overlap to protect ordering/ties
  
  # 1) Primary filter: only look at games after last_date (with overlap)
  if (!is.na(last_date)) {
    games_slice <- games_cat[Date >= (last_date - OVERLAP_DAYS)]
  } else {
    games_slice <- games_cat
  }
  
  # 2) Within the slice, try to skip precisely after last_key if present
  # 2) Within the slice, only match last_key on the same day (smaller vector)
  games_todo <- games_slice
  
  if (!is.na(last_date)) {
    newer_games <- games_slice[Date > last_date]
    same_day    <- games_slice[Date == last_date]
    
    same_day_after <- same_day[0]  # empty
    
    if (!is.na(last_key) && nzchar(last_key) && nrow(same_day) > 0) {
      pos <- match(last_key, same_day$GameKey)
      if (!is.na(pos) && pos < nrow(same_day)) {
        same_day_after <- same_day[(pos + 1L):nrow(same_day)]
      }
    }
    
    games_todo <- rbind(same_day_after, newer_games)
  } else if (!is.na(last_key) && nzchar(last_key)) {
    # fallback if key exists but date doesn't
    pos <- match(last_key, games_slice$GameKey)
    if (!is.na(pos) && pos < nrow(games_slice)) {
      games_todo <- games_slice[(pos + 1L):nrow(games_slice)]
    } else {
      games_todo <- games_slice
    }
  }  
  cat("New games to process:", nrow(games_todo), "\n")
  
  ratings <- state$ratings[[catg]]
  games_cnt <- state$games_cnt[[catg]]
  
  # Collect history rows into a list (fast), bind once at the end
  W  <- games_todo$White
  B  <- games_todo$Black
  SW <- games_todo$WhiteScore
  SB <- games_todo$BlackScore
  DT <- games_todo$Date
  EV <- games_todo$Event
  RE <- games_todo$Result
  WE <- games_todo$WhiteElo
  BE <- games_todo$BlackElo
  GK <- games_todo$GameKey
  
  nG <- length(W)
  
  # Precompute provisional targets once (avoids year() inside the game loop)
  Y <- year(DT)
  prov_target_vec <- ifelse(Y < 1850L, 10L, ifelse(Y < 1900L, 20L, 50L))
  
  last_print_5y <- NA_integer_
  
  use_linear_weight <- identical(PROV_WEIGHT_MODE, "linear")
  
  
  # Build stable player index (includes checkpoint players)
  players <- unique(c(names(ratings), names(games_cnt), W, B))
  players <- players[players != ""]
  nP <- length(players)
  
  rating <- rep(START_R, nP)
  gamesN <- integer(nP)
  
  if (length(ratings)) {
    idx <- match(names(ratings), players)
    ok <- !is.na(idx)
    rating[idx[ok]] <- as.numeric(unlist(ratings)[ok])
  }
  if (length(games_cnt)) {
    idx <- match(names(games_cnt), players)
    ok <- !is.na(idx)
    gamesN[idx[ok]] <- as.integer(unlist(games_cnt)[ok])
  }
  
  wid <- match(W, players)
  bid <- match(B, players)
  
  if (nG == 0L) {
    game_history_new <- tibble(
      Date = as.Date(character()),
      Event = character(),
      Category = character(),
      White = character(),
      Black = character(),
      Result = character(),
      WhiteElo = double(),
      BlackElo = double(),
      Kw = double(), Kb = double(),
      Weight = double(),
      Rw_Before = double(), Rb_Before = double(),
      Rw_After = double(),  Rb_After = double(),
      GameKey = character()
    )
  } else {
    
    # prealloc history vectors
    h_Date <- DT
    h_Event <- EV
    h_Category <- rep(catg, nG)
    h_White <- W
    h_Black <- B
    h_Result <- RE
    h_WhiteElo <- WE
    h_BlackElo <- BE
    h_Kw <- numeric(nG)
    h_Kb <- numeric(nG)
    h_Weight <- numeric(nG)
    h_Rw_Before <- numeric(nG)
    h_Rb_Before <- numeric(nG)
    h_Rw_After <- numeric(nG)
    h_Rb_After <- numeric(nG)
    h_GameKey <- GK
    
    for (i in seq_len(nG)) {
      
      # progress: every 5-year block and every 100k games
      last_print_5y <- progress_every_5_years(DT[i], last_print_5y)
      
      if (i %% 100000L == 0L) {
        cat(sprintf("  ... %s: %d / %d games (%.1f%%)\n",
                    catg, i, nG, 100 * i / nG))
        flush.console()
      }
      
      wi <- wid[i]; bi <- bid[i]
      if (is.na(wi) || is.na(bi)) next
      
      Rw <- rating[wi]; Rb <- rating[bi]
      gw <- gamesN[wi]; gb <- gamesN[bi]
      
      Kw <- if (gw < K_NEW_GAMES) K_NEW else K_NORMAL
      Kb <- if (gb < K_NEW_GAMES) K_NEW else K_NORMAL
      
      # Inline prov_target_by_date() + provisional_weight() (same formula, less overhead)
      prov_target <- prov_target_vec[i]
      
      gmin <- if (gw < gb) gw else gb
      x <- gmin / prov_target
      if (x < 0) x <- 0
      if (x > 1) x <- 1
      
      w_game <- if (use_linear_weight) x else sqrt(x)
      
      Ew <- 1 / (1 + 10^((Rb - Rw) / 400))
      Eb <- 1 / (1 + 10^((Rw - Rb) / 400))
      
      Rw_new <- Rw + w_game * Kw * (SW[i] - Ew)
      Rb_new <- Rb + w_game * Kb * (SB[i] - Eb)
      
      rating[wi] <- Rw_new
      rating[bi] <- Rb_new
      gamesN[wi] <- gw + 1L
      gamesN[bi] <- gb + 1L
      
      h_Kw[i] <- Kw
      h_Kb[i] <- Kb
      h_Weight[i] <- w_game
      h_Rw_Before[i] <- Rw
      h_Rb_Before[i] <- Rb
      h_Rw_After[i] <- Rw_new
      h_Rb_After[i] <- Rb_new
    }
    
    game_history_new <- tibble(
      Date = h_Date,
      Event = h_Event,
      Category = h_Category,
      White = h_White,
      Black = h_Black,
      Result = h_Result,
      WhiteElo = h_WhiteElo,
      BlackElo = h_BlackElo,
      Kw = h_Kw,
      Kb = h_Kb,
      Weight = h_Weight,
      Rw_Before = h_Rw_Before,
      Rb_Before = h_Rb_Before,
      Rw_After = h_Rw_After,
      Rb_After = h_Rb_After,
      GameKey = h_GameKey
    )
  }
  
  # back to your list-style state objects
  ratings <- as.list(rating); names(ratings) <- players
  games_cnt <- as.list(gamesN); names(games_cnt) <- players
  
  
  
  # Append history
  history_file <- history_file_for(catg)
  if (nrow(game_history_new) > 0) {
    
    game_history_new <- game_history_new %>%
      mutate(Date = format(as.Date(Date), "%Y-%m-%d"))
    
    fwrite(
      game_history_new,
      history_file,
      append = file.exists(history_file),
      col.names = !file.exists(history_file)
    )
    
    cat("Appended", nrow(game_history_new), "rows to", basename(history_file), "\n")
  } else {
    cat("No new history rows to write\n")
  }
  
  # Build final table safely even if no players were created this run
  if (length(ratings) == 0) {
    final_table <- tibble(
      name = character(),
      rating = integer(),
      games = integer(),
      is_seed = logical(),
      category = character()
    )
  } else {
    final_table <- tibble(
      name   = names(ratings),
      rating = as.integer(round(as.numeric(unlist(ratings)), 0)),
      games  = as.integer(unlist(games_cnt)),
      is_seed = as.integer(unlist(games_cnt)) >= 20,
      category = catg
    ) %>%
      arrange(desc(rating), name)
  }
  
  fwrite(final_table, final_file_for(catg))
  cat("Wrote", basename(final_file_for(catg)), "(", nrow(final_table), "players )\n")
  
  # Update state
  if (nrow(game_history_new) > 0) {
    state$last_key[[catg]]  <- tail(game_history_new$GameKey, 1)
    state$last_date[[catg]] <- max(as.Date(game_history_new$Date), na.rm = TRUE)
  }
  state$ratings[[catg]]   <- ratings
  state$games_cnt[[catg]] <- games_cnt
  
  cat("Last key:", state$last_key[[catg]] %||% "", "\n")
}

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
    
    gh <- read_csv(history_path, show_col_types = FALSE) %>%
      mutate(Date = parse_history_date(Date)) %>%
      filter(!is.na(Date))
    
    # long format: one row per (player, game)
    long <- bind_rows(
      gh %>% transmute(Date, Player = White, Rating = Rw_After),
      gh %>% transmute(Date, Player = Black, Rating = Rb_After)
    )
    
    peak_table <- long %>%
      group_by(Player) %>%
      summarise(
        peak_rating = as.integer(round(max(Rating, na.rm = TRUE), 0)),
        peak_date   = Date[which.max(Rating)][1],
        .groups = "drop"
      )
    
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
    
    out_peak <- file.path(out_dir, paste0("peak_ratings_", tolower(catg), ".csv"))
    write_csv(peak_plus_final, out_peak)
    
    cat("Wrote", basename(out_peak), "(", nrow(peak_plus_final), "players )\n")
  }
}


# -----------------------------
# Save checkpoint
# -----------------------------
saveRDS(
  list(
    ratings   = map(state$ratings, unlist),
    games_cnt = map(state$games_cnt, unlist),
    last_key  = state$last_key,
    last_date = map(state$last_date, as.character),  # NEW (store as character safely)
    saved_at  = Sys.time(),
    pgn_dir   = pgn_dir,
    settings  = list(
      K_NORMAL = K_NORMAL,
      K_NEW = K_NEW,
      K_NEW_GAMES = K_NEW_GAMES,
      START_R = START_R,
      RUN_START_DATE = RUN_START_DATE,
      RUN_END_DATE = RUN_END_DATE
    )
  ),
  ckpt_file
)

cat("\nCheckpoint saved:", ckpt_file, "\n")
cat("Output dir:", out_dir, "\n")
cat("Extracted cache dir:", extracted_dir, "\n")
cat("Per-category outputs:\n")
cat("  - game_history_blitz.csv / final_ratings_blitz.csv\n")
cat("  - game_history_rapid.csv / final_ratings_rapid.csv\n")
cat("  - game_history_classical.csv / final_ratings_classical.csv\n")
cat("  - game_history_freestyle.csv / final_ratings_freestyle.csv\n")



# -----------------------------
# Compare selected players on one rating graph
# -----------------------------
plot_selected_players <- function(category = "Classical",
                                  players,
                                  from_date = NULL,
                                  to_date = NULL,
                                  use_peak_step = FALSE,
                                  aggregate = c("none", "monthly")) {
  aggregate <- match.arg(aggregate)
  
  history_path <- history_file_for(category)
  if (!file.exists(history_path)) {
    stop("History file not found: ", history_path)
  }
  
  gh <- read_csv(history_path, show_col_types = FALSE) %>%
    mutate(Date = parse_history_date(Date)) %>%
    filter(!is.na(Date))
  
  # Long format: one row per player per game
  long <- bind_rows(
    gh %>% transmute(Date, Player = White, Rating = Rw_After),
    gh %>% transmute(Date, Player = Black, Rating = Rb_After)
  ) %>%
    filter(Player %in% players)
  
  if (!is.null(from_date)) long <- long %>% filter(Date >= as.Date(from_date))
  if (!is.null(to_date))   long <- long %>% filter(Date <= as.Date(to_date))
  
  if (nrow(long) == 0) {
    all_names <- sort(unique(c(gh$White, gh$Black)))
    cat("No rows found.\n")
    cat("Check:\n")
    cat("- date filter (your data ends in", as.character(max(gh$Date, na.rm = TRUE)), ")\n")
    cat("- exact player names\n\n")
    cat("Matching names in file:\n")
    print(all_names[grepl(paste(players, collapse = "|"), all_names, ignore.case = TRUE)])
    stop("No rows found for selected players in ", category)
  }
  
  # Keep legend order same as `players`
  long <- long %>%
    mutate(Player = factor(Player, levels = players))
  
  # Optional: only keep points where player reaches a new peak
  if (isTRUE(use_peak_step)) {
    long <- long %>%
      arrange(Player, Date) %>%
      group_by(Player) %>%
      mutate(PeakSoFar = cummax(Rating)) %>%
      filter(Rating >= PeakSoFar) %>%
      ungroup() %>%
      select(Date, Player, Rating)
  }
  
  # Aggregate to month-end rating (last available rating in each month)
  if (aggregate == "monthly") {
    long <- long %>%
      arrange(Player, Date) %>%
      mutate(Month = floor_date(Date, unit = "month")) %>%
      group_by(Player, Month) %>%
      summarise(
        Date = max(Date),
        Rating = Rating[which.max(Date)][1],
        .groups = "drop"
      ) %>%
      mutate(Player = factor(Player, levels = players)) %>%
      arrange(Player, Date)
  }
  
  p <- ggplot(long, aes(x = Date, y = Rating, colour = Player)) +
    geom_line(linewidth = 0.8, alpha = 0.9) +
    labs(
      title = paste0(category, " ratings comparison", if (aggregate == "monthly") " (monthly)" else ""),
      x = NULL,
      y = "Rating",
      colour = "Player"
    ) +
    theme_minimal(base_size = 12)
  
  print(p)
  invisible(long)
}

plot_selected_players(
  
  category = "Classical",
  
  players = c("Korchnoi, Victor",
              "Fischer, R",
              "Tal, Mikhail",
              "Karpov, A",
              "Kasparov, Garry",
              "Viswanathan Anand",
              "Carlsen, Magnus"
  ),
  
  aggregate = "monthly"
)
