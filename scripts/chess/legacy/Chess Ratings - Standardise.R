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
# Date window (inclusive)
# -----------------------------
RUN_START_DATE <- as.Date("1500-01-01")
RUN_END_DATE   <- as.Date("2009-12-31")

# -----------------------------
# Settings
# -----------------------------
K_NORMAL <- 20
K_NEW    <- 40
K_NEW_GAMES <- 100
START_R  <- 2500

PROV_WEIGHT_GAMES <- 50      # weight reaches 1 once BOTH players have >= this many games
PROV_WEIGHT_MODE  <- "sqrt"  # "sqrt" (default) or "linear"

ELO_MIN_GATE <- 2300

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

extracted_dir <- file.path(out_dir, "extracted_pgn_rds")
dir.create(extracted_dir, recursive = TRUE, showWarnings = FALSE)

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

classify_category <- function(event_name) {
  e <- str_to_lower(event_name %||% "")
  
  # Exhibition / non-standard first
  if (is_exhibition_event(e)) return("Other")
  
  # Freestyle/960 overrides everything else
  if (str_detect(e, "freestyle|\\b960\\b")) return("Freestyle")
  if (str_detect(e, "\\bblitz\\b")) return("Blitz")
  if (str_detect(e, "\\brapid\\b")) return("Rapid")
  "Classical"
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
parse_pgn_headers_only <- function(path, chunk_n = 200000L) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  
  # dynamic list accumulator (fast)
  cap <- 200000L
  games <- vector("list", cap)
  n <- 0L
  
  in_header <- FALSE
  
  # current-game tag buffers
  ev <- dr <- wh <- bl <- rs <- we <- be <- NA_character_
  
  extract_tag_value <- function(line) sub('^\\[[^ ]+ "(.*)"\\]$', "\\1", line)
  
  push_game <- function() {
    n <<- n + 1L
    if (n > cap) {
      cap <<- cap * 2L
      length(games) <<- cap
    }
    
    # store RAW strings (UTF-8 coerced once)
    games[[n]] <<- list(
      Event      = enc2utf8(ev),
      DateRaw    = enc2utf8(dr),
      White      = enc2utf8(wh),
      Black      = enc2utf8(bl),
      Result     = enc2utf8(rs),
      WhiteElo   = enc2utf8(we),
      BlackElo   = enc2utf8(be),
      SourceFile = basename(path)
    )
  }
  
  repeat {
    chunk <- readLines(con, n = chunk_n, warn = FALSE)
    if (!length(chunk)) break
    chunk <- enc2utf8(chunk)
    
    for (ln in chunk) {
      if (!in_header) {
        if (startsWith(ln, '[Event "')) {
          in_header <- TRUE
          ev <- extract_tag_value(ln)
          dr <- wh <- bl <- rs <- we <- be <- NA_character_
        }
        next
      }
      
      # blank line ends header
      if (ln == "" || str_trim(ln) == "") {
        push_game()
        in_header <- FALSE
        next
      }
      
      # only tag lines
      if (!startsWith(ln, "[")) next
      
      if (startsWith(ln, '[Event "'))        ev <- extract_tag_value(ln)
      else if (startsWith(ln, '[Date "'))    dr <- extract_tag_value(ln)
      else if (startsWith(ln, '[White "'))   wh <- extract_tag_value(ln)
      else if (startsWith(ln, '[Black "'))   bl <- extract_tag_value(ln)
      else if (startsWith(ln, '[Result "'))  rs <- extract_tag_value(ln)
      else if (startsWith(ln, '[WhiteElo "')) we <- extract_tag_value(ln)
      else if (startsWith(ln, '[BlackElo "')) be <- extract_tag_value(ln)
    }
  }
  
  # file ended mid-header
  if (in_header) push_game()
  if (n == 0L) return(tibble())
  
  g <- games[seq_len(n)]
  tibble::tibble(
    Event      = vapply(g, `[[`, "", "Event"),
    DateRaw    = vapply(g, `[[`, "", "DateRaw"),
    White      = vapply(g, `[[`, "", "White"),
    Black      = vapply(g, `[[`, "", "Black"),
    Result     = vapply(g, `[[`, "", "Result"),
    WhiteElo   = vapply(g, `[[`, "", "WhiteElo"),
    BlackElo   = vapply(g, `[[`, "", "BlackElo"),
    SourceFile = vapply(g, `[[`, "", "SourceFile")
  )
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
  )
  
  # Keep only those that overlap the requested window.
  # If we cannot parse a range (NA), keep it (fail-safe).
  pgn_files <- yr_df %>%
    filter(is.na(y1) | is.na(y2) | years_overlap(y1, y2, run_y1, run_y2)) %>%
    pull(file)
  
  # Prefer *_tags.pgn if both exist for the same base range
  base_key <- function(f) sub("_tags\\.pgn$|\\.pgn$", "", basename(f), ignore.case = TRUE)
  
  pgn_tbl <- tibble(file = pgn_files) %>%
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
    
    if (file.exists(out_rds) && file.info(out_rds)$mtime >= file.info(f)$mtime) {
      return(tibble(file = basename(f), status = "skipped", rows = NA_integer_))
    }
    
    one <- parse_pgn_headers_only(f)
    
    # cheapest possible filters during extraction
    one <- one %>%
      filter(DateRaw != "", White != "", Black != "") %>%
      filter(Result %in% c("1-0", "0-1", "1/2-1/2"))
    
    saveRDS(one, out_rds)
    tibble(file = basename(f), status = "extracted", rows = nrow(one))
  }
  
  # -----------------------------
  # Extract per PGN -> RDS cache (parallel) with log file
  # -----------------------------
  cat("Extracting PGNs (parallel):", length(pgn_files), "\n")
  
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
  
  map_dfr(rds_files, readRDS) %>%
    mutate(
      Date     = vapply(DateRaw, parse_pgn_date, as.Date(NA)),
      White    = vapply(White,  normalise_player, character(1)),
      Black    = vapply(Black,  normalise_player, character(1)),
      WhiteElo = vapply(WhiteElo, parse_numeric_elo, numeric(1)),
      BlackElo = vapply(BlackElo, parse_numeric_elo, numeric(1)),
      Result   = str_trim(Result),
      Category = vapply(Event, classify_category, character(1))
    )
  
}

# ====== NEW: "rehydrate" once after loading all RDS (do the expensive work here, not during extraction) ======
games_clean <- build_extracted_per_pgn(pgn_dir, extracted_dir)

games_clean <- games_clean %>%
  mutate(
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
    GameKey = paste(Date, Event, White, Black, Result, Category, SourceFile, sep = "|")
  ) %>%
  filter(!is.na(Date)) %>%
  filter(!is.na(WhiteScore), !is.na(BlackScore))


cutoff <- as.Date("1970-01-01")

games_clean <- games_clean %>%
  filter(Date >= RUN_START_DATE, Date <= RUN_END_DATE) %>%
  filter(
    Date < cutoff |
      (
        !is.na(WhiteElo) & !is.na(BlackElo) &
          pmax(WhiteElo, BlackElo, na.rm = TRUE) >= ELO_MIN_GATE
      )
  )

games_clean <- games_clean %>%
  filter(Category %in% c("Blitz", "Rapid", "Classical", "Freestyle"))


cat("Combined extracted rows:", nrow(games_clean), "\n")

# -----------------------------
# Manual name merges (apply before fuzzy aliasing)
# -----------------------------
manual_alias <- c(
  "Fischer, Raphael" = "Fischer, Robert J",
  "Kortchnoi, V." = "Korchnoi, Viktor",
  "GligoriÄ‡, Svetozar" = "Gligoric, Svetozar",
  "O'Kelly, AlbÃ©ric de Galway" = "O'Kelly de Galway, Alberic",
  "Cseshkovsky, Vitaly" = "Tseshkovsky, Vitaly",
  "Quinteros, Miguel A." = "Quinteros, Miguel A",
  "Ivanov, Igor V." = "Ivanov, Igor V",
  "Sokolov, Ivan." = "Sokolov, Ivan",
  "Vaganian Rafael Agred" = "Vaganian, Rafael A",
  "Karpov, Aleksandr" = "Karpov, Anatoly"
)

# Apply map to both colours
games_clean <- games_clean %>%
  mutate(
    White = ifelse(White %in% names(manual_alias), unname(manual_alias[White]), White),
    Black = ifelse(Black %in% names(manual_alias), unname(manual_alias[Black]), Black)
  )


# -----------------------------
# Alias / deduplicate player names (fuzzy within surname+initial blocks)
# -----------------------------
all_names <- unique(c(games_clean$White, games_clean$Black))
all_names <- all_names[all_names != ""]

freq <- tibble(name = c(games_clean$White, games_clean$Black)) %>%
  filter(name != "") %>%
  count(name, sort = TRUE)

name_df <- tibble(raw = all_names) %>%
  mutate(
    block = make_block_key(raw),
    key   = name_compare_key(raw)
  ) %>%
  left_join(freq, by = c("raw" = "name")) %>%
  mutate(n = n %||% 0L)

DIST_THRESHOLD <- 0.12  # lower = safer, higher = more aggressive

alias_map <- name_df %>%
  group_by(block) %>%
  group_modify(\(.x, .y) {
    x <- .x
    if (nrow(x) == 1) return(tibble(raw = x$raw, canonical = x$raw))
    
    d <- stringdistmatrix(x$key, x$key, method = "jw", p = 0.1)
    
    canonical <- character(nrow(x))
    for (i in seq_len(nrow(x))) {
      close <- which(d[i, ] <= DIST_THRESHOLD)
      cand <- x[close, ] %>% arrange(desc(n), desc(nchar(raw)))
      canonical[i] <- cand$raw[1]
    }
    
    tibble(raw = x$raw, canonical = canonical)
  }) %>%
  ungroup()

# Optional: inspect what would be merged
# print(alias_map %>% filter(raw != canonical) %>% head(50))

games_clean <- games_clean %>%
  left_join(alias_map, by = c("White" = "raw")) %>%
  mutate(White = canonical) %>%
  select(-canonical) %>%
  left_join(alias_map, by = c("Black" = "raw")) %>%
  mutate(Black = canonical) %>%
  select(-canonical)


# -----------------------------
# Checkpoint state (per category)
# -----------------------------
categories <- c("Blitz", "Rapid", "Classical", "Freestyle")

state <- list(
  ratings = setNames(vector("list", length(categories)), categories),
  games_cnt = setNames(vector("list", length(categories)), categories),
  last_key = setNames(vector("character", length(categories)), categories)
)

for (catg in categories) {
  state$ratings[[catg]] <- list()
  state$games_cnt[[catg]] <- list()
  state$last_key[[catg]] <- NA_character_
}

if (file.exists(ckpt_file)) {
  ckpt <- readRDS(ckpt_file)
  
  for (catg in categories) {
    state$ratings[[catg]] <- as.list((ckpt$ratings[[catg]] %||% numeric()))
    state$games_cnt[[catg]] <- as.list((ckpt$games_cnt[[catg]] %||% integer()))
    state$last_key[[catg]] <- (ckpt$last_key[[catg]] %||% NA_character_)
  }
  
  cat("Loaded checkpoint:", ckpt_file, "\n")
} else {
  cat("No checkpoint found: starting from scratch\n")
}

# -----------------------------
# Process per category (incremental)
# -----------------------------
for (catg in categories) {
  cat("\n--- Category:", catg, "---\n")
  
  games_cat <- games_clean %>%
    filter(Category == catg) %>%
    arrange(Date, Event, White, Black, Result, SourceFile)
  
  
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
  
  last_key <- state$last_key[[catg]]
  
  if (!is.na(last_key) && nzchar(last_key)) {
    pos <- match(last_key, games_cat$GameKey)
    if (!is.na(pos) && pos < nrow(games_cat)) {
      games_todo <- games_cat[(pos + 1L):nrow(games_cat), , drop = FALSE]
    } else {
      games_todo <- games_cat[0, , drop = FALSE]
    }
  } else {
    games_todo <- games_cat
  }
  
  # keep chronological order after filtering too
  games_todo <- games_todo %>%
    arrange(Date, Event, White, Black, Result, SourceFile)
  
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
    state$last_key[[catg]] <- tail(game_history_new$GameKey, 1)
  }
  state$ratings[[catg]] <- ratings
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
    mutate(Date = as.Date(Date))
  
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
  
  peak_plus_final <- peak_table %>%
    left_join(final_table, by = "Player") %>%
    filter(peak_rating >= 2700) %>%
    select(Player, games, final_rating, peak_rating, peak_date) %>%
    arrange(desc(peak_rating), Player)
  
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
    ratings = map(state$ratings, unlist),
    games_cnt = map(state$games_cnt, unlist),
    last_key = state$last_key,
    saved_at = Sys.time(),
    pgn_dir = pgn_dir,
    settings = list(
      K_NORMAL = K_NORMAL,
      K_NEW = K_NEW,
      K_NEW_GAMES = K_NEW_GAMES,
      START_R = START_R,
      ELO_MIN_GATE = ELO_MIN_GATE,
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





# ============================================================
# Plot helpers
# ============================================================

read_game_history <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    mutate(Date = as.Date(Date))
}

plot_player_history_daily <- function(players, game_history) {
  df <- game_history %>%
    filter(White %in% players | Black %in% players) %>%
    mutate(
      Player = ifelse(White %in% players, White, Black),
      Rating = ifelse(White %in% players, Rw_After, Rb_After)
    )
  
  ggplot(df, aes(x = Date, y = Rating, colour = Player)) +
    geom_line() +
    labs(
      title = paste("Rating history:", paste(players, collapse = " vs ")),
      x = "Date", y = "Rating"
    ) +
    theme_minimal()
}

plot_player_history_monthly <- function(players, game_history) {
  df <- game_history %>%
    filter(White %in% players | Black %in% players) %>%
    mutate(
      Player = ifelse(White %in% players, White, Black),
      Rating = ifelse(White %in% players, Rw_After, Rb_After),
      Month  = floor_date(Date, "month")
    ) %>%
    group_by(Player, Month) %>%
    summarise(Rating = mean(Rating, na.rm = TRUE), .groups = "drop")
  
  ggplot(df, aes(x = Month, y = Rating, colour = Player)) +
    geom_line() +
    geom_point(size = 1) +
    labs(
      title = paste("Monthly average rating history:", paste(players, collapse = " vs ")),
      x = "Month", y = "Average rating"
    ) +
    theme_minimal()
}

# Example:
# gh <- read_game_history(history_file_for("Blitz"))
# top10 <- read_csv(final_file_for("Blitz"), show_col_types = FALSE) %>% slice_head(n = 10) %>% pull(name)
# plot_player_history_daily(top10, gh)
# plot_player_history_monthly(top10, gh)











# =========================
# Inputs
# =========================
CATEGORY <- "Classical"          # "Blitz" / "Rapid" / "Classical" / "Freestyle"
NAME     <- "Morphy, Paul"       # exact string as in your PGNs

gh <- read_csv(history_file_for(CATEGORY), show_col_types = FALSE) %>%
  mutate(Date = as.Date(Date))


# =========================
# A) Selected players (monthly average)
# =========================
CATEGORY <- "Classical"
NAMES <- c("Morphy, Paul",
           "Capablanca, Jose",
           "Lasker, Emanuel",
           "Karpov, Anatoly",
           "Kasparov, Garry",
           "Magnus, Carlsen",
           "Anand, Viswanathan",
           "Fischer, Robert J"
)
           
gh <- read_csv(history_file_for(CATEGORY), show_col_types = FALSE) %>%
  mutate(Date = as.Date(Date))

df <- bind_rows(
  gh %>% filter(White %in% NAMES) %>% transmute(Date, Player = White, Rating = Rw_After),
  gh %>% filter(Black %in% NAMES) %>% transmute(Date, Player = Black, Rating = Rb_After)
) %>%
  arrange(Date)

# If multiple games on the same day, keep the last rating that day
df_daily <- df %>%
  group_by(Date, Player) %>%
  summarise(Rating = last(Rating), .groups = "drop")

# Monthly average rating (mean of daily end-of-day ratings)
df_monthly <- df_daily %>%
  mutate(Month = floor_date(Date, "year")) %>%
  group_by(Month, Player) %>%
  summarise(Rating = mean(Rating, na.rm = TRUE), .groups = "drop")

ggplot(df_monthly, aes(x = Month, y = Rating, colour = Player)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(
    title = "",
    x = "", y = "Rating"
  ) +
  theme_minimal()

