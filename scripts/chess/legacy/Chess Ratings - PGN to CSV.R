# ============================================================
# PGN -> one big CSV (no Elo calculation)
# Extracts: Event, Date, White, Black, Result, WhiteElo, BlackElo, Category, SourceFile
# ============================================================

library(dplyr)
library(readr)
library(stringr)
library(purrr)

options(stringsAsFactors = FALSE)

# -----------------------------
# Paths
# -----------------------------
pgn_dir <- "C:/Users/stjuk/OneDrive/Desktop/Baduk/Go-Go-Ratings/Chess"
out_csv <- file.path(pgn_dir, "pgn_all_games.csv")

# -----------------------------
# Helpers
# -----------------------------
normalise_player <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("")
  x <- str_trim(as.character(x))
  str_squish(x)
}

parse_numeric_elo <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_real_)
  x <- str_trim(as.character(x))
  if (x == "") return(NA_real_)
  suppressWarnings(as.numeric(x))
}

parse_pgn_date <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_character_)
  x <- str_trim(as.character(x))
  if (x == "") return(NA_character_)
  x
}

classify_category <- function(event_name) {
  e <- str_to_lower(event_name %||% "")
  if (str_detect(e, "freestyle|\\b960\\b")) return("Freestyle")
  if (str_detect(e, "\\bblitz\\b")) return("Blitz")
  if (str_detect(e, "\\brapid\\b")) return("Rapid")
  "Classical"
}

`%||%` <- function(a, b) if (!is.null(a)) a else b

parse_pgn_file <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(lines) == 0) return(tibble())
  
  event_idx <- which(str_detect(lines, "^\\[Event\\s+\""))
  if (length(event_idx) == 0) return(tibble())
  
  ends <- c(event_idx[-1] - 1, length(lines))
  starts <- event_idx
  games <- map2(starts, ends, function(s, e) lines[s:e])
  
  extract_tag <- function(game_lines, tag) {
    pat <- paste0("^\\[", tag, "\\s+\"(.*)\"\\]$")
    m <- str_match(game_lines, pat)
    val <- m[!is.na(m[, 2]), 2]
    if (length(val) == 0) return(NA_character_)
    val[[1]]
  }
  
  map_dfr(games, function(g) {
    event  <- extract_tag(g, "Event")
    date   <- extract_tag(g, "Date")
    white  <- extract_tag(g, "White")
    black  <- extract_tag(g, "Black")
    result <- extract_tag(g, "Result")
    welo   <- extract_tag(g, "WhiteElo")
    belo   <- extract_tag(g, "BlackElo")
    
    tibble(
      Event = event,
      DateRaw = parse_pgn_date(date),        # keep PGN format "YYYY.MM.DD" as text
      White = normalise_player(white),
      Black = normalise_player(black),
      Result = str_trim(result %||% ""),
      WhiteElo = parse_numeric_elo(welo),
      BlackElo = parse_numeric_elo(belo),
      Category = classify_category(event),
      SourceFile = basename(path)
    )
  })
}

# -----------------------------
# Export
# -----------------------------
pgn_files <- list.files(pgn_dir, pattern = "\\.pgn$", full.names = TRUE)
if (length(pgn_files) == 0) stop("No .pgn files found in: ", pgn_dir)

cat("Parsing", length(pgn_files), "PGN files...\n")
all_games <- map_dfr(pgn_files, parse_pgn_file)

# Optional: drop completely unusable rows
all_games <- all_games %>%
  filter(White != "", Black != "", Result != "")

write_csv(all_games, out_csv)
cat("Wrote:", out_csv, "\n")
cat("Rows:", nrow(all_gam_
                  