# Run from the repo root with the pre-change script as the first argument.
# Loads function definitions only. Never invokes the pipeline or writes ratings.
suppressPackageStartupMessages({
  library(dplyr); library(data.table); library(stringr); library(lubridate)
  library(readr); library(purrr)
})
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
source("scripts/chess/performance_helpers.R")
source("scripts/chess/rating_policy.R")
load_helpers <- function(path) {
  env <- new.env(parent = globalenv())
  script <- parse(path, encoding = "UTF-8")
  eval(script[[1]], env)
  constants <- c("K_NORMAL", "K_NEW", "K_NEW_GAMES", "START_R", "OPP_WEIGHT_GAMES",
                 "OPP_WEIGHT_FLOOR", "OPP_WEIGHT_MODE", "force_blitz_patterns",
                 "force_rapid_patterns", "force_classical_patterns", "force_freestyle_patterns")
  for (expr in as.list(body(env$run_chess_calculation))[-1]) {
    if (!is.call(expr) || !identical(expr[[1]], as.name("<-")) || !is.symbol(expr[[2]])) next
    if (as.character(expr[[2]]) %in% constants ||
        (is.call(expr[[3]]) && identical(expr[[3]][[1]], as.name("function")))) eval(expr, env)
  }
  env
}
old <- load_helpers(args[[1]])
new <- load_helpers("scripts/chess/legacy/Chess Ratings - Calculation.R")

raw <- readRDS("Chess/pipeline_data/cache/extracted_pgn_rds_v2/lichess_db_broadcast_2026-06.rds")
dt <- as.data.table(raw)[seq_len(min(3000L, nrow(raw)))]
dates <- c(dt$DateRaw, NA_character_, "", "1900.??.??", "1980.00.00", "2026.02.31")
reference <- vapply(dates, function(z) as.character(old$parse_pgn_date(z)), character(1), USE.NAMES = FALSE)
stopifnot(identical(reference, chess_map_unique(dates, function(z) as.character(new$parse_pgn_date(z)), character(1))))
elo <- c(dt$WhiteElo, dt$BlackElo, NA_character_, "", "?", " 2500 ")
stopifnot(identical(vapply(elo, old$parse_numeric_elo, numeric(1), USE.NAMES = FALSE),
                    chess_map_unique(elo, new$parse_numeric_elo, numeric(1))))
for (name in c("Event", "StudyName", "Variant", "TimeControl", "BroadcastName")) {
  if (!(name %in% names(dt))) dt[, (name) := NA_character_]
}
before_time <- system.time(reference <- vapply(seq_len(nrow(dt)), function(i)
  old$classify_category_lichess(dt$Event[i], dt$StudyName[i], dt$Variant[i], dt$TimeControl[i]), character(1)))
after_time <- system.time(dt[, optimized := chess_classify_unique(.SD,
  c("Event", "StudyName", "Variant", "TimeControl"), new$classify_category_lichess)])
stopifnot(identical(unname(reference), dt$optimized))
reference <- mapply(old$manual_category_override, dt$Event, dt$StudyName, dt$BroadcastName, USE.NAMES = FALSE)
stopifnot(identical(reference, chess_classify_unique(dt,
  c("Event", "StudyName", "BroadcastName"), new$manual_category_override)))
edge <- data.table(Event = c(NA, "", "Rapid", "Rapid", "Blitz", "Chess960"),
                   StudyName = c(NA, "", NA, NA, "test", ""), Variant = NA_character_, TimeControl = "600+5")
stopifnot(identical(vapply(seq_len(nrow(edge)), function(i) old$classify_category_lichess(
  edge$Event[i], edge$StudyName[i], edge$Variant[i], edge$TimeControl[i]), character(1)),
  chess_classify_unique(edge, c("Event", "StudyName", "Variant", "TimeControl"), new$classify_category_lichess)))
cat(sprintf("PASS: exact date/rating parsing and categories. Category sample: %.3fs -> %.3fs\n",
            before_time[['elapsed']], after_time[['elapsed']]))

# Compare every history field, unrounded state and final table, including resume.
games <- as_tibble(fread("Chess/pipeline_data/Elo/game_history_classical.csv", nrows = 6000L,
  select = c("Date", "Event", "White", "Black", "Result", "WhiteElo", "BlackElo", "WhiteScore", "BlackScore", "GameKey")))
games <- games %>% filter(!chess_is_nn(White), !chess_is_nn(Black))
split_at <- as.integer(nrow(games) %/% 2L)
for (mode in c("linear", "sqrt")) {
  old$OPP_WEIGHT_MODE <- new$OPP_WEIGHT_MODE <- mode
  original <- old$run_elo_checkpoint_category(games, "Classical")
  optimized <- new$run_elo_checkpoint_category(games, "Classical")
  stopifnot(identical(original, optimized))
  resumed <- new$run_elo_checkpoint_category(games[(split_at+1L):nrow(games), ], "Classical",
    new$run_elo_checkpoint_category(games[seq_len(split_at), ], "Classical")$state)
  original_resumed <- old$run_elo_checkpoint_category(games[(split_at+1L):nrow(games), ], "Classical",
    old$run_elo_checkpoint_category(games[seq_len(split_at), ], "Classical")$state)
  stopifnot(identical(original_resumed, resumed), identical(original$final, resumed$final))
  for (field in names(original$state)) {
    a <- original$state[[field]]; b <- resumed$state[[field]]
    stopifnot(identical(a[sort(names(a))], b[sort(names(b))]))
  }
  stopifnot(identical(old$run_elo_checkpoint_category(games[0, ], "Classical", original$state),
                      new$run_elo_checkpoint_category(games[0, ], "Classical", original$state)))
}
cat("PASS: identical Elo histories, exact checkpoint states, final ratings, resumed and empty runs (linear and sqrt).\n")

path <- "Chess/pipeline_data/Elo/game_history_classical.csv"
full <- read_csv(path, show_col_types = FALSE, n_max = 6000L)
projected <- read_csv(path, show_col_types = FALSE, n_max = 6000L,
                      col_select = c("Date", "White", "Black", "Rw_After", "Rb_After"))
stopifnot(identical(as.data.frame(full[names(projected)]), as.data.frame(projected)))
cat("PASS: projected peak input columns identical to full history read.\n")
reference_peaks <- function(gh) {
  bind_rows(gh %>% transmute(Date, Player = White, Rating = Rw_After),
            gh %>% transmute(Date, Player = Black, Rating = Rb_After)) %>%
    group_by(Player) %>% summarise(
      peak_rating = as.integer(round(max(Rating, na.rm = TRUE), 0)),
      peak_date = Date[which.max(Rating)][1], .groups = "drop")
}
projected$Date <- old$parse_history_date(projected$Date)
stopifnot(identical(reference_peaks(projected), chess_peak_table(projected)))
ties <- tibble(Date = as.Date(c("2026-03-01", "2026-02-01", "2026-01-01")),
  White = c("A", "A", "B"), Black = c("B", "B", "A"),
  Rw_After = c(2500.49, 2500.49, 2400), Rb_After = c(2400, 2400, 2500.49))
stopifnot(identical(reference_peaks(ties), chess_peak_table(ties)))
stopifnot(identical(reference_peaks(ties[0, ]), chess_peak_table(ties[0, ])))
cat("PASS: identical peaks and dates, including repeated peaks, cross-colour ties and empty input.\n")
