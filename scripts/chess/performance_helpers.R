# Pure helpers: reuse identical inputs without changing parsing/classification rules.
chess_normalise_names_vector <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stringr::str_replace_all(x, "\\u00A0", " ")
  x <- stringr::str_squish(stringr::str_trim(x))
  x <- stringr::str_replace_all(x, "\\s*,\\s*", ", ")
  x <- stringr::str_replace_all(x, "\\s*\\.\\s*", ".")
  x <- stringr::str_replace_all(x, "\\s*'\\s*", "'")
  stringr::str_replace_all(x, "[\\.,;:]+$", "")
}

chess_map_unique <- function(x, fun, prototype) {
  values <- unique(x)
  mapped <- vapply(values, fun, prototype, USE.NAMES = FALSE)
  mapped[match(x, values)]
}

chess_classify_unique <- function(dt, columns, classifier) {
  groups <- unique(dt[, columns, with = FALSE])
  if (!nrow(groups)) return(character())
  inputs <- lapply(columns, function(column) groups[[column]])
  groups[, chess_classification_value := vapply(seq_len(.N), function(i) {
    do.call(classifier, lapply(inputs, `[[`, i))
  }, character(1))]
  groups[dt, on = columns, chess_classification_value]
}

chess_peak_table <- function(gh) {
  # Keep the first maximum for each colour, then resolve White before Black,
  # matching the original bind_rows(all White games, all Black games) tie rule.
  white <- gh %>% group_by(White) %>% summarise(
    Date = Date[which.max(Rw_After)][1],
    Rating = max(Rw_After, na.rm = TRUE), .groups = "drop"
  ) %>% rename(Player = White)
  black <- gh %>% group_by(Black) %>% summarise(
    Date = Date[which.max(Rb_After)][1],
    Rating = max(Rb_After, na.rm = TRUE), .groups = "drop"
  ) %>% rename(Player = Black)
  bind_rows(white, black) %>% group_by(Player) %>% summarise(
    peak_rating = as.integer(round(max(Rating, na.rm = TRUE), 0)),
    peak_date = Date[which.max(Rating)][1], .groups = "drop"
  )
}

# Monthly broadcast files are authoritative for archive-month selection. Ajedrez
# is already explicitly excluded from 2020 onward by the main import policy.
chess_source_overlaps_window <- function(files,from,to) {
  names<-basename(files)
  monthly<-grepl('^lichess_db_broadcast_[0-9]{4}-[0-9]{2}\\.(pgn|rds)$',names)
  keep<-rep(TRUE,length(files))
  month<-sub('^lichess_db_broadcast_([0-9]{4}-[0-9]{2})\\.(pgn|rds)$','\\1',names)
  keep[monthly]<-month[monthly]>=format(as.Date(from),'%Y-%m') & month[monthly]<=format(as.Date(to),'%Y-%m')
  if(as.Date(from)>=as.Date('2020-01-01'))keep[grepl('ajedrez',names,ignore.case=TRUE)]<-FALSE
  keep
}
