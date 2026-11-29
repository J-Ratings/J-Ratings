# Anonymous placeholders are fixed model opponents, not one historical person.
chess_excluded_players <- c('Eichborn, Louis')
chess_is_excluded_player <- function(name) {
  key <- tolower(gsub('[^[:alpha:]]','',name))
  !is.na(key) & key %in% c('eichbornlouis','louiseichborn')
}

chess_is_nn <- function(name) {
  base <- sub("\\s*\\((wh|bl)\\)\\s*$", "", name, ignore.case = TRUE, perl = TRUE)
  !is.na(base) & toupper(gsub("[[:space:].]", "", base)) == "NN"
}

chess_listing_minimum <- function(last_game) {
  ifelse(!is.na(last_game) & as.Date(last_game) < as.Date("1950-01-01"), 10L, 50L)
}
