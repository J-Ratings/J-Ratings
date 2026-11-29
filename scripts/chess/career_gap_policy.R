# A dataset exclusion rule, not a claim that a gap proves different people.
chess_fifth_anniversary <- function(dates) {
  dates <- as.Date(dates)
  target <- sprintf('%04d-%s', as.integer(format(dates,'%Y'))+5L, format(dates,'%m-%d'))
  result <- as.Date(target,format='%Y-%m-%d')
  # A February 29 anniversary in a non-leap year falls on February 28.
  bad <- is.na(result) & !is.na(dates)
  if (any(bad)) result[bad] <- as.Date(paste0(substr(target[bad],1,4),'-02-28'),format='%Y-%m-%d')
  result
}

chess_apply_career_gap_rule <- function(games) {
  g <- data.table::as.data.table(games)
  stopifnot(!anyNA(g$Date))
  appearances <- data.table::rbindlist(list(
    g[,.(row=.I,name=White,Date=as.Date(Date))],
    g[,.(row=.I,name=Black,Date=as.Date(Date))]))
  appearances <- unique(appearances,by=c('row','name'))
  appearances <- appearances[!chess_is_nn(name)]
  data.table::setorder(appearances,name,Date,row)
  appearances[, previous := data.table::shift(Date),by=name]
  appearances[, boundary := !is.na(previous) & Date >= chess_fifth_anniversary(previous)]
  appearances[, segment := cumsum(boundary),by=name]
  segments <- appearances[,.(games=.N,first=min(Date),last=max(Date)),by=.(name,segment)]
  data.table::setorderv(segments,c('name','games','first'),c(1L,-1L,1L))
  chosen <- segments[, .SD[1L],by=name]
  segments[,kept:=FALSE]
  segments[chosen,on=.(name,segment),kept:=TRUE]
  removed_sides <- appearances[segments[kept==FALSE],on=.(name,segment),nomatch=0L]
  excluded_rows <- sort(unique(removed_sides$row))
  excluded <- data.table::copy(g[excluded_rows])
  excluded[,CleanupReason:='Career gap >=5 calendar years: outside largest game-count segment across all pools; ties keep earliest']
  ledger <- removed_sides[,.(excluded_players=paste(sort(unique(name)),collapse='; ')),by=row]
  excluded[,GapExcludedPlayers:=ledger$excluded_players[match(excluded_rows,ledger$row)]]
  list(games=g[!seq_len(nrow(g)) %in% excluded_rows],excluded=excluded,
       segments=segments,windows=chosen,affected_players=data.table::uniqueN(removed_sides$name))
}
