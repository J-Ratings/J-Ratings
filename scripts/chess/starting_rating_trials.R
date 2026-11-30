# Alternative starting maps only. The existing Elo engine is unchanged.
chess_trial_starts <- function(baseline,evidence,reference,prior_games=25L) {
  audit <- data.table::copy(data.table::as.data.table(baseline))
  reference <- data.table::copy(data.table::as.data.table(reference))
  data.table::setorder(reference,month)
  reference[,trailing:=data.table::shift(data.table::frollmean(top_100_mean,12L,align='right'))]
  anchor <- reference[month=='1920-01',trailing]
  if (length(anchor)!=1L || !is.finite(anchor)) stop('Missing 12-month reference at January 1920.')
  audit[,debut_month:=format(as.Date(first_recorded_game),'%Y-%m')]
  audit[,top100_reference:=reference$trailing[match(debut_month,reference$month)]]
  audit[,top100_start:=performance_rating]
  audit[start_basis=='2500_fallback' & debut_month>='1920-01' & is.finite(top100_reference),
    top100_start:=pmax(0,pmin(6000,performance_rating-(top100_reference-anchor)))]
  evidence <- data.table::as.data.table(evidence)
  eligible <- audit[start_basis=='2500_fallback',name]
  estimates <- evidence[name %in% eligible,.(early_games=.N,
    blended_start=chess_performance_rating(c(opponent_rating,rep(2500,prior_games)),
      c(score,rep(.5,prior_games)))),by=name]
  audit[,early_results_start:=performance_rating]
  index <- match(audit$name,estimates$name)
  audit[,early_games:=data.table::fifelse(is.na(index),0L,estimates$early_games[index])]
  audit[!is.na(index),early_results_start:=estimates$blended_start[index[!is.na(index)]]]
  protected <- audit$start_basis!='2500_fallback'
  stopifnot(all(audit$top100_start[protected]==audit$performance_rating[protected]),
    all(audit$early_results_start[protected]==audit$performance_rating[protected]))
  list(audit=audit,anchor=anchor,prior_games=prior_games)
}

chess_trial_history_summary <- function(history,eligible) {
  h <- data.table::as.data.table(history)
  points <- data.table::rbindlist(list(
    h[White %in% eligible,.(name=White,date=as.Date(Date),seq=Seq,rating=round(Rw_After))],
    h[Black %in% eligible,.(name=Black,date=as.Date(Date),seq=Seq,rating=round(Rb_After))]))
  data.table::setorder(points,name,date,seq)
  points[,month:=format(date,'%Y-%m')]
  list(updates=points[, .SD[.N],by=.(name,month)],
    peaks=points[,.(peak=max(rating),peak_date=min(date[rating==max(rating)])),by=name])
}
