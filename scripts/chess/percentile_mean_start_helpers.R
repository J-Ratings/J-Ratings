# Shift starts only; preserve original Elo differences within a debut reference.
chess_percentile_starts <- function(starts,reference) {
 audit <- data.table::copy(data.table::as.data.table(starts))
 audit[,debut_month:=format(as.Date(first_recorded_game),'%Y-%m')]
 index <- match(audit$debut_month,reference$month)
 audit[,reference_mean:=reference$prior_12_month_mean[index]]
 audit[,new_start:=performance_rating]
 usable <- is.finite(audit$reference_mean) & !chess_is_nn(audit$name)
 audit[,reference_status:=ifelse(usable,'available','unavailable')]
 target <- audit$performance_rating-audit$reference_mean+2500
 invalid <- usable & (target<0 | target>6000)
 audit[invalid,reference_status:='out_of_bounds_unchanged']
 audit[usable & !invalid,new_start:=target[usable & !invalid]]
 audit[,clipped:=FALSE]
 stopifnot(all(is.finite(audit$new_start)))
 audit
}
