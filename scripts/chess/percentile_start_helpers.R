chess_percentile_starts <- function(starts,reference) {
 audit <- data.table::copy(data.table::as.data.table(starts))
 audit[,debut_month:=format(as.Date(first_recorded_game),'%Y-%m')]
 index <- match(audit$debut_month,reference$month)
 audit[,`:=`(reference_mean=reference$prior_12_month_mean[index],reference_sd=reference$prior_12_month_sd[index])]
 audit[,new_start:=performance_rating]
 usable <- is.finite(audit$reference_mean) & is.finite(audit$reference_sd) & audit$reference_sd>0 & !chess_is_nn(audit$name)
 audit[,reference_status:=ifelse(usable,'available','unavailable')]
 target <- 2500+100*(audit$performance_rating-audit$reference_mean)/audit$reference_sd
 invalid <- usable & (target<0 | target>6000)
 audit[invalid,reference_status:='out_of_bounds_unchanged']
 audit[usable & !invalid,new_start:=target[usable & !invalid]]
 audit[,clipped:=FALSE]
 stopifnot(all(is.finite(audit$new_start)))
 audit
}
