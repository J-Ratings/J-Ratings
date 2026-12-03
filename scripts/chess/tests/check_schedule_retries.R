local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 source('scripts/chess/round_schedule_dates.R',local=TRUE)
 http_error<-function(status,header=NULL){
  resp<-httr2::response(status_code=status,headers=if(is.null(header))list() else list('retry-after'=header))
  structure(list(message=paste('HTTP',status),call=NULL,status=status,resp=resp),class=c('error','condition'))
 }
 stopifnot(chess_schedule_retry_delay(http_error(429,'120'),1)==120,
  chess_schedule_retry_delay(http_error(429),2)==30,
  chess_schedule_retry_delay(http_error(429),3)==30,
  chess_schedule_retry_delay(http_error(503),1)==30,
  chess_schedule_retry_delay(http_error(503),9)==30,is.na(chess_schedule_retry_delay(http_error(404),1)))
 now<-as.POSIXct('2026-12-03 08:00:00',tz='UTC')
 stopifnot(chess_schedule_retry_delay(http_error(429,'Thu, 03 Dec 2026 08:03:00 GMT'),1,now=now)==180)
 base<-tempfile('schedule_retry_');dir.create(file.path(base,'cache'),recursive=TRUE)
 round_calls<-0L;tour_calls<-0L;waits<-numeric()
 round_fetch<-function(id){round_calls<<-round_calls+1L;if(round_calls==1L)stop(http_error(429,'120'));list(tour=list(id='TOUR0001'))}
 metadata<-list(tour=list(id='TOUR0001'),rounds=list(list(id='ROUND001',startsAt=1795528800000)))
 tour_fetch<-function(id){tour_calls<<-tour_calls+1L;if(tour_calls==1L)stop('Connection timed out');metadata}
 result<-chess_update_round_schedules('ROUND001',base,round_fetch,tour_fetch,pace=function(){},retry_transient=TRUE,
  sleep=function(seconds)waits<<-c(waits,seconds))
 stopifnot(round_calls==2L,tour_calls==2L,identical(waits,c(120,30)),nrow(result)==1L,
  !file.exists(file.path(base,'cache/schedule_rate_limit_until.rds')))
 never<-function(id)stop('Cached request must not run')
 cached<-chess_update_round_schedules('ROUND001',base,never,never,pace=function(){},retry_transient=TRUE)
 stopifnot(nrow(cached)==1L)
 missing_base<-tempfile('schedule_missing_');dir.create(file.path(missing_base,'cache'),recursive=TRUE)
 calls<-0L
 missing<-function(id){calls<<-calls+1L;stop(http_error(404))}
 held<-chess_update_round_schedules(paste0('ROUND00',1:4),missing_base,missing,never,pace=function(){},retry_transient=TRUE,
  sleep=function(seconds)stop('A permanent 404 must not retry'))
 stopifnot(calls==4L,length(attr(held,'unresolved_round_ids'))==4L)
 cat('PASS: fixed 30-second retries, server Retry-After, timeout recovery, cached resume and permanent-error reporting; no real waits or network calls.\n')
})
