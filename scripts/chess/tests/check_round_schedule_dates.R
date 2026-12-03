local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 source('scripts/chess/round_schedule_dates.R',local=TRUE)
 stamp<-function(date)as.numeric(as.POSIXct(paste(date,'14:00:00'),tz='UTC'))*1000
 base<-tempfile('schedule_test_');dir.create(file.path(base,'cache'),recursive=TRUE)
 metadata<-list(tour=list(id='TOUR0001'),rounds=list(
  list(id='ROUND001',startsAt=stamp('2026-11-25')),
  list(id='ROUND002',startsAt=stamp('2026-11-27')),
  list(id='ROUND003',startedAt=stamp('2026-11-29'))))
 calls<-0L
 round_fetch<-function(id){calls<<-calls+1L;list(tour=list(id='TOUR0001'))}
 tour_fetch<-function(id){calls<<-calls+1L;metadata}
 cache<-chess_update_round_schedules(c('ROUND001','ROUND002','ROUND003'),base,round_fetch,tour_fetch,pace=function(){})
 stopifnot(calls==2L,cache[round_id=='ROUND003',scheduled_date]=='')
 chess_update_round_schedules(c('ROUND001','ROUND002','ROUND003'),base,round_fetch,tour_fetch,pace=function(){})
 stopifnot(calls==2L)
 failed_base<-tempfile('schedule_failed_');dir.create(file.path(failed_base,'cache'),recursive=TRUE)
 failed_calls<-0L
 failed_fetch<-function(id){failed_calls<<-failed_calls+1L;stop('Mock connection failure')}
 failure<-tryCatch(chess_update_round_schedules(c('ROUND001','ROUND002','ROUND003','ROUND004'),failed_base,failed_fetch,tour_fetch,pace=function(){}),error=function(e)e)
 stopifnot(inherits(failure,'error'),failed_calls==3L)
 # All HTTP requests share a pacer, including round -> tournament requests.
 clock<-0;waits<-numeric()
 pace<-chess_schedule_pacer(now=function()clock,sleep=function(seconds){waits<<-c(waits,seconds);clock<<-clock+seconds})
 pace();clock<-clock+.25;pace();pace()
 stopifnot(identical(waits,c(4.75,5)))
 attr(pace,'rate_limited')();pace()
 attr(pace,'rate_limited')();pace()
 stopifnot(identical(tail(waits,2),c(10,20)))
 limited_base<-tempfile('schedule_429_');dir.create(file.path(limited_base,'cache'),recursive=TRUE)
 limited_calls<-0L
 limited_fetch<-function(id){limited_calls<<-limited_calls+1L;stop('HTTP 429 Too Many Requests')}
 for(i in 1:2)tryCatch(chess_update_round_schedules('ROUND001',limited_base,limited_fetch,tour_fetch,pace=function(){}),error=function(e)NULL)
 stopifnot(limited_calls==1L,file.exists(file.path(limited_base,'cache/schedule_rate_limit_until.rds')))
 urls<-paste0('https://lichess.org/broadcast/test/game-',1:3,'/ROUND00',1:3,'/GAME0001')
 stopifnot(identical(chess_broadcast_round_id(urls),paste0('ROUND00',1:3)),chess_broadcast_round_id('https://example.com/foo/ROUND001')=='')
 g<-data.table(Date=as.Date(rep('2026-11-11',3)),GameURL=urls,White='One',Black='Two',Result='1-0')
 out<-chess_apply_round_schedules(g,base)
 stopifnot(identical(as.character(out$Date),c('2026-11-25','2026-11-27','2026-11-11')),
  identical(out$White,g$White),identical(out$Result,g$Result),is.na(out$ScheduleOriginalDate[3]),
  all(as.character(g$Date)=='2026-11-11'),all(as.character(out$ScheduleOriginalDate[1:2])=='2026-11-11'))
 # A real cached Lichess response: Norway round 7 was scheduled for June 1.
 real<-fromJSON('Chess/pipeline_data/reports/norway_2026_dates/tournament_metadata.json',simplifyVector=FALSE)
 chess_cache_tour_schedule(real,base)
 round7<-Filter(function(r)identical(r$name,'Round 7'),real$rounds)[[1]]
 stopifnot(chess_read_round_schedules(base)[round_id==round7$id,scheduled_date]=='2026-06-01')
 # Both parsed HTTP helpers must remain extractable without starting a calculation.
 parsed<-parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
 def<-Filter(function(e)is.call(e)&&identical(e[[1]],as.name('<-'))&&is.symbol(e[[2]])&&as.character(e[[2]])=='run_chess_calculation',as.list(parsed))[[1]]
 env<-new.env(parent=environment())
 for(e in as.list(body(eval(def[[3]],env)))[-1])if(is.call(e)&&identical(e[[1]],as.name('<-'))&&is.symbol(e[[2]])&&as.character(e[[2]]) %in% c('fetch_broadcast_round_meta','fetch_broadcast_tour_meta'))eval(e,env)
 stopifnot(is.function(env$fetch_broadcast_round_meta),is.function(env$fetch_broadcast_tour_meta))
 cat('PASS: schedule precedence, missing schedules, UTC dates, round identity, two-request tournament lookup, cached resume and real Norway metadata.\n')
})
