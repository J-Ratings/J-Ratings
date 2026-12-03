local({
 script<-normalizePath('scripts/chess/finish_schedule_update.R',winslash='/')
 expected<-c('scripts/chess/audit_cached_2020_2026_schedules.R','scripts/chess/prepare_schedule_dates.R','scripts/chess/run_two_pass_rebuild.R')
 calls<-character();env<-new.env(parent=environment())
 env$source<-function(file,...)calls<<-c(calls,file)
 base::source(script,local=env)
 stopifnot(identical(calls,expected))
 calls<-character()
 env$source<-function(file,...){calls<<-c(calls,file);if(length(calls)==2L)stop('Simulated preparation failure')}
 failure<-tryCatch(base::source(script,local=env),error=function(e)e)
 stopifnot(inherits(failure,'error'),identical(calls,expected[1:2]))
 text<-paste(readLines('scripts/chess/audit_cached_2020_2026_schedules.R'),collapse=' ')
 invisible(parse(text=text))
 stopifnot(grepl("chess.schedule.from='2020-01'",text,fixed=TRUE),
   grepl("chess.schedule.to='2026-10'",text,fixed=TRUE),grepl('chess.schedule.fetch=FALSE',text,fixed=TRUE))
 cat('PASS: cached full-range audit, preparation and rebuild order; failures stop later stages. No actual rebuild, API or Git calls.\n')
})
