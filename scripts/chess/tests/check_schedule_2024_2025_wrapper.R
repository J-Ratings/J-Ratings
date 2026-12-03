local({
 script<-normalizePath('scripts/chess/audit_2024_2025_schedules.R',winslash='/')
 repo<-getwd();fixture<-tempfile('audit_scope_');dir.create(fixture)
 folder<-file.path(fixture,'Chess/pipeline_data/reports/round_schedule_dates')
 dir.create(folder,recursive=TRUE)
 writeLines('prior completed audit',file.path(folder,'summary.json'))
 writeLines('prior receipt',file.path(folder,'audit_receipt.rds'))
 env<-new.env(parent=environment());seen<-NULL
 env$source<-function(file,...){
  stopifnot(identical(file,'scripts/chess/audit_schedule_dates.R'))
  seen<<-list(from=getOption('chess.schedule.from'),to=getOption('chess.schedule.to'),
    cutoff=getOption('chess.schedule.min_elo'),retry=getOption('chess.schedule.retry_transient'))
 }
 previous<-options()[c('chess.schedule.from','chess.schedule.to','chess.schedule.min_elo')]
 setwd(fixture);on.exit(setwd(repo),add=TRUE)
 base::source(script,local=env)
 stopifnot(identical(seen,list(from='2024-01',to='2025-12',cutoff=2600,retry=TRUE)),
   identical(options()[c('chess.schedule.from','chess.schedule.to','chess.schedule.min_elo')],previous))
 archives<-list.dirs(folder,recursive=FALSE,full.names=TRUE)
 stopifnot(length(archives)==1L,
   identical(readLines(file.path(archives,'summary.json')),'prior completed audit'),
   identical(readLines(file.path(folder,'summary.json')),'prior completed audit'))
 cat('PASS: January 2024–December 2025 only, 2600+ filter, retry mode, prior-report archive and option restoration. No API requests.\n')
})
