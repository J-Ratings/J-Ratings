# Unattended preview: January 2024 through October 2026, inclusive.
local({
 old<-options(chess.schedule.from='2024-01',chess.schedule.to='2026-10',chess.schedule.retry_transient=TRUE,
   chess.schedule.min_elo=2600,chess.schedule.adaptive_pacing=FALSE)
 on.exit(options(old),add=TRUE)
 folder<-file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data/reports/round_schedule_dates')
 dir.create(folder,recursive=TRUE,showWarnings=FALSE)
 log<-file.path(folder,paste0('audit_2024_2026_',format(Sys.time(),'%Y%m%d_%H%M%S'),'.log'))
 sink(log,split=TRUE);on.exit(sink(),add=TRUE)
 cat('Unattended schedule audit: 2024-01 through 2026-10. Log:',log,'\n')
 cat('Only events with a 2600+ player in the PGN are selected. Requests stay 5 seconds apart. Temporary errors retry after 30 seconds; longer server instructions take priority.\n')
 withCallingHandlers(source('scripts/chess/audit_schedule_dates.R',local=TRUE,encoding='UTF-8'),
  error=function(e){cat('AUDIT STOPPED:',conditionMessage(e),'\n');try(beepr::beep('sword'),silent=TRUE)})
})
