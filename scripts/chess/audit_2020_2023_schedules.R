# Unattended preview: January 2020 through December 2023, inclusive.
local({
 old<-options(chess.schedule.from='2020-01',chess.schedule.to='2023-12',chess.schedule.retry_transient=TRUE,
   chess.schedule.min_elo=2600,chess.schedule.adaptive_pacing=FALSE,chess.schedule.request_interval=2.5)
 on.exit(options(old),add=TRUE)
 folder<-file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data/reports/round_schedule_dates')
 dir.create(folder,recursive=TRUE,showWarnings=FALSE)
 # Preserve the completed audit report before the next audit writes its outputs.
 reports<-c('audit_receipt.rds','summary.json','proposed_date_changes.csv','unresolved_rounds.csv')
 existing<-reports[file.exists(file.path(folder,reports))]
 if(length(existing)){
  archive<-file.path(folder,paste0('archive_before_2020_2023_',format(Sys.time(),'%Y%m%d_%H%M%S')))
  dir.create(archive,recursive=TRUE,showWarnings=FALSE)
  if(!all(file.copy(file.path(folder,existing),file.path(archive,existing),overwrite=TRUE)))stop('Could not archive the previous audit report.')
  cat('Previous audit report preserved:',archive,'\n')
 }

 log<-file.path(folder,paste0('audit_2020_2023_',format(Sys.time(),'%Y%m%d_%H%M%S'),'.log'))
 sink(log,split=TRUE);on.exit(sink(),add=TRUE)
 cat('Unattended schedule audit: 2020-01 through 2023-12. Log:',log,'\n')
 cat('Only events with a 2600+ player in the PGN are selected. Requests stay 2.5 seconds apart. Temporary errors retry after 30 seconds; longer server instructions take priority.\n')
 withCallingHandlers(source('scripts/chess/audit_schedule_dates.R',local=TRUE,encoding='UTF-8'),
  error=function(e){cat('AUDIT STOPPED:',conditionMessage(e),'\n');try(beepr::beep('sword'),silent=TRUE)})
})
