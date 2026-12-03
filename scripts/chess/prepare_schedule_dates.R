# Apply a completed schedule audit to a new preparation. Never calculates ratings.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/performance_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/broadcast_dates.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/round_schedule_dates.R',local=TRUE,encoding='UTF-8')
 execute<-function(){
  started<-proc.time()[['elapsed']]
  if(.Platform$OS.type=='windows'&&!l10n_info()[['UTF-8']]){
   old<-Sys.getlocale('LC_CTYPE');on.exit(Sys.setlocale('LC_CTYPE',old),add=TRUE)
   if(!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8')))stop('UTF-8 locale required.')
  }
  base<-file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  active<-file.path(base,'reference/identity_resolution/active_policy.json')
  policy<-chess_load_identity_policy(base,active)
  prior<-file.path(base,'rebuilds',policy$rebuild_work)
  audit<-file.path(base,'reports/round_schedule_dates/audit_receipt.rds')
  if(!file.exists(audit))stop('Run audit_schedule_dates.R first.')
  receipt<-readRDS(audit);prepared_path<-file.path(prior,'prepared_games.rds')
  if(is.null(receipt$code)||!identical(receipt$code,tools::md5sum(names(receipt$code))))stop('Schedule audit code changed; rerun audit_schedule_dates.R.')
  if(!identical(receipt$policy_checksum,unname(tools::md5sum(active)))||
     !identical(receipt$prepared_md5,unname(tools::md5sum(prepared_path)))||
     !identical(receipt$schedule_md5,unname(tools::md5sum(file.path(base,'cache/broadcast_schedule_dates.csv')))))
   stop('The audit inputs changed; rerun audit_schedule_dates.R before activating dates.')
  input<-chess_rebuild_fingerprint(base,active)
  old_inputs<-readRDS(file.path(prior,'preparation_receipt.rds'))
  if(!identical(input$sources,old_inputs$sources)||!identical(input$caches,old_inputs$caches)||!identical(input$imports,old_inputs$imports))stop('Original source/category inputs changed; nothing activated.')
  allowed<-c('scripts/chess/legacy/Chess Ratings - Calculation.R','scripts/chess/two_pass_helpers.R',
    'scripts/chess/run_two_pass_rebuild.R','scripts/chess/round_schedule_dates.R',
    'scripts/chess/audit_schedule_dates.R','scripts/chess/prepare_schedule_dates.R')
  shared<-setdiff(union(names(input$code),names(old_inputs$code)),allowed)
  if(!identical(input$code[shared],old_inputs$code[shared]))stop('Unrelated preparation code changed.')
  prepared<-readRDS(prepared_path);before<-as.data.table(prepared$games)
  idx<-which(before$SourceFile %in% receipt$source_files)
  if(!is.null(receipt$selected_input_rows))idx<-which(before$CleanupInputRow %in% receipt$selected_input_rows)
  if(length(idx)!=receipt$rows)stop('Audited game selection differs from the prepared inputs.')
  ids<-chess_game_round_ids(before[idx],base,restore_source_urls=TRUE)
  work_name<-paste0('full_two_pass_schedules_',substr(digest::digest(receipt,algo='sha256'),1,12))
  work<-file.path(base,'rebuilds',work_name)
  if(dir.exists(file.path(work,'top20_start_window_3y_k20_start2450_perf40_v1')))stop('Rating passes exist here; do not replace their inputs.')
  dir.create(file.path(work,'validation'),recursive=TRUE,showWarnings=FALSE)
  replacement<-chess_apply_round_schedules(before[idx],base,ids,audit_path=file.path(work,'validation/date_changes.csv'))
  if(sum(before$Date[idx]!=replacement$Date)!=receipt$changed)stop('Schedule changes differ from the audited result.')
  final<-copy(before)
  if(!'ScheduleOriginalDate' %in% names(final))final[,ScheduleOriginalDate:=as.Date(NA)]
  if(!'ScheduledRoundId' %in% names(final))final[,ScheduledRoundId:='']
  for(column in c('Date','ScheduleOriginalDate','ScheduledRoundId'))set(final,i=idx,j=column,value=replacement[[column]])
  unchanged<-setdiff(names(before),c('Date','ScheduleOriginalDate','ScheduledRoundId'))
  stopifnot(identical(before[,..unchanged],final[,..unchanged]),nrow(final)==nrow(before))
  ledger_path<-file.path(prior,'identity_cleanup.csv')
  stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger_path))))
  stopifnot(file.copy(ledger_path,file.path(work,'identity_cleanup.csv'),overwrite=TRUE))
  # A fresh work directory prevents reuse of passes ordered by the previous dates.
  changed<-which(final$Date!=before$Date)
  final[changed,GameKey:=paste0(GameKey,'|scheduled:',Date)]
  setorder(final,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  draft<-fromJSON(active,simplifyVector=FALSE);draft$rebuild_work<-work_name;draft$round_schedule_version<-'scheduled_round_dates_v1'
  draft$schedule_source_files<-unique(c(unlist(draft$schedule_source_files),receipt$source_files))
  target<-file.path(work,'identity_policy.json');write_json(draft,target,auto_unbox=TRUE)
  checked<-chess_load_identity_policy(base,target);stopifnot(identical(checked$identities,policy$identities))
  prepared$games<-final;prepared$identity_policy<-list(id=checked$policy_id,checksum=checked$checksum)
  prepared$round_schedule_version<-'scheduled_round_dates_v1'
  appearances<-rbindlist(list(final[,.(name=White,Date=as.Date(Date))],final[,.(name=Black,Date=as.Date(Date))]))
  latest<-appearances[,.(first=min(Date),last=max(Date),games=.N),by=name]
  if(!is.null(prepared$career_windows)){
   windows<-as.data.table(prepared$career_windows)
   for(column in c('first','last','games'))set(windows,j=column,value=latest[[column]][match(windows$name,latest$name)])
   prepared$career_windows<-windows
  }
  summary<-list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=nrow(before),games_after=nrow(final),dates_changed=length(changed),ratings_calculated=FALSE)
  if(!identical(input,chess_rebuild_fingerprint(base,active)))stop('Inputs changed during preparation; nothing activated.')
  saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
  saveRDS(chess_rebuild_fingerprint(base,target),file.path(work,'preparation_receipt.rds'))
  write_json(summary,file.path(work,'validation/summary.json'),auto_unbox=TRUE,pretty=TRUE)
  if(!file.exists(file.path(work,'previous_active_policy.json')))stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
  stopifnot(file.copy(target,active,overwrite=TRUE))
  print(summary)
  cat(sprintf('SCHEDULE PREPARATION COMPLETE: %.1f seconds. Ratings and website unchanged.\n',proc.time()[['elapsed']]-started))
  cat('Next: source("scripts/chess/run_two_pass_rebuild.R",encoding="UTF-8")\n')
  if(isTRUE(getOption('chess.notify',TRUE)))try(beepr::beep(1),silent=TRUE)
 }
 execute()
})
