# Preview only. Default to the latest broadcast month; fetch once per tournament.
# Historical scope: options(chess.schedule.from='2020-01') before sourcing.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite);library(httr2)})
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/performance_helpers.R',local=TRUE,encoding='UTF-8')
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
  prepared<-file.path(base,'rebuilds',policy$rebuild_work,'prepared_games.rds')
  g<-as.data.table(readRDS(prepared)$games)
  files<-sort(unique(g$SourceFile[grepl('^lichess_db_broadcast_[0-9]{4}-[0-9]{2}\\.pgn$',g$SourceFile)]))
  months<-sub('^lichess_db_broadcast_([0-9]{4}-[0-9]{2})\\.pgn$','\\1',files)
  from<-getOption('chess.schedule.from',max(months))
  to<-getOption('chess.schedule.to',max(months))
  if(!grepl('^[0-9]{4}-(0[1-9]|1[0-2])$',from)||!grepl('^[0-9]{4}-(0[1-9]|1[0-2])$',to)||from>to)stop('Schedule scope must be valid YYYY-MM dates with from <= to.')
  selected<-files[months>=from&months<=to]
  if(!length(selected))stop('No broadcast sources exist in the selected date range.')
  g<-g[SourceFile %in% selected]
  scope_rows<-nrow(g)
  min_rating<-getOption('chess.schedule.min_elo',NULL)
  g<-g[chess_major_schedule_events(g,min_rating)]
  if(!nrow(g))stop('No games remain after the major-event filter.')
  stopifnot('CleanupInputRow' %in% names(g),!anyNA(g$CleanupInputRow),!anyDuplicated(g$CleanupInputRow))
  if(!is.null(min_rating))cat('[MAJOR EVENTS] PGN rating cutoff:',min_rating,';',nrow(g),'of',scope_rows,'games selected. Smaller events skipped.\n')
  cat('Schedule audit from',from,'through',to,':',nrow(g),'games. Ratings/website/preparation remain unchanged.\n')
  ids<-chess_game_round_ids(g,base,restore_source_urls=TRUE)
  # Use the same HTTP helpers as the normal broadcast metadata lookup.
  env<-new.env(parent=environment());env$base_dir<-base
  parsed<-parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
  definition<-Filter(function(e)is.call(e)&&identical(e[[1]],as.name('<-'))&&is.symbol(e[[2]])&&as.character(e[[2]])=='run_chess_calculation',as.list(parsed))[[1]]
  for(e in as.list(body(eval(definition[[3]],env)))[-1]){
   if(is.call(e)&&identical(e[[1]],as.name('<-'))&&is.symbol(e[[2]])&&as.character(e[[2]]) %in% c('fetch_broadcast_round_meta','fetch_broadcast_tour_meta'))eval(e,env)
  }
  fetch_live<-isTRUE(getOption('chess.schedule.fetch',TRUE))
  if(fetch_live){
   schedules<-chess_update_round_schedules(ids,base,env$fetch_broadcast_round_meta,env$fetch_broadcast_tour_meta,
     retry_transient=isTRUE(getOption('chess.schedule.retry_transient',TRUE)))
  }else{
   schedules<-chess_read_round_schedules(base)
   attr(schedules,'unresolved_round_ids')<-setdiff(unique(ids[nzchar(ids)]),schedules$round_id)
   cat('[SCHEDULE] Cache-only audit: no API requests.\n')
  }
  folder<-file.path(base,'reports/round_schedule_dates');dir.create(folder,recursive=TRUE,showWarnings=FALSE)
  after<-chess_apply_round_schedules(g,base,ids,audit_path=file.path(folder,'proposed_date_changes.csv'))
  receipt<-list(policy_checksum=unname(tools::md5sum(active)),prepared_md5=unname(tools::md5sum(prepared)),
    schedule_md5=unname(tools::md5sum(file.path(base,'cache/broadcast_schedule_dates.csv'))),
    source_files=selected,from=from,to=to,selected_input_rows=g$CleanupInputRow,min_pgn_rating=min_rating,
    scope_games=scope_rows,rows=nrow(g),changed=sum(g$Date!=after$Date),rounds=uniqueN(ids[nzchar(ids)]),fetch_live=fetch_live,
    unresolved_rounds=length(attr(schedules,'unresolved_round_ids')),
    games_with_schedule=sum(nzchar(after$ScheduledRoundId)),games_without_round_id=sum(!nzchar(ids)),
    elapsed_seconds=proc.time()[['elapsed']]-started)
  receipt$code<-tools::md5sum(c('scripts/chess/round_schedule_dates.R','scripts/chess/broadcast_dates.R',
    'scripts/chess/performance_helpers.R','scripts/chess/legacy/Chess Ratings - Calculation.R'))
  saveRDS(receipt,file.path(folder,'audit_receipt.rds'))
  fwrite(data.table(round_id=attr(schedules,'unresolved_round_ids')),file.path(folder,'unresolved_rounds.csv'))
  write_json(receipt,file.path(folder,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
  print(receipt[c('rows','changed','rounds','games_with_schedule','games_without_round_id','unresolved_rounds','elapsed_seconds')])
  cat('AUDIT COMPLETE. Report:',file.path(folder,'proposed_date_changes.csv'),'\n')
  cat('Next, to prepare these corrected dates: source("scripts/chess/prepare_schedule_dates.R",encoding="UTF-8")\n')
  if(isTRUE(getOption('chess.notify',TRUE)))try(beepr::beep(1),silent=TRUE)
 }
 execute()
})
