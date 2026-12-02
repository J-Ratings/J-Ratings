# One-time preparation for verified FIDE career returns, including pending monthly PGNs.
# Reuses validated history/clock caches; never calculates ratings or exports the website.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite);library(lubridate)})
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/career_gap_policy.R',local=TRUE,encoding='UTF-8')
 execute<-function(){
  started<-proc.time()[['elapsed']]
  if(.Platform$OS.type=='windows'&&!l10n_info()[['UTF-8']]){
   old_locale<-Sys.getlocale('LC_CTYPE');if(!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8')))stop('UTF-8 locale required.')
   on.exit(Sys.setlocale('LC_CTYPE',old_locale),add=TRUE)
  }
  base<-file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  active<-file.path(base,'reference/identity_resolution/active_policy.json')
  prior_policy<-chess_load_identity_policy(base,active)
  if(identical(prior_policy$career_gap_rule$version,'verified_returns_v1')){
   cat('Verified-return preparation already active. Run run_two_pass_rebuild.R.\n');return(invisible(NULL))
  }
  previous<-file.path(base,'rebuilds',prior_policy$rebuild_work)
  previous_receipt<-readRDS(file.path(previous,'preparation_receipt.rds'))
  current<-chess_rebuild_fingerprint(base,active)
  # Old validated sources must be unchanged; additional monthly PGNs are allowed.
  old_sources<-previous_receipt$sources
  now_sources<-current$sources[match(old_sources$file,current$sources$file),,drop=FALSE]
  rownames(old_sources)<-NULL;rownames(now_sources)<-NULL
  if(!identical(old_sources,now_sources))stop('Previously prepared source PGNs changed or disappeared; nothing activated.')
  canonical<-function(x){if(is.null(x))return(NULL);x<-x[order(x$file,method='radix'),,drop=FALSE];rownames(x)<-NULL;x}
  if(!identical(canonical(previous_receipt$imports),canonical(current$imports)))stop('Frozen historical imports changed.')
  alias_path<-file.path(base,'cache/alias_map_cache.csv')
  if(!identical(unname(previous_receipt$caches[alias_path]),unname(current$caches[alias_path])))stop('Alias cache changed; identity preparation must be reviewed.')
  work_name<-paste0('full_two_pass_verified_returns_v1_',substr(prior_policy$policy_id,1,10))
  work<-file.path(base,'rebuilds',work_name);dir.create(work,recursive=TRUE,showWarnings=FALSE)
  if(dir.exists(file.path(work,'top20_start_window_3y_k20_start2450_perf40_v1')))stop('Rating passes already exist here; do not replace their inputs.')
  prepared<-readRDS(file.path(previous,'prepared_games.rds'))
  stopifnot(identical(prepared$identity_policy$id,prior_policy$policy_id))
  ledger_path<-file.path(previous,'identity_cleanup.csv')
  stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger_path))))
  before<-as.data.table(prepared$games);ledger<-fread(ledger_path,encoding='UTF-8')
  # A verified identity is a canonical player with one non-empty approved FIDE ID.
  working_policy<-prior_policy
  working_policy$career_gap_rule<-list(version='verified_returns_v1',years=5L,pools='combined',keep='most games for unverified identities',tie='earliest',anonymous_exempt=TRUE,verified_fide_exempt=TRUE,unverified_returns='hold_for_review')
  verified<-chess_verified_career_names(working_policy)
  cat('Verified FIDE career identities:',length(verified),'\n')
  pending<-setdiff(current$sources$file,previous_receipt$sources$file)
  added<-copy(before[0]);new_holds<-copy(before[0])
  if(length(pending)){
   if(any(!grepl('^lichess_db_broadcast_[0-9]{4}-[0-9]{2}\\.pgn$',pending)))stop('New non-monthly PGN needs separate source validation.')
   months<-sub('^lichess_db_broadcast_([0-9]{4}-[0-9]{2})\\.pgn$','\\1',pending)
   from<-as.Date(paste0(min(months),'-01'));last_month<-as.Date(paste0(max(months),'-01'))
   until<-seq(last_month,by='month',length.out=2L)[2]-1L
   if(from<=max(as.Date(before$Date)))stop('A new source overlaps already prepared dates; separate review required.')
   cat('Preparing new monthly data from',as.character(from),'to',as.character(until),'using existing caches.\n')
   delta_work<-file.path(work,'pending_months');dir.create(delta_work,showWarnings=FALSE)
   delta_path<-file.path(delta_work,'prepared_games.rds');delta_receipt<-file.path(delta_work,'input_receipt.rds')
   if(!file.exists(delta_path)||!file.exists(delta_receipt)||!identical(readRDS(delta_receipt),current)){
    old_options<-options(chess.prepare.start=as.character(from),chess.prepare.end=as.character(until));on.exit(options(old_options),add=TRUE)
    env<-new.env(parent=environment())
    for(e in parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8'))if(is.call(e)&&identical(e[[1]],as.name('<-'))&&is.symbol(e[[2]])&&as.character(e[[2]])=='run_chess_calculation')eval(e,env)
    saveRDS(current,file.path(delta_work,'started_input_receipt.rds'))
    env$run_chess_calculation(prepare_only_dir=delta_work);options(old_options)
    after_prepare<-chess_rebuild_fingerprint(base,active)
    if(!chess_expected_preparation_cache_refresh(current,after_prepare))stop('Source, code, identity or alias inputs changed during preparation. Nothing activated.')
    current<-after_prepare
    saveRDS(current,delta_receipt)
   }
   delta<-readRDS(delta_path);added<-as.data.table(delta$games)
   stopifnot(all(as.Date(added$Date)>=from),all(as.Date(added$Date)<=until))
   known_keys<-unique(c(before$IdentityOriginalGameKey,ledger$IdentityOriginalGameKey))
   added<-added[!IdentityOriginalGameKey %in% known_keys]
   max_id<-max(c(0,before$CleanupInputRow,ledger$CleanupInputRow),na.rm=TRUE)
   added[,CleanupInputRow:=max_id+seq_len(.N)]
   if(any(added$White==added$Black & !chess_is_nn(added$White)))stop('New named self-opponent games require identity review.')
   uncertain<-chess_uncertain_career_returns(added,as.data.table(prepared$career_windows),verified)
   held_rows<-sort(unique(uncertain$row))
   new_holds<-copy(added[held_rows])
   new_holds[,CleanupReason:='Career gap >=5 calendar years: unverified returning identity held for review']
   if(length(held_rows))added<-added[!seq_len(nrow(added)) %in% held_rows]
   prepared$manifest<-delta$manifest
  }
  # Restore only career-gap exclusions. Duplicate, source and other removals stay removed.
  gap_rows<-grepl('^Career gap >=5 calendar years:',ledger$CleanupReason)
  restore<-copy(ledger[gap_rows]);preserved<-copy(ledger[!gap_rows])
  columns<-names(before)
  combined<-rbindlist(list(before,restore[,intersect(columns,names(restore)),with=FALSE],added),use.names=TRUE,fill=TRUE)
  gap<-chess_apply_career_gap_rule(combined,verified_names=verified)
  final<-gap$games
  exclusions<-rbindlist(list(preserved,gap$excluded,new_holds),use.names=TRUE,fill=TRUE)
  stopifnot(nrow(final)+nrow(gap$excluded)==nrow(combined),!anyDuplicated(final$CleanupInputRow),
   !any(final$CleanupInputRow %in% exclusions$CleanupInputRow),!anyDuplicated(exclusions$CleanupInputRow))
  directory<-file.path(work,'validation');dir.create(directory,showWarnings=FALSE)
  restored_kept<-restore[CleanupInputRow %in% final$CleanupInputRow]
  fwrite(restored_kept,file.path(directory,'restored_verified_career_games.csv'))
  fwrite(gap$excluded,file.path(directory,'unverified_separated_career_review.csv'))
  fwrite(new_holds,file.path(directory,'new_unverified_return_review.csv'))
  fwrite(gap$segments,file.path(directory,'career_segments.csv'))
  fwrite(exclusions,file.path(work,'identity_cleanup.csv'))
  draft<-fromJSON(active,simplifyVector=FALSE);draft$rebuild_work<-work_name;draft$career_gap_rule<-working_policy$career_gap_rule
  policy_path<-file.path(work,'identity_policy.json');write_json(draft,policy_path,auto_unbox=TRUE)
  policy<-chess_load_identity_policy(base,policy_path);stopifnot(identical(policy$identities,prior_policy$identities))
  prepared$games<-final;setorder(prepared$games,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  prepared$identity_policy<-list(id=policy$policy_id,checksum=policy$checksum)
  prepared$career_gap_settings<-policy$career_gap_rule;prepared$career_windows<-gap$windows
  prepared$cleanup_policy<-list(version=7L,ledger_md5=unname(tools::md5sum(file.path(work,'identity_cleanup.csv'))))
  prepared$run_start_date<-min(as.Date(final$Date))
  summary<-list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=nrow(before),
   restored_prior_gap_games=nrow(restored_kept),new_month_games_accepted=nrow(added),new_month_games_held=nrow(new_holds),
   unverified_gap_games_held=nrow(gap$excluded),games_after=nrow(final),verified_identities=length(verified),ratings_calculated=FALSE)
  if(!identical(current,chess_rebuild_fingerprint(base,active)))stop('Inputs changed; nothing activated.')
  saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
  saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
  write_json(summary,file.path(directory,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
  if(!file.exists(file.path(work,'previous_active_policy.json')))stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
  stopifnot(file.copy(policy_path,active,overwrite=TRUE))
  print(summary)
  cat(sprintf('VERIFIED CAREER RETURNS PREPARED: %.1f seconds. Ratings and website unchanged.\n',proc.time()[['elapsed']]-started))
  cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
  try(beepr::beep(1),silent=TRUE)
 }
 withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
