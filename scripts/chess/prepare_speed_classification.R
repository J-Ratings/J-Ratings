# Reclassify the existing accepted games, preserving reviewed identities/exclusions.
# No rating calculation or website export. May take >5 minutes on historical PGNs.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite);library(lubridate)})
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/performance_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/broadcast_dates.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/speed_classification.R',local=TRUE,encoding='UTF-8')
 execute<-function(){
  started<-proc.time()[['elapsed']]
  if(.Platform$OS.type=='windows'&&!l10n_info()[['UTF-8']]){
   old<-Sys.getlocale('LC_CTYPE');on.exit(Sys.setlocale('LC_CTYPE',old),add=TRUE)
   if(!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8')))stop('UTF-8 locale required.')
  }
  base<-file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  active<-file.path(base,'reference/identity_resolution/active_policy.json')
  policy<-chess_load_identity_policy(base,active)
  if(identical(policy$speed_classification_version,'per_game_speed_v1')){
   cat('Per-game speed preparation already active. Run run_two_pass_rebuild.R.\n');return(invisible(NULL))
  }
  input<-chess_rebuild_fingerprint(base,active)
  previous<-file.path(base,'rebuilds',policy$rebuild_work)
  receipt<-readRDS(file.path(previous,'preparation_receipt.rds'))
  if(!identical(receipt$sources,input$sources)||!identical(receipt$caches,input$caches)||!identical(receipt$imports,input$imports)||!identical(receipt$identity_policy,input$identity_policy))
   stop('Sources, caches, imports or registry changed since preparation; nothing activated.')
  # Only this reviewed speed implementation and its runner marker changed.
  allowed<-c('scripts/chess/legacy/Chess Ratings - Calculation.R','scripts/chess/two_pass_helpers.R',
             'scripts/chess/run_two_pass_rebuild.R','scripts/chess/speed_classification.R','scripts/chess/speed_classification.py',
             'scripts/chess/prepare_speed_classification.R','scripts/chess/compact_speed_evidence.py')
  shared<-setdiff(union(names(receipt$code),names(input$code)),allowed)
  if(!identical(receipt$code[shared],input$code[shared]))stop('Unrelated preparation code changed.')
  work_name<-paste0('full_two_pass_speed_',substr(policy$policy_id,1,12))
  work<-file.path(base,'rebuilds',work_name)
  if(dir.exists(file.path(work,'top20_start_window_3y_k20_start2450_perf40_v1')))stop('Rating passes exist here; do not replace inputs.')
  dir.create(file.path(work,'validation'),recursive=TRUE,showWarnings=FALSE)
  prepared<-readRDS(file.path(previous,'prepared_games.rds'))
  stopifnot(identical(prepared$identity_policy,list(id=policy$policy_id,checksum=policy$checksum)))
  ledger_path<-file.path(previous,'identity_cleanup.csv')
  stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger_path))))
  before<-as.data.table(prepared$games);changed<-copy(before)
  for(column in c('GameURL','SpeedEvidence','SpeedExcludedReason'))if(!column %in% names(changed))changed[,(column):='']
  if(!'SourceRecord' %in% names(changed))changed[,SourceRecord:=NA_integer_]
  signature<-function(key,w,b)paste(key,as.character(w),as.character(b),sep='\r')
  changed[,RepairKey:=signature(IdentityOriginalGameKey,WhiteElo,BlackElo)]
  reviews<-list();files<-unique(changed$SourceFile)
  source_work<-file.path(work,'source_preparation');dir.create(source_work,showWarnings=FALSE)
  update_columns<-c('Category','Round','SourceRecord','GameURL','SpeedEvidence','SpeedExcludedReason')
  for(i in seq_along(files)){
   filename<-files[i];cat(sprintf('[SPEED PREPARATION %d/%d] %s\n',i,length(files),filename));flush.console()
   cache<-file.path(base,'cache/extracted_pgn_rds_v2',paste0(tools::file_path_sans_ext(filename),'.rds'))
   if(!file.exists(file.path(base,'source',filename))||!file.exists(cache)){
    reviews[[filename]]<-data.table(SourceFile=filename,reason='Frozen supplementary import: existing category retained',games=sum(changed$SourceFile==filename));next
   }
   source_rows<-which(changed$SourceFile==filename)
   checkpoint_path<-file.path(source_work,paste0(digest::digest(filename,algo='sha256'),'.rds'))
   info<-file.info(cache)
   stamp<-list(inputs=input,source=filename,cache_size=info$size,cache_mtime=as.numeric(info$mtime))
   if(file.exists(checkpoint_path)){
    saved<-readRDS(checkpoint_path)
    if(identical(saved$stamp,stamp)&&identical(saved$rows,source_rows)){
     for(column in update_columns)set(changed,i=source_rows,j=column,value=saved$updates[[column]])
     if(!is.null(saved$review))reviews[[filename]]<-saved$review
     cat('[SPEED PREPARATION] Reused completed source.\n');next
    }
   }
   x<-as.data.table(readRDS(cache))
   if(!'StudyName' %in% names(x))x[,StudyName:='']
   x[,StudyName:=ifelse(is.na(StudyName),'',StudyName)]
   x[,White:=chess_normalise_names_vector(White)];x[,Black:=chess_normalise_names_vector(Black)]
   parse_date<-function(z){
    if(is.na(z)||!grepl('^[0-9]{4}\\.',z))return(NA_character_)
    if(grepl('\\?|^[0-9]{4}\\.(00\\.[0-9]{2}|[0-9]{2}\\.00)$',z))return(paste0(substr(z,1,4),'-07-01'))
    as.character(suppressWarnings(as.Date(z,format='%Y.%m.%d')))
   }
   x[,Date:=as.Date(chess_map_unique(DateRaw,parse_date,character(1)))]
   x<-normalise_broadcast_dates(x)
   x[,RawKey:=paste(Date,Event,StudyName,White,Black,trimws(Result),SourceFile,sep='|')]
   x[,WhiteElo:=suppressWarnings(as.numeric(WhiteElo))];x[,BlackElo:=suppressWarnings(as.numeric(BlackElo))]
   x[,RepairKey:=signature(RawKey,WhiteElo,BlackElo)]
   old<-changed[SourceFile==filename];wanted<-unique(old$RepairKey)
   x<-x[RepairKey %in% wanted]
   gc(FALSE)
   if(!nrow(x)){reviews[[filename]]<-data.table(SourceFile=filename,reason='No matching original source headers: existing category retained',games=nrow(old));next}
   fallback<-unique(old[,.(RepairKey,Category)])
   mixed<-fallback$RepairKey[duplicated(fallback$RepairKey)]
   fallback<-fallback[!duplicated(RepairKey)]
   fallback[RepairKey %in% mixed,Category:='Classical']
   x[,Category:=fallback$Category[match(RepairKey,fallback$RepairKey)]]
   x<-chess_apply_speed_classification(x,base,update=TRUE,evidence_only=TRUE)
   # Explicit variant/exclusion evidence takes priority when reusing old preparation.
   protected<-fallback[Category=='Freestyle',RepairKey]
   x[RepairKey %in% protected&!nzchar(SpeedExcludedReason),Category:='Freestyle']
   fresh_counts<-x[,.(fresh=.N),by=RepairKey]
   speed_counts<-unique(x[,.(RepairKey,Category)])[,.(speeds=.N),by=RepairKey]
   fresh_counts[,speeds:=speed_counts$speeds[match(RepairKey,speed_counts$RepairKey)]]
   fresh_counts[,excluded:=RepairKey %in% unique(x[nzchar(SpeedExcludedReason),RepairKey])]
   counts<-merge(old[,.(old=.N),by=RepairKey],fresh_counts,all.x=TRUE,by='RepairKey')
   exact<-counts[!is.na(fresh)&fresh==old,RepairKey]
   # For a partial group removed by earlier cleanup, only unanimous non-exclusion
   # speed evidence is safe; never choose a different round to fill that gap.
   unanimous<-counts[!is.na(fresh)&fresh>old&speeds==1L&!excluded,RepairKey]
   unresolved<-counts[!RepairKey %in% c(exact,unanimous)]
   if(nrow(unresolved))reviews[[filename]]<-unresolved[,.(SourceFile=filename,reason='No unique source match: existing category retained',games=sum(old))]
   global_rows<-which(changed$SourceFile==filename&changed$RepairKey %in% exact)
   oldmap<-data.table(row=global_rows,RepairKey=changed$RepairKey[global_rows])
   # Pair only identical original headers/Elo, using explicit global row indices.
   oldmap[,Occurrence:=data.table::rowid(RepairKey)]
   fresh<-x[RepairKey %in% exact];setorder(fresh,SourceRecord);fresh[,Occurrence:=data.table::rowid(RepairKey)]
   pairs<-fresh[oldmap,on=.(RepairKey,Occurrence)]
   for(column in c('Category','Round','SourceRecord','GameURL','SpeedEvidence','SpeedExcludedReason'))
    set(changed,i=pairs$row,j=column,value=pairs[[column]])
   if(length(unanimous)){
    agreed<-x[RepairKey %in% unanimous][!duplicated(RepairKey),.(RepairKey,Category,SpeedEvidence)]
    rows<-which(changed$SourceFile==filename&changed$RepairKey %in% unanimous)
    for(column in c('Category','SpeedEvidence'))set(changed,i=rows,j=column,value=agreed[[column]][match(changed$RepairKey[rows],agreed$RepairKey)])
   }
   saveRDS(list(stamp=stamp,rows=source_rows,updates=changed[source_rows,..update_columns],
                review=reviews[[filename]]),checkpoint_path,compress=FALSE)
   rm(x,old,fresh,pairs);gc(FALSE)
  }
  protected_columns<-setdiff(names(before),c('Category','Round','GameKey','SourceRecord','GameURL','SpeedEvidence','SpeedExcludedReason'))
  stopifnot(identical(before[,..protected_columns],changed[,..protected_columns]))
  removed<-changed[Category=='Other'];removed[,CleanupReason:=paste0('PGN speed exclusion: ',SpeedExcludedReason)]
  final<-changed[Category!='Other'];final[,RepairKey:=NULL];removed[,RepairKey:=NULL]
  stopifnot(nrow(final)+nrow(removed)==nrow(before),all(unique(c(final$White,final$Black)) %in% policy$identities$canonical_name))
  ledger<-rbindlist(list(fread(ledger_path,encoding='UTF-8'),removed),use.names=TRUE,fill=TRUE)
  fwrite(ledger,file.path(work,'identity_cleanup.csv'))
  fwrite(rbindlist(reviews,fill=TRUE),file.path(work,'validation/source_match_review.csv'))
  differences<-changed$Category!=before$Category
  fwrite(changed[differences],file.path(work,'validation/speed_changes.csv'))
  transitions<-data.table(before=before$Category[differences],after=changed$Category[differences])[,.(games=.N),by=.(before,after)]
  fwrite(transitions,file.path(work,'validation/pool_changes.csv'))
  draft<-fromJSON(active,simplifyVector=FALSE);draft$rebuild_work<-work_name;draft$speed_classification_version<-'per_game_speed_v1'
  target<-file.path(work,'identity_policy.json');write_json(draft,target,auto_unbox=TRUE)
  checked<-chess_load_identity_policy(base,target);stopifnot(identical(checked$identities,policy$identities))
  final[!is.na(SourceRecord),GameKey:=paste0(IdentityOriginalGameKey,'|identity:',policy$policy_id,'|record:',SourceRecord)]
  setorder(final,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  prepared$games<-final;prepared$identity_policy<-list(id=checked$policy_id,checksum=checked$checksum)
  prepared$cleanup_policy$ledger_md5<-unname(tools::md5sum(file.path(work,'identity_cleanup.csv')))
  prepared$speed_classification_version<-'per_game_speed_v1'
  summary<-list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=nrow(before),games_after=nrow(final),categories_changed=sum(differences),explicit_exclusions=nrow(removed),ratings_calculated=FALSE)
  if(!identical(input,chess_rebuild_fingerprint(base,active)))stop('Inputs changed during preparation; nothing activated.')
  saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
  saveRDS(chess_rebuild_fingerprint(base,target),file.path(work,'preparation_receipt.rds'))
  write_json(summary,file.path(work,'validation/summary.json'),auto_unbox=TRUE,pretty=TRUE)
  if(!file.exists(file.path(work,'previous_active_policy.json')))stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
  stopifnot(file.copy(target,active,overwrite=TRUE))
  print(summary);print(transitions)
  cat(sprintf('SPEED PREPARATION COMPLETE: %.1f seconds. Ratings and website unchanged.\n',proc.time()[['elapsed']]-started))
  cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
  if(isTRUE(getOption("chess.notify",TRUE)))try(beepr::beep(1),silent=TRUE)
 }
 withCallingHandlers(execute(),error=function(e)if(isTRUE(getOption('chess.notify',TRUE)))try(beepr::beep('sword'),silent=TRUE))
})
