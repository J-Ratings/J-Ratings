# Scheduled round dates only. Missing schedules retain the existing PGN date.
chess_broadcast_round_id <- function(url) {
 url<-as.character(url);url[is.na(url)]<-''
 pattern<-'^https?://(?:www\\.)?lichess\\.org/broadcast/[^/]+/[^/]+/([A-Za-z0-9]{8,12})(?:/[^/?#]+)?/?(?:[?#].*)?$'
 out<-rep('',length(url));valid<-grepl(pattern,url,perl=TRUE)
 out[valid]<-sub(pattern,'\\1',url[valid],perl=TRUE);out
}

chess_scheduled_date <- function(value) {
 if(is.null(value)||length(value)!=1L||is.na(value))return('')
 # Lichess startsAt is Unix milliseconds. Do not substitute startedAt or
 # finishedAt: those timestamps do not describe the scheduled round date.
 seconds<-suppressWarnings(as.numeric(value))/1000
 if(!is.finite(seconds)||seconds<0||seconds>7258118400)return('')
 format(as.POSIXct(seconds,origin='1970-01-01',tz='UTC'),'%Y-%m-%d',tz='UTC')
}

chess_cache_tour_schedule <- function(metadata,base) {
 id<-metadata$tour$id
 if(is.null(id)||length(id)!=1L||!grepl('^[A-Za-z0-9]{8,12}$',id))return(invisible(NULL))
 rounds<-metadata$rounds
 if(is.null(rounds))return(invisible(NULL))
 if(is.data.frame(rounds))rounds<-lapply(seq_len(nrow(rounds)),function(i)as.list(rounds[i,,drop=FALSE]))
 if(!length(rounds))return(invisible(NULL))
 rows<-data.table::rbindlist(lapply(rounds,function(r){
  if(is.null(r$id)||!grepl('^[A-Za-z0-9]{8,12}$',r$id))return(NULL)
  date<-chess_scheduled_date(r$startsAt)
  data.table::data.table(round_id=as.character(r$id),tour_id=id,scheduled_date=date,
    status=if(nzchar(date))'scheduled' else 'no_schedule',checked_at=format(Sys.time(),tz='UTC',usetz=TRUE))
 }))
 if(!nrow(rows))return(invisible(NULL))
 distinct<-unique(rows[,.(round_id,scheduled_date)])
 if(anyDuplicated(distinct$round_id))stop('Conflicting schedules for a round; nothing cached.')
 rows<-rows[!duplicated(round_id)]
 path<-file.path(base,'cache/broadcast_schedule_dates.csv')
 prior<-if(file.exists(path))data.table::fread(path,colClasses='character',na.strings=NULL) else rows[0]
 out<-data.table::rbindlist(list(prior[!round_id %in% rows$round_id],rows),use.names=TRUE)
 folder<-file.path(base,'cache/broadcast_schedule_responses');dir.create(folder,recursive=TRUE,showWarnings=FALSE)
 jsonlite::write_json(metadata,file.path(folder,paste0(id,'.json')),auto_unbox=TRUE,null='null')
 temp<-paste0(path,'.part');data.table::fwrite(out,temp)
 if(!file.copy(temp,path,overwrite=TRUE))stop('Could not save the round schedule cache.')
 unlink(temp)
 invisible(rows)
}

chess_read_round_schedules <- function(base) {
 path<-file.path(base,'cache/broadcast_schedule_dates.csv')
 if(!file.exists(path))return(data.table::data.table(round_id=character(),tour_id=character(),scheduled_date=character(),status=character(),checked_at=character()))
 x<-data.table::fread(path,colClasses='character',na.strings=NULL)
 if(anyDuplicated(x$round_id))stop('Duplicate round IDs in schedule cache.')
 x
}

chess_schedule_pacer <- function(interval=5,now=function()proc.time()[['elapsed']],sleep=Sys.sleep) {
 last<--Inf
 pace<-function(){
  remaining<-interval-(now()-last)
  if(is.finite(remaining)&&remaining>0)sleep(remaining)
  last<<-now()
 }
 attr(pace,'rate_limited')<-function(){
  interval<<-min(30,interval*2)
  cat('[SCHEDULE] Slowing remaining requests to at least',interval,'seconds apart.\n')
 }
 pace
}

chess_schedule_retry_delay <- function(error,attempt,now=Sys.time()) {
 message<-conditionMessage(error)
 status<-error$status
 if(is.null(status)){
  hit<-regmatches(message,regexpr('\\b[45][0-9]{2}\\b',message,perl=TRUE))
  status<-if(length(hit)&&nzchar(hit))as.integer(hit) else NA_integer_
 }
 transient<-(!is.na(status)&&status %in% c(408L,425L,429L,500L,502L,503L,504L)) ||
   (is.na(status)&&grepl('connect|timeout|timed out|resolve host|network|temporar|connection reset',message,ignore.case=TRUE))
 if(!transient)return(NA_real_)
 delay<-30
 if(!is.null(error$resp)){
  header<-tryCatch(httr2::resp_header(error$resp,'retry-after'),error=function(e)NULL)
  if(!is.null(header)){
   seconds<-suppressWarnings(as.numeric(header))
   if(!is.finite(seconds))seconds<-as.numeric(difftime(suppressWarnings(as.POSIXct(header,format='%a, %d %b %Y %H:%M:%S',tz='UTC')),now,units='secs'))
   if(is.finite(seconds))delay<-max(delay,seconds)
  }
 }
 delay
}

# Backfill selection uses the original published PGN ratings, not J-Ratings.
# Keep every game of a qualifying named event within its monthly source.
chess_major_schedule_events <- function(games,min_rating=NULL) {
 g<-data.table::as.data.table(games)
 if(is.null(min_rating))return(rep(TRUE,nrow(g)))
 if(length(min_rating)!=1L||!is.finite(min_rating)||min_rating<1000||min_rating>3500)stop('Invalid major-event PGN rating cutoff.')
 keys<-paste(g$SourceFile,g$Event,sep='\r')
 ratings<-pmax(suppressWarnings(as.numeric(g$WhiteElo)),suppressWarnings(as.numeric(g$BlackElo)),na.rm=TRUE)
 major<-unique(keys[is.finite(ratings)&ratings>=min_rating])
 keys %in% major
}

chess_schedule_request <- function(fetch,retry=FALSE,sleep=Sys.sleep,cooldown=NULL,on_rate_limit=NULL) {
 attempt<-0L
 repeat {
  result<-tryCatch(fetch(),error=function(e)e)
  if(!inherits(result,'error')){
   if(!is.null(cooldown)&&file.exists(cooldown))unlink(cooldown)
   return(result)
  }
  attempt<-attempt+1L
  delay<-chess_schedule_retry_delay(result,attempt)
  if(!retry||is.na(delay))stop(result)
  if(grepl('429|rate.limit',conditionMessage(result),ignore.case=TRUE)&&is.function(on_rate_limit))on_rate_limit()
  if(!is.null(cooldown))saveRDS(Sys.time()+delay,cooldown)
  cat(sprintf('[SCHEDULE RETRY] %s Waiting %.0f seconds before retry %d.\n',conditionMessage(result),delay,attempt));flush.console()
  sleep(delay)
 }
}

chess_update_round_schedules <- function(ids,base,fetch_round,fetch_tour,
 pace=chess_schedule_pacer(interval=getOption('chess.schedule.request_interval',5)),
 retry_transient=FALSE,sleep=Sys.sleep) {
 ids<-unique(ids[nzchar(ids)])
 known<-chess_read_round_schedules(base)
 cooldown<-file.path(base,'cache/schedule_rate_limit_until.rds')
 if(file.exists(cooldown)){
  remaining<-ceiling(as.numeric(difftime(readRDS(cooldown),Sys.time(),units='secs')))
  if(is.finite(remaining)&&remaining>0){
   if(!retry_transient)stop('Lichess schedule lookup is cooling down. Wait ',remaining,' seconds, then rerun; completed lookups are cached.')
   cat('[SCHEDULE] Resuming after saved cooldown:',remaining,'seconds.\n');flush.console();sleep(remaining)
  }
  unlink(cooldown)
 }
 tc_path<-file.path(base,'cache/broadcast_tc_cache.csv')
 tc<-if(file.exists(tc_path))data.table::fread(tc_path,colClasses='character',na.strings=NULL) else data.table::data.table(round_id=character(),tour_id=character())
 attempted<-character();failed<-character();requests<-0L;consecutive_failures<-0L
 fetch<-function(fun,id)chess_schedule_request(function(){pace();requests<<-requests+1L;fun(id)},
   retry=retry_transient,sleep=sleep,cooldown=cooldown,
   on_rate_limit=if(isTRUE(getOption('chess.schedule.adaptive_pacing',TRUE)))attr(pace,'rate_limited') else NULL)
 repeat {
  need<-setdiff(ids,c(known$round_id,attempted))
  if(!length(need))break
  rid<-need[1];attempted<-c(attempted,rid)
  tour<-tc$tour_id[match(rid,tc$round_id)]
  cat('[SCHEDULE]',length(need),'rounds still unchecked; fetching',rid,'\n');flush.console()
  result<-tryCatch({
   if(length(tour)&&!is.na(tour)&&grepl('^[A-Za-z0-9]{8,12}$',tour)){
    fetch(fetch_tour,tour)
   }else{
    round<-fetch(fetch_round,rid)
    tour<-round$tour$id
    if(is.null(tour)||!grepl('^[A-Za-z0-9]{8,12}$',tour))stop('Round has no tournament ID.')
    fetch(fetch_tour,tour)
   }
  },error=function(e)e)
  if(inherits(result,'error')){
   consecutive_failures<-consecutive_failures+1L
   failed<-c(failed,rid)
   cat('[SCHEDULE] Lookup failed; existing date retained:',conditionMessage(result),'\n')
   if(grepl('429|rate.limit',conditionMessage(result),ignore.case=TRUE)){
    saveRDS(Sys.time()+120,cooldown)
    stop('Lichess rate limit: wait at least two minutes, then rerun. Completed schedules remain cached.')
   }
   if(consecutive_failures>=3L&&!retry_transient)stop('Three consecutive Lichess schedule lookups failed. Stop here; cached schedules are retained. Check the connection before rerunning.')
  }else{
   consecutive_failures<-0L
   chess_cache_tour_schedule(result,base)
  }
  known<-chess_read_round_schedules(base)
  # One fetched tournament normally resolves many round IDs at once.
  if(length(tour)&&!is.na(tour)&&nzchar(tour))attempted<-unique(c(attempted,tc[tour_id==tour,round_id]))
 }
 cat('[SCHEDULE]',requests,'API requests;',length(failed),'failed lookups.\n')
 attr(known,'unresolved_round_ids')<-setdiff(ids,known$round_id)
 known
}

chess_game_round_ids <- function(games,base,restore_source_urls=FALSE) {
 g<-data.table::as.data.table(games);ids<-rep('',nrow(g))
 for(column in intersect(c('GameURL','BroadcastURL'),names(g))){
  found<-chess_broadcast_round_id(g[[column]])
  use<-!nzchar(ids)&nzchar(found);ids[use]<-found[use]
 }
 if(!restore_source_urls)return(ids)
 # Reviewed preparation retains original header keys even after name merges.
 files<-unique(g$SourceFile[!nzchar(ids)&grepl('^lichess_db_broadcast_',g$SourceFile)])
 for(filename in files){
  path<-file.path(base,'cache/per_game_speed',paste0(tools::file_path_sans_ext(filename),'.csv'))
  if(!file.exists(path))next
  columns<-c('SourceRecord','BroadcastURL','GameURL','Event','StudyName','DateRaw','White','Black','Result')
  e<-data.table::fread(path,select=columns,colClasses='character',na.strings=NULL)
  e[,RoundId:=chess_broadcast_round_id(BroadcastURL)]
  idx<-which(g$SourceFile==filename&!nzchar(ids))
  if('SourceRecord' %in% names(g)){
   record<-match(as.character(g$SourceRecord[idx]),e$SourceRecord)
   found<-e$RoundId[record];use<-which(!is.na(found)&nzchar(found))
   ids[idx[use]]<-found[use]
  }
  idx<-which(g$SourceFile==filename&!nzchar(ids))
  if(!length(idx)||!'IdentityOriginalGameKey' %in% names(g))next
  parse_date<-function(x){
   if(is.na(x)||!grepl('^[0-9]{4}\\.',x))return(NA_character_)
   if(grepl('\\?|^[0-9]{4}\\.(00\\.[0-9]{2}|[0-9]{2}\\.00)$',x))return(paste0(substr(x,1,4),'-07-01'))
   as.character(suppressWarnings(as.Date(x,format='%Y.%m.%d')))
  }
  e[,Date:=as.Date(chess_map_unique(DateRaw,parse_date,character(1)))]
  e[,SourceFile:=filename]
  e[,White:=chess_normalise_names_vector(White)];e[,Black:=chess_normalise_names_vector(Black)]
  e<-normalise_broadcast_dates(e)
  e[,Key:=paste(Date,Event,StudyName,White,Black,Result,SourceFile,sep='|')]
  pairs<-unique(e[,.(Key,RoundId)])
  ambiguous<-pairs$Key[duplicated(pairs$Key)]
  pairs<-pairs[!duplicated(Key)&!Key %in% ambiguous]
  found<-pairs$RoundId[match(g$IdentityOriginalGameKey[idx],pairs$Key)]
  use<-which(!is.na(found)&nzchar(found));ids[idx[use]]<-found[use]
 }
 ids
}

chess_apply_round_schedules <- function(games,base,round_ids=NULL,audit_path=NULL) {
 g<-data.table::copy(data.table::as.data.table(games))
 if(is.null(round_ids))round_ids<-chess_game_round_ids(g,base)
 stopifnot(length(round_ids)==nrow(g))
 cache<-chess_read_round_schedules(base)
 dates<-as.Date(cache$scheduled_date[match(round_ids,cache$round_id)],format='%Y-%m-%d')
 original<-data.table::copy(as.Date(g$Date));use<-which(!is.na(dates))
 if(!'ScheduleOriginalDate' %in% names(g))g[,ScheduleOriginalDate:=as.Date(NA)]
 if(!'ScheduledRoundId' %in% names(g))g[,ScheduledRoundId:='']
 if(length(use)){
  data.table::set(g,i=use,j='ScheduleOriginalDate',value=original[use])
  data.table::set(g,i=use,j='ScheduledRoundId',value=round_ids[use])
  data.table::set(g,i=use,j='Date',value=dates[use])
 }
 changed<-which(!is.na(dates)&original!=dates)
 if(!is.null(audit_path)){
  report<-data.table::copy(g[changed]);report[,PreviousDate:=original[changed]]
  dir.create(dirname(audit_path),recursive=TRUE,showWarnings=FALSE);data.table::fwrite(report,audit_path)
 }
 cat('[SCHEDULE]',length(use),'games have scheduled dates;',length(changed),'dates changed.\n')
 g
}
