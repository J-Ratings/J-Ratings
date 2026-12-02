# Vectorized consensus: repeated contexts must agree on each evidence field.
chess_speed_lookup <- function(e) {
 columns<-c('TimeControlCategory','ClockCategory','ExcludedReason','GameURL','Round')
 # Work directly on unique rows; never execute an R function per game group.
 lookup<-e[!duplicated(MatchKey),c('MatchKey','SourceRecord',columns),with=FALSE]
 repeated<-e$MatchKey[duplicated(e$MatchKey)]
 lookup[MatchKey %in% repeated,SourceRecord:=NA_integer_]
 for(column in columns){
  pairs<-unique(e[,c('MatchKey',column),with=FALSE])
  conflicts<-pairs$MatchKey[duplicated(pairs$MatchKey)]
  if(length(conflicts))data.table::set(lookup,i=which(lookup$MatchKey %in% conflicts),j=column,value='')
 }
 lookup
}

# One speed decision: PGN time control, opening clocks, existing broadcast/text fallback.
# Exclusions and freestyle remain separate from speed.
chess_apply_speed_classification <- function(games,base,update=TRUE,audit_path=NULL,evidence_only=FALSE) {
 g<-data.table::copy(data.table::as.data.table(games))
 evidence<-list()
 for(filename in unique(g$SourceFile)) {
  if(update){
   status<-system2('python',c(shQuote('scripts/chess/speed_classification.py'),'--source',shQuote(filename)))
   if(status!=0L)stop('Per-game speed scan failed: ',filename)
  }
  path<-file.path(base,'cache/per_game_speed',paste0(tools::file_path_sans_ext(filename),'.csv'))
  if(evidence_only){
   status<-system2('python',c(shQuote('scripts/chess/compact_speed_evidence.py'),shQuote(path)))
   if(status!=0L)stop('Cached speed evidence indexing failed: ',filename)
   path<-sub('\\.csv$','.speed.csv',path)
  }
  # "NA" can be a literal PGN header/name, rather than a missing R value.
  e<-data.table::fread(path,colClasses='character',encoding='UTF-8',na.strings=NULL)
  e[,SourceFile:=filename];e[,SourceRecord:=as.integer(SourceRecord)]
  evidence[[filename]]<-e
 }
 e<-data.table::rbindlist(evidence)
 if(!any(nzchar(e$TimeControlCategory)|nzchar(e$ClockCategory)|nzchar(e$ExcludedReason))){
  # Most historical PGNs have neither time controls nor clock annotations.
  # There is no speed evidence to match: retain their existing classifications.
  if(!'SourceRecord' %in% names(g))g[,SourceRecord:=NA_integer_]
  if(!'GameURL' %in% names(g))g[,GameURL:='']
  if(!'Round' %in% names(g))g[,Round:='']
  g[,SpeedEvidence:='broadcast/text fallback'];g[,SpeedExcludedReason:='']
  cat('[SPEED] No time-control/clock/exclusion evidence; existing categories retained.\n')
  return(g)
 }
 if(anyDuplicated(e[,.(SourceFile,SourceRecord)]))stop('Duplicate source-record speed evidence.')
 if(evidence_only)e<-e[nzchar(TimeControlCategory)|nzchar(ClockCategory)|nzchar(ExcludedReason)]
 # Prefer the round's broadcast URL plus original game headers. Old tag caches
 # omit some empty PGN records, so dataframe row numbers are NOT source ordinals.
 key_columns<-c('SourceFile','BroadcastURL','Event','StudyName','DateRaw','White','Black','Result','TimeControl')
 make_key<-function(x){
  for(column in key_columns){
   if(!column %in% names(x))x[,(column):='']
   data.table::set(x,j=column,value=ifelse(is.na(x[[column]]),'',trimws(as.character(x[[column]]))))
  }
  x[,White:=chess_normalise_names_vector(White)];x[,Black:=chess_normalise_names_vector(Black)]
  do.call(paste,c(as.list(x[,..key_columns]),sep='\r'))
 }
 e[,MatchKey:=make_key(data.table::copy(e))]
 keys<-make_key(data.table::copy(g))
 e<-e[MatchKey %in% keys]
 # If even a full URL/header context repeats, only unanimous evidence is usable.
 columns<-c('TimeControlCategory','ClockCategory','ExcludedReason','GameURL','Round')
 lookup<-chess_speed_lookup(e)
 ev<-lookup[match(keys,lookup$MatchKey)]
 missing<-is.na(ev$MatchKey)
 if(any(missing)){
  path<-file.path(base,'reports/speed_unmatched',paste0(tools::file_path_sans_ext(unique(g$SourceFile)[1]),'.csv'))
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  review<-missing
  if(evidence_only){
   tc<-if('TimeControl' %in% names(g))as.character(g$TimeControl) else rep('',nrow(g))
   review<-missing & !is.na(tc) & nzchar(trimws(tc)) & !trimws(tc) %in% c('?','-')
  }
  if(any(review))data.table::fwrite(g[review],path)
  for(column in columns)data.table::set(ev,i=which(missing),j=column,value='')
  cat('[SPEED]',sum(missing),'games without usable matching speed evidence; existing categories retained.\n')
  if(any(review))cat('[SPEED] Header review:',path,'\n')
 }
 g[,SourceRecord:=ev$SourceRecord]
 previous<-g$Category
 chosen<-ifelse(nzchar(ev$TimeControlCategory),ev$TimeControlCategory,
                ifelse(nzchar(ev$ClockCategory),ev$ClockCategory,g$Category))
 protected<-g$Category %in% c('Other','Freestyle')
 chosen[protected]<-g$Category[protected]
 chosen[nzchar(ev$ExcludedReason)]<-'Other'
 g[,Category:=chosen]
 g[,SpeedEvidence:=ifelse(nzchar(ev$ExcludedReason),'excluded',ifelse(protected,'variant/exclusion',
    ifelse(nzchar(ev$TimeControlCategory),'PGN time control',ifelse(nzchar(ev$ClockCategory),'opening clocks','broadcast/text fallback'))))]
 g[,SpeedExcludedReason:=ev$ExcludedReason]
 g[,GameURL:=ev$GameURL]
 # Actual PGN rounds belong to individual games, too.
 valid<-grepl('^[1-9][0-9]{0,2}(\\.[1-9][0-9]*)?$',sub('^0+','',ev$Round))
 if(!'Round' %in% names(g))g[,Round:='']
 g[which(valid),Round:=sub('\\..*$','',sub('^0+','',ev$Round[valid]))]
 if(!is.null(audit_path)){
  changed<-g[previous!=Category];changed[,PreviousCategory:=previous[previous!=g$Category]]
  dir.create(dirname(audit_path),recursive=TRUE,showWarnings=FALSE);data.table::fwrite(changed,audit_path)
 }
 cat('[SPEED]',sum(previous!=g$Category),'changes; per-game PGN time control > opening clocks > broadcast/text.\n')
 g
}
