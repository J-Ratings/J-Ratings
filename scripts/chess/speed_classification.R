# One speed decision: PGN time control, opening clocks, existing broadcast/text fallback.
# Exclusions and freestyle remain separate from speed.
chess_apply_speed_classification <- function(games,base,update=TRUE,audit_path=NULL) {
 g<-data.table::copy(data.table::as.data.table(games))
 if(!all(c('SourceRecord','SourceFile') %in% names(g)))stop('Individual source-record IDs are required for speed classification.')
 evidence<-list()
 for(filename in unique(g$SourceFile)) {
  if(update){
   status<-system2('python',c(shQuote('scripts/chess/speed_classification.py'),'--source',shQuote(filename)))
   if(status!=0L)stop('Per-game speed scan failed: ',filename)
  }
  path<-file.path(base,'cache/per_game_speed',paste0(tools::file_path_sans_ext(filename),'.csv'))
  e<-data.table::fread(path,colClasses='character',encoding='UTF-8')
  e[,SourceFile:=filename];e[,SourceRecord:=as.integer(SourceRecord)]
  evidence[[filename]]<-e
 }
 e<-data.table::rbindlist(evidence)
 if(anyDuplicated(e[,.(SourceFile,SourceRecord)]))stop('Duplicate source-record speed evidence.')
 index<-e[g,on=.(SourceFile,SourceRecord),which=TRUE]
 if(anyNA(index))stop('A source record has no speed evidence.')
 ev<-e[index]
 # Verify ordinals against names/results before trusting a cached extraction.
 if(!identical(chess_normalise_names_vector(ev$White),chess_normalise_names_vector(g$White)) ||
    !identical(chess_normalise_names_vector(ev$Black),chess_normalise_names_vector(g$Black)) ||
    !identical(trimws(ev$Result),trimws(g$Result)))stop('Source-record evidence does not match extracted game headers.')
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
