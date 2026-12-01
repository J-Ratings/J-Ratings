# Restore rounds from the PGN scan without changing event identities or rating order.
chess_apply_pgn_rounds <- function(games,base) {
 g <- data.table::copy(data.table::as.data.table(games))
 if (!'Round' %in% names(g)) g[,Round:=''] else g[,Round:=as.character(Round)]
 folder <- file.path(base,'cache/opening_clocks');filled<-0L
 for (filename in unique(g$SourceFile)) {
  path <- file.path(folder,paste0(tools::file_path_sans_ext(filename),'.rounds.csv'))
  if (!file.exists(path)) next
  ev <- data.table::fread(path,colClasses='character',encoding='UTF-8')
  if (!nrow(ev)) next
  ev[,DateRaw:=ifelse(nzchar(Date),Date,UTCDate)]
  parse_date <- function(x) {
   if(is.na(x)||!grepl('^\\d{4}\\.',x))return(as.Date(NA))
   if(grepl('\\?|^\\d{4}\\.(00\\.\\d{2}|\\d{2}\\.00)$',x))return(as.Date(paste0(substr(x,1,4),'-07-01')))
   suppressWarnings(as.Date(x,format='%Y.%m.%d'))
  }
  ev[,Date:=as.Date(chess_map_unique(DateRaw,function(x)as.character(parse_date(x)),character(1)))]
  ev<-normalise_broadcast_dates(ev)
  ev[,White:=chess_normalise_names_vector(White)];ev[,Black:=chess_normalise_names_vector(Black)]
  ev[,Key:=paste(Date,Event,StudyName,White,Black,Result,SourceFile,sep='|')]
  lookup<-ev[,.(Round=if(uniqueN(Round)==1L)Round[1L] else ''),by=Key]
  idx<-which(g$SourceFile==filename)
  if ('IdentityOriginalGameKey' %in% names(g)) keys<-g$IdentityOriginalGameKey[idx] else {
   study<-if('StudyName' %in% names(g))ifelse(is.na(g$StudyName[idx]),'',g$StudyName[idx]) else rep('',length(idx))
   keys<-paste(g$Date[idx],g$Event[idx],study,g$White[idx],g$Black[idx],g$Result[idx],g$SourceFile[idx],sep='|')
  }
  values<-lookup$Round[match(keys,lookup$Key)];valid<-which(!is.na(values)&nzchar(values))
  if(length(valid)){data.table::set(g,i=idx[valid],j='Round',value=values[valid]);filled<-filled+length(valid)}
 }
 cat('[ROUNDS]',filled,'games matched to unambiguous PGN/broadcast round numbers.\n')
 g
}
