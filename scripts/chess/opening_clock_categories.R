# Clock evidence only overrides standard speed pools. Ambiguous cases keep the prior category.
chess_apply_opening_clocks <- function(games,base,update=FALSE,audit_path=NULL) {
 g <- data.table::copy(data.table::as.data.table(games))
 if (update) {
  status <- system2('python',shQuote('scripts/chess/opening_clock_categories.py'))
  if (status!=0L) stop('Opening-clock scan failed; no ratings should be calculated.')
 }
 folder <- file.path(base,'cache/opening_clocks')
 manifest_path <- file.path(folder,'manifest.json')
 if (!file.exists(manifest_path)) return(g)
 manifest <- jsonlite::fromJSON(manifest_path,simplifyVector=FALSE)
 if (!identical(manifest$version,'opening_clocks_five_moves_v1')) stop('Unsupported opening-clock cache.')
 rows <- list()
 for (filename in intersect(names(manifest$files),unique(g$SourceFile))) {
  source_path <- file.path(base,'source',filename)
  entry <- manifest$files[[filename]]
  if (!file.exists(source_path) || file.info(source_path)$size!=entry$source$bytes || abs(as.numeric(file.info(source_path)$mtime)-entry$source$mtime)>.001) stop('Stale opening-clock cache for ',filename)
  path <- file.path(folder,paste0(tools::file_path_sans_ext(filename),'.csv'))
  rows[[filename]] <- data.table::fread(path,colClasses='character',encoding='UTF-8')
 }
 if (!length(rows)) return(g)
 evidence <- data.table::rbindlist(rows,use.names=TRUE)
 if (!nrow(evidence)) return(g)
 parse_date <- function(x) {
  if (is.na(x)||!nzchar(x)||!grepl('^\\d{4}\\.',x)) return(as.Date(NA))
  if (grepl('\\?|^\\d{4}\\.(00\\.\\d{2}|\\d{2}\\.00)$',x)) return(as.Date(paste0(substr(x,1,4),'-07-01')))
  suppressWarnings(as.Date(x,format='%Y.%m.%d'))
 }
 evidence[,DateRaw:=ifelse(nzchar(Date),Date,UTCDate)]
 evidence[,Date:=as.Date(chess_map_unique(DateRaw,function(x)as.character(parse_date(x)),character(1)))]
 evidence <- normalise_broadcast_dates(evidence)
 evidence[,White:=chess_normalise_names_vector(White)]
 evidence[,Black:=chess_normalise_names_vector(Black)]
 evidence[,ClockKey:=paste(Date,Event,StudyName,White,Black,Result,SourceFile,sep='|')]
 # A normalized collision with contradictory or missing clock evidence stays inconclusive.
 lookup <- evidence[,.(ClockCategory=if (data.table::uniqueN(ClockCategory)==1L && all(nzchar(ClockCategory))) ClockCategory[1L] else ''),by=ClockKey]
 if ('IdentityOriginalGameKey' %in% names(g)) keys <- g$IdentityOriginalGameKey else {
  study <- if ('StudyName' %in% names(g)) ifelse(is.na(g$StudyName),'',g$StudyName) else rep('',nrow(g))
  keys <- paste(g$Date,g$Event,study,g$White,g$Black,g$Result,g$SourceFile,sep='|')
 }
 chosen <- lookup$ClockCategory[match(keys,lookup$ClockKey)]
 changed <- which(!is.na(chosen) & nzchar(chosen) & g$Category %in% c('Classical','Rapid','Blitz') & chosen!=g$Category)
 if (length(changed)) {
  report <- data.table::copy(g[changed]);report[,PreviousCategory:=Category];report[,Category:=chosen[changed]]
  if (!is.null(audit_path)) {dir.create(dirname(audit_path),recursive=TRUE,showWarnings=FALSE);data.table::fwrite(report,audit_path)}
  data.table::set(g,i=changed,j='Category',value=chosen[changed])
 }
 cat('[OPENING CLOCKS]',length(changed),'categories changed; incomplete/mixed clock evidence keeps the original category.\n')
 g
}
