# Small end-to-end preparation test using the 48 inspected Total Chess records.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 Sys.setlocale('LC_CTYPE','English_United States.utf8')
 repo<-normalizePath(getwd(),winslash='/');fixture<-tempfile('chess_speed_')
 dir.create(file.path(fixture,'scripts/chess'),recursive=TRUE)
 fixture<-normalizePath(fixture,winslash='/')
 files<-c('prepare_speed_classification.R','speed_classification.R','speed_classification.py','compact_speed_evidence.py',
          'opening_clock_categories.py','identity_helpers.R','performance_helpers.R','two_pass_helpers.R','rating_policy.R','broadcast_dates.R')
 stopifnot(all(file.copy(file.path(repo,'scripts/chess',files),file.path(fixture,'scripts/chess',files))))
 data<-fromJSON(file.path(repo,'Chess/pipeline_data/reports/total_chess_november/carlsen_source_evidence.json'),simplifyVector=FALSE)
 base<-file.path(fixture,'Chess/pipeline_data')
 for(dir in c('source','cache/extracted_pgn_rds_v2','reference/identity_resolution','rebuilds/old/validation'))dir.create(file.path(base,dir),recursive=TRUE,showWarnings=FALSE)
 filename<-'lichess_db_broadcast_2026-11.pgn'
 con<-file(file.path(base,'source',filename),'w',encoding='UTF-8')
 for(record in data){
  h<-record$headers
  writeLines(c(vapply(names(h),function(k)paste0('[',k,' "',h[[k]],'"]'),character(1)),'','1. e4 *',''),con)
 }
 close(con)
 raw<-rbindlist(lapply(data,function(record){
  h<-record$headers
  as.data.table(c(h[c('Event','White','Black','Result','WhiteElo','BlackElo','TimeControl','BroadcastURL')],list(DateRaw=h$Date,StudyName='',SourceFile=filename)))
 }),fill=TRUE)
 saveRDS(raw,file.path(base,'cache/extracted_pgn_rds_v2',sub('pgn$','rds',filename)))
 source(file.path(repo,'scripts/chess/broadcast_dates.R'),local=TRUE)
 source(file.path(repo,'scripts/chess/performance_helpers.R'),local=TRUE)
 g<-copy(raw);g[,Date:=as.Date(DateRaw,format='%Y.%m.%d')];g<-normalise_broadcast_dates(g)
 g[,White:=chess_normalise_names_vector(White)];g[,Black:=chess_normalise_names_vector(Black)]
 g[,WhiteElo:=as.numeric(WhiteElo)];g[,BlackElo:=as.numeric(BlackElo)]
 g[,Category:='Classical'];g[,Round:=''];g[,CleanupInputRow:=seq_len(.N)]
 g[,IdentityOriginalGameKey:=paste(Date,Event,StudyName,White,Black,Result,SourceFile,sep='|')]
 g[,GameKey:=IdentityOriginalGameKey];g[,ResultCode:=ifelse(Result=='1-0',2L,ifelse(Result=='0-1',0L,1L))]
 names<-unique(c(g$White,g$Black))
 p<-list(version=2L,policy_id='fixture',rebuild_work='old',identities=data.frame(name=names,canonical_name=names,player_id=paste0('person',seq_along(names)),fide_id='',federation='',flag='',gender=''))
 active<-file.path(base,'reference/identity_resolution/active_policy.json');write_json(p,active,auto_unbox=TRUE,dataframe='rows')
 ledger<-g[0];ledger[,CleanupReason:=''];ledger_path<-file.path(base,'rebuilds/old/identity_cleanup.csv');fwrite(ledger,ledger_path)
 prepared<-list(games=g,identity_policy=list(id='fixture',checksum=unname(tools::md5sum(active))),cleanup_policy=list(ledger_md5=unname(tools::md5sum(ledger_path))))
 saveRDS(prepared,file.path(base,'rebuilds/old/prepared_games.rds'))
 setwd(fixture);on.exit(setwd(repo),add=TRUE)
 source('scripts/chess/two_pass_helpers.R',local=TRUE)
 suppressWarnings(saveRDS(chess_rebuild_fingerprint(base,active),file.path(base,'rebuilds/old/preparation_receipt.rds')))
 options(chess.notify=FALSE);on.exit(options(chess.notify=NULL),add=TRUE)
 suppressWarnings(source('scripts/chess/prepare_speed_classification.R',local=TRUE))
 p<-fromJSON(active);out<-readRDS(file.path(base,'rebuilds',p$rebuild_work,'prepared_games.rds'))$games
 stopifnot(nrow(out)==42L,sum(out$Category=='Classical')==11L,sum(out$Category=='Rapid')==6L,sum(out$Category=='Blitz')==25L,!anyDuplicated(out$GameKey))
 original<-g[match(out$CleanupInputRow,g$CleanupInputRow)]
 stopifnot(identical(out$White,original$White),identical(out$Black,original$Black),identical(out$Result,original$Result))
 # Simulate an interruption before activation: finished source work must resume.
 stopifnot(file.copy(file.path(base,'rebuilds',p$rebuild_work,'previous_active_policy.json'),active,overwrite=TRUE))
 suppressWarnings(source('scripts/chess/prepare_speed_classification.R',local=TRUE))
 resumed<-readRDS(file.path(base,'rebuilds',p$rebuild_work,'prepared_games.rds'))$games
 stopifnot(identical(out,resumed))
 cat('PASS: end-to-end preparation retained names/results, separated all 48 games, excluded six, and produced unique game keys.\n')
})
