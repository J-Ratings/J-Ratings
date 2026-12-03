local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 Sys.setlocale('LC_CTYPE','English_United States.utf8')
 repo<-normalizePath(getwd(),winslash='/');fixture<-tempfile('schedule_prepare_')
 dir.create(file.path(fixture,'scripts/chess/legacy'),recursive=TRUE);fixture<-normalizePath(fixture,winslash='/')
 scripts<-c('round_schedule_dates.R','audit_schedule_dates.R','prepare_schedule_dates.R',
  'identity_helpers.R','rating_policy.R','performance_helpers.R','two_pass_helpers.R','broadcast_dates.R',
  'legacy/Chess Ratings - Calculation.R')
 stopifnot(all(file.copy(file.path(repo,'scripts/chess',scripts),file.path(fixture,'scripts/chess',scripts))))
 base<-file.path(fixture,'Chess/pipeline_data')
 for(d in c('cache','source','reference/identity_resolution','rebuilds/old/validation'))dir.create(file.path(base,d),recursive=TRUE,showWarnings=FALSE)
 source(file.path(repo,'scripts/chess/round_schedule_dates.R'),local=TRUE)
 metadata<-list(tour=list(id='TOUR0001'),rounds=list(
  list(id='ROUND001',startsAt=as.numeric(as.POSIXct('2026-11-25 14:00:00',tz='UTC'))*1000),
  list(id='ROUND002',startsAt=as.numeric(as.POSIXct('2026-11-27 14:00:00',tz='UTC'))*1000),list(id='ROUND003')))
 chess_cache_tour_schedule(metadata,base)
 filename<-'lichess_db_broadcast_2026-11.pgn';writeLines('[Event "fixture"]',file.path(base,'source',filename))
 g<-data.table(Date=as.Date(rep('2026-11-11',3)),Event='Championship',Category='Classical',White='One',Black='Two',Result='1-0',
  ResultCode=2L,WhiteElo=2700,BlackElo=2700,SourceFile=filename,Round=as.character(1:3),CleanupInputRow=1:3,
  GameURL=paste0('https://lichess.org/broadcast/test/game-',1:3,'/ROUND00',1:3,'/GAME0001'),
  IdentityOriginalGameKey=paste0('original',1:3),GameKey=paste0('original',1:3))
 p<-list(version=2L,policy_id='fixture',rebuild_work='old',identities=data.frame(name=c('One','Two'),canonical_name=c('One','Two'),
   player_id=c('one','two'),fide_id='',federation='',flag='',gender=''))
 active<-file.path(base,'reference/identity_resolution/active_policy.json');write_json(p,active,auto_unbox=TRUE,dataframe='rows')
 ledger<-g[0];ledger[,CleanupReason:=''];ledger_path<-file.path(base,'rebuilds/old/identity_cleanup.csv');fwrite(ledger,ledger_path)
 prepared<-list(games=g,identity_policy=list(id='fixture',checksum=unname(tools::md5sum(active))),cleanup_policy=list(ledger_md5=unname(tools::md5sum(ledger_path))))
 saveRDS(prepared,file.path(base,'rebuilds/old/prepared_games.rds'))
 setwd(fixture);on.exit(setwd(repo),add=TRUE)
 source('scripts/chess/two_pass_helpers.R',local=TRUE)
 suppressWarnings(saveRDS(chess_rebuild_fingerprint(base,active),file.path(base,'rebuilds/old/preparation_receipt.rds')))
 old_options<-options(chess.notify=FALSE);on.exit(options(old_options),add=TRUE)
 suppressWarnings(source('scripts/chess/audit_schedule_dates.R',local=TRUE))
 changes<-fread(file.path(base,'reports/round_schedule_dates/proposed_date_changes.csv'))
 stopifnot(nrow(changes)==2L,fromJSON(active)$rebuild_work=='old')
 suppressWarnings(source('scripts/chess/prepare_schedule_dates.R',local=TRUE))
 p<-fromJSON(active);out<-readRDS(file.path(base,'rebuilds',p$rebuild_work,'prepared_games.rds'))$games
 out<-out[order(CleanupInputRow)]
 stopifnot(nrow(out)==3L,identical(as.character(out$Date),c('2026-11-25','2026-11-27','2026-11-11')),
   identical(out$White,g$White),identical(out$Result,g$Result),identical(out$Category,g$Category),!anyDuplicated(out$GameKey))
 cat('PASS: audit reports two changes without activation; preparation corrects dates while preserving all games, names, results and pools. No network or ratings run.\n')
})
