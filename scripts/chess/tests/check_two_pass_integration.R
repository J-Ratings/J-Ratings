# Exercise the real runner against an isolated miniature repository and prepared
# sample. Preparation/network and website export are excluded from this fixture.
suppressPackageStartupMessages({library(data.table);library(dplyr);library(readr);library(lubridate)})
repo <- normalizePath(getwd(),winslash="/",mustWork=TRUE)
p <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R",encoding="UTF-8")
e <- new.env();eval(p[[1]],e)
settings <- c("K_NORMAL","K_NEW","K_NEW_GAMES","START_R","OPP_WEIGHT_GAMES","OPP_WEIGHT_FLOOR","OPP_WEIGHT_MODE")
for(x in as.list(body(e$run_chess_calculation))[-1]) if(is.call(x)&&identical(x[[1]],as.name('<-'))&&is.symbol(x[[2]])&&as.character(x[[2]]) %in% settings) eval(x,e)
fixture <- tempfile("chess_rebuild_fixture_");dir.create(fixture)
fixture <- normalizePath(fixture,winslash="/",mustWork=TRUE)
base <- file.path(fixture,"Chess/pipeline_data");work<-file.path(base,"rebuilds/full_two_pass_v1")
for(d in c("source","cache","Elo","rebuilds/full_two_pass_v1")) dir.create(file.path(base,d),recursive=TRUE,showWarnings=FALSE)
code <- paste0('scripts/chess/',list.files('scripts/chess',pattern='\\.(R|py|cjs)$',recursive=TRUE))
for(name in code) {dir.create(dirname(file.path(fixture,name)),recursive=TRUE,showWarnings=FALSE);stopifnot(file.copy(name,file.path(fixture,name)))}
writeLines('cat("Fixture website export completed.\\n")',file.path(fixture,"scripts/chess/02_write_json.R"))
writeLines("fixture",file.path(base,"source/fixture.pgn"))
for(name in c("alias_map_cache.csv","broadcast_tc_cache.csv"))writeLines("fixture",file.path(base,"cache",name))
writeLines("preserve this file",file.path(base,"Elo/original_extra.txt"))
saveRDS(list(method_version="old"),file.path(base,"Elo/checkpoint_latest_chess.rds"))
sample <- fread(file.path(repo,"Chess/pipeline_data/Elo/game_history_classical.csv"),nrows=3500L,
 select=c("Date","Event","White","Black","Result","WhiteElo","BlackElo","WhiteScore","BlackScore","GameKey"))
sample[,Date:=as.Date(Date)];sample[,SourceFile:="fixture.pgn"];sample[,ResultCode:=0L]
games <- rbindlist(lapply(c("Blitz","Rapid","Classical","Freestyle"),function(catg){z<-copy(sample);z[,Category:=catg];z}))
info <- file.info(file.path(base,"source/fixture.pgn"))
manifest<-data.table(SourceFile="fixture.pgn",path=file.path(base,"source/fixture.pgn"),size=info$size,mtime=format(info$mtime,"%Y-%m-%d %H:%M:%OS6"))
saveRDS(list(games=games,manifest=manifest,settings=mget(settings,e),run_start_date=as.Date("1840-01-01"),run_end_date=as.Date("2026-12-31")),file.path(work,"prepared_games.rds"),compress=FALSE)
dir.create(file.path(work,"outputs"))
for (pool in c("blitz","rapid","classical","freestyle")) {
 baseline <- copy(sample);baseline[, `:=`(Seq=seq_len(.N),Rw_Before=2500,Rb_Before=2500,Rw_After=2500,Rb_After=2500)]
 fwrite(baseline,file.path(work,"outputs",paste0("game_history_",pool,".csv")))
}
oldwd <- getwd();setwd(fixture)
source('scripts/chess/two_pass_helpers.R')
receipt <- chess_rebuild_fingerprint(base)
saveRDS(receipt,file.path(work,"preparation_receipt.rds"))
sys.source("scripts/chess/run_two_pass_rebuild.R",envir=new.env(),keep.source=FALSE)
work <- file.path(work,'top20_start_window_3y_k20_start2450_perf40_v1')
checkpoint<-readRDS(file.path(base,"Elo/checkpoint_latest_chess.rds"))
stopifnot(checkpoint$method_version=="chess_two_pass_perf40_start2450_nn2000_v1",length(checkpoint$categories)==4L,
 checkpoint$settings$START_R==2450,checkpoint$settings$K_NEW==20,
 checkpoint$retro_start_settings$first_games==40L,checkpoint$retro_start_settings$fallback==2450,
 checkpoint$retro_start_settings$max_elapsed_years==3L,
 readRDS(file.path(work,"previous_live_outputs/checkpoint_latest_chess.rds"))$method_version=="old",
 readLines(file.path(base,"Elo/original_extra.txt"))=="preserve this file")
before<-tools::md5sum(list.files(file.path(base,"Elo"),full.names=TRUE))
sys.source("scripts/chess/run_two_pass_rebuild.R",envir=new.env(),keep.source=FALSE)
stopifnot(identical(before,tools::md5sum(names(before))))
# The normal monthly entry point must accept the new checkpoint method and
# preserve it unchanged when no new PGN exists.
e$run_chess_calculation()
stopifnot(identical(before,tools::md5sum(names(before))))
setwd(oldwd)
cat("PASS: complete four-pool two-pass runner, output installation, backup, metadata and completed-run reuse in fixture only.\n")
