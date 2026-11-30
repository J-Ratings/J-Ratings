# Small, isolated tests only. Never invokes the full pipeline or live installation.
suppressPackageStartupMessages({library(data.table);library(dplyr);library(readr);library(lubridate)})
source("scripts/chess/two_pass_helpers.R")
source("scripts/chess/performance_helpers.R")
parsed <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R", encoding = "UTF-8")
env <- new.env(); eval(parsed[[1]], env)
needed <- c("K_NORMAL", "K_NEW", "K_NEW_GAMES", "START_R", "OPP_WEIGHT_GAMES", "OPP_WEIGHT_FLOOR", "OPP_WEIGHT_MODE",
            "expected_score", "opponent_weight", "run_elo_checkpoint_category")
for (expr in as.list(body(env$run_chess_calculation))[-1]) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
      as.character(expr[[2]]) %in% needed) eval(expr, env)
}
stopifnot(chess_performance_rating(rep(2500,25),rep(.5,25)) == 2500,
          chess_performance_rating(rep(2500,25),rep(1,25)) == 3300,
          chess_performance_rating(rep(2500,25),rep(0,25)) == 1700)
evidence <- data.table(name=c(rep("A",25),rep("B",24)),opponent_rating=2500,score=1)
starts <- chess_retro_starts(evidence,c("A","B","C"))
stopifnot(starts$map[['A']]==3300,starts$map[['B']]==2450,starts$map[['C']]==2450)
empty <- chess_retro_starts(evidence[0],c("A","B"))
stopifnot(all(empty$map==2450))
boundary <- data.table(Date=as.Date("2000-01-01"),White="A",Black="B",Gw_Before=c(0,39,40,2),Gb_Before=c(50,50,50,49),
  Rw_Before=2500,Rb_Before=2600,WhiteScore=.5,BlackScore=.5)
stopifnot(nrow(chess_first_games_evidence(boundary))==2L)
stopifnot(formals(chess_first_games_evidence)$n_games==40L,env$START_R==2450,env$K_NEW==20,env$K_NORMAL==20)
cat("PASS: performance solving, draws, perfect scores, 2450 fallback and first-40/opponent eligibility.\n")

window <- data.table(Date=as.Date(c('2000-02-29','2003-02-27','2003-02-28','2004-01-01')),
 White='Young',Black='Established',Gw_Before=0:3,Gb_Before=100:103,
 Rw_Before=2500,Rb_Before=2700,WhiteScore=1,BlackScore=0)
debuts <- chess_first_play_dates(window)
eligible <- chess_first_games_evidence(window,first_dates=debuts)
stopifnot(nrow(eligible)==2L,all(eligible$game_date<as.Date('2003-02-28')))
chunked <- rbindlist(lapply(1:4,function(i)chess_first_games_evidence(window[i],first_dates=debuts)))
stopifnot(identical(eligible,chunked))
late <- data.table(Date=as.Date(c('1976-07-01',rep('1983-07-01',27))),
 White='Novikov-like',Black='Established',Gw_Before=0:27,Gb_Before=100:127,
 Rw_Before=2500,Rb_Before=2700,WhiteScore=1,BlackScore=0)
start <- chess_retro_starts(chess_first_games_evidence(late),c('Novikov-like'))
stopifnot(start$audit$qualifying_results==1L,start$map[['Novikov-like']]==2450)
dense <- copy(late);dense[,Date:=as.Date('1976-07-01')+seq_len(.N)]
stopifnot(chess_retro_starts(chess_first_games_evidence(dense),'Novikov-like')$map[['Novikov-like']]>2500)
original <- chess_retro_starts(data.table(name=rep(c('High','Ordinary','Low'),each=25),
 opponent_rating=rep(c(2800,2600,2300),each=25),score=.5),c('High','Ordinary','Low'))
restricted <- chess_retro_starts(data.table(name=character(),opponent_rating=numeric(),score=numeric()),c('High','Ordinary','Low'))
targeted <- chess_targeted_starts(original,restricted,data.table(name=c('High','Low'),debut_rank=c(3L,10L)))
stopifnot(targeted$map[['High']]==2450,targeted$map[['Ordinary']]==2600,targeted$map[['Low']]==2300,
 all(targeted$map<=original$map),sum(targeted$audit$safeguard_applied)==1L)
cat('PASS: safeguard targets high debuts only, preserves ordinary starts and never increases a start.\n')

receipt <- list(sources='same',code=setNames(c('old','unchanged'),c('scripts/chess/two_pass_helpers.R','parser.R')),caches='same')
current <- receipt;current$code[1]<-'new'
stopifnot(chess_start_window_preparation_matches(receipt,current))
current$code[2]<-'changed parser'
stopifnot(!chess_start_window_preparation_matches(receipt,current))
current<-receipt;current$sources<-'changed source'
stopifnot(!chess_start_window_preparation_matches(receipt,current))
receipt$imports<-data.frame(file=c('z','A'),md5=c('hash-z','hash-a'))
current<-receipt;current$imports<-current$imports[2:1,]
stopifnot(chess_start_window_preparation_matches(receipt,current))
current$imports$md5[1]<-'different contents'
stopifnot(!chess_start_window_preparation_matches(receipt,current))
cat('PASS: three-year cutoff, leap-day boundary, global debut across chunks, sparse/dense careers and preparation safeguards.\n')

g <- fread("Chess/pipeline_data/Elo/game_history_classical.csv", nrows=3500L,
  select=c("Date","Event","White","Black","Result","WhiteElo","BlackElo","WhiteScore","BlackScore","GameKey"))
g[, Date:=as.Date(Date)]
map <- setNames(rep(c(2300,2700),length.out=length(unique(c(g$White,g$Black)))), unique(c(g$White,g$Black)))
reference <- env$run_elo_checkpoint_category(g,"Classical",start_map=map)
reference$history$Seq <- seq_len(nrow(reference$history))
work <- tempfile("chess_two_pass_tests_")
dir.create(work)
count <- 0L
interrupting <- function(...) {
  count <<- count+1L
  if(count==3L) stop("simulated interruption")
  env$run_elo_checkpoint_category(...)
}
interrupted <- tryCatch(chess_run_pass(g,"Classical",file.path(work,"chunks"),interrupting,map,777L),error=function(e)e)
stopifnot(inherits(interrupted,"error"),length(list.files(file.path(work,"chunks"),pattern="\\.rds$"))==2L)
resumed <- chess_run_pass(g,"Classical",file.path(work,"chunks"),env$run_elo_checkpoint_category,map,777L)
h <- bind_rows(lapply(resumed$files,function(p)readRDS(p)$history))
stopifnot(identical(reference$history,h),identical(reference$final,resumed$final))
for(name in names(reference$state)) {
  a<-reference$state[[name]];b<-resumed$state[[name]]
  stopifnot(identical(a[sort(names(a))],b[sort(names(b))]))
}
before <- tools::md5sum(resumed$files)
again <- chess_run_pass(g,"Classical",file.path(work,"chunks"),env$run_elo_checkpoint_category,map,777L)
stopifnot(identical(before,tools::md5sum(resumed$files)),identical(again$final,resumed$final))
cat("PASS: chunked and resumed pass exactly matches uninterrupted history, ratings and state; completed chunks reused.\n")

staged<-file.path(work,"staged"); live<-file.path(work,"live"); backup<-file.path(work,"backup")
dir.create(staged);dir.create(live);dir.create(backup)
writeLines("old",file.path(live,"final.csv"));writeLines("untouched",file.path(live,"original_extra.txt"))
writeLines("new",file.path(staged,"final.csv"));saveRDS(list(method="test"),file.path(staged,"checkpoint_latest_chess.rds"))
file.copy(file.path(live,"final.csv"),backup)
saveRDS(list(files=c("final.csv","checkpoint_latest_chess.rds"),existing="final.csv",backup=backup),
        file.path(live,"two_pass_install_in_progress.rds"))
writeLines("interrupted partial install",file.path(live,"final.csv"))
chess_install_rebuild(staged,live,backup)
stopifnot(readLines(file.path(backup,"final.csv"))=="old",readLines(file.path(live,"final.csv"))=="new",
  readLines(file.path(live,"original_extra.txt"))=="untouched",!file.exists(file.path(live,"two_pass_install_in_progress.rds")))
cat("PASS: interrupted installation recovery, backup integrity, installed checksums and preservation of unrelated files.\n")
invisible(parse("scripts/chess/run_two_pass_rebuild.R",encoding="UTF-8"))
cat("PASS: rebuild runner syntax. Live files were not modified.\n")
