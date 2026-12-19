local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Short comparison inputs")
  on.exit({tictoc::toc();audit_sound(ok)})
  Sys.setlocale("LC_CTYPE","English_United States.utf8")
  library(data.table)
  path <- "Chess/pipeline_data"
  out <- file.path(path,"reports/short_comparison")
  dir.create(out,showWarnings=FALSE)
  g <- readRDS(file.path(path,"rebuilds/historical_tournaments_20261219_123035/games.rds"))
  setDT(g)
  print(unique(g[grepl("^Short, N",White),White]))
  print(g[Category=="Classical",range(Date)])
  fwrite(g[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore)],file.path(out,"after.csv"))
  h <- fread(file.path(path,"Elo/game_history_classical.csv"),select=c("Date","White","Black","WhiteScore","Rw_After","Rb_After","Gw_Before","BlackOppWeight"),encoding="UTF-8")
  print(h[,range(Date)])
  print(unique(h[Gw_Before %in% c(1,10,20,40,50,100),.(Gw_Before,BlackOppWeight)]))
  fwrite(h[,.(Date,White,Black,WhiteScore,Rw_After,Rb_After)],file.path(out,"before.csv"))
  ok <- TRUE
 }
 run()
})
