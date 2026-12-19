local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess animation stability inputs")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  base <- "Chess/pipeline_data"
  out <- file.path(base,"reports/stability")
  dir.create(out,showWarnings=FALSE)
  latest <- file.path(base,"rebuilds/historical_broad_20261219_130148")
  rmkeys <- fread(file.path(latest,"removed.csv"),encoding="UTF-8")
  g <- readRDS(file.path(base,"rebuilds/historical_results_20261219_125757/games.rds"))
  setDT(g)
  x <- g[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore,GameKey)]
  stopifnot(nrow(x)==687838L,sum(x$GameKey %chin% rmkeys$RemovedKey)==2140L)
  export <- function(y,file) fwrite(y[,.(Date,White,Black,WhiteScore)],file.path(out,file))
  export(x,"reviewed.csv")
  export(x[!GameKey %chin% rmkeys[!ShortDraw & !DifferentFullDates,RemovedKey]],"sensitivity.csv")
  rm(g)
  gc()
  latestgames <- readRDS(file.path(latest,"games.rds"))
  setDT(latestgames)
  y <- latestgames[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore,GameKey)]
  stopifnot(nrow(y)==685698L,identical(y$GameKey,x[!GameKey %chin% rmkeys$RemovedKey,GameKey]))
  export(y,"latest.csv")
  ok <- TRUE
 }
 run()
})
