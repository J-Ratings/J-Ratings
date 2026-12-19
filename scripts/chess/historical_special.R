local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess special games")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  path <- "Chess/pipeline_data"
  out <- file.path(path,"reports/historical_special")
  dir.create(out,showWarnings=FALSE)
  g <- readRDS(file.path(path,"rebuilds/historical_tournaments_20261219_123035/games.rds"))
  setDT(g)
  idx <- which(g$Category=="Classical" & g$Date<as.Date("2000-01-01"))
  stopifnot(length(idx)==687951)
  fwrite(g[idx,.(Date,Event,White,Black,Result,GameKey,SourceFile)],file.path(out,"pool.csv"))
  if(Sys.getenv("SPECIAL_STAGE")=="apply"){
    a <- fread(file.path(out,"events.csv"),encoding="UTF-8")
    a[,Reason:=""]
    a[Seq %in% c(427071L,427072L) & Site=="1/94 4th Harvard" & Year==1993 & Plies %in% c(136,69),Reason:="Harvard Cup computer"]
    a[Seq %in% c(443259L,443260L,452044L,452045L) & Year==1993 & White=="Short, Nigel D" &
      Black=="Kasparov, Garry" & startsWith(Opening,"e4 e5 f4 exf4") & Plies %in% c(105,29),Reason:="London thematic exhibition"]
    leon <- c("Man + Computer","Man + Computer '60","Leon Man+Comp m")
    a[Event %in% leon & ((Year==1998 & ((White=="Kasparov, Garry" & Black=="Topalov, Veselin") |
      (Black=="Kasparov, Garry" & White=="Topalov, Veselin"))) |
      (Year==1999 & ((White=="Anand, Viswanathan" & Black=="Karpov, Anatoly") |
      (Black=="Anand, Viswanathan" & White=="Karpov, Anatoly")))),Reason:="Leon computer-assisted"]
    d <- a[Reason!=""]
    stopifnot(nrow(d)==19,!anyDuplicated(d$GameKey))
    k <- sub("[|]identity:.*$","",g$GameKey[idx])
    drop <- idx[match(d$GameKey,k)]
    stopifnot(!anyNA(drop),sum(k %chin% d$GameKey)==19,all(g$White[drop]==d$White & g$Black[drop]==d$Black &
      g$Result[drop]==d$Result & g$Event[drop]==d$Event))
    d[,FullKey:=g$GameKey[drop]]
    clean <- g[-drop]
    stopifnot(!any(d$FullKey %chin% clean$GameKey),nrow(clean)==nrow(g)-19)
    dest <- file.path(path,"rebuilds",paste0("historical_special_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    stopifnot(dir.create(dest))
    fwrite(d,file.path(dest,"removed.csv"))
    saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
    fwrite(clean[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore)],file.path(out,"after.csv"))
    print(d[, .N,by=Reason])
    cat(dest,"\n")
  }
  ok <- TRUE
 }
 run()
})

