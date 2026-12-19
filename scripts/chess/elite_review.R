local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess elite history")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  base <- "Chess/pipeline_data"
  out <- file.path(base,"reports/elite_review")
  dir.create(out,showWarnings=FALSE)
  g <- readRDS(file.path(base,"rebuilds/historical_gap_20261219_135602/games.rds"))
  setDT(g)
  elite <- unique(fread(file.path(base,"reports/gap_followup/second_top20.csv"),encoding="UTF-8")$Player)
  x <- g[Category=="Classical" & Date<as.Date("2000-01-01") & (White %chin% elite | Black %chin% elite)]
  fwrite(x[,.(Date,Event,White,Black,Result,Round,GameKey,CleanupInputRow)],file.path(out,"pool.csv"))
  if("--stage" %in% commandArgs(TRUE)){
   d <- fread(file.path(out,"changes.csv"),encoding="UTF-8",colClasses="character")
   delta <- d[Action!="add"]
   j <- match(delta$GameKey,g$GameKey)
   stopifnot(!anyNA(j),!anyDuplicated(j),sum(g$GameKey %chin% delta$GameKey)==length(j),
             all(g$White[j]==delta$OldWhite),all(g$Black[j]==delta$OldBlack))
   for(i in which(delta$Action=="rename")){
    g[j[i],`:=`(White=delta$White[i],Black=delta$Black[i],GameKey=paste0(GameKey,"|review:Joop"))]
   }
   for(i in which(delta$Action=="date")){
    g[j[i],`:=`(Date=as.Date(delta$Date[i]),Round=delta$Round[i],DayEstimatedFromMonth=FALSE,DayEstimatedFromRound=TRUE)]
   }
   g <- g[!GameKey %chin% delta[Action=="hold",GameKey]]
   a <- d[Action=="add",.(GameKey,White,Black,Date=as.Date(Date),Event,Round,SourceFile,Result,Category="Classical",
       DayEstimatedFromMonth=Estimate=="month",DayEstimatedFromRound=Estimate=="round",EvidenceSupported=FALSE)]
   a[,ResultCode:=match(Result,c("0-1","1/2-1/2","1-0"))-1L]
   a[,`:=`(WhiteScore=ResultCode/2,BlackScore=1-ResultCode/2)]
   stopifnot(nrow(a)==17L,!anyNA(a$WhiteScore),!any(a$GameKey %chin% g$GameKey))
   clean <- rbindlist(list(g,a),use.names=TRUE,fill=TRUE)
   setorder(clean,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
   y <- clean[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore)]
   stopifnot(nrow(y)==703389L+nrow(a)-sum(d$Action=="hold"))
   dest <- file.path(base,"rebuilds",paste0("historical_elite_",format(Sys.time(),"%Y%m%d_%H%M%S")))
   stopifnot(dir.create(dest),file.copy(file.path(out,"changes.csv"),dest))
   saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
   fwrite(y,file.path(out,"latest.csv"))
   cat(dest,nrow(y),"games\n")
  }
  ok <- TRUE
 }
 run()
})
