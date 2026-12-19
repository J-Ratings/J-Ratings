local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess verified results")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  base <- "Chess/pipeline_data"
  root <- file.path(base,"rebuilds")
  g <- readRDS(file.path(root,"historical_near_20261219_124909/games.rds"))
  setDT(g)
  pool <- which(g$Category=="Classical" & g$Date<as.Date("2000-01-01"))
  k <- sub("[|]identity:.*$","",g$GameKey[pool])
  a <- fread(file.path(base,"reports/historical_special/near_audit.csv"),encoding="UTF-8")[Decision=="result conflict"]
  d <- merge(a,fread("scripts/chess/near_results.csv"),by="SeqA")
  stopifnot(nrow(a)==23,nrow(d)==9,length(pool)==687847,all(d$ResultA!=d$ResultB),
    sum(k %chin% c(d$KeyA,d$KeyB))==18,!anyDuplicated(c(d$KeyA,d$KeyB)))
  keep <- pool[match(ifelse(d$KeepSide=="A",d$KeyA,d$KeyB),k)]
  drop <- pool[match(ifelse(d$KeepSide=="A",d$KeyB,d$KeyA),k)]
  for(i in list(keep,drop)) stopifnot(!anyNA(i),all(g$White[i]==d$White & g$Black[i]==d$Black))
  stopifnot(all(g$Result[keep]==d$Expected),all(g$Result[drop]!=d$Expected))
  d[,RetainedKey:=g$GameKey[keep]]
  d[,RemovedKey:=g$GameKey[drop]]
  d[,PreviousDate:=g$Date[keep]]
  ix <- which(!is.na(d$VerifiedDate))
  g[keep[ix],Date:=as.Date(d$VerifiedDate[ix])]
  g[keep[ix],DayEstimatedFromMonth:=FALSE]
  g[keep[ix],DayEstimatedFromRound:=FALSE]
  ix <- which(!is.na(d$VerifiedRound))
  g[keep[ix],HistoricalRoundEvidence:=d$VerifiedRound[ix]]
  clean <- g[-drop]
  setorder(clean,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  stopifnot(all(d$RetainedKey %chin% clean$GameKey),!any(d$RemovedKey %chin% clean$GameKey),
    !is.unsorted(clean[Category=="Classical",Date]),nrow(g)-nrow(clean)==9)
  dest <- file.path(root,paste0("historical_results_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  stopifnot(dir.create(dest))
  fwrite(d,file.path(dest,"verified.csv"))
  fwrite(a[!SeqA %in% d$SeqA],file.path(dest,"open.csv"))
  saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
  print(d[,.(SeqA,Expected,PreviousDate,VerifiedDate)])
  cat(dest,"\n")
  ok <- TRUE
 }
 run()
})
