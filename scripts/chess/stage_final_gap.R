local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess archive follow-up")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  base <- "Chess/pipeline_data"
  out <- file.path(base,"reports/final_gap")
  d <- fread(file.path(out,"decisions.csv"),encoding="UTF-8",colClasses="character")
  a <- d[Decision=="restore",.(Date=as.Date(Played),White,Black,Round=RoundUsed,Result,Event,Category="Classical",
    DayEstimatedFromRound=Precision=="round",DayEstimatedFromMonth=Precision %chin% c("month","event"),
    SourceFile="Ajedrez Data - OTB.pgn",EvidenceSupported=FALSE,GameKey=paste0("archive|",Offset,"|",Digest))]
  a[,ResultCode:=match(Result,c("0-1","1/2-1/2","1-0"))-1L]
  a[,':='(WhiteScore=ResultCode/2,BlackScore=1-ResultCode/2)]
  stopifnot(!anyNA(a$Date),!anyNA(a$WhiteScore),!anyDuplicated(a$GameKey),!anyDuplicated(d[Decision=="restore",Digest]))
  g <- readRDS(file.path(base,"rebuilds/historical_elite_20261219_140315/games.rds"))
  setDT(g)
  hold <- g[Category=="Classical" & ((Date==as.Date("1966-07-01") & Event=="Havana olm" & Black=="Christiansen, Larry") |
    (Date==as.Date("1969-07-01") & Event=="JUG-24ch" & (White=="Nikolic, Predrag" | Black=="Nikolic, Predrag")))]
  stopifnot(nrow(hold)==11L)
  fwrite(hold,file.path(out,"held.csv"))
  check <- merge(g[,.(White,Black,Date,Category,Event,Year=year(Date))],a[,.(White,Black,Year=year(Date))],by=c("White","Black","Year"))
  print(check)
  stopifnot(!nrow(check))
  clean <- rbindlist(list(g[!GameKey %chin% hold$GameKey],a),use.names=TRUE,fill=TRUE)
  setorder(clean,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  x <- clean[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore)]
  stopifnot(nrow(x)==703371L+nrow(a)-nrow(hold))
  dest <- file.path(base,"rebuilds",paste0("historical_archive_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  stopifnot(dir.create(dest),file.copy(file.path(out,c("decisions.csv","held.csv")),dest))
  saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
  fwrite(x,file.path(out,"latest.csv"))
  cat(dest,nrow(x),"games\n")
  ok <- TRUE
 }
 run()
})
