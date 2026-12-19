local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess career recovery")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  base <- "Chess/pipeline_data"
  follow <- "--followup" %in% commandArgs(TRUE)
  out <- file.path(base,if(follow) "reports/gap_followup" else "reports/gap_preview")
  d <- read.csv(file.path(out,"decisions.csv"),fileEncoding="UTF-8-BOM",colClasses="character",na.strings=NULL,check.names=FALSE)
  if(follow) stopifnot(nrow(d)==11174L) else stopifnot(nrow(d)==29906L,!anyDuplicated(d$CleanupInputRow))
  a <- as.data.table(d[d$Decision=="restore",])
  stopifnot(nrow(a)>0,all(a$White!=a$Black),all(as.numeric(a$WhiteScore)+as.numeric(a$BlackScore)==1))
  g <- readRDS(file.path(base,"rebuilds",if(follow) "historical_gap_20261219_133438" else "historical_broad_20261219_130148","games.rds"))
  setDT(g)
  initial <- if(follow) 701800L else 685698L
  stopifnot(g[Category=="Classical" & Date<as.Date("2000-01-01"),.N]==initial,!anyDuplicated(a$GameKey))
  if(follow){
   suspect <- g[Category=="Classical" & ((Date==as.Date("1890-07-01") & Black=="Seger, Ruediger" & White=="Mieses, Jacques") |
    (Date==as.Date("1905-05-08") & White=="Prusikin, Michael" & Black=="Fischer, Johannes"))]
   stopifnot(nrow(suspect)==2L)
   fwrite(suspect,file.path(out,"quarantine.csv"))
   g <- g[!GameKey %chin% suspect$GameKey]
   initial <- initial-2L
   print(g[Date>=as.Date("1992-01-01") & Date<as.Date("1993-01-01") & grepl("Fischer",White) & grepl("Spassky",Black),.N,by=Category])
   a[DayEstimatedFromRound=="",DayEstimatedFromRound:="FALSE"]
  } else a[,DayEstimatedFromRound:="FALSE"]
  for(n in intersect(names(g),names(a))){
   x <- a[[n]]
   v <- g[[n]]
   x[x==""] <- NA_character_
   y <- if(inherits(v,"Date")) as.Date(x) else if(is.integer(v)) as.integer(x) else if(is.numeric(v)) as.numeric(x) else if(is.logical(v)) as.logical(x) else x
   stopifnot(!any(is.na(y)&!is.na(x)))
   set(a,j=n,value=y)
  }
  add <- a[,intersect(names(g),names(a)),with=FALSE]
  stopifnot(!anyNA(add$Date),!anyNA(add$WhiteScore),!any(add$GameKey %chin% g$GameKey))
  clean <- rbindlist(list(g,add),use.names=TRUE,fill=TRUE)
  setorder(clean,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  x <- clean[Category=="Classical" & Date<as.Date("2000-01-01"),.(Date,White,Black,WhiteScore)]
  stopifnot(nrow(x)==initial+nrow(a))
  dest <- file.path(base,"rebuilds",paste0("historical_gap_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  stopifnot(dir.create(dest))
  saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
  stopifnot(file.copy(file.path(out,"decisions.csv"),dest))
  fwrite(x,file.path(out,"latest.csv"))
  cat(dest,nrow(x),"games\n")
  ok <- TRUE
 }
 run()
})
