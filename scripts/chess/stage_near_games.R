# Review stage only. No production outputs.
local({
 source("scripts/chess/historical_audit.R",local=TRUE)
 run <- function(){
  ok <- FALSE
  tictoc::tic("Chess near copies and special games")
  on.exit({tictoc::toc();audit_sound(ok)})
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
  library(data.table)
  base <- "Chess/pipeline_data"
  reports <- file.path(base,"reports/historical_special")
  g <- readRDS(file.path(base,"rebuilds/historical_special_20261219_124418/games.rds"))
  setDT(g)
  pool <- which(g$Category=="Classical" & g$Date<as.Date("2000-01-01"))
  stopifnot(length(pool)==687932)
  k <- sub("[|]identity:.*$","",g$GameKey[pool])
  d <- fread(file.path(reports,"near_audit.csv"),encoding="UTF-8")[nzchar(Basis)]
  stopifnot(nrow(d)==34,!anyDuplicated(c(d$Keep,d$Drop)),all(d$ResultA==d$ResultB),
    all(d$FailedPlyA==0 & d$FailedPlyB==0),sum(k %chin% c(d$Keep,d$Drop))==2*nrow(d))
  keep <- pool[match(d$Keep,k)]
  drop <- pool[match(d$Drop,k)]
  for(ix in list(keep,drop)) stopifnot(!anyNA(ix),all(g$White[ix]==d$White & g$Black[ix]==d$Black &
    g$Result[ix]==d$ResultA & format(g$Date[ix],"%Y")==as.character(d$Year)))
  # Do not discard a refined date in favour of a less precise copy.
  quality <- function(ix) ifelse(g$DayEstimatedFromRound[ix],2L,ifelse(g$DayEstimatedFromMonth[ix],1L,0L))
  exact <- function(raw) grepl("^[0-9]{4}[.](0[1-9]|1[012])[.](0[1-9]|[12][0-9]|3[01])$",raw)
  qa <- ifelse(exact(d$DateA),3L,quality(pool[match(d$KeyA,k)]))
  qb <- ifelse(exact(d$DateB),3L,quality(pool[match(d$KeyB,k)]))
  flip <- which((d$Keep==d$KeyA & qa<qb) | (d$Keep==d$KeyB & qb<qa))
  if(length(flip)){
    tmp <- drop[flip];drop[flip] <- keep[flip];keep[flip] <- tmp
  }
  d[,RetainedKey:=g$GameKey[keep]]
  d[,RemovedKey:=g$GameKey[drop]]
  z <- fread(file.path(reports,"special_review.csv"),encoding="UTF-8")
  z[,Action:="Review"]
  z[Reason=="computer participant",Action:="Computer"]
  z[Reason=="thematic label" & Event %in% c("London theme m","Breslau theme m","Berlin Thema m",
    "Zweden thema","Thematic (Sicilian)","Thematic French","French Defence Theme Tournament"),Action:="Thematic"]
  z[Event=="Clock Exhibition" & White=="Kasparov, Garry" & Black=="Smirin, Ilia" &
    Result=="1/2-1/2" & year(Date)==1998,Action:="Clock simul"]
  z[Action=="Clock simul",SourceURL:="https://theweekinchess.com/html/twic185.html"]
  selected <- z[Action!="Review"]
  spec <- pool[g$GameKey[pool] %chin% selected$GameKey]
  stopifnot(identical(sort(g$GameKey[spec]),sort(selected$GameKey)),!any(spec %in% c(keep,drop)),
            sum(z$Action=="Computer")==25,sum(z$Action=="Clock simul")==1)
  clean <- g[-c(spec,drop)]
  stopifnot(nrow(clean)==nrow(g)-nrow(d)-nrow(selected),all(d$RetainedKey %chin% clean$GameKey),
    !any(c(d$RemovedKey,selected$GameKey) %chin% clean$GameKey),
    !is.unsorted(clean[Category=="Classical",Date]))
  dest <- file.path(base,"rebuilds",paste0("historical_near_",format(Sys.time(),"%Y%m%d_%H%M%S")))
  stopifnot(dir.create(dest))
  fwrite(d,file.path(dest,"duplicates.csv"))
  fwrite(z,file.path(dest,"special_decisions.csv"))
  saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
  print(z[,.N,by=Action])
  print(d[,.N,by=ResultA])
  cat(dest,length(pool)-length(spec)-length(drop),"\n")
  ok <- TRUE
 }
 run()
})
