# Separate offline candidate. Keep the calendar review as an immutable baseline.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function(){
    ok <- FALSE
    tictoc::tic("Stage podium trial")
    on.exit({ tictoc::toc(); audit_sound(ok) },add=TRUE)
    if(!l10n_info()[["UTF-8"]]){
      old <- Sys.getlocale("LC_CTYPE")
      stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
      on.exit(Sys.setlocale("LC_CTYPE",old),add=TRUE)
    }
    library(data.table)
    base <- "Chess/pipeline_data/reports/integrity"
    leaders <- identical(Sys.getenv("CHESS_REVIEW_TRIAL"),"leaders")
    if(leaders) base <- file.path(base,"podium")
    out <- file.path(base,if(leaders) "leaders" else "podium")
    src <- readLines(file.path(base,"candidate.txt"),n=1L)
    stopifnot(src==(if(leaders) "classical_253023037f79.rds" else "classical_1c1436592f25.rds"))
    g <- as.data.table(readRDS(file.path(base,src)))
    read <- function(f) fread(file.path(out,paste0(f,".csv")),encoding="UTF-8")
    d <- fread(file.path(out,"dates.csv"),encoding="UTF-8",colClasses=c(Round="character"))
    exc <- read("removed")
    add <- read("restored")
    idx <- function(i) match(paste0("archive-adb6eb51-",i),g$ReviewID)
    di <- idx(d$Seq)
    ei <- idx(exc$Seq)
    stopifnot(nrow(g)==(if(leaders) 1215243L else 1215430L),!anyDuplicated(c(di,ei)),!anyNA(c(di,ei)),
      all(g$Date[di]==d$OldDate),all(g$White[ei]==exc$White),all(g$Black[ei]==exc$Black),
      all(c(g$Date[ei],g$Date[di],as.Date(d$Date),as.Date(add$Date))<as.Date("1995-01-01")))
    g[di, ':='(Date=as.Date(d$Date),Round=ifelse(is.na(d$Round)|d$Round=="",as.character(Round),d$Round),
      DayEstimatedFromMonth=d$Evidence=="estimated window",
      DayEstimatedFromRound=d$Evidence %in% c("estimated round","reconstructed pairing"))]
    extra <- add[,.(Date=as.Date(Date),White,Black,WhiteScore,BlackScore=1-WhiteScore,
      Category="Classical",Event,Round=as.character(Round),SourceFile=URL,
      ResultCode=as.integer(WhiteScore*2),Result=c("0-1","1/2-1/2","1-0")[1L+as.integer(WhiteScore*2)],
      EvidenceSupported=TRUE,DayEstimatedFromRound=FALSE,DayEstimatedFromMonth=FALSE,
      GameKey=paste("review",Event,Round,Hash,sep="|"))]
    extra[,ReviewID:=GameKey]
    trial <- rbindlist(list(g[-ei],extra),fill=TRUE,use.names=TRUE)
    setorder(trial,Date)
    stopifnot(!anyNA(trial$Date),!anyDuplicated(trial$ReviewID),all(trial$White!=trial$Black),
      all(trial$WhiteScore+trial$BlackScore==1),max(trial$Date)==as.Date("2026-11-30"))
    target <- tempfile("classical_",tmpdir=out,fileext=".rds")
    saveRDS(trial,target,compress=FALSE)
    writeLines(basename(target),file.path(out,"candidate.txt"))
    cat(nrow(trial),"games",target,"\n")
    ok <- TRUE
  }
  run()
})
