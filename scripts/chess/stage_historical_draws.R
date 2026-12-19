# Restore uncertain draws from the original inputs into a separate staging area.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function() {
    ok <- FALSE
    tictoc::tic("Chess draw review")
    on.exit({tictoc::toc(); audit_sound(ok)})
    if (.Platform$OS.type=="windows") stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
    library(data.table)
    base <- "Chess/pipeline_data"
    root <- file.path(base,"rebuilds")
    first <- file.path(root,"historical_dedup_20261219_120058")
    last <- file.path(root,"historical_conflicts_20261219_121510")
    d <- fread(file.path(base,"reports/draw_review.csv"),encoding="UTF-8",colClasses=list(character=c("RoundA","RoundB")))
    ledger <- rbindlist(lapply(c(first,last),function(p)
      fread(file.path(p,"removed.csv"),select=c("SeqA","SeqB","KeepSeq","SetAsideSeq","KeepKey","RemovedKey","MoveHash"),encoding="UTF-8")))
    d <- merge(d,ledger,by=c("KeepSeq","SetAsideSeq","MoveHash"))
    stopifnot(nrow(d)==694,!anyDuplicated(d$RemovedKey))
    d[,Restore:=!(DateA==DateB & grepl("^[0-9]{4}[.][0-9]{2}[.][0-9]{2}$",DateA) &
      RoundA==RoundB & grepl("^[1-9][0-9]*$",RoundA))]
    x <- d[Restore==TRUE]
    stopifnot(nrow(x)==688)
    work <- jsonlite::fromJSON(file.path(base,"reference/identity_resolution/active_policy.json"))$rebuild_work
    orig <- readRDS(file.path(root,work,"prepared_games.rds"))$games
    setDT(orig)
    stopifnot(sum(orig$GameKey %chin% x$RemovedKey)==nrow(x))
    add <- orig[match(x$RemovedKey,GameKey)]
    rm(orig)
    stopifnot(all(add$Category=="Classical" & add$White==x$White & add$Black==x$Black &
      add$Result=="1/2-1/2" & add$GameKey==x$RemovedKey))
    m <- fread(file.path(first,"known_months.csv"),encoding="UTF-8")
    j <- match(x$SetAsideSeq,m$OriginalSeq)
    ix <- which(!is.na(j))
    stopifnot(length(ix)==58,all(m$OriginalDate[j[ix]]==ifelse(x$SetAsideSeq==x$SeqA,x$DateA,x$DateB)[ix]))
    add[,DayEstimatedFromMonth:=FALSE]
    add[ix,DayEstimatedFromMonth:=TRUE]
    add[ix,Date:=as.Date(paste0(m$KnownMonth[j[ix]],"-15"))]
    add[,HistoricalRoundEvidence:=NA_integer_]
    g <- readRDS(file.path(last,"games.rds"))
    setDT(g)
    stopifnot(all(d$KeepKey %chin% g$GameKey),!any(d$RemovedKey %chin% g$GameKey))
    g[GameKey %chin% x$KeepKey,HistoricalRoundEvidence:=NA_integer_]
    final <- rbindlist(list(g,add),use.names=TRUE)
    setorder(final,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    stopifnot(final[Category=="Classical" & as.character(Date)<"2000-01-01",.N]==687951,
      sum(final$GameKey %chin% x$RemovedKey)==688,!any(d[Restore==FALSE,RemovedKey] %chin% final$GameKey),
      sum(final$DayEstimatedFromMonth)==71109)
    dest <- file.path(root,paste0("historical_draws_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    stopifnot(dir.create(dest))
    fwrite(d,file.path(dest,"draw_decisions.csv"))
    saveRDS(final,file.path(dest,"games.rds"),compress=FALSE)
    cat(dest,"\n")
    ok <- TRUE
  }
  run()
})

