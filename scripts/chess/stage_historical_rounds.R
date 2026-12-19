# Stage only. Never replace the active preparation or install ratings.
local({
  source("scripts/chess/historical_audit.R", local=TRUE)
  run <- function() {
    ok <- FALSE
    tictoc::tic("Stage Chess duplicates")
    on.exit({tictoc::toc(); audit_sound(ok)})
    if (.Platform$OS.type=="windows") stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
    library(data.table)
    base <- "Chess/pipeline_data"
    dates <- identical(Sys.getenv("CHESS_DUPLICATE_STAGE"),"date_conflicts")
    review <- file.path(base,if(dates) "reports/date_conflict_evidence.csv" else "reports/round_evidence.csv")
    input <- file.path(base,if(dates) "rebuilds/historical_rounds_20261219_121321/games.rds" else "rebuilds/historical_eligibility_20261219_121041/games.rds")
    dest <- file.path(base,"rebuilds",paste0(if(dates) "historical_conflicts_" else "historical_rounds_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    d <- fread(review,colClasses=list(character=c("FlagsA","FlagsB","EventA","EventB")),encoding="UTF-8")[Decision=="proposed"]
    stopifnot(nrow(d)==(if(dates) 583L else 10247L),!anyDuplicated(c(d$KeepSeq,d$SetAsideSeq)),
      all((d$KeepSeq==d$SeqA & d$SetAsideSeq==d$SeqB) | (d$KeepSeq==d$SeqB & d$SetAsideSeq==d$SeqA)),
      all(d$FlagsA=="" & d$FlagsB==""))
    h <- fread(file.path(base,"Elo/game_history_classical.csv"),encoding="UTF-8",
      select=c("Seq","GameKey","White","Black","Result","Event","Date"))
    h <- h[Seq %in% c(d$KeepSeq,d$SetAsideSeq)]
    stopifnot(nrow(h)==2*nrow(d),!anyDuplicated(h$Seq))
    for (side in c("A","B")) {
      v <- h[match(d[[paste0("Seq",side)]],Seq)]
      stopifnot(all(v$White==d$White & v$Black==d$Black & v$Result==d$Result &
        v$Event==d[[paste0("Event",side)]]))
    }
    g <- readRDS(input)
    setDT(g)
    # Identity policy suffixes can change between preparations. Verify every
    # original key and both canonical players before accepting a match.
    key <- function(x) sub("[|]identity:.*$", "", x)
    ids <- key(h$GameKey)
    if(dates) stopifnot(all(d$OtherPairings>=1 & d$OrderedRounds>=2)) else stopifnot(all(d$MatchedGames>=10L & d$PlayersAcrossRounds>=2L))
    pool <- which(g$Category=="Classical" & as.character(g$Date)<"2000-01-01")
    k <- key(g$GameKey[pool])
    pos <- pool[match(ids,k)]
    message("Matched ",sum(!is.na(pos))," of ",length(ids)," records")
    stopifnot(length(pool)==(if(dates) 687846L else 698057L))
    valid <- !is.na(pos) & !(ids %chin% ids[duplicated(ids)]) & g$White[pos]==h$White & g$Black[pos]==h$Black &
      g$Result[pos]==h$Result & g$Event[pos]==h$Event & (g$DayEstimatedFromMonth[pos] | as.character(g$Date[pos])==as.character(h$Date))
    valid <- valid & !(ids %chin% k[duplicated(k)])
    bad <- h$Seq[which(!valid | is.na(valid))]
    held <- d[KeepSeq %in% bad | SetAsideSeq %in% bad]
    print(head(held[,.(KeepSeq,SetAsideSeq,EventA,EventB)]))
    d <- d[!KeepSeq %in% bad & !SetAsideSeq %in% bad]
    stopifnot(nrow(d)>0)
    keep <- pos[match(d$KeepSeq,h$Seq)]
    drop <- pos[match(d$SetAsideSeq,h$Seq)]
    d[, `:=`(KeepKey=g$GameKey[keep],RemovedKey=g$GameKey[drop])]
    raw <- ifelse(d$KeepSeq==d$SeqA,d$DateA,d$DateB)
    known <- grepl("^[0-9]{4}[.](0[1-9]|1[012])[.]",raw)
    stopifnot(all(format(g$Date[keep[known]],"%Y-%m")==chartr(".","-",substr(raw[known],1,7))))
    if(!dates) g[,HistoricalRoundEvidence:=NA_integer_]
    prior <- sum(!is.na(g$HistoricalRoundEvidence))
    if(dates) stopifnot(prior==10211L,all(is.na(g$HistoricalRoundEvidence[c(keep,drop)])),
      all(format(g$Date[keep],"%Y.%m.%d")==raw),!any(g$DayEstimatedFromMonth[keep]))
    g[keep,HistoricalRoundEvidence:=as.integer(d$EvidenceRound)]
    d[,EstimatedRemoved:=g$DayEstimatedFromMonth[drop]]
    d[,EstimatedKept:=g$DayEstimatedFromMonth[keep]]
    clean <- g[-drop]
    stopifnot(sum(!is.na(clean$HistoricalRoundEvidence))==prior+nrow(d))
    stopifnot(nrow(clean)==nrow(g)-nrow(d),all(d$KeepKey %chin% clean$GameKey),
      !any(d$RemovedKey %chin% clean$GameKey))
    stopifnot(dir.create(dest))
    fwrite(held,file.path(dest,"held.csv"))
    fwrite(d,file.path(dest,"removed.csv"))
    saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
    cat("Pre-2000 classical",length(pool),"to",length(pool)-nrow(d),"\n",dest,"\n")
    ok <- TRUE
  }
  run()
})




