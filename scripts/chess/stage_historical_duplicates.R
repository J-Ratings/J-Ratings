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
    review <- file.path(base,"reports/duplicate_review_20261219_115749_740412/decisions.csv")
    work <- jsonlite::fromJSON(file.path(base,"reference/identity_resolution/active_policy.json"))$rebuild_work
    input <- file.path(base,"rebuilds",work,"prepared_games.rds")
    dest <- file.path(base,"rebuilds",paste0("historical_dedup_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    d <- fread(review,encoding="UTF-8")[Decision=="proposed"]
    stopifnot(nrow(d)==14043L,!anyDuplicated(c(d$KeepSeq,d$SetAsideSeq)),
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
    prepared <- readRDS(input)
    g <- as.data.table(prepared$games)
    # Identity policy suffixes can change between preparations. Verify every
    # original key and both canonical players before accepting a match.
    key <- function(x) sub("[|]identity:.*$", "", x)
    ids <- key(h$GameKey)
    stopifnot(!anyDuplicated(ids))
    pool <- which(g$Category=="Classical" & as.character(g$Date)<"2000-01-01")
    k <- key(g$GameKey[pool])
    pos <- pool[match(ids,k)]
    message("Matched ",sum(!is.na(pos))," of ",length(ids)," records")
    valid <- !is.na(pos) & g$White[pos]==h$White & g$Black[pos]==h$Black &
      g$Result[pos]==h$Result & g$Event[pos]==h$Event & as.character(g$Date[pos])==as.character(h$Date)
    valid <- valid & !(ids %chin% k[duplicated(k)])
    bad <- h$Seq[which(!valid | is.na(valid))]
    held <- d[KeepSeq %in% bad | SetAsideSeq %in% bad]
    print(head(held[,.(KeepSeq,SetAsideSeq,EventA,EventB)]))
    d <- d[!KeepSeq %in% bad & !SetAsideSeq %in% bad]
    stopifnot(nrow(d)>0)
    keep <- pos[match(d$KeepSeq,h$Seq)]
    drop <- pos[match(d$SetAsideSeq,h$Seq)]
    d[, `:=`(KeepKey=g$GameKey[keep],RemovedKey=g$GameKey[drop])]
    clean <- g[-drop]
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

