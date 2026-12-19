# Only apply within-event round estimates. Links and gaps remain review-only.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function() {
    ok <- FALSE
    tictoc::tic("Chess round dates")
    on.exit({tictoc::toc(); audit_sound(ok)})
    if (.Platform$OS.type=="windows") stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
    library(data.table)
    base <- "Chess/pipeline_data"
    root <- file.path(base,"rebuilds")
    expanded <- identical(Sys.getenv("CHESS_ROUND_SCOPE"),"expanded")
    d <- fread(file.path(base,"reports/tournament_dates.csv"),encoding="UTF-8")
    if(expanded) d <- rbind(d,fread(file.path(base,"reports/tournament_dates_review.csv"),encoding="UTF-8"))
    stopifnot(!anyDuplicated(d$GameKey))
    g <- readRDS(file.path(root,"historical_draws_20261219_121857/games.rds"))
    setDT(g)
    h <- fread(file.path(base,"Elo/game_history_classical.csv"),select=c("Seq","GameKey","Date","Event","White","Black","Result"),encoding="UTF-8")
    key <- function(x) sub("[|]identity:.*$","",x)
    anchors <- strsplit(d$AnchorSeqs,"|",fixed=TRUE)
    ids <- unique(c(d$Seq,as.integer(unlist(anchors))))
    h <- h[match(ids,Seq)]
    pool <- which(g$Category=="Classical" & as.character(g$Date)<"2000-01-01")
    k <- key(g$GameKey[pool])
    hk <- key(h$GameKey)
    p <- pool[match(hk,k)]
    good <- !is.na(p) & !(hk %chin% k[duplicated(k)]) & g$Event[p]==h$Event &
      g$White[p]==h$White & g$Black[p]==h$Black & g$Result[p]==h$Result
    good[is.na(good)] <- FALSE
    t <- match(d$Seq,h$Seq)
    stopifnot(length(pool)==687951L,!anyDuplicated(d$Seq),all(d$GameKey==h$GameKey[t]),
      all(lengths(anchors)==d$Support),all(d$Support>=(if(expanded) 1L else 3L)))
    valid <- vapply(seq_len(nrow(d)),function(i) {
      j <- match(as.integer(anchors[[i]]),h$Seq)
      a <- p[t[i]]
      isTRUE(good[t[i]] && all(good[j]) && length(unique(j))==d$Support[i] &&
        all(g$Date[p[j]]==d$EstimatedDate[i]) && all(g$Event[p[j]]==d$Event[i]) &&
        (is.na(g$HistoricalRoundEvidence[a]) || g$HistoricalRoundEvidence[a]==d$EvidenceRound[i]) &&
        (g$DayEstimatedFromMonth[a] || g$Date[a]==h$Date[t[i]]))
    },logical(1))
    stopifnot(sum(valid & d$Support>=3)==401L)
    d[,Applied:=valid]
    d[,PreviousDate:=g$Date[p[t]]]
    d[,PreviousMonthEstimate:=g$DayEstimatedFromMonth[p[t]]]
    take <- which(valid)
    idx <- p[t[take]]
    old <- copy(g$Date)
    g[,DayEstimatedFromRound:=FALSE]
    g[idx,Date:=as.Date(d$EstimatedDate[take])]
    g[idx,DayEstimatedFromMonth:=FALSE]
    g[idx,DayEstimatedFromRound:=TRUE]
    g[idx,HistoricalRoundEvidence:=as.integer(d$EvidenceRound[take])]
    stopifnot(length(idx)>0,!anyDuplicated(idx),identical(old[-idx],g$Date[-idx]),
      all(g$Date[idx]==d$EstimatedDate[take]),all(format(old[idx],"%Y")==format(g$Date[idx],"%Y")))
    setorder(g,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    stopifnot(!is.unsorted(g[Category=="Classical",Date]))
    dest <- file.path(root,paste0("historical_tournaments_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    stopifnot(dir.create(dest))
    fwrite(d,file.path(dest,"round_dates.csv"))
    saveRDS(g,file.path(dest,"games.rds"),compress=FALSE)
    print(d[,.(rows=.N,changed=sum(EstimatedDate!=PreviousDate),months=sum(PreviousMonthEstimate)),by=.(Applied,SupportGroup=pmin(Support,3L))])
    cat(dest,"\n")
    ok <- TRUE
  }
  run()
})

