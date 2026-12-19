# Apply the broader same-player near-match rule to the reviewed historical snapshot.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function(){
    ok <- FALSE
    tictoc::tic("Chess same-player near matches")
    on.exit({tictoc::toc();audit_sound(ok)})
    stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
    library(data.table)
    root <- "Chess/pipeline_data/rebuilds"
    g <- readRDS(file.path(root,"historical_results_20261219_125757/games.rds"))
    setDT(g)
    pool <- which(g$Category=="Classical" & g$Date<as.Date("2000-01-01"))
    stopifnot(length(pool)==687838L)
    keys <- sub("[|]identity:.*$","",g$GameKey[pool])
    allpairs <- as.data.table(read.csv(file.path("Chess/pipeline_data","reports/historical_special/near_audit.csv"),
      fileEncoding="UTF-8-BOM",colClasses="character",na.strings=NULL,check.names=FALSE))
    for(col in c("SeqA","SeqB","PliesA","PliesB","FailedPlyA","FailedPlyB")) set(allpairs,j=col,value=as.integer(allpairs[[col]]))
    d <- allpairs[ResultA==ResultB & Decision!="already excluded" & !nzchar(Basis)]
    stopifnot(nrow(d)==2166L,all(d$FailedPlyA==0 & d$FailedPlyB==0))
    nodes <- unique(rbindlist(lapply(c("A","B"),function(s) data.table(
      k=d[[paste0("Key",s)]],seq=d[[paste0("Seq",s)]],raw=d[[paste0("Date",s)]],
      rnd=d[[paste0("Round",s)]],plies=d[[paste0("Plies",s)]],
      white=d$White,black=d$Black,result=d$ResultA,yr=d$Year))))
    print(c(nrow(nodes),sum(keys %chin% nodes$k)))
    print(head(nodes[!k %chin% keys,.(seq,k)]))
    stopifnot(!anyDuplicated(nodes$k),!anyDuplicated(nodes$seq),
      sum(keys %chin% nodes$k)==nrow(nodes))
    pos <- pool[match(nodes$k,keys)]
    stopifnot(!anyNA(pos),all(g$White[pos]==nodes$white & g$Black[pos]==nodes$black &
      g$Result[pos]==nodes$result & format(g$Date[pos],"%Y")==as.character(nodes$yr)),
      !any(nodes$white=="NN" | nodes$black=="NN"))
    a <- match(d$KeyA,nodes$k)
    b <- match(d$KeyB,nodes$k)
    # Choose an actual neighbour as keeper. Never merge just by transitivity.
    nodes[,degree:=tabulate(c(a,b),nbins=.N)]
    nodes[,quality:=fcase(grepl("^[0-9]{4}[.](0[1-9]|1[012])[.](0[1-9]|[12][0-9]|3[01])$",raw),3L,
      g$DayEstimatedFromRound[pos],2L,g$DayEstimatedFromMonth[pos],1L,default=0L)]
    nodes[,knownRound:=grepl("^[2-9]$|^[1-9][0-9]+$",rnd) | !is.na(g$HistoricalRoundEvidence[pos])]
    priority <- with(nodes,order(-quality,-degree,-plies,-knownRound,seq))
    neighbours <- split(c(b,a),c(a,b))
    keeper <- integer(nrow(nodes))
    for(i in priority){
      if(keeper[i]!=0L) next
      keeper[i] <- i
      j <- neighbours[[as.character(i)]]
      keeper[j[keeper[j]==0L]] <- i
    }
    rem <- which(keeper!=seq_along(keeper))
    keep <- keeper[rem]
    stopifnot(all(keeper[keep]==keep),all(keeper>0L),all(keeper[a]!=a | keeper[b]!=b),
      all(nodes$quality[keep]>=nodes$quality[rem]))
    edge <- function(x,y) paste(pmin(x,y),pmax(x,y))
    ix <- match(edge(rem,keep),edge(a,b))
    stopifnot(!anyNA(ix))
    ledger <- d[ix]
    ledger[,RemovedKey:=g$GameKey[pos[rem]]]
    ledger[,RetainedKey:=g$GameKey[pos[keep]]]
    ledger[,RemovedDate:=g$Date[pos[rem]]]
    ledger[,RetainedDate:=g$Date[pos[keep]]]
    ledger[,DifferentFullDates:=nodes$quality[rem]==3L & RemovedDate!=RetainedDate]
    ledger[,ShortDraw:=ResultA=="1/2-1/2" & pmin(PliesA,PliesB)<40]
    d[,KeeperA:=nodes$seq[keeper[a]]]
    d[,KeeperB:=nodes$seq[keeper[b]]]
    clean <- g[-pos[rem]]
    stopifnot(!any(ledger$RemovedKey %chin% clean$GameKey),
      all(ledger$RetainedKey %chin% clean$GameKey),!anyDuplicated(ledger$RemovedKey),
      nrow(clean)==nrow(g)-nrow(ledger),!is.unsorted(clean[Category=="Classical",Date]))
    dest <- file.path(root,paste0("historical_broad_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    stopifnot(dir.create(dest))
    fwrite(ledger,file.path(dest,"removed.csv"))
    fwrite(d,file.path(dest,"pairs.csv"))
    fwrite(ledger[ShortDraw==TRUE | DifferentFullDates==TRUE],file.path(dest,"sensitive.csv"))
    saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
    print(ledger[,.(removed=.N,shortDraws=sum(ShortDraw),differentDates=sum(DifferentFullDates)),by=ResultA])
    print(ledger[White=="Kasparov, Garry" | Black=="Kasparov, Garry",.N])
    cat(dest,"remaining",length(pool)-nrow(ledger),"\n")
    ok <- TRUE
  }
  run()
})


