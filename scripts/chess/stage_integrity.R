# Staged classical inputs, independent of live updater. Retain source identifiers.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function(){
    ok <- FALSE
    tictoc::tic("Stage historical integrity review")
    on.exit({tictoc::toc(); audit_sound(ok)},add=TRUE)
    if(!l10n_info()[["UTF-8"]]){
      old <- Sys.getlocale("LC_CTYPE")
      stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
      on.exit(Sys.setlocale("LC_CTYPE",old),add=TRUE)
    }
    library(data.table)
    base <- "Chess/pipeline_data"
    out <- file.path(base,"reports/integrity")
    archive <- file.path(base,"rebuilds/historical_archive_20261219_141038/games.rds")
    stopifnot(unname(tools::md5sum(archive))=="adb6eb51203ca79f6850bdab8b550c7d")
    g <- as.data.table(readRDS(archive))[Category=="Classical"]
    read <- function(f) fread(file.path(out,paste0(f,".csv")),encoding="UTF-8")
    h <- fread(file.path(out,"history.csv"),select=c("Date","White","Black","WhiteScore","GameKey"),encoding="UTF-8")
    stopifnot(nrow(g)==1244710L,nrow(g)==nrow(h),all(g$Date==h$Date),
              all(g$WhiteScore==h$WhiteScore),identical(g$GameKey,gsub('""','"',h$GameKey,fixed=TRUE)))
    rm(h)
    drops <- rbind(read("withheld"),read("newyork_drops"))
    dates <- read("dates")
    ids <- read("aliases")
    title <- read("matches")
    stopifnot(!anyDuplicated(drops$Seq),!anyDuplicated(dates$Seq),!anyDuplicated(ids$Seq),
              !any(c(ids$Seq,dates$Seq) %in% drops$Seq),all(dates$Date<as.Date("2020-01-01")))
    overlay <- fread(file.path(out,"calendar/overlay.csv"),encoding="UTF-8",
                     strip.white=FALSE,colClasses=c(Round="character"))
    dup <- read("calendar/duplicates")
    forfeits <- read("calendar/forfeits")
    stopifnot(all(forfeits$Seq %in% overlay$Seq), !any(forfeits$Seq %in% dup$KeepSeq))
    overlay <- overlay[!Seq %in% forfeits$Seq]
    drops <- rbind(drops,forfeits[,.(Seq,Reason="confirmed unplayed")])
    stopifnot(!anyDuplicated(overlay$Seq),!anyDuplicated(dup$Seq),
              !any(c(overlay$Seq,dup$Seq,dup$KeepSeq) %in% drops$Seq),
              !any(c(overlay$Seq,dup$KeepSeq) %in% dup$Seq),
              all(dup$Plies>=36L),all(dup$KeepSeq %in% overlay$Seq),
              all(overlay$Date<as.Date("2020-01-01")))
    drops <- rbind(drops,dup[,.(Seq,Reason=paste("same scheduled moves",KeepSeq))])
    rows <- sort(unique(c(ids$Seq,dates$Seq,drops$Seq,overlay$Seq)))
    stopifnot(all(rows>0L),all(g$Date[rows]<as.Date("2024-01-01")))
    before <- g[rows,.(Seq=rows,GameKey,Date,Event,White,Black,Result)]
    g[ids$Seq,':='(White=ids$White,Black=ids$Black)]
    g[dates$Seq,':='(Date=as.Date(dates$Date),Round=as.character(dates$Round),
      DayEstimatedFromRound=dates$Evidence!="published",DayEstimatedFromMonth=FALSE)]
    mismatch <- which(g$Event[overlay$Seq]!=gsub('""','"',overlay$OriginalEvent,fixed=TRUE))
    if(length(mismatch)) print(head(data.table(idx=overlay$Seq[mismatch],source=g$Event[overlay$Seq[mismatch]],ledger=overlay$OriginalEvent[mismatch])))
    stopifnot(all(g$Date[overlay$Seq]==overlay$OldDate),all(g$Event[overlay$Seq]==gsub('""','"',overlay$OriginalEvent,fixed=TRUE)),
              all(g$White[dup$Seq]==dup$White),all(g$Black[dup$Seq]==dup$Black),
              all(g$WhiteScore[dup$Seq]==g$WhiteScore[dup$KeepSeq]))
    # Preserve original keys. A midpoint only identifies a month or event window.
    g[overlay$Seq, ':='(Date=as.Date(overlay$Date),
      Round=ifelse(is.na(overlay$Round) | overlay$Round=="",as.character(Round),overlay$Round),
      DayEstimatedFromMonth=overlay$Evidence %in% c("source month","estimated window"),
      DayEstimatedFromRound=overlay$Evidence %in% c("estimated round","estimated New Year","same round"))]
    changes <- cbind(before,g[rows,.(NewDate=Date,NewWhite=White,NewBlack=Black)])
    changes[drops,on="Seq",Reason:=i.Reason]
    changes[dates,on="Seq",Evidence:=i.Evidence]
    changes[overlay,on="Seq",Evidence:=i.Evidence]
    changes[is.na(Reason),Reason:=ifelse(White!=NewWhite | Black!=NewBlack,"identity","date")]
    fwrite(changes,file.path(out,"changes.csv"))
    # Source IDs sometimes use the cycle year for a rematch played years later.
    title[,Label:=paste("World Championship",paste(sort(unique(substr(Date,1,4))),collapse="-")),by=Match]
    ny <- read("newyork_games")
    ny[,Label:="New York 1927"]
    title <- rbind(title,ny[,names(title),with=FALSE])
    extra <- title[,.(Date=as.Date(Date),White,Black,WhiteScore,BlackScore=1-WhiteScore,
      Category="Classical",Event=Label,
      Round=as.character(Round),SourceFile=URL,ResultCode=as.integer(WhiteScore*2),
      Result=c("0-1","1/2-1/2","1-0")[1L+as.integer(WhiteScore*2)],
      EvidenceSupported=TRUE,DayEstimatedFromRound=FALSE,DayEstimatedFromMonth=FALSE,
      GameKey=paste("review",Match,Round,Hash,sep="|"))]
    g[,ReviewID:=paste0("archive-adb6eb51-",.I)]
    extra[,ReviewID:=GameKey]
    candidate <- rbindlist(list(g[-drops$Seq],extra),fill=TRUE,use.names=TRUE)
    setorder(candidate,Date)
    stopifnot(!anyNA(candidate$Date),all(candidate$WhiteScore+candidate$BlackScore==1),
      all(candidate$White!=candidate$Black),!anyDuplicated(candidate$ReviewID),
      nrow(candidate)==nrow(g)-nrow(drops)+nrow(title),
      identical(candidate[Date>=as.Date("2024-01-01"),GameKey],g[Date>=as.Date("2024-01-01"),GameKey]),
      max(candidate$Date)==as.Date("2026-11-30"))
    stopifnot(all(g$ResultCode==2*g$WhiteScore,na.rm=TRUE))
    cat(nrow(candidate),"staged games\n")
    fwrite(candidate[duplicated(GameKey) | duplicated(GameKey,fromLast=TRUE),.(GameKey,ReviewID,Date,Event,White,Black,Result)],file.path(out,"shared_keys.csv"))
    target <- tempfile("classical_",tmpdir=out,fileext=".rds")
    saveRDS(candidate,target,compress=FALSE)
    writeLines(basename(target),file.path(out,"candidate.txt"))
    cat(target,"\n")
    ok <- TRUE
  }
  run()
})

