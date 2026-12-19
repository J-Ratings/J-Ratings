# Run from repository root. Offline staging only.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function() {
    ok <- FALSE
    tictoc::tic("Chess historical eligibility")
    on.exit({tictoc::toc(); audit_sound(ok)})
    if (.Platform$OS.type=="windows") stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
    library(data.table)
    base <- "Chess/pipeline_data"
    src <- file.path(base,"rebuilds/historical_months_20261219_120306")
    ev <- file.path(base,"reports/historical_evidence_20261219_114936")
    g <- readRDS(file.path(src,"games.rds"))
    setDT(g)
    pre <- which(as.character(g$Date)<"2000-01-01")
    pool <- pre[g$Category[pre]=="Classical"]
    stopifnot(length(pool)==698891L,sum(g$DayEstimatedFromMonth)==72105L)
    h <- fread(file.path(base,"Elo/game_history_classical.csv"),encoding="UTF-8",
               select=c("Seq","GameKey","White","Black","Result","Event"))
    orig <- fread(file.path(ev,"proposals.csv"),encoding="UTF-8")
    repeated <- fread(file.path(ev,"repeated_moves.csv"),select="Seq")
    stopifnot(nrow(orig)==796L,!anyDuplicated(orig$Seq))
    key <- function(x) sub("[|]identity:.*$","",x)
    keys <- key(h$GameKey)
    ids <- key(g$GameKey[pool])
    pos <- match(ids,keys)
    valid <- !is.na(pos) & !(ids %chin% keys[duplicated(keys)]) &
      !(ids %chin% ids[duplicated(ids)]) & g$White[pool]==h$White[pos] &
      g$Black[pool]==h$Black[pos] & g$Result[pool]==h$Result[pos] & g$Event[pool]==h$Event[pos]
    # Repeated simul identifiers can be resolved as a group only if every
    # member has the same exclusion and the two counts agree.
    grouped <- rep(FALSE,length(pool))
    for (id in unique(ids[which(!valid & grepl(" sim$",g$Event[pool]))])) {
      ix <- which(ids==id)
      hx <- which(keys==id)
      if(length(ix)==length(hx) && all(h$Seq[hx] %in% orig[Proposal=="exclude simul",Seq]) &&
         all(g$Event[pool[ix]]==h$Event[hx])) {
        pos[ix] <- hx
        grouped[ix] <- TRUE
        valid[ix] <- TRUE
      }
    }
    seqs <- h$Seq[pos]
    initial <- orig$Proposal[match(seqs,orig$Seq)]
    pattern <- paste0("simul|handicap|\\b(odds|sim|blind\\w*|postal|telegraph\\w*|corresp\\w*|corr|armageddon|consult\\w*|",
      "fernschach|ICCF|IECG|e-?mail|tandem|exhib\\w*|giving|pawn and move|blitz\\w*|bullet|lightning|rapid\\w*|",
      "active|quick\\w*|speed|rpd|blz|schnell\\w*|allegro|semirapid\\w*|action)\\b|\\b[0-9]{1,2}\\s*(min|'|\\+\\d|m\\b)|\\bg\\s*/\\d")
    hit <- which(!is.na(initial) | grepl(pattern,g$Event[pool],ignore.case=TRUE,perl=TRUE))
    i <- pool[hit]
    a <- g[i,.(GameKey,Date,Event,White,Black,Result,SourceFile,DayEstimatedFromMonth)]
    a[,RowIndex:=i]
    a[,OriginalSeq:=seqs[hit]]
    a[,Initial:=initial[hit]]
    a[,VerifiedLink:=valid[hit]]
    a[,GroupOnly:=grouped[hit]]
    a[,Action:="Review"]
    a[,Reason:="ambiguous label"]
    label <- trimws(tolower(a$Event))
    detect <- function(pattern) grepl(pattern,label,perl=TRUE)
    sim <- detect(" (sim|simul|simultaneous)$")
    corr <- detect("\\b(corr|correspondence|iccf|iecg)\\b")
    a[which(sim),c("Action","Reason"):=list("Exclude","simul")]
    a[which(corr),c("Action","Reason"):=list("Exclude","correspondence")]
    # Initial minutes follow the existing project convention, including G/10.
    numeric_label <- "(?:\\bg\\s*/\\s*([0-9]{1,2})(?![0-9])|\\b([0-9]{1,2})\\s*(?:min\\b|'(?![0-9])))"
    parts <- regmatches(label,gregexpr(numeric_label,label,perl=TRUE))
    minutes <- vapply(parts,function(x) {
      if(length(x)!=1L) return(NA_integer_)
      as.integer(gsub("[^0-9]","",x))
    },integer(1))
    safe <- !sim & !corr & !detect("odds|handicap|blind|armageddon|consult|simul|[0-9]'\\s*[/0-9]")
    a[which(safe & minutes>=1 & minutes<10),Action:="Blitz"]
    a[which(safe & minutes>=10 & minutes<=30),Action:="Rapid"]
    a[Action %in% c("Rapid","Blitz"),Reason:="explicit minutes"]
    a[which(safe & minutes>30),c("Action","Reason"):=list("Retain","over 30 minutes")]
    a[is.na(VerifiedLink) | !VerifiedLink,c("Action","Reason"):=list("Review","check source link")]
    # Never transfer a possible second copy into a destination pool.
    signature <- function(x) paste(format(x$Date,"%Y"),x$White,x$Black,x$Result,sep="|")
    for (target in c("Rapid","Blitz")) {
      j <- which(a$Action==target)
      same <- signature(g[pre[ g$Category[pre]==target ]])
      s <- signature(a[j])
      risk <- s %chin% same | duplicated(s) | duplicated(s,fromLast=TRUE) | a$OriginalSeq[j] %in% repeated$Seq
      a[j[risk],c("Action","Reason"):=list("Review","possible duplicate before transfer")]
    }
    stopifnot(!anyNA(a$Action),all(a[GroupOnly==TRUE,Action]=="Exclude"),
      all(a[Initial=="move to Rapid",Action] %in% c("Rapid","Review")),
      all(a[Initial=="move to Blitz",Action] %in% c("Blitz","Review")))
    a[,InitialFlag:=!is.na(Initial)]
    print(a[, .N,by=.(InitialFlag,Action,Reason)])
    print(a[InitialFlag==TRUE, .N,by=.(Initial,Action)])
    print(a[Action %in% c("Rapid","Blitz"),.N,by=.(Action,Event)])
    for(target in c("Rapid","Blitz")) {
      j <- a[Action==target,RowIndex]
      if(length(j)) g[j,Category:=target]
    }
    drop <- a[Action=="Exclude",RowIndex]
    clean <- g[-drop]
    setorder(clean,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    stopifnot(!anyNA(clean$Category),nrow(clean)==nrow(g)-length(drop),
      !any(a[Action=="Exclude",GameKey] %chin% clean$GameKey),
      clean[Category=="Classical" & as.character(Date)<"2000-01-01",.N]==length(pool)-sum(a$Action %in% c("Exclude","Rapid","Blitz")))
    for(target in c("Rapid","Blitz")) stopifnot(all(a[Action==target,GameKey] %chin% clean[Category==target,GameKey]))
    dest <- file.path(base,"rebuilds",paste0("historical_eligibility_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    stopifnot(dir.create(dest))
    fwrite(a,file.path(dest,"decisions.csv"))
    fwrite(orig[!Seq %in% a$OriginalSeq],file.path(dest,"unmatched.csv"))
    saveRDS(clean,file.path(dest,"games.rds"),compress=FALSE)
    cat(dest,"\n")
    ok <- TRUE
  }
  run()
})

