# Isolated calculation dates. GameKey preserves original identity and source date.
local({
  source("scripts/chess/historical_audit.R", local=TRUE)
  run <- function() {
    ok <- FALSE
    tictoc::tic("Stage Chess month estimates")
    on.exit({tictoc::toc(); audit_sound(ok)})
    if (.Platform$OS.type=="windows") stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
    library(data.table)
    base <- "Chess/pipeline_data"
    src <- file.path(base,"rebuilds/historical_dedup_20261219_120058")
    dest <- file.path(base,"rebuilds",paste0("historical_months_",format(Sys.time(),"%Y%m%d_%H%M%S")))
    d <- fread(file.path(src,"known_months.csv"),encoding="UTF-8")
    stopifnot(nrow(d)==72201L,!anyDuplicated(d$OriginalSeq),
      all(grepl("^[0-9]{4}[.](0[1-9]|1[012])[.](00|[?][?])$",d$OriginalDate)),
      all(chartr(".","-",substr(d$OriginalDate,1,7))==d$KnownMonth))
    h <- fread(file.path(base,"Elo/game_history_classical.csv"),encoding="UTF-8",
      select=c("Seq","GameKey","White","Black","Result","Event","Date"))
    h <- h[match(d$OriginalSeq,Seq)]
    stopifnot(all(h$GameKey==d$GameKey),all(h$Date==d$RatedDate))
    g <- readRDS(file.path(src,"games.rds"))
    setDT(g)
    stopifnot(inherits(g$Date,"Date"),!"DayEstimatedFromMonth" %in% names(g))
    pool <- which(g$Category=="Classical" & as.character(g$Date)<"2000-01-01")
    stopifnot(length(pool)==698891L)
    key <- function(x) sub("[|]identity:.*$", "", x)
    ids <- key(d$GameKey)
    k <- key(g$GameKey[pool])
    p <- pool[match(ids,k)]
    valid <- !is.na(p) & !(ids %chin% k[duplicated(k)]) & !(ids %chin% ids[duplicated(ids)]) &
      g$Date[p]==d$RatedDate & g$White[p]==h$White & g$Black[p]==h$Black &
      g$Event[p]==h$Event & g$Result[p]==h$Result
    if ("ScheduleOriginalDate" %in% names(g)) valid <- valid & is.na(g$ScheduleOriginalDate[p])
    if ("DateExact" %in% names(g)) valid <- valid & !g$DateExact[p]
    take <- which(valid)
    idx <- p[take]
    a <- d[take]
    a[,CalculationDate:=as.Date(paste0(KnownMonth,"-15"))]
    a[,PreparedKey:=g$GameKey[idx]]
    stopifnot(length(idx)>0,!anyDuplicated(idx),!anyNA(a$CalculationDate),
      all(substr(a$KnownMonth,1,4)==format(a$RatedDate,"%Y")))
    before <- copy(g$Date)
    g[,DayEstimatedFromMonth:=FALSE]
    g[idx,`:=`(Date=a$CalculationDate,DayEstimatedFromMonth=TRUE)]
    stopifnot(all(g$Date[idx]==a$CalculationDate),identical(before[-idx],g$Date[-idx]))
    setorder(g,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    stopifnot(sum(g$DayEstimatedFromMonth)==nrow(a),!is.unsorted(g[Category=="Classical",Date]))
    stopifnot(dir.create(dest))
    fwrite(a,file.path(dest,"estimated_dates.csv"))
    fwrite(d[-take],file.path(dest,"held.csv"))
    saveRDS(g,file.path(dest,"games.rds"),compress=FALSE)
    cat("Estimated",nrow(a),"changed month",sum(format(a$RatedDate,"%Y-%m")!=a$KnownMonth),
      "held",nrow(d)-nrow(a),"\n",dest,"\n")
    ok <- TRUE
  }
  run()
})
