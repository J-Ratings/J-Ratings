# Source from the J-Ratings root. No network access, Elo calculations or edits to inputs.
audit_sound <- function(success) {
  if (requireNamespace("beepr", quietly=TRUE)) {
    played <- tryCatch({
      wav <- if (success) system.file("sounds","microwave_ping_mono.wav",package="beepr") else
        file.path(Sys.getenv("WINDIR"), "Media", "Windows Exclamation.wav")
      clip <- audio::load.wave(wav)
      for (i in seq_len(if (success) 2L else 1L)) {
        audio::wait(audio::play(clip), timeout=4)
        if (i==1L && success) Sys.sleep(0.25)
      }
      TRUE
    }, error=function(e) {
      message("Audio fallback: ",conditionMessage(e))
      FALSE
    })
    if (played) return(invisible(NULL))
  }
  if (.Platform$OS.type == "windows") {
    sound <- if (success) "Windows Ding.wav" else "Windows Exclamation.wav"
    command <- sprintf("(New-Object System.Media.SoundPlayer (Join-Path $env:WINDIR 'Media/%s')).PlaySync()", sound)
    status <- tryCatch(suppressWarnings(system2("powershell.exe",
      c("-NoProfile","-NonInteractive","-WindowStyle","Hidden","-Command",shQuote(command)),
      stdout=FALSE,stderr=FALSE)), error=function(e) 1L)
    if (isTRUE(status==0L)) return(invisible(NULL))
  }
  cat(if (success) "\a" else "\a\a")
}

audit_history <- function(last_year = 1999L, use_cache = TRUE, sample_rows = Inf,
                          root = "Chess/pipeline_data",
                          output = file.path(root, "reports", "historical_audit")) {
  start <- proc.time()[["elapsed"]]
  success <- FALSE
  timed <- requireNamespace("tictoc", quietly=TRUE)
  if (timed) tictoc::tic("Chess audit")
  on.exit({
    message(if (success) "Audit finished." else "Audit stopped before completion.")
    if (timed) tictoc::toc() else
      message(sprintf("Chess audit: %.2f seconds elapsed", proc.time()[["elapsed"]] - start))
    audit_sound(success)
  })
  suppressPackageStartupMessages(library(data.table))
  old <- setDTthreads(2L)
  on.exit(setDTthreads(old), add=TRUE, after=FALSE)
  cols <- c("Seq","Date","Event","Round","White","Black","Result","GameKey",
            "Rw_Before","Rb_Before")
  message("Reading rated classical games...")
  g <- fread(file.path(root,"Elo","game_history_classical.csv"), select=cols,
             nrows=sample_rows, colClasses=list(character=cols[2:8]), encoding="UTF-8")
  stopifnot(all(cols %in% names(g)), !anyDuplicated(g$Seq), !anyNA(g$Date))
  g <- g[as.integer(substr(Date,1,4)) <= last_year]
  if (!nrow(g)) stop("No games in selected years")
  g[is.na(Event), Event := ""]
  g[is.na(Round), Round := ""]
  g[, Year := as.integer(substr(Date,1,4))]
  g[, Source := sub("^.*[|]", "", sub("[|]identity:.*$", "", GameKey))]
  g[, KeyCount := .N, by=GameKey]
  g[, MaxRating := pmax(Rw_Before,Rb_Before,0,na.rm=TRUE)]
  g[, c("Rw_Before","Rb_Before") := NULL]
  g[, Bucket := paste(Year,Event,sep=" | ")]
  g[, DateStatus := fcase(substr(Date,6,10)=="07-01","July 1 unverified",
                          substr(Date,6,10)=="01-01","January 1 unverified",
                          default="other unverified")]
  g[, `:=`(RawDate="", MoveHash="", SourceGame="")]
  # Link only unambiguous source records. Matching by date alone would hide errors.
  link <- function(r, mentor) {
    keys <- c("Year","Event","White","Black","Result","Source")
    r <- r[Year <= last_year & !is.na(Year)]
    ix <- g[Source %chin% r$Source, .(Seq,Year,Event,White,Black,Result,Source)]
    ix <- ix[!duplicated(ix,by=keys) & !duplicated(ix,by=keys,fromLast=TRUE)]
    r <- r[!duplicated(r,by=keys) & !duplicated(r,by=keys,fromLast=TRUE)]
    m <- merge(ix,r,by=keys)
    g[m,on="Seq",RawDate := i.RawDate]
    if (mentor) g[m,on="Seq",`:=`(MoveHash=i.MoveHash,SourceGame=i.SourceGame)]
    message("Linked ",nrow(m)," source rows")
  }
  pg <- file.path(root,"imports/pgnmentor/compiled_with_players/accepted_games.csv")
  if (file.exists(pg)) {
    p <- fread(pg,colClasses="character",encoding="UTF-8")
    link(p[,.(Year=as.integer(substr(Date,1,4)),Event,White=canonical_white,
              Black=canonical_black,Result,Source=paste0("pgnmentor__",source_file),
              RawDate=Date,SourceGame=source_game,
              MoveHash= fifelse(as.numeric(plies)>=20 & !nzchar(FEN),move_hash,""))],TRUE)
    rm(p)
  }
  cache <- file.path(root,"cache/extracted_pgn_rds_v2/Ajedrez Data - OTB.rds")
  if (use_cache && file.exists(cache)) {
    message("Reading large Ajedrez cache for original dates...")
    a <- readRDS(cache)
    if (is.data.frame(a) && all(c("DateRaw","White","Black","Event","Result") %in% names(a))) {
      setDT(a)
      link(a[substr(DateRaw,1,4) %chin% as.character(unique(g$Year)),
             .(Year=as.integer(substr(DateRaw,1,4)),Event,White,Black,Result,
               Source="Ajedrez Data - OTB.pgn",RawDate=DateRaw)],FALSE)
    } else warning("Unrecognised Ajedrez cache. Dates remain unverified.")
    rm(a)
    gc()
  }
  g[grepl("[?]|[.]00([.]|$)",RawDate),DateStatus := "partial source date"]
  g[grepl("^[0-9]{4}[.][0-9]{2}[.][0-9]{2}$",RawDate) &
      !grepl("[.]00",RawDate), DateStatus := fifelse(chartr(".","-",RawDate)==Date,
      "source agrees","source differs")]
  g[, ReviewDate := !DateStatus %chin% c("source agrees","other unverified")]
  message("Scanning dates, pairings and event names...")
  g[, SameDay := .N,by=.(Date,White,Black)]
  g[, SameRound := .N,by=.(Bucket,Round,White,Black)]
  g[, SameMoves := FALSE]
  g[!is.na(MoveHash) & nzchar(MoveHash), SameMoves := .N>1L,by=.(MoveHash,White,Black)]
  g[, RepeatPair := .N>1L,by=.(Bucket,White,Black,Result)]
  g[, KnownRound := grepl("^[1-9]",Round)]
  g[, DuplicateReview := SameMoves | (!ReviewDate & SameDay>1) |
      (SameRound>1 & KnownRound)]
  # A year-only date can collapse a whole match onto the same day.
  # Even GameKey can then be identical for two genuinely different games.
  g[, AmbiguousRepeat := !DuplicateReview & (KeyCount>1 | SameDay>1 | RepeatPair)]
  g[, Conflict := FALSE]
  g[ReviewDate==FALSE,Conflict := uniqueN(Result)>1L,by=.(Date,White,Black)]
  g[KnownRound==TRUE,Conflict := Conflict | uniqueN(Result)>1L,by=.(Bucket,Round,White,Black)]
  g[SameMoves==TRUE,Conflict := Conflict | uniqueN(Result)>1L,by=.(MoveHash,White,Black)]
  g[, RoundNo := suppressWarnings(as.integer(sub("^([0-9]+)[.][0-9]+$","\\1",Round)))]
  g[, Pair := paste(pmin(White,Black),pmax(White,Black),sep=" | ")]
  g[, WeakName := nchar(trimws(Event))<3 | tolower(trimws(Event)) %chin%
      c("unknown","?","-","casual","friendly","match","tournament","open")]
  people <- rbindlist(lapply(c("White","Black"),function(side)
    g[,.(Seq,Year,Date,Bucket,Player=get(side),ReviewDate)]))
  people[, Players := uniqueN(Player),by=Bucket]
  clashes <- people[ReviewDate==FALSE,.(Games=.N,Events=uniqueN(Bucket),
      Records=paste(Seq,collapse=";")),by=.(Player,Date)][Events>1]
  careers <- people[,.(First=min(Year),Last=max(Year),Games=.N),by=Player][Last-First>=60]
  reverse <- g[!ReviewDate & RoundNo>0,.(First=if(.N) min(Date) else NA_character_,
      Last=if(.N) max(Date) else NA_character_),by=.(Bucket,RoundNo)]
  setorder(reverse,Bucket,RoundNo)
  reverse[, PriorRoundStart := shift(First),by=Bucket]
  reverse <- reverse[First<PriorRoundStart]
  q <- g[,.(Games=.N,Dates=sum(ReviewDate),Partial=sum(DateStatus=="partial source date"),
      DuplicateRows=sum(DuplicateReview),AmbiguousRows=sum(AmbiguousRepeat),
      ConflictRows=sum(Conflict),Pairs=uniqueN(Pair),
      MaxPairGames=max(tabulate(match(Pair,unique(Pair)))),TopRating=round(max(MaxRating)),
      WeakName=any(WeakName),Sources=uniqueN(Source)),by=.(Bucket,Year,Event)]
  q[unique(people[,.(Bucket,Players)]),on="Bucket",Players := i.Players]
  q[, RoundAlert := Bucket %chin% reverse$Bucket]
  q[, Clash := Bucket %chin% people[clashes,on=.(Player,Date),nomatch=0,Bucket]]
  # Only test dense, small fields. These could still be Swiss or incomplete fields.
  q[, PossiblePairs := Players*(Players-1)/2]
  q[, FormatGuess := fcase(Players>=4 & Players<=24 & Games>=0.85*PossiblePairs &
      Pairs>=0.85*PossiblePairs & Games<PossiblePairs & MaxPairGames==1,"single",
      Players>=4 & Players<=24 & Games>=1.85*PossiblePairs & Games<2*PossiblePairs &
      MaxPairGames<=2 & Pairs>=0.95*PossiblePairs,"double",default="")]
  holes <- data.table(Bucket=character(),PlayerA=character(),PlayerB=character(),Observed=integer())
  if (any(nzchar(q$FormatGuess))) {
    holes <- g[q[nzchar(FormatGuess)],on="Bucket",{
      z <- combn(sort(unique(c(White,Black))),2)
      counts <- tabulate(match(Pair,paste(z[1,],z[2,],sep=" | ")),nbins=ncol(z))
      keep <- counts < if (i.FormatGuess[1]=="double") 2 else 1
      .(PlayerA=z[1,keep],PlayerB=z[2,keep],Observed=counts[keep])
    },by=.EACHI]
  }
  q[, Normal := gsub("[^[:alnum:]]","",tolower(Event))]
  q[, NameVariant := .N>1 & nzchar(Normal),by=.(Year,Normal)]
  q[, Priority := round(10*log1p(Dates)+8*log1p(DuplicateRows)+10*log1p(ConflictRows)+
      12*nzchar(FormatGuess)+5*WeakName+5*NameVariant+8*RoundAlert+5*Clash+
      pmax(0,TopRating-2400)/20+10*grepl("candidates|world champ|wch",Event,ignore.case=TRUE),1)]
  queue <- q[Dates+DuplicateRows+AmbiguousRows>0 | nzchar(FormatGuess) | WeakName | NameVariant | RoundAlert | Clash]
  setorder(queue,-Priority,Bucket)
  annual <- g[,.(Games=.N,July1=sum(substr(Date,6,10)=="07-01"),
      January1=sum(substr(Date,6,10)=="01-01"),Partial=sum(DateStatus=="partial source date"),
      ReviewDates=sum(ReviewDate),DuplicateRows=sum(DuplicateReview)),by=Year][order(Year)]
  summary <- g[,.(Games=.N,Events=uniqueN(Bucket),DateReview=sum(ReviewDate),
      ConfirmedPartial=sum(DateStatus=="partial source date"),DuplicateCandidates=sum(DuplicateReview),
      ConflictingRows=sum(Conflict),PossiblePairGaps=nrow(holes),Queue=nrow(queue),
      First=min(Date),Last=max(Date))]
  folder <- file.path(output,paste0(if(is.finite(sample_rows)) "sample-" else "audit-",
      format(Sys.time(),"%Y%m%d-%H%M%S")))
  if (!dir.create(folder,recursive=TRUE,showWarnings=FALSE)) stop("Cannot create new report folder")
  write <- function(x,name) fwrite(x,file.path(folder,paste0(name,".csv")))
  write(summary,"summary")
  write(annual,"annual")
  write(queue,"research_queue")
  write(q,"event_inventory")
  write(g[,.(Games=.N),by=.(Source,DateStatus)],"source_coverage")
  write(g[ReviewDate==TRUE],"date_review")
  write(g[DuplicateReview==TRUE][order(White,Black,Date)],"duplicate_review")
  write(g[AmbiguousRepeat==TRUE][order(White,Black,Date)],"ambiguous_repeats")
  write(holes,"possible_pair_gaps")
  write(reverse,"round_order")
  write(clashes,"same_day_events")
  write(careers,"long_careers")
  write(g[Bucket %chin% head(queue$Bucket,10)],"first_batch")
  print(summary)
  print(head(queue[,.(Bucket,Games,Dates,DuplicateRows,FormatGuess,Priority)],10))
  message("Reports complete: ",normalizePath(folder))
  success <- TRUE
  invisible(folder)
}

