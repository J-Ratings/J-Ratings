# Local sensitivity test only. Keep starting ratings fixed to isolate game changes.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  trial <- function(){
    ok <- FALSE
    tictoc::tic("Classical sensitivity test")
    on.exit({tictoc::toc();audit_sound(ok)},add=TRUE)
    if(!l10n_info()[["UTF-8"]]){
      old <- Sys.getlocale("LC_CTYPE")
      stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
      on.exit(Sys.setlocale("LC_CTYPE",old),add=TRUE)
    }
    suppressPackageStartupMessages({library(data.table);library(dplyr);library(lubridate)})
    base <- "Chess/pipeline_data"
    out <- file.path(base,"reports/classical_review_2019")
    live <- file.path(base,"Elo")
    for(helper in c("performance_helpers","two_pass_helpers","identity_helpers"))
      source(paste0("scripts/chess/",helper,".R"),local=TRUE,encoding="UTF-8")
    engine <- new.env(parent=environment())
    cp <- readRDS(file.path(live,"checkpoint_latest_chess.rds"))
    stopifnot(as.character(cp$updated_to)=="2026-11-30")
    for(n in names(cp$settings)) assign(n,cp$settings[[n]],engine)
    rm(cp)
    for(expr in parse("scripts/chess/legacy/Chess Ratings - Calculation.R",encoding="UTF-8"))
      if(is.call(expr) && identical(expr[[1]],as.name("<-")) && identical(expr[[2]],as.name("run_chess_calculation"))) eval(expr)
    wanted <- c("expected_score","opponent_weight","run_elo_checkpoint_category","elo_gate_by_date","parse_history_date")
    for(expr in as.list(body(run_chess_calculation))[-1])
      if(is.call(expr) && identical(expr[[1]],as.name("<-")) && as.character(expr[[2]])[1] %in% wanted) eval(expr,engine)
    data <- as.data.table(readRDS(file.path(base,"rebuilds/historical_archive_20261219_141038/games.rds")))[Category=="Classical"]
    plan <- as.data.table(read.csv(file.path(out,"proposals.csv"),fileEncoding="UTF-8-BOM",colClasses="character"))
    bad <- setdiff(plan$GameKey,data$GameKey)
    if(length(bad)) {print(length(bad));print(head(bad,2))}
    stopifnot(!anyDuplicated(plan$GameKey),sum(data$GameKey %chin% plan$GameKey)==nrow(plan),
      all(plan[Keep!="",Keep] %chin% data$GameKey),!any(plan$Keep %chin% plan$GameKey))
    starts <- fread(file.path(live,"retro_start_ratings.csv"),encoding="UTF-8")[category=="Classical"]
    map <- setNames(starts$performance_rating,starts$name)
    focus <- c("Kasparov, Garry","Karpov, Anatoly","Botvinnik, Mikhail URS","Morozevich, Alexander")
    summarize_games <- function(h,scenario){
      h <- as.data.table(h)
      h[,Date:=as.character(Date)]
      h[,idx:=.I]
      both <- rbind(h[White %chin% focus,.(Player=White,Date,idx,Rating=Rw_After)],
                    h[Black %chin% focus,.(Player=Black,Date,idx,Rating=Rb_After)])
      setorder(both,idx)
      both[,.(Rating=last(Rating),Games=.N,Scenario=scenario),by=.(Player,Date)]
    }
    original <- fread(file.path(live,"game_history_classical.csv"),select=c("White","Black","Date","Rw_After","Rb_After"),encoding="UTF-8")
    stopifnot(nrow(original)==nrow(data))
    before <- summarize_games(original,"Original")
    rm(original)
    g <- data[!GameKey %chin% plan$GameKey]
    dates <- as.data.table(read.csv(file.path(out,"chronology.csv"),fileEncoding="UTF-8-BOM",colClasses="character"))
    ids <- match(dates$GameKey,g$GameKey)
    stopifnot(!anyNA(ids),!anyDuplicated(ids),all(as.character(g$Date[ids])==dates$OldDate),
              !anyNA(as.Date(dates$NewDate)),all(dates$NewDate<"2020-01-01"))
    g[,stable_order:=.I]
    g[ids,Date:=as.Date(dates$NewDate)]
    setorder(g,Date,stable_order)
    g[,stable_order:=NULL]
    message("Chronology changes ",length(ids))
    message("Trial games withheld ",nrow(plan))
    test <- engine$run_elo_checkpoint_category(g,"Classical",start_map=map)$history
    stopifnot(nrow(test)==nrow(g),all(is.finite(test$Rw_After)),all(is.finite(test$Rb_After)))
    result <- rbind(before,summarize_games(test,"Chronology"))
    stopifnot(uniqueN(result$Player)==4L)
    fwrite(result,file.path(out,"chronology_trial.csv"))
    print(result[,.(Peak=max(Rating),Games=sum(Games)),by=.(Player,Scenario)])
    ok <- TRUE
  }
  trial()
})



