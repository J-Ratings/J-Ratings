# Offline two-pass review using the frozen top-20 debut list.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  trial <- function(){
    ok <- FALSE
    tictoc::tic("Classical integrity replay")
    on.exit({tictoc::toc();audit_sound(ok)},add=TRUE)
    if(!l10n_info()[["UTF-8"]]){
      old <- Sys.getlocale("LC_CTYPE")
      stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
      on.exit(Sys.setlocale("LC_CTYPE",old),add=TRUE)
    }
    suppressPackageStartupMessages({library(data.table);library(dplyr);library(lubridate)})
    base <- "Chess/pipeline_data"
    out <- file.path(base,"reports/integrity")
    if (identical(Sys.getenv("CHESS_REVIEW_TRIAL"),"podium")) out <- file.path(out,"podium")
    if (identical(Sys.getenv("CHESS_REVIEW_TRIAL"),"leaders")) out <- file.path(out,"podium","leaders")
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
    src <- readLines(file.path(out,"candidate.txt"),n=1)
    games <- readRDS(file.path(out,src))
    setDT(games)
    stopifnot(!anyDuplicated(games$ReviewID),!is.unsorted(games$Date),max(games$Date)==as.Date("2026-11-30"))
    top <- fread(file.path(live,"retro_start_ratings.csv"),encoding="UTF-8")[category=="Classical" & top20_debut==TRUE,.(name,debut_rank)]
    run_pass <- function(map=NULL){
      state <- NULL
      blocks <- list()
      first <- is.null(map)
      for(i in seq(1L,nrow(games),by=50000L)){
        j <- min(i+49999L,nrow(games))
        r <- engine$run_elo_checkpoint_category(games[i:j],"Classical",state_cat=state,start_map=map)
        state <- r$state
        stopifnot(nrow(r$history)==j-i+1L,all(is.finite(r$history$Rw_After)),all(is.finite(r$history$Rb_After)))
        if(first) blocks[[length(blocks)+1L]] <- chess_first_games_evidence(r$history,first_dates=debut,max_years=NULL)
        else blocks[[length(blocks)+1L]] <- as.data.table(r$history)[,.(Date,White,Black,WhiteScore,Rw_After,Rb_After,Event,Round,ReviewID=games$ReviewID[i:j])]
        if(j%%250000L==0L) message("Games calculated ",j)
      }
      rbindlist(blocks)
    }
    debut <- chess_first_play_dates(games)
    evidence <- run_pass()
    players <- unique(c(games$White,games$Black))
    orig <- chess_retro_starts(evidence,players)
    window <- chess_retro_starts(evidence[game_date<chess_start_window_end(first_date)],players)
    starts <- chess_targeted_starts(orig,window,top)
    fwrite(starts$audit,file.path(out,"candidate_starts.csv"))
    result <- run_pass(starts$map)
    stopifnot(identical(result$ReviewID,games$ReviewID),identical(result$White,games$White),identical(result$Black,games$Black))
    fwrite(result,file.path(out,"candidate_ratings.csv"))
    print(nrow(result))
    ok <- TRUE
  }
  trial()
})
