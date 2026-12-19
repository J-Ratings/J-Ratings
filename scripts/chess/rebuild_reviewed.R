# One-off production migration of the reviewed November baseline.
local({
  source("scripts/chess/historical_audit.R",local=TRUE)
  run <- function(){
    ok <- FALSE
    tictoc::tic("Chess reviewed history, ratings and website")
    on.exit({tictoc::toc();audit_sound(ok)},add=TRUE)
    if(!l10n_info()[["UTF-8"]]){
      old <- Sys.getlocale("LC_CTYPE")
      stopifnot(nzchar(Sys.setlocale("LC_CTYPE","English_United States.utf8")))
      on.exit(Sys.setlocale("LC_CTYPE",old),add=TRUE)
    }
    suppressPackageStartupMessages({library(data.table);library(dplyr);library(readr);library(lubridate)})
    for (helper in c("performance_helpers","two_pass_helpers","identity_helpers"))
      source(paste0("scripts/chess/",helper,".R"),local=TRUE,encoding="UTF-8")
    legacy <- "scripts/chess/legacy/Chess Ratings - Calculation.R"
    for(expr in parse(legacy,encoding="UTF-8"))
      if(is.call(expr) && identical(expr[[1]],as.name("<-")) && identical(expr[[2]],as.name("run_chess_calculation"))) eval(expr)
    base <- file.path(normalizePath(getwd(),winslash="/"),"Chess/pipeline_data")
    live <- file.path(base,"Elo")
    archive <- file.path(base,"rebuilds/historical_archive_20261219_141038/games.rds")
    work <- file.path(base,"rebuilds/reviewed_november_adb6eb51")
    staged <- file.path(work,"outputs")
    policy <- file.path(base,"reference/identity_resolution/active_policy.json")
    identity_policy <- chess_load_identity_policy(base,policy)
    baseline_work <- file.path(base,"rebuilds",identity_policy$start_rank_baseline_work)
    categories <- c("Blitz","Rapid","Classical","Freestyle")
    histories <- paste0("game_history_",tolower(categories),".csv")
    inputs <- c(archive,policy,legacy,"scripts/chess/rebuild_reviewed.R",
       paste0("scripts/chess/",c("rating_policy","two_pass_helpers","performance_helpers","identity_helpers"),".R"),
       file.path(baseline_work,"outputs",histories))
    fingerprint <- function(){
      hashes <- tools::md5sum(inputs)
      stopifnot(!anyNA(hashes),unname(hashes[1])=="adb6eb51203ca79f6850bdab8b550c7d")
      hashes
    }
    hashes <- fingerprint()
    cpfile <- "checkpoint_latest_chess.rds"
    prepared <- readRDS(file.path(live,cpfile))
    stopifnot(as.character(prepared$updated_to)=="2026-11-30",
      identical(prepared$identity_policy,list(id=identity_policy$policy_id,checksum=identity_policy$checksum)),
      prepared$settings$K_NORMAL==20,prepared$settings$K_NEW==20,prepared$settings$START_R==2450,
      unname(tools::md5sum(file.path(live,"identity_cleanup.csv")))==prepared$cleanup_policy$ledger_md5)
    receipt <- file.path(work,"inputs.rds")
    if(file.exists(receipt)) stopifnot(identical(readRDS(receipt),hashes))
    installed <- file.path(work,"installed.rds")
    finish <- function(){
      stopifnot(identical(readRDS(installed),unname(tools::md5sum(file.path(live,cpfile)))))
      source("scripts/chess/02_write_json.R",local=TRUE,encoding="UTF-8")
      stopifnot(system2("powershell.exe",c("-NoProfile","-NonInteractive","-ExecutionPolicy","Bypass","-File","scripts/chess/compact/refresh_reviewed.ps1"))==0L)
    }
    if(file.exists(installed)){
      finish()
      ok <- TRUE
      return(invisible(NULL))
    }
    live_hash <- tools::md5sum(file.path(live,c(cpfile,histories,"processed_source_manifest.csv")))
    stopifnot(!anyNA(live_hash))
    games <- readRDS(archive)
    setDT(games)
    extra <- c("Gonzalez, V. [Gijon 1944]","Gallego, L. [Gijon 1944]","Mampel, M. [Gijon 1944]",
      "Rico, A. [Gijon 1944]","Perez, F. [Madrid 1945]","Sanz, J. [Madrid 1945]","Weber, Robert")
    stopifnot(setequal(setdiff(unique(c(games$White,games$Black)),identity_policy$identities$canonical_name),extra),
       !anyNA(games$Date),max(games$Date)==as.Date("2026-11-30"),
       all(games$WhiteScore+games$BlackScore==1),all(games$WhiteScore %in% c(0,.5,1)),
       games[Category=="Classical" & Date<as.Date("2000-01-01"),.N]==703432L,
       games[Category=="Classical" & Date>=as.Date("1992-01-01") & Date<as.Date("1993-01-01") &
         White %chin% c("Fischer, Robert J","Spassky, Boris V") & Black %chin% c("Fischer, Robert J","Spassky, Boris V"),.N]==30L)
    print(games[,.(Games=.N,First=min(Date),Last=max(Date)),by=Category])
    for(i in seq_along(categories)){
      current <- fread(file.path(live,histories[i]),select=c("Date","GameKey"),encoding="UTF-8")
      newer <- games[Category==categories[i] & Date>=as.Date("2000-01-01"),GameKey]
      stopifnot(identical(gsub('""','"',current[Date>=as.Date("2000-01-01"),GameKey],fixed=TRUE),newer))
    }
    if (any(chess_is_excluded_player(games$White) | chess_is_excluded_player(games$Black))) {
      stop("Prepared data contains excluded players. Run scripts/chess/prepare_player_exclusions.R before recalculating.")
    }
    engine_env <- new.env(parent = environment())
    for (name in names(prepared$settings)) assign(name, prepared$settings[[name]], envir = engine_env)
    wanted <- c("expected_score", "opponent_weight", "run_elo_checkpoint_category", "elo_gate_by_date", "parse_history_date")
    for (expr in as.list(body(run_chess_calculation))[-1]) {
      if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
          as.character(expr[[2]]) %in% wanted) eval(expr, engine_env)
    }
    categories <- c("Blitz", "Rapid", "Classical", "Freestyle")
    states <- list(); audits <- list()
    if(isTRUE(getOption("chess.review.check",FALSE))){
      for(pool in categories){
        sample <- games[Category==pool][1:20]
        trial <- engine_env$run_elo_checkpoint_category(sample,pool,state_cat=NULL,start_map=NULL)
        stopifnot(nrow(trial$history)==20L,all(is.finite(trial$history$Rw_After)))
      }
      cat("Archive, current histories and all four rating engine samples verified. No installation.\n")
      ok <- TRUE
      return(invisible(NULL))
    }
    dir.create(staged,recursive=TRUE,showWarnings=FALSE)
    if(!file.exists(receipt)) chess_save_new_rds(hashes,receipt)
    sink(file.path(work,"rebuild.log"),append=TRUE,split=TRUE)
    on.exit(sink(),add=TRUE,after=FALSE)
    total_started <- proc.time()[["elapsed"]]
    for (catg in categories) {
      cat("\n==========", catg, "==========\n")
      g <- games[Category == catg]
      started <- proc.time()[["elapsed"]]
      pass1 <- chess_run_pass(g, catg, file.path(work, "pass1", tolower(catg)), engine_env$run_elo_checkpoint_category)
      cat(sprintf("%s PASS 1: %.1fs elapsed in this invocation\n", catg, proc.time()[["elapsed"]] - started))
      first_dates <- chess_first_play_dates(g)
      evidence <- rbindlist(lapply(pass1$files, function(path) chess_first_games_evidence(readRDS(path)$history, first_dates = first_dates, max_years = NULL)))
      players <- unique(c(g$White, g$Black))
      original <- chess_retro_starts(evidence, players)
      window <- chess_retro_starts(evidence[game_date < chess_start_window_end(first_date)], players)
      baseline_path <- file.path(baseline_work, "outputs", paste0("game_history_", tolower(catg), ".csv"))
      if (!file.exists(baseline_path)) stop("Frozen original two-pass history is required for top-20 debut selection: ", baseline_path)
      top20 <- chess_top20_debuts(fread(baseline_path,
        select = c("Seq", "Date", "White", "Black", "Rw_Before", "Rb_Before", "Rw_After", "Rb_After")))
      if (!is.null(identity_policy)) {
        aliases <- setNames(identity_policy$identities$canonical_name,trimws(identity_policy$identities$name))
        mapped <- unname(aliases[trimws(top20$name)])
        top20[!is.na(mapped),name:=mapped[!is.na(mapped)]]
        setorder(top20,debut_rank)
        top20 <- unique(top20,by='name')
      }
      starts <- chess_targeted_starts(original, window, top20)
      fwrite(top20, file.path(work, paste0("top20_debut_baseline_", tolower(catg), ".csv")))
      cat("Top-20 debut safeguard lowered", sum(starts$audit$safeguard_applied), "of", length(players), "starting estimates; no increases.\n")
      starts$audit[, first_recorded_game := as.Date(unname(first_dates[name]))]
      starts$audit[, evidence_window_end_exclusive := chess_start_window_end(first_recorded_game)]
      starts$audit[, max_evidence_years := 3L]
      starts$audit[, category := catg]
      audits[[catg]] <- starts$audit
      fwrite(starts$audit, file.path(work, paste0("retro_starts_", tolower(catg), ".csv")))
      cat("Performance starts:", sum(starts$audit$qualifying_results >= 25L), "of", length(players), "players.\n")
      rm(evidence)
      started <- proc.time()[["elapsed"]]
      pass2 <- chess_run_pass(g, catg, file.path(work, "pass2", tolower(catg)),
                              engine_env$run_elo_checkpoint_category, start_map = starts$map)
      if (!is.null(identity_policy) && identity_policy$version == 2L) {
        if (!all(pass2$final$name %in% c(identity_policy$identities$canonical_name,extra))) {
          stop("Rating output contains a noncanonical alias; nothing installed.")
        }
        expected_names <- unique(c(g$White, g$Black))
        if (!setequal(pass2$final$name, expected_names)) stop("Rating output lost or added player identities; nothing installed.")
      }
      cat(sprintf("%s PASS 2: %.1fs elapsed in this invocation\n", catg, proc.time()[["elapsed"]] - started))
      history_path <- file.path(staged, paste0("game_history_", tolower(catg), ".csv"))
      for (i in seq_along(pass2$files)) {
        h <- readRDS(pass2$files[[i]])$history
        fwrite(h, history_path, append = i > 1L, col.names = i == 1L)
      }
      fwrite(pass2$final, file.path(staged, paste0("final_ratings_", tolower(catg), ".csv")))
      state <- pass2$state
      state$last_game_key <- tail(g$GameKey, 1)
      state$last_date <- max(as.Date(g$Date))
      states[[catg]] <- state
      # Same eligibility, rounding and peak-date tie rules as the normal pipeline.
      h <- read_csv(history_path, show_col_types = FALSE,
        col_select = c("Date", "White", "Black", "Rw_After", "Rb_After")) %>%
        mutate(Date = engine_env$parse_history_date(Date)) %>% filter(!is.na(Date))
      peak <- chess_peak_table(h) %>% filter(!chess_is_nn(Player))
      final <- pass2$final %>% rename(Player = name, final_rating = rating)
      if (tolower(catg) == "freestyle") {
        peak <- peak %>% left_join(final, by = "Player") %>% filter(!is.na(games) & games >= 10)
      } else {
        peak <- peak %>% mutate(req = chess_map_unique(peak_date, function(d) {
          gate <- engine_env$elo_gate_by_date(d); if (is.na(gate)) 0 else gate
        }, numeric(1))) %>% left_join(final, by = "Player") %>% filter(peak_rating >= req)
      }
      peak <- peak %>% select(Player, games, final_rating, peak_rating, peak_date) %>% arrange(desc(peak_rating), Player)
      fwrite(peak, file.path(staged, paste0("peak_ratings_", tolower(catg), ".csv")))
      rm(h, pass1, pass2, starts, g)
      gc(verbose = FALSE)
    }
    for(i in seq_along(categories)){
      test <- fread(file.path(staged,histories[i]),select=c("GameKey","Rw_After","Rb_After"),encoding="UTF-8")
      stopifnot(identical(gsub('""','"',test$GameKey,fixed=TRUE),games[Category==categories[i],GameKey]),
                all(is.finite(test$Rw_After)),all(is.finite(test$Rb_After)))
    }
    prepared$categories <- states
    prepared$saved_at <- Sys.time()
    prepared$historical_review <- list(snapshot=basename(dirname(archive)),digest=unname(hashes[1]),counts=games[,.N,by=Category])
    windows <- as.data.table(prepared$career_windows)
    spans <- rbindlist(list(games[,.(name=White,Date)],games[,.(name=Black,Date)]))[,.(first=min(Date),last=max(Date),games=.N),by=name]
    windows[spans,on="name",':='(first=i.first,last=i.last,games=i.games)]
    prepared$career_windows <- windows
    saveRDS(prepared,file.path(staged,cpfile))
    fwrite(rbindlist(audits),file.path(staged,"retro_start_ratings.csv"))
    stopifnot(identical(hashes,fingerprint()),identical(live_hash,tools::md5sum(names(live_hash))))
    stopifnot(system2("python",c("-B","scripts/chess/compact/refresh_reviewed.py","backup"))==0L)
    chess_install_rebuild(staged,live,file.path(work,"previous_live_outputs"))
    chess_save_new_rds(unname(tools::md5sum(file.path(live,cpfile))),installed)
    rm(games,prepared,spans,current,test,states,audits)
    gc()
    finish()
    cat("REVIEWED CHESS REBUILD AND ENCRYPTED SEED COMPLETE.\n")
    ok <- TRUE
  }
  run()
})
