# Classical-only experiments. Never installs ratings or exports the website.
local({
 execute <- function() {
  suppressPackageStartupMessages({library(data.table);library(dplyr);library(lubridate)})
  if (.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
    previous <- Sys.getlocale('LC_CTYPE');Sys.setlocale('LC_CTYPE','English_United States.utf8')
    on.exit(Sys.setlocale('LC_CTYPE',previous),add=TRUE)
  }
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/starting_rating_trials.R',local=TRUE,encoding='UTF-8')
  base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  policy_path <- file.path(base,'reference/identity_resolution/active_policy.json')
  policy <- jsonlite::fromJSON(policy_path)
  parent <- file.path(base,'rebuilds',policy$rebuild_work)
  baseline <- file.path(parent,'top20_start_window_3y_v1')
  if (!file.exists(file.path(baseline,'installed.rds'))) stop('Complete the normal two-pass rebuild first.')
  fingerprint <- chess_rebuild_fingerprint(base,policy_path)
  if (!identical(readRDS(file.path(baseline,'rating_input_receipt.rds')),fingerprint)) stop('Installed baseline inputs/code changed. Do not reuse its pass-one evidence.')
  output <- file.path(parent,'starting_rating_trials_v1');dir.create(output,recursive=TRUE,showWarnings=FALSE)
  live_files <- list.files(file.path(base,'Elo'),full.names=TRUE)
  live_hash <- tools::md5sum(live_files)
  own_code <- tools::md5sum(c('scripts/chess/run_starting_rating_trials.R','scripts/chess/starting_rating_trials.R','scripts/chess/summarise_starting_rating_trials.py'))
  receipt <- list(inputs=fingerprint,code=own_code,baseline_starts=tools::md5sum(file.path(baseline,'retro_starts_classical.csv')),
    baseline_players=tools::md5sum('Chess/data/classical/players.json'))
  receipt_path <- file.path(output,'receipt.rds')
  if (file.exists(receipt_path)) {
    if (!identical(readRDS(receipt_path),receipt)) stop('Trial inputs changed; do not resume these checkpoints.')
  } else chess_save_new_rds(receipt,receipt_path)
  ref_path <- file.path(output,'baseline_monthly.csv')
  if (!file.exists(ref_path)) {
    status <- system2('python',shQuote('scripts/chess/monthly_rating_averages.py'))
    if (status!=0L) stop('Baseline monthly summary failed.')
    stopifnot(file.copy(file.path(base,'reports/monthly_rating_averages/classical/monthly_averages.csv'),ref_path))
    stopifnot(file.copy('Chess/data/classical/players.json',file.path(output,'baseline_players.json')))
  }
  parsed <- parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
  for (expr in parsed) if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&as.character(expr[[2]])=='run_chess_calculation') eval(expr)
  prepared <- readRDS(file.path(parent,'prepared_games.rds'))
  if (!identical(prepared$identity_policy$id,policy$policy_id)) stop('Prepared identities differ from baseline.')
  games <- as.data.table(prepared$games)[Category=='Classical']
  engine <- new.env(parent=environment())
  for(name in names(prepared$settings)) assign(name,prepared$settings[[name]],envir=engine)
  wanted <- c('expected_score','opponent_weight','run_elo_checkpoint_category')
  for(expr in as.list(body(run_chess_calculation))[-1]) if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&as.character(expr[[2]]) %in% wanted) eval(expr,engine)
  starts <- fread(file.path(baseline,'retro_starts_classical.csv'))
  dates <- chess_first_play_dates(games)
  pass1 <- sort(list.files(file.path(baseline,'pass1/classical'),pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE))
  if (!length(pass1) || readRDS(tail(pass1,1))$end!=nrow(games)) stop('Complete baseline pass-one chunks are required.')
  cat('Reusing baseline pass one; only two alternative classical replays will run. Live ratings stay unchanged.\n')
  evidence <- rbindlist(lapply(pass1,function(p) chess_first_games_evidence(readRDS(p)$history,first_dates=dates)))
  trials <- chess_trial_starts(starts,evidence,fread(ref_path))
  fwrite(trials$audit,file.path(output,'starting_rating_comparison.csv'))
  jsonlite::write_json(list(top100_anchor=trials$anchor,reference='January 1920: mean of the 12 completed months before debut; top 100 or fewer available; correction begins in 1920',
    early_results='First 50 games within 3 years against opponents with 50 prior games; 25-game neutral weight at 2500 in the starting estimate only',
    scope='Only existing 2500_fallback starts change. Performance estimates, high-debut safeguard, NN and Elo engine unchanged.'),file.path(output,'method.json'),auto_unbox=TRUE,pretty=TRUE)
  if (isTRUE(getOption('chess.start_trials.plan_only',FALSE))) {
    for (variant in c('top100','early_results')) cat(variant,':',sum(abs(trials$audit[[paste0(variant,'_start')]]-trials$audit$performance_rating)>1e-8),'starts would change.\n')
    cat('Plan checked. No rating replays run.\n');return(invisible(NULL))
  }
  published <- jsonlite::fromJSON(file.path(output,'baseline_players.json'))$name
  for (variant in c('top100','early_results')) {
    column <- paste0(variant,'_start');audit <- trials$audit
    cat('\nTRIAL',variant,':',sum(abs(audit[[column]]-audit$performance_rating)>1e-8),'starts changed.\n')
    result <- chess_run_pass(games,'Classical',file.path(output,variant,'pass2'),engine$run_elo_checkpoint_category,
      start_map=setNames(audit[[column]],audit$name))
    parts <- lapply(result$files,function(p) chess_trial_history_summary(readRDS(p)$history,published))
    updates <- rbindlist(lapply(parts,`[[`,'updates'));setorder(updates,name,date,seq)
    updates <- updates[, .SD[.N],by=.(name,month)]
    fwrite(updates,file.path(output,variant,'monthly_updates.csv'))
    peaks <- rbindlist(lapply(parts,`[[`,'peaks'));setorder(peaks,name,-peak,peak_date)
    peaks <- unique(peaks,by='name')
    fwrite(merge(peaks,as.data.table(result$final),by='name'),file.path(output,variant,'players.csv'))
    rm(result,parts,updates,peaks);gc(verbose=FALSE)
  }
  if (!identical(live_hash,tools::md5sum(live_files))) stop('Live rating files changed during the experiment.')
  if (!identical(fingerprint,chess_rebuild_fingerprint(base,policy_path))) stop('Inputs changed during trials.')
  status <- system2('python',c(shQuote('scripts/chess/summarise_starting_rating_trials.py'),shQuote(output)))
  if(status!=0L) stop('Trial summaries failed; replay checkpoints are saved.')
  cat('\nTRIALS COMPLETE. Live ratings and website data were not changed.\nReports:',output,'\n')
 }
 execute()
})
