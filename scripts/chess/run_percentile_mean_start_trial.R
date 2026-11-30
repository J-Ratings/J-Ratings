# Genuine classical pass-two replay. No live install, scraping or website export.
local({
 execute <- function() {
  suppressPackageStartupMessages({library(data.table);library(dplyr);library(lubridate)})
  old_threads <- getDTthreads();setDTthreads(min(8L,old_threads));on.exit(setDTthreads(old_threads),add=TRUE)
  if (.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
   previous <- Sys.getlocale('LC_CTYPE');Sys.setlocale('LC_CTYPE','English_United States.utf8')
   on.exit(Sys.setlocale('LC_CTYPE',previous),add=TRUE)
  }
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/starting_rating_trials.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/percentile_mean_start_helpers.R',local=TRUE,encoding='UTF-8')
  base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  policy_path <- file.path(base,'reference/identity_resolution/active_policy.json')
  policy <- jsonlite::fromJSON(policy_path)
  parent <- file.path(base,'rebuilds',policy$rebuild_work)
  baseline <- file.path(parent,'top20_start_window_3y_v1')
  fingerprint <- chess_rebuild_fingerprint(base,policy_path)
  if (!file.exists(file.path(baseline,'installed.rds')) || !identical(readRDS(file.path(baseline,'rating_input_receipt.rds')),fingerprint)) stop('Validated installed baseline and unchanged pass-one inputs required.')
  output <- file.path(parent,'percent20_min15_mean_trial_v1');dir.create(output,recursive=TRUE,showWarnings=FALSE)
  live <- list.files(file.path(base,'Elo'),full.names=TRUE);live_hash <- tools::md5sum(live)
  code <- c('scripts/chess/run_percentile_mean_start_trial.R','scripts/chess/percentile_mean_start_helpers.R','scripts/chess/percentile_mean_start_trial.py','scripts/chess/starting_rating_trials.R','scripts/chess/monthly_rating_averages.py','scripts/chess/extend_historical_activity.py','scripts/chess/preview_era_spread.py')
  receipt <- list(inputs=fingerprint,code=tools::md5sum(code),players=tools::md5sum('Chess/data/classical/players.json'),starts=tools::md5sum(file.path(baseline,'retro_starts_classical.csv')))
  path <- file.path(output,'receipt.rds')
  if(file.exists(path)) {
   if(!identical(readRDS(path),receipt)) stop('Trial inputs changed; do not reuse these results.')
  } else chess_save_new_rds(receipt,path)
  run_python <- function(mode) {
   status <- system2('python',c(shQuote('scripts/chess/percentile_mean_start_trial.py'),mode,shQuote(output)))
   if(status!=0L) stop('Trial Python step failed: ',mode)
  }
  previous_trial <- file.path(parent,'percent20_min15_sd100_trial_v1')
  prior_receipt_path <- file.path(previous_trial,'receipt.rds')
  if(file.exists(prior_receipt_path)) {
   prior_receipt <- readRDS(prior_receipt_path)
   if(identical(prior_receipt$inputs,fingerprint) && identical(prior_receipt$players,receipt$players)) {
    for(cached in c('baseline_monthly.csv','baseline_players.json','pass1_monthly_updates.csv')) {
     if(!file.exists(file.path(output,cached)) && file.exists(file.path(previous_trial,cached))) stopifnot(file.copy(file.path(previous_trial,cached),file.path(output,cached)))
    }
   }
  }
  if(!file.exists(file.path(output,'baseline_monthly.csv'))) {
   if(system2('python',shQuote('scripts/chess/monthly_rating_averages.py'))!=0L) stop('Baseline summary failed.')
   stopifnot(file.copy(file.path(base,'reports/monthly_rating_averages/classical/monthly_averages.csv'),file.path(output,'baseline_monthly.csv')))
   stopifnot(file.copy('Chess/data/classical/players.json',file.path(output,'baseline_players.json')))
  }
  published <- jsonlite::fromJSON(file.path(output,'baseline_players.json'))$name
  # Reuse the validated first pass, not post-processed website ratings, for the reference.
  pass1 <- sort(list.files(file.path(baseline,'pass1/classical'),pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE))
  if(!length(pass1)) stop('Baseline pass one missing.')
  if(!file.exists(file.path(output,'pass1_monthly_updates.csv'))) {
   cat('Reading validated pass-one histories to measure the top 20%, minimum 15.\n')
   parts <- lapply(pass1,function(p) chess_trial_history_summary(readRDS(p)$history,published)$updates)
   updates <- rbindlist(parts);setorder(updates,name,date,seq)
   fwrite(updates[,.SD[.N],by=.(name,month)],file.path(output,'pass1_monthly_updates.csv'))
   rm(parts,updates);gc(verbose=FALSE)
  }
  run_python('reference')
  starts <- fread(file.path(baseline,'retro_starts_classical.csv'))
  audit <- chess_percentile_starts(starts,fread(file.path(output,'pass1_reference.csv')))
  fwrite(audit,file.path(output,'starting_rating_comparison.csv'))
  jsonlite::write_json(list(formula='existing estimated start - reference mean + 2500; targets outside 0..6000 held unchanged and flagged',
   reference='Validated pass one; top ceil(20% of active public-career-eligible players), minimum 15 or all available. Includes player if already present.',
   time='Mean of monthly reference means over prior 12 completed months; available months at history start. No SD scaling.',
   scope='All non-NN starts, including performance and fallback starts. Existing debut safeguard is incorporated before transformation. Missing reference mean leaves start unchanged; SD is not used.',
   model='Full chronological pass-two replay; unchanged Elo formula, K factors, games and identity policy. No display adjustment and no live installation.'),file.path(output,'method.json'),auto_unbox=TRUE,pretty=TRUE)
  cat(sum(abs(audit$new_start-audit$performance_rating)>1e-8),'starts change;',sum(audit$reference_status=='unavailable'),'lack a usable reference;',sum(audit$reference_status=='out_of_bounds_unchanged'),'extreme targets held unchanged.\n')
  if(isTRUE(getOption('chess.percentile_trial.plan_only',FALSE))) {cat('Plan checked; no replay run.\n');return(invisible(NULL))}
  prepared <- readRDS(file.path(parent,'prepared_games.rds'))
  if(!identical(prepared$identity_policy$id,policy$policy_id)) stop('Prepared identity policy differs.')
  games <- as.data.table(prepared$games)[Category=='Classical']
  if(readRDS(tail(pass1,1))$end!=nrow(games)) stop('Incomplete pass one.')
  parsed <- parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
  for(expr in parsed) if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&as.character(expr[[2]])=='run_chess_calculation') eval(expr)
  engine <- new.env(parent=environment())
  for(name in names(prepared$settings)) assign(name,prepared$settings[[name]],envir=engine)
  for(expr in as.list(body(run_chess_calculation))[-1]) if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&as.character(expr[[2]]) %in% c('expected_score','opponent_weight','run_elo_checkpoint_category')) eval(expr,engine)
  cat('Reusing validated pass one; replaying ALL classical games with revised starts.\n')
  result <- chess_run_pass(games,'Classical',file.path(output,'trial/pass2'),engine$run_elo_checkpoint_category,start_map=setNames(audit$new_start,audit$name))
  parts <- lapply(result$files,function(p) chess_trial_history_summary(readRDS(p)$history,published))
  updates <- rbindlist(lapply(parts,`[[`,'updates'));setorder(updates,name,date,seq)
  fwrite(updates[,.SD[.N],by=.(name,month)],file.path(output,'trial/monthly_updates.csv'))
  peaks <- rbindlist(lapply(parts,`[[`,'peaks'));setorder(peaks,name,-peak,peak_date)
  fwrite(merge(unique(peaks,by='name'),as.data.table(result$final),by='name'),file.path(output,'trial/players.csv'))
  stopifnot(identical(live_hash,tools::md5sum(live)),identical(fingerprint,chess_rebuild_fingerprint(base,policy_path)))
  run_python('report')
  cat('\nTRIAL COMPLETE. Live ratings and website unchanged.\nReports:',output,'\n')
 }
 execute()
})
