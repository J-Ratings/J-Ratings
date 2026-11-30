# Isolated classical TWO-pass control: only K_NEW changes from 40 to 20.
local({
 execute <- function() {
  started <- proc.time()[['elapsed']]
  suppressPackageStartupMessages({library(data.table);library(dplyr);library(lubridate)})
  old_threads <- getDTthreads();setDTthreads(min(8L,old_threads));on.exit(setDTthreads(old_threads),add=TRUE)
  if(.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
   old_locale <- Sys.getlocale('LC_CTYPE');Sys.setlocale('LC_CTYPE','English_United States.utf8')
   on.exit(Sys.setlocale('LC_CTYPE',old_locale),add=TRUE)
  }
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/starting_rating_trials.R',local=TRUE,encoding='UTF-8')
  base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  policy_path <- file.path(base,'reference/identity_resolution/active_policy.json')
  policy <- jsonlite::fromJSON(policy_path)
  parent <- file.path(base,'rebuilds',policy$rebuild_work)
  baseline <- file.path(parent,'top20_start_window_3y_v1')
  fingerprint <- chess_rebuild_fingerprint(base,policy_path)
  stopifnot(identical(readRDS(file.path(baseline,'rating_input_receipt.rds')),fingerprint))
  output <- file.path(parent,'fixed_k20_two_pass_trial_v1');dir.create(output,recursive=TRUE,showWarnings=FALSE)
  live <- list.files(file.path(base,'Elo'),full.names=TRUE);live_hash <- tools::md5sum(live)
  top20_path <- file.path(baseline,'top20_debut_baseline_classical.csv')
  stopifnot(file.exists(top20_path),file.exists(file.path(parent,'prepared_games.rds')))
  receipt <- list(inputs=fingerprint,code=tools::md5sum(c('scripts/chess/run_fixed_k_two_pass_trial.R','scripts/chess/starting_rating_trials.R','scripts/chess/report_fixed_k_trial.py','scripts/chess/plot_first_second_pass.py')),
                  live=live_hash,players=tools::md5sum('Chess/data/classical/players.json'),top20=tools::md5sum(top20_path))
  receipt_path <- file.path(output,'receipt.rds')
  if(file.exists(receipt_path)) {
   saved_receipt <- readRDS(receipt_path)
   changed <- union(names(saved_receipt),names(receipt))
   changed <- changed[!vapply(changed,function(n) identical(saved_receipt[[n]],receipt[[n]]),logical(1))]
   if(length(changed)) {
    chunks <- unlist(lapply(c('pass1','pass2'),function(pass) list.files(file.path(output,pass),pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE)))
    if(length(chunks)) stop('Trial inputs changed (',paste(changed,collapse=', '),'); saved replay chunks exist, so they cannot safely be reused.')
    archived <- tempfile('unused_preparation_receipt_',tmpdir=output,fileext='.rds')
    if(!file.rename(receipt_path,archived)) stop('Could not archive unused preparation receipt.')
    chess_save_new_rds(receipt,receipt_path)
    cat('Replaced unused preparation receipt (',paste(changed,collapse=', '),'); no replay checkpoints existed.\n',sep='')
   }
  } else chess_save_new_rds(receipt,receipt_path)
  if(isTRUE(getOption('chess.fixed_k_trial.plan_only',FALSE))) {
   cat('Trial inputs verified. Both passes will use K_NEW=20 and K_NORMAL=20. No replay run.\n');return(invisible(NULL))
  }
  prepared <- readRDS(file.path(parent,'prepared_games.rds'))
  stopifnot(identical(prepared$identity_policy$id,policy$policy_id),prepared$settings$K_NORMAL==20)
  games <- as.data.table(prepared$games)[Category=='Classical']
  parsed <- parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
  for(expr in parsed) if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&as.character(expr[[2]])=='run_chess_calculation') eval(expr)
  engine <- new.env(parent=environment())
  for(name in names(prepared$settings)) assign(name,prepared$settings[[name]],envir=engine)
  engine$K_NEW <- engine$K_NORMAL
  for(expr in as.list(body(run_chess_calculation))[-1]) if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&as.character(expr[[2]]) %in% c('expected_score','opponent_weight','run_elo_checkpoint_category')) eval(expr,engine)
  cat('PASS 1: all named starts 2500; base K=20 throughout. Opponent weighting unchanged.\n')
  pass1 <- chess_run_pass(games,'Classical',file.path(output,'pass1'),engine$run_elo_checkpoint_category)
  stopifnot(all(as.data.table(pass1$final)[!chess_is_nn(name),entry_rating]==2500))
  dates <- chess_first_play_dates(games)
  evidence <- rbindlist(lapply(pass1$files,function(p) chess_first_games_evidence(readRDS(p)$history,first_dates=dates,max_years=NULL)))
  names <- unique(c(games$White,games$Black))
  original <- chess_retro_starts(evidence,names)
  window <- chess_retro_starts(evidence[game_date<chess_start_window_end(first_date)],names)
  starts <- chess_targeted_starts(original,window,fread(top20_path))
  fwrite(starts$audit,file.path(output,'starting_estimates.csv'))
  rm(evidence,pass1);gc(verbose=FALSE)
  cat('PASS 2: recalculated performance starts, same frozen debut safeguard, base K=20 throughout.\n')
  pass2 <- chess_run_pass(games,'Classical',file.path(output,'pass2'),engine$run_elo_checkpoint_category,start_map=starts$map)
  stopifnot(setequal(pass2$final$name,names))
  # Export monthly updates for all named players; public eligibility filters player curves only.
  named <- names[!chess_is_nn(names)]
  parts <- lapply(pass2$files,function(p) {
   h <- readRDS(p)$history
   stopifnot(all(h$Kw_Base %in% c(0,20)),all(h$Kb_Base %in% c(0,20)))
   chess_trial_history_summary(h,named)
  })
  updates <- rbindlist(lapply(parts,`[[`,'updates'));setorder(updates,name,date,seq)
  updates <- updates[,.SD[.N],by=.(name,month)]
  fwrite(updates,file.path(output,'all_profiles_pass2_monthly.csv'))
  published <- jsonlite::fromJSON('Chess/data/classical/players.json')$name
  fwrite(updates[name %in% published],file.path(output,'monthly_updates.csv'))
  peaks <- rbindlist(lapply(parts,`[[`,'peaks'));setorder(peaks,name,-peak,peak_date)
  fwrite(merge(unique(peaks[name %in% published],by='name'),as.data.table(pass2$final),by='name'),file.path(output,'players.csv'))
  stopifnot(file.copy('Chess/data/classical/players.json',file.path(output,'baseline_players.json'),overwrite=TRUE))
  # Read current main two-pass history for its uncapped pool distribution.
  main <- fread(file.path(base,'Elo/game_history_classical.csv'),select=c('Seq','Date','White','Black','Rw_After','Rb_After'))
  main_updates <- chess_trial_history_summary(main,named)$updates
  fwrite(main_updates,file.path(output,'all_profiles_pass1_monthly.csv'))
  jsonlite::write_json(list(change='K_NEW 40 -> 20 in both passes; K_NORMAL remains 20',
   unchanged='Opponent weighting, games, identities, NN=2000, initial pass-one starts=2500, performance estimation and frozen top-20 safeguard selection.',
   model='Two real chronological passes, regenerated performance starts. No era correction or display warping. No live installation.'),file.path(output,'method.json'),auto_unbox=TRUE,pretty=TRUE)
  stopifnot(identical(live_hash,tools::md5sum(live)),identical(fingerprint,chess_rebuild_fingerprint(base,policy_path)))
  status <- system2('python',c(shQuote('scripts/chess/report_fixed_k_trial.py'),shQuote(output)))
  if(status!=0L) stop('Reports failed; trial passes are saved.')
  elapsed <- proc.time()[['elapsed']]-started
  cat(sprintf('\nTRIAL COMPLETE. Website unchanged. TOTAL TIME: %dm %.1fs.\n',as.integer(elapsed%/%60),elapsed%%60))
  cat('Reports:',output,'\n')
  if(requireNamespace('beepr',quietly=TRUE)) try(beepr::beep(1),silent=TRUE) else cat('\a')
 }
 execute()
})
