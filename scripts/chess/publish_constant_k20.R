# Promote the validated classical K20 trial, rebuild smaller pools, export normal JSON.
# No git operations or remote publication. Older ratings are backed up by the installer.
local({
 execute <- function() {
  started <- proc.time()[['elapsed']]
  if(.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
   old_locale <- Sys.getlocale('LC_CTYPE');Sys.setlocale('LC_CTYPE','English_United States.utf8')
   on.exit(Sys.setlocale('LC_CTYPE',old_locale),add=TRUE)
  }
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  policy_path <- file.path(base,'reference/identity_resolution/active_policy.json')
  policy <- jsonlite::fromJSON(policy_path)
  parent <- file.path(base,'rebuilds',policy$rebuild_work)
  work <- file.path(parent,'top20_start_window_3y_k20_v1')
  migration_path <- file.path(base,'reference/k20_production_migration.rds')
  if(!file.exists(migration_path)) stop('Missing validated K20 promotion receipt. Do not install unverified trial output.')
  migration <- readRDS(migration_path)
  current <- chess_rebuild_fingerprint(base,policy_path)
  if(is.null(migration$target_fingerprint) || !identical(current,migration$target_fingerprint)) stop('Production inputs/code changed since K20 promotion was prepared.')
  trial <- migration$trial
  if(!identical(readRDS(file.path(trial,'receipt.rds')),migration$trial_receipt)) stop('Completed trial receipt changed.')
  if(!file.exists(file.path(work,'installed.rds'))) {
   live <- tools::md5sum(list.files(file.path(base,'Elo'),full.names=TRUE))
   order_hashes <- function(x) x[order(names(x),method='radix')]
   if(!identical(order_hashes(live),order_hashes(migration$live_hash))) stop('Live rating outputs changed since promotion was prepared.')
   if(!chess_start_window_preparation_matches(migration$original_fingerprint,current)) stop('This is not an approved rating-only migration.')
   if(!identical(unname(tools::md5sum('Chess/data/classical/players.json')),unname(migration$trial_receipt$players))) stop('Public career profiles changed since trial validation.')
   for(pass in c('pass1','pass2')) {
    files <- sort(list.files(file.path(trial,pass),pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE))
    if(length(files)!=25L || readRDS(tail(files,1))$end!=1217473L) stop('Completed classical trial chunks are missing.')
   }
   if(isTRUE(getOption('chess.k20_production.plan_only',FALSE))) {
    cat('K20 production checks passed. Reuse classical trial; recalculate Blitz, Rapid and Freestyle; export standard JSON. No ratings installed.\n')
    return(invisible(NULL))
   }
   # Hard-link immutable chunk files to avoid another large local copy where supported.
   # New calculation output always uses new numbered files; committed chunks are never overwritten.
   for(pass in c('pass1','pass2')) {
    source_dir <- file.path(trial,pass)
    target_dir <- file.path(work,pass,'classical')
    dir.create(target_dir,recursive=TRUE,showWarnings=FALSE)
    files <- sort(list.files(source_dir,pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE))
    for(from in files) {
     to <- file.path(target_dir,basename(from))
     if(!file.exists(to) && !suppressWarnings(file.link(from,to)) && !file.copy(from,to)) stop('Could not stage completed classical chunk: ',from)
    }
    if(!identical(unname(tools::md5sum(files)),unname(tools::md5sum(file.path(target_dir,basename(files)))))) stop('Staged classical chunk checksum mismatch.')
   }
   receipt <- file.path(work,'rating_input_receipt.rds')
   if(file.exists(receipt)) {
    if(!identical(readRDS(receipt),current)) stop('K20 production checkpoint inputs differ.')
   } else chess_save_new_rds(current,receipt)
   cat('Validated classical K20 passes staged. Smaller pools will now rebuild; old live outputs remain until installation.\n')
  }
  source('scripts/chess/run_two_pass_rebuild.R',local=TRUE,encoding='UTF-8')
  checkpoint <- readRDS(file.path(base,'Elo/checkpoint_latest_chess.rds'))
  stopifnot(checkpoint$settings$K_NEW==20,checkpoint$settings$K_NORMAL==20)
  carlsen <- jsonlite::fromJSON('Chess/data/classical/players.json')
  stopifnot(carlsen$peak[carlsen$name=='Carlsen, Magnus']==2967)
  cat(sprintf('\nK20 PRODUCTION EXPORT COMPLETE. Total: %dm %.1fs. No git commit or push performed.\n',as.integer((proc.time()[['elapsed']]-started)%/%60),(proc.time()[['elapsed']]-started)%%60))
  if(requireNamespace('beepr',quietly=TRUE)) try(beepr::beep(1),silent=TRUE) else cat('\a')
 }
 execute()
})
