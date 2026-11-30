# Timing/sound wrapper; leaves existing replay code and checkpoint receipts intact.
# Default: mean-only trial. Set options(chess.percentile_trial.with_sd=TRUE) for SD trial.
local({
 started <- proc.time()[['elapsed']]
 with_sd <- isTRUE(getOption('chess.percentile_trial.with_sd',FALSE))
 script <- if(with_sd) 'scripts/chess/run_percentile_start_trial.R' else 'scripts/chess/run_percentile_mean_start_trial.R'
 source(script,local=TRUE,encoding='UTF-8')
 seconds <- proc.time()[['elapsed']]-started
 cat(sprintf('\nTOTAL TRIAL TIME: %dm %.1fs (%.1f seconds).\n',as.integer(seconds%/%60),seconds%%60,seconds))
 if(!isTRUE(getOption('chess.percentile_trial.plan_only',FALSE))) {
  sounded <- FALSE
  if(requireNamespace('beepr',quietly=TRUE)) {
   sounded <- tryCatch({beepr::beep(sound=1);TRUE},error=function(e) FALSE)
  }
  if(!sounded) {cat('\a');flush.console()}
 }
})
