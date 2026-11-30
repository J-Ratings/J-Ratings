# Reuse the validated first pass: all named entries must be exactly 2500.
local({
 suppressPackageStartupMessages({library(data.table);library(lubridate)})
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/starting_rating_trials.R',local=TRUE,encoding='UTF-8')
 old_threads <- getDTthreads();setDTthreads(min(8L,old_threads));on.exit(setDTthreads(old_threads),add=TRUE)
 base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
 policy_path <- file.path(base,'reference/identity_resolution/active_policy.json')
 policy <- jsonlite::fromJSON(policy_path)
 parent <- file.path(base,'rebuilds',policy$rebuild_work)
 baseline <- file.path(parent,'top20_start_window_3y_v1')
 fingerprint <- chess_rebuild_fingerprint(base,policy_path)
 stopifnot(identical(readRDS(file.path(baseline,'rating_input_receipt.rds')),fingerprint))
 files <- sort(list.files(file.path(baseline,'pass1/classical'),pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE))
 last <- readRDS(tail(files,1))
 final <- as.data.table(last$final)
 stopifnot(all(final[!chess_is_nn(name),entry_rating]==2500),all(final[chess_is_nn(name),entry_rating]==2000))
 cat('Verified',final[!chess_is_nn(name),.N],'named players entered at 2500. NN remains fixed at 2000.\n')
 output <- file.path(base,'reports/fixed2500_single_pass');dir.create(output,recursive=TRUE,showWarnings=FALSE)
 stopifnot(file.copy('Chess/data/classical/players.json',file.path(output,'baseline_players.json'),overwrite=TRUE))
 published <- jsonlite::fromJSON('Chess/data/classical/players.json')$name
 cat('Reading saved pass-one histories; no rating replay required.\n')
 parts <- lapply(files,function(p) {
  h <- readRDS(p)$history
  stopifnot(all(h$WhiteStartRating[!chess_is_nn(h$White)]==2500),all(h$BlackStartRating[!chess_is_nn(h$Black)]==2500))
  chess_trial_history_summary(h,published)
 })
 updates <- rbindlist(lapply(parts,`[[`,'updates'));setorder(updates,name,date,seq)
 fwrite(updates[,.SD[.N],by=.(name,month)],file.path(output,'monthly_updates.csv'))
 peaks <- rbindlist(lapply(parts,`[[`,'peaks'));setorder(peaks,name,-peak,peak_date)
 fwrite(merge(unique(peaks,by='name'),final,by='name'),file.path(output,'players.csv'))
 writeLines(c('Validated original classical pass one, no start_map: every named player starts at 2500.',
  'Unnamed NN remains fixed at 2000, as in the existing engine. No performance estimates, safeguards or era corrections applied.',
  'Public career eligibility, inactivity rules and rounding unchanged. Actual daily peaks; monthly mean comparison.',
  'No rating replay or live installation performed.'),file.path(output,'method.txt'))
 cat('Saved fixed-start results:',output,'\n')
})
