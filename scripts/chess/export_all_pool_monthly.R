# Read-only monthly updates for ALL named profiles, including short careers.
local({
 suppressPackageStartupMessages(library(data.table))
 if(.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
  old_locale <- Sys.getlocale('LC_CTYPE');Sys.setlocale('LC_CTYPE','English_United States.utf8')
  on.exit(Sys.setlocale('LC_CTYPE',old_locale),add=TRUE)
 }
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 old_threads <- getDTthreads();setDTthreads(min(8L,old_threads));on.exit(setDTthreads(old_threads),add=TRUE)
 base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
 policy_path <- file.path(base,'reference/identity_resolution/active_policy.json')
 policy <- jsonlite::fromJSON(policy_path)
 baseline <- file.path(base,'rebuilds',policy$rebuild_work,'top20_start_window_3y_v1')
 stopifnot(identical(readRDS(file.path(baseline,'rating_input_receipt.rds')),chess_rebuild_fingerprint(base,policy_path)))
 out <- file.path(base,'reports/fixed2500_single_pass')
 compact <- function(h) {
  p <- rbindlist(list(h[!chess_is_nn(White),.(name=White,date=as.Date(Date),seq=Seq,rating=round(Rw_After))],
                     h[!chess_is_nn(Black),.(name=Black,date=as.Date(Date),seq=Seq,rating=round(Rb_After))]))
  setorder(p,name,date,seq);p[,month:=format(date,'%Y-%m')]
  p[,.SD[.N],by=.(name,month)]
 }
 for(pass in 1:2) {
  cat('Reading all named players, pass',pass,'\n')
  if(pass==1) {
   paths <- sort(list.files(file.path(baseline,'pass1/classical'),pattern='^chunk_[0-9]{5}\\.rds$',full.names=TRUE))
   parts <- lapply(paths,function(p) compact(as.data.table(readRDS(p)$history)))
   updates <- rbindlist(parts);setorder(updates,name,date,seq)
   updates <- updates[,.SD[.N],by=.(name,month)]
  } else {
   h <- fread(file.path(base,'Elo/game_history_classical.csv'),select=c('Seq','Date','White','Black','Rw_After','Rb_After'))
   updates <- compact(h)
  }
  fwrite(updates,file.path(out,paste0('all_profiles_pass',pass,'_monthly.csv')))
  cat(uniqueN(updates$name),'named profiles exported.\n')
 }
})
