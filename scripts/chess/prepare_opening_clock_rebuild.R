# Scan clocks once, then change only pool classification in validated preparation.
# No ratings or website exports; the user runs both passes after reviewing counts.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 source('scripts/chess/performance_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/broadcast_dates.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/opening_clock_categories.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/pgn_rounds.R',local=TRUE,encoding='UTF-8')
 execute <- function() {
  started <- proc.time()[['elapsed']]
  if (.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
   old_locale <- Sys.getlocale('LC_CTYPE')
   if (!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8'))) stop('UTF-8 locale required.')
   on.exit(Sys.setlocale('LC_CTYPE',old_locale),add=TRUE)
  }
  base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  active <- file.path(base,'reference/identity_resolution/active_policy.json')
  old_policy <- chess_load_identity_policy(base,active)
  if (identical(old_policy$opening_clock_version,'opening_clocks_five_moves_v1') && identical(old_policy$round_metadata_version,'pgn_rounds_v1')) {
   cat('Opening-clock preparation already active. Run run_two_pass_rebuild.R.\n');return(invisible(NULL))
  }
  previous <- file.path(base,'rebuilds',old_policy$rebuild_work)
  old_receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
  input <- chess_rebuild_fingerprint(base,active)
  canonical <- function(x) {if(is.null(x))return(NULL);x<-x[order(x$file,method='radix'),,drop=FALSE];rownames(x)<-NULL;x}
  if (!identical(input$sources,old_receipt$sources) || !identical(input$caches,old_receipt$caches) || !identical(canonical(input$imports),canonical(old_receipt$imports))) stop('Sources/classification caches/imports changed; cannot reuse old preparation.')
  work_name <- paste0(old_policy$rebuild_work,'_clocks5_rounds')
  work <- file.path(base,'rebuilds',work_name);dir.create(work,recursive=TRUE,showWarnings=FALSE)
  if (dir.exists(file.path(work,'top20_start_window_3y_k20_start2450_perf40_v1'))) stop('Rating passes already exist here; do not replace their inputs.')
  status <- system2('python',shQuote('scripts/chess/opening_clock_categories.py'))
  if (status!=0L) stop('Clock scan stopped. Completed source files cached; rerun to resume.')
  after_scan <- chess_rebuild_fingerprint(base,active)
  input$opening_clocks <- after_scan$opening_clocks
  if (!identical(input,after_scan)) stop('Inputs changed during clock scan; nothing activated.')
  prepared <- readRDS(file.path(previous,'prepared_games.rds'))
  stopifnot(identical(prepared$identity_policy$id,old_policy$policy_id))
  ledger_path <- file.path(previous,'identity_cleanup.csv')
  stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger_path))))
  before <- as.data.table(prepared$games)
  audit <- file.path(work,'validation/opening_clock_changes.csv')
  changed <- chess_apply_opening_clocks(before,base,update=FALSE,audit_path=audit)
  stopifnot(nrow(before)==nrow(changed))
  changed <- chess_apply_pgn_rounds(changed,base)
  unchanged <- setdiff(names(before),c('Category','Round'))
  stopifnot(identical(before[,..unchanged],changed[,..unchanged]))
  ledger <- fread(ledger_path,encoding='UTF-8')
  # Keep exclusions in the same speed pool if a future recovery restores them.
  ledger <- chess_apply_pgn_rounds(chess_apply_opening_clocks(ledger,base,update=FALSE),base)
  fwrite(ledger,file.path(work,'identity_cleanup.csv'))
  differences <- before$Category!=changed$Category
  transitions <- data.table(before=before$Category[differences],after=changed$Category[differences])[,.(games=.N),by=.(before,after)]
  fwrite(transitions,file.path(work,'pool_changes.csv'))
  draft <- fromJSON(active,simplifyVector=FALSE)
  draft$rebuild_work <- work_name;draft$opening_clock_version <- 'opening_clocks_five_moves_v1';draft$round_metadata_version <- 'pgn_rounds_v1'
  policy_path <- file.path(work,'identity_policy.json');write_json(draft,policy_path,auto_unbox=TRUE)
  policy <- chess_load_identity_policy(base,policy_path)
  stopifnot(identical(policy$identities,old_policy$identities))
  prepared$games <- changed
  setorder(prepared$games,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  prepared$identity_policy <- list(id=policy$policy_id,checksum=policy$checksum)
  prepared$cleanup_policy$ledger_md5 <- unname(tools::md5sum(file.path(work,'identity_cleanup.csv')))
  prepared$opening_clock_version <- policy$opening_clock_version
  directory <- file.path(work,'validation');dir.create(directory,showWarnings=FALSE)
  summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=nrow(before),games_after=nrow(changed),categories_changed=sum(differences),ratings_calculated=FALSE)
  if (!identical(after_scan,chess_rebuild_fingerprint(base,active))) stop('Inputs changed during preparation; nothing activated.')
  saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
  saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
  write_json(summary,file.path(directory,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
  if (!file.exists(file.path(work,'previous_active_policy.json'))) stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
  stopifnot(file.copy(policy_path,active,overwrite=TRUE))
  print(summary);print(transitions)
  cat(sprintf('CLOCK PREPARATION COMPLETE: %.1f seconds. Ratings and website unchanged.\n',proc.time()[['elapsed']]-started))
  cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
  try(beepr::beep(1),silent=TRUE)
 }
 withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
