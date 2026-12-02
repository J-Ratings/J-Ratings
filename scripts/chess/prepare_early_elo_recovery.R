# Recover the January 1970--June 1971 import gap using existing extraction caches.
# Preserves validated identities/imports/exclusions. No rating passes or exports.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite);library(dplyr);library(readr);library(lubridate)})
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/career_gap_policy.R',local=TRUE,encoding='UTF-8')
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
  if (identical(old_policy$import_filter_version,'published_elo_from_197107_v1')) {
   cat('Historical Elo cutoff recovery is already active. Run run_two_pass_rebuild.R.\n')
   return(invisible(NULL))
  }
  previous <- file.path(base,'rebuilds',old_policy$rebuild_work)
  work_name <- paste0(old_policy$rebuild_work,'_elo197107')
  work <- file.path(base,'rebuilds',work_name)
  dir.create(work,recursive=TRUE,showWarnings=FALSE)
  if (dir.exists(file.path(work,'top20_start_window_3y_k20_start2450_perf40_v1'))) stop('Rating passes already exist in recovery folder; do not replace their preparation.')
  original_receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
  input <- chess_rebuild_fingerprint(base,active)
  canonical_imports <- function(x) {
   if (is.null(x)) return(NULL)
   x <- x[order(x$file,method='radix'),,drop=FALSE];rownames(x)<-NULL;x
  }
  if (!identical(input$sources,original_receipt$sources) || !identical(input$caches,original_receipt$caches) ||
      !identical(canonical_imports(input$imports),canonical_imports(original_receipt$imports))) stop('Source files, classification caches or imports changed since validated preparation. Do not recover from stale inputs.')
  prepared <- readRDS(file.path(previous,'prepared_games.rds'))
  ledger_path <- file.path(previous,'identity_cleanup.csv')
  stopifnot(identical(prepared$identity_policy$id,old_policy$policy_id),
    identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger_path))))
  original <- as.data.table(prepared$games)
  ledger <- fread(ledger_path,encoding='UTF-8')
  cat('Preparing only 1970-01-01 through 1971-06-30 from the existing PGN extraction cache.\n')
  delta_work <- file.path(work,'corrected_window');dir.create(delta_work,showWarnings=FALSE)
  delta_receipt <- file.path(delta_work,'input_receipt.rds')
  delta_path <- file.path(delta_work,'prepared_games.rds')
  if (file.exists(delta_path) && file.exists(delta_receipt) && identical(readRDS(delta_receipt),input)) {
   cat('Reusing the completed recovery-window preparation.\n')
  } else {
   prior <- options(chess.prepare.start='1970-01-01',chess.prepare.end='1971-06-30')
   on.exit(options(prior),add=TRUE)
   parsed <- parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
   env <- new.env(parent=environment())
   for (expr in parsed) if (is.call(expr) && identical(expr[[1]],as.name('<-')) && is.symbol(expr[[2]]) && as.character(expr[[2]])=='run_chess_calculation') eval(expr,env)
   env$run_chess_calculation(prepare_only_dir=delta_work)
   options(prior)
   saveRDS(input,delta_receipt)
  }
  delta <- as.data.table(readRDS(delta_path)$games)
  stopifnot(all(as.Date(delta$Date)>=as.Date('1970-01-01')),all(as.Date(delta$Date)<as.Date('1971-07-01')))
  # Preserve every audited removal. Only earlier career-gap removals are restored
  # for a fresh gap check, because recovered games can bridge a five-year gap.
  gap_rows <- grepl('^Career gap >=5 calendar years:',ledger$CleanupReason)
  restored <- copy(ledger[gap_rows])
  ledger <- ledger[!gap_rows]
  cols <- names(original)
  games <- rbindlist(list(original,restored[,intersect(cols,names(restored)),with=FALSE]),use.names=TRUE,fill=TRUE)
  game_keys <- function(x) if ('IdentityOriginalGameKey' %in% names(x)) x$IdentityOriginalGameKey else x$GameKey
  existing_keys <- unique(c(game_keys(games),game_keys(ledger)))
  delta <- delta[!game_keys(delta) %in% existing_keys]
  # Unknown names are held, never silently introduced as a second profile.
  known <- unique(old_policy$identities$canonical_name)
  delta[,RecoveryHold:=fifelse((!White %in% known & !chess_is_nn(White)) | (!Black %in% known & !chess_is_nn(Black)),
       'Name not resolved by active identity policy','')]
  delta[White==Black & !chess_is_nn(White),RecoveryHold:='Named self-opponent']
  # Header contexts cannot distinguish multiple games without round/move proof.
  # Keep these in a review CSV rather than guessing which copy to add.
  context <- c('Category','Date','Event','White','Black','Result')
  repeated <- delta[, .N, by=context][N>1L,..context]
  existing <- unique(games[,..context])
  blocked <- unique(rbindlist(list(repeated,existing),use.names=TRUE))
  delta[blocked,on=context,RecoveryHold:=fifelse(nzchar(RecoveryHold),RecoveryHold,'Repeated existing or incoming game context; needs move review')]
  held <- copy(delta[nzchar(RecoveryHold)])
  added <- copy(delta[!nzchar(RecoveryHold)])
  added[,RecoveryHold:=NULL]
  all_ids <- c(games$CleanupInputRow,ledger$CleanupInputRow)
  next_id <- max(c(0L,all_ids),na.rm=TRUE)
  added[,CleanupInputRow:=next_id+seq_len(.N)]
  combined <- rbindlist(list(games,added),use.names=TRUE,fill=TRUE)
  gap <- chess_apply_career_gap_rule(combined,verified_names=chess_verified_career_names(old_policy))
  final <- gap$games
  ledger <- rbindlist(list(ledger,gap$excluded),use.names=TRUE,fill=TRUE)
  stopifnot(nrow(final)==nrow(games)+nrow(added)-nrow(gap$excluded),
    !anyDuplicated(final$CleanupInputRow),!any(final$CleanupInputRow %in% ledger$CleanupInputRow))
  directory <- file.path(work,'validation');dir.create(directory,showWarnings=FALSE)
  fwrite(held,file.path(directory,'recovery_held_for_review.csv'))
  fwrite(added,file.path(directory,'recovered_games.csv'))
  fwrite(ledger,file.path(work,'identity_cleanup.csv'))
  fwrite(gap$segments,file.path(directory,'career_segments.csv'))
  fwrite(gap$excluded,file.path(directory,'career_gap_exclusions.csv'))
  by_year <- rbindlist(list(original[,.(stage='before',games=.N),by=.(year=year(as.Date(Date)))],
                          final[,.(stage='after',games=.N),by=.(year=year(as.Date(Date)))]))
  fwrite(by_year,file.path(directory,'year_counts.csv'))
  # Only preparation location/import-policy metadata changes; identities stay fixed.
  draft <- fromJSON(active,simplifyVector=FALSE)
  draft$rebuild_work <- work_name
  draft$import_filter_version <- 'published_elo_from_197107_v1'
  policy_path <- file.path(work,'identity_policy.json')
  write_json(draft,policy_path,auto_unbox=TRUE)
  policy <- chess_load_identity_policy(base,policy_path)
  stopifnot(identical(policy$identities,old_policy$identities))
  prepared$games <- final
  setorder(prepared$games,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
  prepared$identity_policy <- list(id=policy$policy_id,checksum=policy$checksum)
  prepared$cleanup_policy <- list(version=6L,ledger_md5=unname(tools::md5sum(file.path(work,'identity_cleanup.csv'))))
  prepared$career_windows <- gap$windows
  prepared$run_start_date <- min(as.Date(final$Date))
  prepared$import_filter_version <- policy$import_filter_version
  summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=nrow(original),
    window_games_recovered=nrow(added),window_games_held=nrow(held),prior_gap_rows_restored=nrow(restored),
    career_gap_rows_excluded=nrow(gap$excluded),games_after=nrow(final),ratings_calculated=FALSE)
  if (!identical(input,chess_rebuild_fingerprint(base,active))) stop('Inputs changed during recovery; nothing activated.')
  saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
  saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
  write_json(summary,file.path(directory,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
  if (!file.exists(file.path(work,'previous_active_policy.json'))) stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
  # Activate only the validated preparation. Rating outputs remain untouched.
  stopifnot(file.copy(policy_path,active,overwrite=TRUE))
  print(summary)
  print(by_year[year>=1969 & year<=1972])
  cat(sprintf('RECOVERY PREPARED: %.1f seconds. Ratings and website unchanged.\n',proc.time()[['elapsed']]-started))
  cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
  try(beepr::beep(1),silent=TRUE)
 }
 withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
