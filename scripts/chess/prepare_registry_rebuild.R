# Map the already cleaned history to internal identities. No game equivalence
# matching, source scans, duplicate deletions, Elo passes or website export.
local({
  suppressPackageStartupMessages({library(data.table);library(jsonlite)})
  source('scripts/chess/identity_helpers.R',local=TRUE)
  source('scripts/chess/two_pass_helpers.R',local=TRUE)
  execute <- function() {
    started <- proc.time()[['elapsed']]
    base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
    work <- file.path(base,'rebuilds/full_two_pass_registry_v1')
    if (length(list.files(work,pattern='^pass[12]$'))) stop('Registry passes already exist; preparation cannot be replaced.')
    status <- system2('python',shQuote('scripts/chess/16_freeze_registry_policy.py'))
    if (status != 0L) stop('Registry freeze failed.')
    policy_path <- file.path(work,'identity_policy.json')
    policy <- chess_load_identity_policy(base,policy_path)
    previous <- file.path(base,'rebuilds/full_two_pass_identities_v2')
    old_receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
    current <- chess_rebuild_fingerprint(base,policy_path)
    if (!identical(old_receipt$sources,current$sources) || !identical(old_receipt$caches,current$caches)) stop('Historical sources/caches changed; saved inputs cannot be reused.')
    cat('Reusing cleaned historical inputs. No PGN scans or equivalent-game matching.\n')
    prepared <- readRDS(file.path(previous,'prepared_games.rds'))
    prior_summary <- fromJSON(file.path(previous,'validation/summary.json'))
    stopifnot(prior_summary$status %in% c('PASS','PASS_WITH_RETAINED_RECORDS'))
    original <- as.data.table(prepared$games)
    mapped <- chess_apply_identity_policy(original,policy)
    stopifnot(nrow(mapped)==nrow(original))
    for (field in c('Date','Event','Category','Result','WhiteElo','BlackElo','SourceFile','IdentityOriginalGameKey')) {
      stopifnot(identical(original[[field]],mapped[[field]]))
    }
    directory <- file.path(work,'validation');dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    self <- mapped[White==Black & !chess_is_nn(White)]
    fwrite(self,file.path(directory,'self_opponents.csv'))
    if (nrow(self)) stop('Proposed identity groups create self-opponents. No policy activated; see validation/self_opponents.csv.')
    # Guard the two observed regressions across the actual calculation data.
    for (pair in list(c('Anand V','Anand, Viswanathan'),c('Wang Hao','Wang, Hao'))) {
      values <- unique(c(mapped[IdentityOriginalWhite %in% pair,White],mapped[IdentityOriginalBlack %in% pair,Black]))
      if (length(values)!=1L) stop('Known split remains in prepared data: ',paste(pair,collapse=' / '))
    }
    canonical <- policy$identities$canonical_name
    stopifnot(all(mapped$White %in% canonical),all(mapped$Black %in% canonical))
    # Keep every previously retained game. New potential duplicate records are
    # reported only; they cannot be used as evidence to merge people or delete games.
    semantic <- c('Category','Date','Event','White','Black','Result')
    repeated <- mapped[, .N, by=semantic][N>1L]
    fwrite(repeated,file.path(directory,'retained_repeated_contexts.csv'))
    summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,
      games_before=nrow(original),games_after=nrow(mapped),self_opponent_games=nrow(self),
      all_count_changes_accounted_for=TRUE,additional_records_removed=0L,
      retained_repeated_contexts=nrow(repeated),ratings_calculated=FALSE,
      note='Existing audited exclusions preserved. All remaining records retained; no equivalent-game matching. Internal player IDs with optional FIDE IDs.')
    write_json(summary,file.path(directory,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
    setorder(mapped,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    prepared$games <- mapped
    prepared$identity_policy <- list(id=policy$policy_id,checksum=policy$checksum)
    ledger <- file.path(previous,'identity_cleanup.csv')
    stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger))))
    if (!file.copy(ledger,file.path(work,'identity_cleanup.csv'),overwrite=TRUE)) stop('Cannot copy existing exclusion ledger.')
    saveRDS(prepared,file.path(work,'prepared_games.rds.tmp'),compress=FALSE)
    if (!file.copy(file.path(work,'prepared_games.rds.tmp'),file.path(work,'prepared_games.rds'),overwrite=TRUE)) stop('Cannot save registry inputs.')
    unlink(file.path(work,'prepared_games.rds.tmp'))
    if (!identical(current,chess_rebuild_fingerprint(base,policy_path))) stop('Inputs changed during preparation.')
    saveRDS(current,file.path(work,'preparation_receipt.rds'))
    active <- file.path(base,'reference/identity_resolution/active_policy.json')
    backup <- file.path(work,'previous_active_policy.json')
    if (!file.exists(backup) && !file.copy(active,backup)) stop('Cannot back up installed identity policy.')
    if (!file.copy(policy_path,active,overwrite=TRUE)) stop('Cannot activate validated registry policy.')
    print(summary)
    cat(sprintf('REGISTRY PREPARATION PASSED: %.1fs. No ratings calculated.\n',proc.time()[['elapsed']]-started))
    cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
