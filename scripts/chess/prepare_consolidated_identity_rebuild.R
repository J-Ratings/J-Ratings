# Prepare identity changes, quarantine contradicted metadata, and reconcile
# duplicate copies. No Elo calculation or website export takes place here.
local({
  suppressPackageStartupMessages({library(data.table);library(jsonlite);library(stringr)})
  source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/performance_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/source_cleanup.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/broadcast_dates.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/career_gap_policy.R',local=TRUE,encoding='UTF-8')
  execute <- function() {
    started <- proc.time()[['elapsed']]
    previous_threads <- getDTthreads()
    setDTthreads(min(8L,previous_threads))
    on.exit(setDTthreads(previous_threads),add=TRUE)
    base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
    active <- file.path(base,'reference/identity_resolution/active_policy.json')
    old_policy <- fromJSON(active)
    target_work <- getOption('chess.identity.rebuild_work','full_two_pass_consolidated_identities_v1')
    stopifnot(length(target_work)==1L,grepl('^[a-zA-Z0-9_]+$',target_work))
    if (identical(old_policy$rebuild_work,target_work)) {
      cat('Consolidated preparation is already active. Use run_two_pass_rebuild.R.\n')
      return(invisible(NULL))
    }
    stopifnot(grepl('^[a-zA-Z0-9_]+$',old_policy$rebuild_work))
    previous <- file.path(base,'rebuilds',old_policy$rebuild_work)
    work <- file.path(base,'rebuilds',target_work)
    dir.create(work,recursive=TRUE,showWarnings=FALSE)
    if (any(file.exists(file.path(work,c('pass1','pass2','installed.rds'))))) stop('Rating checkpoints already exist; do not replace their inputs.')
    run_python <- function(script,...) {
      status <- system2('python',c(shQuote(paste0('scripts/chess/',script)),...))
      if (status!=0L) stop('Preparation stopped in ',script,'. Live ratings unchanged.')
    }
    draft_path <- getOption('chess.identity.draft_policy',NULL)
    if (is.null(draft_path)) {
      run_python('build_historical_identity_draft.py')
      draft_path <- file.path(base,'reference/historical_identity_draft/identity_policy_draft.json')
    }
    policy_path <- file.path(work,'identity_policy.json')
    stopifnot(file.copy(draft_path,policy_path,overwrite=TRUE))
    policy <- chess_load_identity_policy(base,policy_path)
    stopifnot(identical(policy$rebuild_work,target_work))
    current <- chess_rebuild_fingerprint(base,active)
    receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
    # Saved receipts may have used an RStudio locale to order import names.
    canonical_imports <- function(rows) {
      if (is.null(rows)) return(NULL)
      rows <- rows[order(rows$file,method='radix'),,drop=FALSE]
      rownames(rows) <- NULL
      rows
    }
    receipt$imports <- canonical_imports(receipt$imports)
    current$imports <- canonical_imports(current$imports)
    if (!identical(receipt$sources,current$sources) || !identical(receipt$caches,current$caches) || !identical(receipt$imports,current$imports)) stop('Original sources/caches/imports changed since saved preparation.')
    prepared <- readRDS(file.path(previous,'prepared_games.rds'))
    stopifnot(identical(prepared$identity_policy$id,old_policy$policy_id))
    old_ledger <- file.path(previous,'identity_cleanup.csv')
    stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(old_ledger))))
    ledger <- fread(old_ledger)
    games <- as.data.table(prepared$games)
    ledger[,Date:=as.Date(Date)];games[,Date:=as.Date(Date)]
    before_live <- nrow(games)
    # Merging careers can bridge gaps. Restore only prior gap exclusions, then
    # repeat that rule after deduplication. Other audited exclusions stay intact.
    restore <- ledger[grepl('^Career gap >=5 calendar years:',CleanupReason)]
    if (nrow(restore)) {
      restore <- restore[!chess_is_excluded_player(White) & !chess_is_excluded_player(Black)]
      ledger <- ledger[!CleanupInputRow %in% restore$CleanupInputRow]
      columns <- names(games)
      available <- intersect(columns,names(restore))
      games <- rbindlist(list(games,restore[,..available]),use.names=TRUE,fill=TRUE)
    }
    stopifnot(!anyDuplicated(games$CleanupInputRow),!any(games$CleanupInputRow %in% ledger$CleanupInputRow))
    games[,OldWhite:=White];games[,OldBlack:=Black]
    lookup <- setNames(policy$identities$canonical_name,policy$identities$name)
    for (column in c('White','Black')) {
      mapped <- unname(lookup[games[[column]]])
      if (anyNA(mapped)) stop('Prepared names missing from consolidated policy: ',paste(head(unique(games[[column]][is.na(mapped)])),collapse=', '))
      set(games,j=column,value=mapped)
    }
    games[,GameKey:=paste0(IdentityOriginalGameKey,'|identity:',policy$policy_id)]
    if (any(games$White==games$Black & !chess_is_nn(games$White))) stop('Proposed merges create self-opponents in restored data. No activation.')
    # Reconcile only repeated contexts introduced by the new identity mappings.
    semantic <- c('Category','Date','Event','White','Black','Result')
    # Only changed identity contexts can introduce a new repeated context.
    # Avoid invoking an R function for every one of ~1.4 million unchanged keys.
    changed_contexts <- unique(games[White!=OldWhite | Black!=OldBlack,..semantic])
    pool <- games[changed_contexts,on=semantic,nomatch=0L]
    groups <- pool[,.(N=.N,old_pairs=uniqueN(paste(OldWhite,OldBlack,sep='\r'))),by=semantic][N>1L & old_pairs>1L]
    groups <- groups[!chess_is_nn(White) & !chess_is_nn(Black)]
    groups[,BoardGroup:=seq_len(.N)]
    candidate <- games[groups,on=semantic,nomatch=0L]
    fwrite(unique(candidate[,.(SourceFile,Event)]),file.path(work,'source_targets.csv'))
    run_python('scan_consolidated_sources.py','--work',shQuote(work))
    files <- list.files(file.path(work,'source_evidence'),pattern='\\.csv$',full.names=TRUE)
    # Old evidence files from a changed target plan are harmless: the attachment
    # below joins exact prepared keys, ratings, and original player names.
    raw <- if (length(files)) rbindlist(lapply(files,fread,colClasses='character',encoding='UTF-8'),fill=TRUE) else data.table()
    parsed <- parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
    helpers <- new.env(parent=environment());eval(parsed[[1]],helpers)
    for (expr in as.list(body(helpers$run_chess_calculation))[-1]) {
      if (is.call(expr) && identical(expr[[1]],as.name('<-')) && is.symbol(expr[[2]]) && as.character(expr[[2]])=='parse_pgn_date') eval(expr,helpers)
    }
    if (nrow(candidate)) {
      if (nrow(raw)) raw <- chess_prepare_source_evidence(raw,unique(c(games$IdentityOriginalWhite,games$IdentityOriginalBlack)),helpers$parse_pgn_date,normalise_broadcast_dates)
      candidate <- chess_attach_source_evidence(candidate,raw)
      keys <- c('IdentityOriginalGameKey','Date','Event','SourceFile','IdentityOriginalWhite','IdentityOriginalBlack','Result','WhiteElo','BlackElo')
      assignments <- unique(candidate[,c(keys,'EvidenceLookupGroup'),with=FALSE])
      sources <- if (nrow(raw)) raw[assignments,on=keys,nomatch=0L,allow.cartesian=TRUE] else data.table()
      source_fields <- c('EvidenceLookupGroup','SourceFile','EvidenceSourceGame','EvidenceRound','EvidenceVariant','EvidenceFEN','EvidenceMoves','EvidencePlies','EvidenceSetup')
      if (!nrow(sources)) stop('No exact source support for the new duplicate candidates. Nothing activated.')
      sources <- unique(sources[,..source_fields])
      source_groups <- unique(candidate[,.(BoardGroup,EvidenceLookupGroup)])
      sources <- sources[source_groups,on='EvidenceLookupGroup',nomatch=0L,allow.cartesian=TRUE]
      fwrite(candidate[,.(BoardGroup,EvidenceLookupGroup,CleanupInputRow,Category,Date,Event,White,Black,Result,SourceFile)],file.path(work,'board_inputs.csv'))
      fwrite(sources,file.path(work,'board_sources.csv'))
      run_python('reconcile_identity_games.py','--work',shQuote(work))
      decisions <- fread(file.path(work,'board_decisions.csv'))
      if (!setequal(decisions$BoardGroup,groups$BoardGroup) || anyDuplicated(decisions$BoardGroup) || any(decisions$status=='NEEDS_CHECKS')) {
        stop('Some duplicate contexts lack reliable legal source support. See board_decisions.csv; no activation or rating passes.')
      }
      exclusions <- fread(file.path(work,'board_exclusions.csv'),colClasses=c(CleanupInputRow='integer',EvidenceKeptRow='integer'))
    } else exclusions <- data.table(CleanupInputRow=integer(),EvidenceKeptRow=integer(),CleanupReason=character(),BoardProofHash=character())
    stopifnot(!anyDuplicated(exclusions$CleanupInputRow),all(exclusions$CleanupInputRow %in% games$CleanupInputRow),
              all(exclusions$EvidenceKeptRow %in% games$CleanupInputRow),!any(exclusions$EvidenceKeptRow %in% exclusions$CleanupInputRow))
    removed <- copy(games[CleanupInputRow %in% exclusions$CleanupInputRow])
    if (nrow(removed)) {
      match_row <- match(removed$CleanupInputRow,exclusions$CleanupInputRow)
      removed[,CleanupReason:=exclusions$CleanupReason[match_row]]
      removed[,EvidenceKeptRow:=exclusions$EvidenceKeptRow[match_row]]
      removed[,BoardProofHash:=exclusions$BoardProofHash[match_row]]
    }
    kept <- games[!CleanupInputRow %in% exclusions$CleanupInputRow]
    gap <- chess_apply_career_gap_rule(kept,verified_names=chess_verified_career_names(policy))
    final <- gap$games
    stopifnot(before_live+nrow(restore)-nrow(removed)-nrow(gap$excluded)==nrow(final))
    final[,c('OldWhite','OldBlack'):=NULL]
    ledger <- rbindlist(list(ledger,removed,gap$excluded),use.names=TRUE,fill=TRUE)
    stopifnot(!anyDuplicated(ledger$CleanupInputRow),!any(final$CleanupInputRow %in% ledger$CleanupInputRow))
    directory <- file.path(work,'validation');dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    fwrite(removed,file.path(directory,'new_duplicate_exclusions.csv'))
    fwrite(gap$segments,file.path(directory,'career_segments.csv'))
    fwrite(gap$excluded,file.path(directory,'career_gap_exclusions.csv'))
    fwrite(ledger,file.path(work,'identity_cleanup.csv'))
    prepared$games <- final
    setorder(prepared$games,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    prepared$identity_policy <- list(id=policy$policy_id,checksum=policy$checksum)
    prepared$cleanup_policy <- list(version=5L,ledger_md5=unname(tools::md5sum(file.path(work,'identity_cleanup.csv'))))
    prepared$career_windows <- gap$windows
    prepared$career_gap_settings <- policy$career_gap_rule
    prepared$run_start_date <- min(as.Date(final$Date))
    summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=before_live,
      prior_gap_games_restored=nrow(restore),verified_duplicate_copies_excluded=nrow(removed),career_gap_games_excluded=nrow(gap$excluded),
      games_after=nrow(final),all_count_changes_accounted_for=TRUE,self_opponent_games=0L,ratings_calculated=FALSE,
      note='Consolidated identities with contradicted FIDE metadata quarantined. New repeated date/event contexts reconciled using legal full moves. Ambiguous supported subsets retained. Gap rule reapplied after merging.')
    if (!identical(current,chess_rebuild_fingerprint(base,active))) stop('Inputs changed during preparation.')
    saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
    saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
    write_json(summary,file.path(directory,'summary.json'),pretty=TRUE,auto_unbox=TRUE)
    if (!file.exists(file.path(work,'previous_active_policy.json'))) stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
    stopifnot(file.copy(policy_path,active,overwrite=TRUE))
    print(summary)
    cat(sprintf('CONSOLIDATED PREPARATION PASSED: %.1fs. No ratings calculated.\n',proc.time()[['elapsed']]-started))
    cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE))
})
