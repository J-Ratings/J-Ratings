# Prepare the user-requested largest-career-segment rule. No Elo or site writes.
local({
  suppressPackageStartupMessages({library(data.table);library(jsonlite)})
  source('scripts/chess/identity_helpers.R',local=TRUE)
  source('scripts/chess/two_pass_helpers.R',local=TRUE)
  source('scripts/chess/career_gap_policy.R',local=TRUE)
  execute <- function() {
    started <- proc.time()[['elapsed']]
    base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
    active <- file.path(base,'reference/identity_resolution/active_policy.json')
    policy <- fromJSON(active)
    work <- file.path(base,'rebuilds/full_two_pass_career_gap_v1')
    dir.create(work,recursive=TRUE,showWarnings=FALSE)
    if (length(list.files(work,pattern='^pass[12]$'))) stop('Career-gap passes already exist; preparation cannot be replaced.')
    parent_work <- if (!is.null(policy$career_gap_source_work)) policy$career_gap_source_work else policy$rebuild_work
    if (is.null(parent_work) || !grepl('^[a-zA-Z0-9_]+$',parent_work)) stop('Expected an installed registry rebuild.')
    previous <- file.path(base,'rebuilds',parent_work)
    prepared <- readRDS(file.path(previous,'prepared_games.rds'))
    previous_receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
    current <- chess_rebuild_fingerprint(base,active)
    if (!identical(previous_receipt$sources,current$sources) || !identical(previous_receipt$caches,current$caches)) stop('Sources/caches changed; saved history cannot be reused.')
    cat('Applying five-calendar-year gaps across all rating pools. Sources remain unchanged.\n')
    result <- chess_apply_career_gap_rule(prepared$games)
    stopifnot(nrow(result$games)+nrow(result$excluded)==nrow(prepared$games),
      setequal(result$games$Category,prepared$games$Category))
    directory <- file.path(work,'validation');dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    fwrite(result$segments,file.path(directory,'career_segments.csv'))
    fwrite(result$excluded,file.path(directory,'career_gap_exclusions.csv'))
    fwrite(result$windows,file.path(directory,'retained_career_windows.csv'))
    old_ledger <- file.path(previous,'identity_cleanup.csv')
    stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(old_ledger))))
    ledger <- rbindlist(list(fread(old_ledger),result$excluded),use.names=TRUE,fill=TRUE)
    fwrite(ledger,file.path(work,'identity_cleanup.csv'))
    policy$checksum <- NULL
    policy$rebuild_work <- 'full_two_pass_career_gap_v1'
    policy$career_gap_source_work <- parent_work
    policy$career_gap_rule <- list(years=5L,pools='combined',keep='most games',tie='earliest',anonymous_exempt=TRUE)
    policy$policy_id <- NULL
    policy$policy_id <- digest::digest(toJSON(policy,auto_unbox=TRUE,na='null'),algo='sha256',serialize=FALSE)
    policy_path <- file.path(work,'identity_policy.json')
    write_json(policy,policy_path,auto_unbox=TRUE,na='null')
    new_policy <- chess_load_identity_policy(base,policy_path)
    g <- result$games
    g[,GameKey:=paste0(IdentityOriginalGameKey,'|identity:',policy$policy_id)]
    setorder(g,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    prepared$games <- g
    prepared$identity_policy <- list(id=policy$policy_id,checksum=new_policy$checksum)
    prepared$cleanup_policy <- list(version=2L,ledger_md5=unname(tools::md5sum(file.path(work,'identity_cleanup.csv'))))
    prepared$career_gap_settings <- policy$career_gap_rule
    prepared$career_windows <- result$windows
    summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,
      games_before=nrow(g)+nrow(result$excluded),games_after=nrow(g),
      career_gap_games_excluded=nrow(result$excluded),affected_players=result$affected_players,
      self_opponent_games=nrow(g[White==Black & !chess_is_nn(White)]),all_count_changes_accounted_for=TRUE,
      ratings_calculated=FALSE,note='User-defined exclusion rule; does not assert identity. Existing exclusions preserved. Opponents lose excluded games too. No source records deleted.')
    stopifnot(summary$self_opponent_games==0L)
    write_json(summary,file.path(directory,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
    saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
    saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
    if (!file.exists(file.path(work,'previous_active_policy.json')) && !file.copy(active,file.path(work,'previous_active_policy.json'))) stop('Cannot back up policy.')
    if (!file.copy(policy_path,active,overwrite=TRUE)) stop('Cannot activate prepared gap policy.')
    print(summary)
    cat('\nBotvinnik segments:\n');print(result$segments[grepl('Botvinnik',name,ignore.case=TRUE)])
    cat(sprintf('CAREER GAP PREPARATION PASSED: %.1fs. No ratings calculated.\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
