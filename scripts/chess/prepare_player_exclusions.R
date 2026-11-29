# Reuse current prepared data in a fresh rebuild; exclude named players and all
# their games from both sides. No ratings or website export occurs here.
local({
  suppressPackageStartupMessages({library(data.table);library(jsonlite)})
  source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  run <- function() {
    base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
    active <- file.path(base,'reference/identity_resolution/active_policy.json')
    policy <- fromJSON(active)
    if (identical(policy$rebuild_work,'full_two_pass_player_exclusions_v1')) {
      cat('Exclusion preparation already active. Run run_two_pass_rebuild.R.\n');return(invisible(NULL))
    }
    stopifnot(grepl('^[a-zA-Z0-9_]+$',policy$rebuild_work))
    previous <- file.path(base,'rebuilds',policy$rebuild_work)
    work <- file.path(base,'rebuilds/full_two_pass_player_exclusions_v1')
    dir.create(work,recursive=TRUE,showWarnings=FALSE)
    if (length(list.files(work,pattern='^pass[12]$'))) stop('Rating passes already exist in exclusion rebuild.')
    current <- chess_rebuild_fingerprint(base,active)
    receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
    if (!identical(receipt$sources,current$sources) || !identical(receipt$caches,current$caches) || !identical(receipt$imports,current$imports)) stop('Source inputs changed since previous preparation.')
    prepared <- readRDS(file.path(previous,'prepared_games.rds'))
    stopifnot(identical(prepared$identity_policy$id,policy$policy_id))
    games <- as.data.table(prepared$games)
    excluded <- copy(games[chess_is_excluded_player(White) | chess_is_excluded_player(Black)])
    excluded[,CleanupReason:='Excluded player: Louis Eichborn; documented selective casual-game record']
    kept <- games[!chess_is_excluded_player(White) & !chess_is_excluded_player(Black)]
    stopifnot(nrow(kept)+nrow(excluded)==nrow(games))
    old_ledger <- file.path(previous,'identity_cleanup.csv')
    stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(old_ledger))))
    ledger <- rbindlist(list(fread(old_ledger),excluded),use.names=TRUE,fill=TRUE)
    stopifnot(!anyDuplicated(ledger$CleanupInputRow))
    fwrite(ledger,file.path(work,'identity_cleanup.csv'))
    policy$rebuild_work <- 'full_two_pass_player_exclusions_v1'
    policy$excluded_players <- chess_excluded_players
    policy$policy_id <- NULL
    policy$policy_id <- digest::digest(toJSON(policy,auto_unbox=TRUE),algo='sha256',serialize=FALSE)
    policy_path <- file.path(work,'identity_policy.json')
    write_json(policy,policy_path,auto_unbox=TRUE)
    new_policy <- chess_load_identity_policy(base,policy_path)
    kept[,GameKey:=paste0(IdentityOriginalGameKey,'|identity:',policy$policy_id)]
    prepared$games <- kept
    prepared$identity_policy <- list(id=policy$policy_id,checksum=new_policy$checksum)
    prepared$cleanup_policy <- list(version=4L,ledger_md5=unname(tools::md5sum(file.path(work,'identity_cleanup.csv'))))
    if (!is.null(prepared$career_windows)) prepared$career_windows <- prepared$career_windows[!chess_is_excluded_player(name)]
    directory <- file.path(work,'validation');dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    fwrite(excluded,file.path(directory,'excluded_player_games.csv'))
    summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,games_before=nrow(games),games_after=nrow(kept),
      excluded_player_games=nrow(excluded),all_count_changes_accounted_for=TRUE,self_opponent_games=0L,ratings_calculated=FALSE)
    write_json(summary,file.path(directory,'summary.json'),pretty=TRUE,auto_unbox=TRUE)
    saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
    saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
    stopifnot(file.copy(active,file.path(work,'previous_active_policy.json'),overwrite=TRUE),file.copy(policy_path,active,overwrite=TRUE))
    print(summary);cat('EXCLUSION PREPARATION PASSED. Next: run_two_pass_rebuild.R\n')
  }
  withCallingHandlers(run(),error=function(e)try(beepr::beep('sword'),silent=TRUE))
})
