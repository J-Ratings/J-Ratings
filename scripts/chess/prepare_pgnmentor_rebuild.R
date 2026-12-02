# Compile PGN Mentor priority into isolated prepared inputs; no Elo passes.
local({
  suppressPackageStartupMessages({library(data.table);library(jsonlite);library(stringr)})
  source('scripts/chess/identity_helpers.R',local=TRUE)
  source('scripts/chess/performance_helpers.R',local=TRUE)
  source('scripts/chess/two_pass_helpers.R',local=TRUE)
  source('scripts/chess/source_cleanup.R',local=TRUE)
  source('scripts/chess/career_gap_policy.R',local=TRUE)
  execute <- function() {
    started <- proc.time()[['elapsed']]
    base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
    include_players <- isTRUE(getOption('chess.pgnmentor.include_players',FALSE))
    staging <- file.path(base,'imports/pgnmentor')
    compiled <- file.path(staging,if (include_players) 'compiled_with_players' else 'compiled')
    work <- file.path(base,'rebuilds',if (include_players) 'full_two_pass_pgnmentor_players_v1' else 'full_two_pass_pgnmentor_v1')
    dir.create(work,recursive=TRUE,showWarnings=FALSE)
    if (length(list.files(work,pattern='^pass[12]$'))) stop('Import rating passes already exist; do not replace their inputs.')
    status <- system2('python',c(shQuote('scripts/chess/compile_pgnmentor_import.py'),if (include_players) '--include-players'))
    if (status!=0L) stop('Import compilation failed. Live ratings unchanged.')
    policy_path <- file.path(work,'identity_policy.json')
    stopifnot(file.copy(file.path(compiled,'identity_policy.json'),policy_path,overwrite=TRUE))
    policy <- chess_load_identity_policy(base,policy_path)
    current <- chess_rebuild_fingerprint(base,policy_path)
    # Start before the gap rule: additional historical games can bridge gaps.
    previous <- file.path(base,'rebuilds/full_two_pass_registry_v1')
    receipt <- readRDS(file.path(previous,'preparation_receipt.rds'))
    if (!identical(receipt$sources,current$sources) || !identical(receipt$caches,current$caches)) stop('Original sources/caches changed; saved registry inputs cannot be reused.')
    prepared <- readRDS(file.path(previous,'prepared_games.rds'))
    g <- as.data.table(prepared$games)
    old_ledger <- file.path(previous,'identity_cleanup.csv')
    stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(old_ledger))))
    ledger <- fread(old_ledger)
    # Reuse the exact original date parser; no PGN scans.
    parsed <- parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
    env <- new.env(parent=environment());eval(parsed[[1]],env)
    for (expr in as.list(body(env$run_chess_calculation))[-1]) {
      if (is.call(expr) && identical(expr[[1]],as.name('<-')) && is.symbol(expr[[2]]) && as.character(expr[[2]])=='parse_pgn_date') eval(expr,env)
    }
    raw <- fread(file.path(staging,'audit/ajedrez_historical_headers.csv'),colClasses='character',encoding='UTF-8')
    raw[,`:=`(UTCDate='',mainline_sha256=move_hash,mainline_tokens='',mainline_plies=plies,source_game_number=source_game)]
    raw <- chess_prepare_source_evidence(raw,unique(c(g$IdentityOriginalWhite,g$IdentityOriginalBlack)),env$parse_pgn_date,function(x)x)
    replacements <- fread(file.path(compiled,'replace_existing.csv'),colClasses='character',encoding='UTF-8')
    incoming <- fread(file.path(compiled,'accepted_games.csv'),colClasses='character',encoding='UTF-8')
    replacement_keys <- raw[,.(source_game,IdentityOriginalGameKey)][replacements,on='source_game',nomatch=0L,allow.cartesian=TRUE]
    # Identical headers do not distinguish different games. Replace a prepared
    # key only when every source record sharing those headers has a preferred copy.
    totals <- raw[,.(raw_count=.N),by=IdentityOriginalGameKey]
    held_refs <- character()
    repeat {
      counts <- unique(replacement_keys[,.(IdentityOriginalGameKey,source_game)])[,.(matched=.N),by=IdentityOriginalGameKey]
      unsafe <- counts[totals,on='IdentityOriginalGameKey'][!is.na(matched) & matched!=raw_count,IdentityOriginalGameKey]
      refs <- unique(replacement_keys[IdentityOriginalGameKey %in% unsafe,paste(preferred_file,preferred_game,sep='|')])
      refs <- setdiff(refs,held_refs)
      if (!length(refs)) break
      held_refs <- c(held_refs,refs)
      replacement_keys <- replacement_keys[!paste(preferred_file,preferred_game,sep='|') %in% held_refs]
    }
    blocked <- incoming[paste(source_file,source_game,sep='|') %in% held_refs]
    incoming <- incoming[!paste(source_file,source_game,sep='|') %in% held_refs]
    safe_keys <- unique(replacement_keys$IdentityOriginalGameKey)
    removed <- copy(g[IdentityOriginalGameKey %in% safe_keys])
    removed[,CleanupReason:='Replaced by PGN Mentor: verified full moves and reconciled source headers']
    before <- nrow(g)
    g <- g[!IdentityOriginalGameKey %in% safe_keys]
    incoming[,DateRaw:=Date]
    incoming[,Date:=as.Date(chess_map_unique(DateRaw,function(d)as.character(env$parse_pgn_date(d)),character(1)))]
    incoming <- incoming[!is.na(Date)]
    if (!nrow(incoming)) stop('No usable additions remain.')
    incoming[,SourceFile:=paste0('pgnmentor__',source_file)]
    incoming[,IdentityOriginalWhite:=chess_normalise_names_vector(White)]
    incoming[,IdentityOriginalBlack:=chess_normalise_names_vector(Black)]
    incoming[,IdentityOriginalGameKey:=paste(Date,Event,StudyName,IdentityOriginalWhite,IdentityOriginalBlack,Result,SourceFile,sep='|')]
    next_row <- max(c(g$CleanupInputRow,ledger$CleanupInputRow,removed$CleanupInputRow),na.rm=TRUE)
    incoming[,`:=`(White=canonical_white,Black=canonical_black,Category='Classical',
      WhiteElo=suppressWarnings(as.numeric(WhiteElo)),BlackElo=suppressWarnings(as.numeric(BlackElo)),
      WhiteScore=fifelse(Result=='1-0',1,fifelse(Result=='0-1',0,.5)),
      BlackScore=fifelse(Result=='0-1',1,fifelse(Result=='1-0',0,.5)),
      ResultCode=fifelse(Result=='1-0',2L,fifelse(Result=='0-1',0L,1L)),
      CleanupInputRow=next_row+seq_len(.N))]
    core <- c('Date','Event','Category','White','Black','Result','WhiteElo','BlackElo','WhiteScore','BlackScore',
      'ResultCode','SourceFile','IdentityOriginalWhite','IdentityOriginalBlack','IdentityOriginalGameKey','CleanupInputRow')
    g <- rbindlist(list(g,incoming[,..core]),use.names=TRUE,fill=TRUE)
    g[,GameKey:=paste0(IdentityOriginalGameKey,'|identity:',policy$policy_id)]
    if (any(g$White==g$Black & !chess_is_nn(g$White))) stop('Import introduces self-opponents; nothing activated.')
    excluded_players <- copy(g[chess_is_excluded_player(White) | chess_is_excluded_player(Black)])
    excluded_players[,CleanupReason:='Excluded player: Louis Eichborn; documented selective casual-game record']
    g <- g[!chess_is_excluded_player(White) & !chess_is_excluded_player(Black)]
    gap <- chess_apply_career_gap_rule(g,verified_names=chess_verified_career_names(policy))
    final <- gap$games
    stopifnot(before-nrow(removed)+nrow(incoming)-nrow(excluded_players)-nrow(gap$excluded)==nrow(final))
    ledger <- rbindlist(list(ledger,removed,excluded_players,gap$excluded),use.names=TRUE,fill=TRUE)
    stopifnot(!anyDuplicated(ledger$CleanupInputRow))
    directory <- file.path(work,'validation');dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    fwrite(blocked,file.path(directory,'held_unreconciled_headers.csv'))
    fwrite(removed,file.path(directory,'replaced_existing_games.csv'))
    fwrite(excluded_players,file.path(directory,'excluded_player_games.csv'))
    fwrite(gap$segments,file.path(directory,'career_segments.csv'))
    fwrite(gap$excluded,file.path(directory,'career_gap_exclusions.csv'))
    fwrite(incoming,file.path(directory,'mentor_games_before_gap_rule.csv'))
    fwrite(ledger,file.path(work,'identity_cleanup.csv'))
    setorder(final,Category,Date,Event,White,Black,ResultCode,SourceFile,GameKey)
    prepared$games <- final
    prepared$identity_policy <- list(id=policy$policy_id,checksum=policy$checksum)
    prepared$cleanup_policy <- list(version=3L,ledger_md5=unname(tools::md5sum(file.path(work,'identity_cleanup.csv'))))
    prepared$career_gap_settings <- policy$career_gap_rule
    prepared$career_windows <- gap$windows
    prepared$run_start_date <- min(as.Date(final$Date))
    summary <- list(status='PASS_WITH_RETAINED_RECORDS',policy_id=policy$policy_id,
      base_games_before_gap=before,existing_prepared_games_replaced=nrow(removed),mentor_games_added_before_gap=nrow(incoming),
      held_for_unreconciled_source_headers=nrow(blocked),career_gap_games_excluded=nrow(gap$excluded),games_after=nrow(final),
      excluded_player_games=nrow(excluded_players),
      mentor_games_retained=sum(grepl('^pgnmentor__',final$SourceFile)),
      pre1880_games_after=sum(final$Date<as.Date('1880-01-01')),pre1900_games_after=sum(final$Date<as.Date('1900-01-01')),
      all_count_changes_accounted_for=TRUE,self_opponent_games=0L,ratings_calculated=FALSE,
      note='PGN Mentor priority for verified overlaps. Ambiguous records held; all other qualifying new games admitted. Five-year gap rule reapplied after additions.')
    write_json(summary,file.path(directory,'summary.json'),auto_unbox=TRUE,pretty=TRUE)
    saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
    if (!identical(current,chess_rebuild_fingerprint(base,policy_path))) stop('Inputs changed during import preparation.')
    saveRDS(current,file.path(work,'preparation_receipt.rds'))
    active <- file.path(base,'reference/identity_resolution/active_policy.json')
    if (!file.exists(file.path(work,'previous_active_policy.json'))) stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
    stopifnot(file.copy(policy_path,active,overwrite=TRUE))
    print(summary)
    cat(sprintf('PGN MENTOR PREPARATION PASSED: %.1fs. No ratings calculated.\n',proc.time()[['elapsed']]-started))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
