# Register genuinely new prepared players, without recalculating or installing ratings.
# Only unambiguous, previously unused source FIDE IDs are accepted here.
local({
 suppressPackageStartupMessages({library(data.table);library(jsonlite)})
 source('scripts/chess/identity_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/performance_helpers.R',local=TRUE,encoding='UTF-8')
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 execute<-function(){
  started<-proc.time()[['elapsed']]
  if(.Platform$OS.type=='windows'&&!l10n_info()[['UTF-8']]){
   old<-Sys.getlocale('LC_CTYPE');on.exit(Sys.setlocale('LC_CTYPE',old),add=TRUE)
   if(!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8')))stop('UTF-8 locale required.')
  }
  base<-file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
  active<-file.path(base,'reference/identity_resolution/active_policy.json')
  policy<-chess_load_identity_policy(base,active)
  before_inputs<-chess_rebuild_fingerprint(base,active)
  previous<-file.path(base,'rebuilds',policy$rebuild_work)
  receipt<-readRDS(file.path(previous,'preparation_receipt.rds'))
  # Only the runner's earlier name preflight is allowed to differ from preparation.
  runner<-'scripts/chess/run_two_pass_rebuild.R'
  a<-receipt;b<-before_inputs
  a$code<-a$code[names(a$code)!=runner];b$code<-b$code[names(b$code)!=runner]
  if(!identical(a,b))stop('Preparation inputs changed beyond the registry preflight; nothing activated.')
  prepared<-readRDS(file.path(previous,'prepared_games.rds'))
  stopifnot(identical(prepared$identity_policy,list(id=policy$policy_id,checksum=policy$checksum)))
  games<-as.data.table(prepared$games)
  missing<-sort(setdiff(unique(c(games$White,games$Black)),policy$identities$canonical_name))
  if(!length(missing)){cat('All prepared players are registered. Run run_two_pass_rebuild.R.\n');return(invisible(NULL))}
  if(any(missing %in% policy$identities$name))stop('Known aliases need canonical mapping, not registration.')
  source_files<-unique(games[White %in% missing|Black %in% missing,SourceFile])
  paths<-file.path(base,'cache/extracted_pgn_rds_v2',sub('\\.pgn$','.rds',basename(source_files)))
  if(!all(file.exists(paths)))stop('Source evidence cache is missing; nothing activated.')
  evidence<-rbindlist(lapply(paths,function(path){
   x<-as.data.table(readRDS(path))
   if(!all(c('White','Black','WhiteFideId','BlackFideId') %in% names(x)))stop('Source cache lacks FIDE IDs: ',basename(path))
   out<-rbindlist(list(x[,.(name=chess_normalise_names_vector(White),fide_id=as.character(WhiteFideId))],
                       x[,.(name=chess_normalise_names_vector(Black),fide_id=as.character(BlackFideId))]))
   unique(out[name %in% missing])
  }))
  evidence<-unique(evidence[!is.na(fide_id)&grepl('^[1-9][0-9]*$',fide_id)])
  counts<-evidence[,.(ids=uniqueN(fide_id)),by=name]
  if(!setequal(counts$name,missing)||any(counts$ids!=1L))stop('Missing or conflicting source FIDE IDs require review.')
  existing_ids<-as.character(policy$identities$fide_id)
  quarantined<-unlist(strsplit(as.character(policy$quarantined_fide_links$fide_ids),';',fixed=TRUE))
  if(any(evidence$fide_id %in% quarantined))stop('A source FIDE ID is quarantined; review required.')
  if(any(evidence$fide_id %in% existing_ids)||anyDuplicated(evidence$fide_id))
   stop('Shared FIDE IDs require consolidation with the existing player; no separate identity was registered.')
  additions<-as.data.frame(evidence)
  additions$canonical_name<-additions$name
  additions$player_id<-paste0('chess:fide:',additions$fide_id)
  for(column in c('federation','flag','gender'))additions[[column]]<-''
  additions<-additions[,names(policy$identities),drop=FALSE]
  draft<-policy;draft$checksum<-NULL
  draft$identities<-rbind(policy$identities,additions)
  signature<-digest::digest(paste(evidence$name,evidence$fide_id,collapse='|'),algo='sha256',serialize=FALSE)
  draft$rebuild_work<-paste0('full_two_pass_new_players_',substr(signature,1,12))
  draft$policy_id<-NULL
  draft$policy_id<-digest::digest(toJSON(draft,auto_unbox=TRUE,dataframe='rows',null='null'),algo='sha256',serialize=FALSE)
  work<-file.path(base,'rebuilds',draft$rebuild_work)
  if(file.exists(file.path(work,'prepared_games.rds'))||file.exists(file.path(work,'previous_active_policy.json')))
   stop('Completed repair folder already exists; do not replace its inputs.')
  ledger<-file.path(previous,'identity_cleanup.csv')
  stopifnot(identical(prepared$cleanup_policy$ledger_md5,unname(tools::md5sum(ledger))))
  # No existing name or game changes: only register names already in the prepared data.
  stopifnot(!anyDuplicated(draft$identities$name),!anyDuplicated(draft$identities$player_id[draft$identities$name %in% missing]),
   all(unique(c(games$White,games$Black)) %in% draft$identities$canonical_name))
  dir.create(file.path(work,'validation'),recursive=TRUE)
  policy_path<-file.path(work,'identity_policy.json')
  write_json(draft,policy_path,auto_unbox=TRUE,dataframe='rows',null='null')
  checked<-chess_load_identity_policy(base,policy_path)
  stopifnot(nrow(checked$identities)==nrow(policy$identities)+length(missing))
  prepared$identity_policy<-list(id=checked$policy_id,checksum=checked$checksum)
  # Preparation already contains reviewed canonical names. Reapplying the old
  # original-name aliases would undo later reviewed cleanup decisions.
  prepared$games<-copy(games)
  prepared$games[,GameKey:=paste0(IdentityOriginalGameKey,'|identity:',checked$policy_id)]
  stopifnot(identical(prepared$games$White,games$White),identical(prepared$games$Black,games$Black),nrow(prepared$games)==nrow(games))
  summary<-fromJSON(file.path(previous,'validation/summary.json'))
  summary$policy_id<-checked$policy_id;summary$new_registered_players<-length(missing)
  summary$verified_identities<-length(unique(checked$identities$canonical_name[nzchar(checked$identities$fide_id)]))
  fwrite(evidence,file.path(work,'validation/new_player_fide_evidence.csv'))
  write_json(summary,file.path(work,'validation/summary.json'),auto_unbox=TRUE,pretty=TRUE)
  stopifnot(file.copy(ledger,file.path(work,'identity_cleanup.csv')))
  saveRDS(prepared,file.path(work,'prepared_games.rds'),compress=FALSE)
  saveRDS(chess_rebuild_fingerprint(base,policy_path),file.path(work,'preparation_receipt.rds'))
  stopifnot(identical(before_inputs,chess_rebuild_fingerprint(base,active)))
  stopifnot(file.copy(active,file.path(work,'previous_active_policy.json')))
  stopifnot(file.copy(policy_path,active,overwrite=TRUE))
  cat(sprintf('Registered %d new players; %d prepared games retained. No ratings or website files changed.\n',length(missing),nrow(games)))
  cat(sprintf('REGISTRY PREPARATION COMPLETE: %.1f seconds.\n',proc.time()[['elapsed']]-started))
  cat('Next: source("scripts/chess/run_two_pass_rebuild.R", encoding="UTF-8")\n')
 }
 execute()
})
