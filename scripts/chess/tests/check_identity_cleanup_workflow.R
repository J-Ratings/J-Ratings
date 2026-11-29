# End-to-end miniature repository only. No real PGNs, histories or policies change.
suppressPackageStartupMessages({library(data.table);library(jsonlite)})
source("scripts/chess/two_pass_helpers.R")
repo<-normalizePath(getwd(),winslash="/",mustWork=TRUE)
fixture<-tempfile("identity_cleanup_workflow_");dir.create(fixture)
fixture<-normalizePath(fixture,winslash="/",mustWork=TRUE)
code<-c("scripts/chess/legacy/Chess Ratings - Calculation.R","scripts/chess/broadcast_dates.R",
 "scripts/chess/performance_helpers.R","scripts/chess/two_pass_helpers.R","scripts/chess/run_two_pass_rebuild.R",
 "scripts/chess/identity_helpers.R","scripts/chess/rating_policy.R","scripts/chess/source_cleanup.R",
 "scripts/chess/09_audit_flagged_pgns.py","scripts/chess/08_freeze_identity_policy.py",
 "scripts/chess/prepare_identity_rebuild.R","scripts/chess/07_resolve_identities.py","scripts/chess/11_verify_remaining_games.py")
for(name in code){dir.create(dirname(file.path(fixture,name)),recursive=TRUE,showWarnings=FALSE);stopifnot(file.copy(name,file.path(fixture,name)))}
base<-file.path(fixture,"Chess/pipeline_data")
input<-file.path(base,"rebuilds/unmerged_identity_inputs_v1")
audit<-file.path(base,"reference/identity_resolution_unmerged")
for(d in c(input,audit,file.path(base,"source"),file.path(base,"cache"),file.path(base,"Elo")))dir.create(d,recursive=TRUE,showWarnings=FALSE)
for(name in c("alias_map_cache.csv","broadcast_tc_cache.csv"))writeLines("unchanged",file.path(base,"cache",name))
saveRDS(list(method_version="live_sentinel"),file.path(base,"Elo/checkpoint_latest_chess.rds"))
white<-c("Alpha, Alice","Alice Alpha","Alice Alpha","Broken","NN")
black<-c("Beta, Bob","Bob Beta","Bob Beta","Broken","NN")
game<-data.table(Date=as.Date("2000-01-01"),Event="Fixture",Category="Classical",White=white,Black=black,
 Result="1-0",WhiteElo=2500,BlackElo=2400,WhiteScore=1,BlackScore=0,ResultCode=2L,SourceFile="Ajedrez Data - OTB.pgn")
game[,GameKey:=paste(Date,Event,"",White,Black,Result,SourceFile,sep="|")]
saveRDS(list(games=game,legacy_name_merges_disabled=TRUE),file.path(input,"prepared_games.rds"))
rounds<-c("1","1","2","3","4")
moves<-c(rep("1. e4 e5 2. Nf3 Nc6 3. Bb5 a6 1-0",2),"1. d4 d5 2. c4 e6 1-0","1. e4 e5 1-0","1. d4 d5 1-0")
lines<-unlist(lapply(1:5,function(i)c('[Event "Fixture"]','[Date "2000.01.01"]',
 sprintf('[Round "%s"]',rounds[i]),sprintf('[White "%s"]',white[i]),sprintf('[Black "%s"]',black[i]),
 '[Result "1-0"]','[WhiteElo "2500"]','[BlackElo "2400"]','',moves[i],'')))
writeLines(lines,file.path(base,"source/Ajedrez Data - OTB.pgn"),useBytes=TRUE)
rows<-data.frame(name=c("Alpha, Alice","Alice Alpha","Beta, Bob","Bob Beta","Broken","NN"),
 canonical_name=c(rep("Alpha, Alice",2),rep("Beta, Bob",2),"",""),fide_id=c("1","1","2","2","",""),
 status=c(rep("accepted_proposal",4),rep("unresolved",2)),source_ids="")
write.csv(rows,file.path(audit,"resolved_identities.csv"),row.names=FALSE)
metadata<-rows[1:4,c("name","canonical_name","fide_id")];metadata$federation<-"";metadata$gender<-"";metadata$flag<-""
write.csv(metadata,file.path(audit,"metadata_proposals.csv"),row.names=FALSE)
writeLines(c('import json,hashlib','from pathlib import Path',
 'b=Path("Chess/pipeline_data"); p=b/"reference/identity_resolution_unmerged/resolved_identities.csv";s=p.stat()',
 'r={"resolver_sha256":hashlib.sha256(Path("scripts/chess/07_resolve_identities.py").read_bytes()).hexdigest(),"inputs":{str(p.relative_to(b)):{"bytes":s.st_size,"mtime_ns":s.st_mtime_ns}}}',
 '(b/"reference/identity_resolution_unmerged/input_receipt.json").write_text(json.dumps(r))'),file.path(fixture,"receipt.py"))
oldwd<-getwd();setwd(fixture)
saveRDS(chess_rebuild_fingerprint(base),file.path(input,"input_receipt.rds"))
stopifnot(system2("python","receipt.py")==0L)
if(requireNamespace("beepr",quietly=TRUE))assignInNamespace("beep",function(...)invisible(NULL),ns="beepr")
sys.source("scripts/chess/prepare_identity_rebuild.R",envir=new.env())
work<-file.path(base,"rebuilds/full_two_pass_identities_v2")
summary<-fromJSON(file.path(work,"validation/summary.json"))
stopifnot(summary$status=="PASS",summary$games_before==5L,summary$games_after==3L,
 summary$quarantined_unrateable_records==1L,summary$duplicate_copies_excluded==1L,
 file.exists(file.path(work,"prepared_games.rds")),file.exists(file.path(base,"reference/identity_resolution/active_policy.json")),
 readRDS(file.path(base,"Elo/checkpoint_latest_chess.rds"))$method_version=="live_sentinel")
setwd(oldwd)
cat("PASS: freeze, cached input reuse, source scan, reconciliation, cleanup, count validation, saved preparation and activation in fixture only; no ratings touched.\n")
