suppressPackageStartupMessages({library(data.table);library(jsonlite)})
source("scripts/chess/identity_helpers.R")
source("scripts/chess/source_cleanup.R")
source("scripts/chess/performance_helpers.R")
policy<-list(policy_id="fixture",identities=data.frame(name=c("A, Alice","Alice A","A. Alice"),canonical_name="A, Alice",fide_id="1"))
original<-data.table(Date=as.Date("2000-01-01"),Event="Fixture",Category="Classical",
 White=c("A, Alice","Alice A","Alice A","Broken","NN","A. Alice"),
 Black=c("Other","Other","Other","Broken","NN","Other"),Result="1-0",
 WhiteElo=2500,BlackElo=2400,SourceFile="fixture.pgn",GameKey=letters[1:6],CleanupInputRow=1:6)
g<-chess_apply_identity_policy(original,policy)
lookup<-c("IdentityOriginalGameKey","Date","Event","SourceFile","IdentityOriginalWhite","IdentityOriginalBlack","Result","WhiteElo","BlackElo")
e<-copy(g[,..lookup]);e[,`:=`(EvidenceRound=c("1","1","2","3","4","1"),EvidenceVariant="Standard",EvidenceFEN="",
 EvidenceHash=c(strrep("a",64),strrep("a",64),strrep("b",64),strrep("c",64),strrep("d",64),strrep("e",64)),
 EvidenceMoves=c(paste(1:30,collapse=" "),paste(1:30,collapse=" "),paste(31:60,collapse=" "),"a b c d","a b c d",paste(1:20,collapse=" ")),
 EvidencePlies=c(30L,30L,30L,4L,4L,20L),EvidenceSetup="",EvidenceSourceGame=1:6)]
attached<-chess_attach_source_evidence(g,e)
stopifnot(all(attached$EvidenceSupported))
cleaned<-chess_cleanup_identity_records(attached)
stopifnot(nrow(cleaned$quarantined)==1L,nrow(cleaned$duplicates)==2L,
 identical(cleaned$games$CleanupInputRow,c(1L,3L,5L)))
folder<-tempfile("source_cleanup_");dir.create(folder)
summary<-chess_validate_clean_identity_records(original,cleaned,policy,folder)
stopifnot(summary$status=="PASS",summary$all_count_changes_accounted_for,
 summary$verified_distinct_round_groups_retained==1L)
# Unsupported copies must remain; different original names still block readiness.
unknown<-copy(attached);unknown[,EvidenceSupported:=FALSE]
held<-chess_cleanup_identity_records(unknown)
stopifnot(nrow(held$duplicates)==0L,nrow(held$games)==5L)
summary<-chess_validate_clean_identity_records(original,held,policy,folder)
stopifnot(summary$status=="NEEDS_CHECKS")
# Same raw lookup with two different rounds can be reconciled as a multiset
# when all calculation inputs and counts match; neither record is deleted.
multi<-copy(g[1]);multi<-rbind(multi,multi);multi[,CleanupInputRow:=1:2]
e2<-copy(e[1]);e2<-rbind(e2,e2);e2[,`:=`(EvidenceRound=c("1","2"),EvidenceSourceGame=1:2)]
m<-chess_attach_source_evidence(multi,e2)
stopifnot(all(m$EvidenceSupported),identical(m$EvidenceRound,c("1","2")))
uncertain_round<-copy(e);uncertain_round[,EvidenceRound:="?"]
stopifnot(!any(chess_attach_source_evidence(g,uncertain_round)$EvidenceSupported))
# Raw source name formatting and dates reproduce the recovered input key.
raw<-data.table(Date="2000.01.01",UTCDate="",source_file="fixture.pgn",Event="Fixture",StudyName="",
 White=" A ,  Alice (wh) ",Black="Other",Result="1-0",WhiteElo="2500",BlackElo="2400",
 Round="1",Variant="",FEN="",SetUp="",mainline_sha256=strrep("a",64),
 mainline_tokens="e4 e5 Nf3 Nc6",mainline_plies="4",source_game_number="1")
raw_result<-chess_prepare_source_evidence(raw,c("A, Alice","Other"),
 function(x)as.Date(x,format="%Y.%m.%d"),function(x)x)
stopifnot(raw_result$IdentityOriginalGameKey=="2000-01-01|Fixture||A, Alice|Other|1-0|fixture.pgn")
# Duplicate copies of a truncated record must point to the final complete row.
chain<-attached[c(6,6,1)];chain[,CleanupInputRow:=1:3]
chain_clean<-chess_cleanup_identity_records(chain)
stopifnot(nrow(chain_clean$duplicates)==2L,all(chain_clean$duplicates$EvidenceKeptRow==3L))
invisible(parse("scripts/chess/prepare_identity_rebuild.R",encoding="UTF-8"))
# Exercise the targeted verifier handoff, including an existing reference column.
pair_original <- original[1:2]
pair <- copy(attached[1:2]); pair[, EvidenceSupported := FALSE]
pending <- chess_cleanup_identity_records(pair)
chess_validate_clean_identity_records(pair_original,pending,policy,folder)
groups <- fread(file.path(folder,"introduced_duplicate_candidates.csv"))
groups[, `:=`(Date=as.Date(Date),BoardGroup=1L)]
fwrite(data.table(BoardGroup=1L,status="verified_duplicate",reason="fixture",input_records=2L),file.path(folder,"decisions.csv"))
fwrite(data.table(BoardGroup=1L,CleanupInputRow=1L,EvidenceKeptRow=2L,BoardProofHash="proof",CleanupReason="verified fixture"),file.path(folder,"exclusions.csv"))
resolved <- chess_apply_board_decisions(pending,groups,folder)
stopifnot(resolved$duplicates$EvidenceKeptRow==2L,
 chess_validate_clean_identity_records(pair_original,resolved,policy,folder)$status=="PASS")
fwrite(data.table(BoardGroup=1L,status="retained_ambiguous_source_subset",reason="fixture",input_records=2L),file.path(folder,"decisions.csv"))
fwrite(data.table(BoardGroup=integer(),CleanupInputRow=integer(),EvidenceKeptRow=integer(),BoardProofHash=character(),CleanupReason=character()),file.path(folder,"exclusions.csv"))
retained <- chess_apply_board_decisions(pending,groups,folder)
stopifnot(chess_validate_clean_identity_records(pair_original,retained,policy,folder)$status=="PASS_WITH_RETAINED_RECORDS",
 nrow(retained$games)==2L)
cat("PASS: exact duplicate and >=20-ply prefix exclusion; named-self quarantine; NN retention; different rounds retained; unproven copies block; all counts balanced.\n")
