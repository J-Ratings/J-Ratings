# Tiny fixtures only: no full data preparation and no rating calculations.
suppressPackageStartupMessages({library(data.table);library(jsonlite)})
source("scripts/chess/identity_helpers.R")
policy <- list(version=1L,policy_id="fixture",identities=data.frame(
  name=c("Anand, V","Viswanathan Anand"),canonical_name=rep("Anand, Viswanathan",2),fide_id=rep("5000017",2)))
g <- data.table(Date=as.Date(c("2000-01-01","2000-01-02")),Event="Fixture",Category="Classical",
  White=c("Anand, V","Viswanathan Anand"),Black=c("Other, A","Other, B"),Result="1-0",
  GameKey=c("one","two"),SourceFile="fixture.pgn")
mapped <- chess_apply_identity_policy(g,policy)
stopifnot(identical(g$White,c("Anand, V","Viswanathan Anand")),all(mapped$White=="Anand, Viswanathan"),
  identical(mapped$Black,g$Black),identical(mapped,chess_apply_identity_policy(mapped,policy)))
work <- tempfile("identity_validation_");dir.create(work)
s <- chess_validate_identity_games(g,mapped,policy,work)
stopifnot(s$status=="PASS",s$games_before==s$games_after)
dup <- copy(g);dup[,Date:=Date[1]];dup[2,Black:="Other, A"]
s <- chess_validate_identity_games(dup,chess_apply_identity_policy(dup,policy),policy,work)
stopifnot(s$status=="NEEDS_CHECKS",s$introduced_duplicate_candidate_groups==1L,s$records_removed==0L)
self <- copy(g);self[1,Black:="Viswanathan Anand"]
s <- chess_validate_identity_games(self,chess_apply_identity_policy(self,policy),policy,work)
stopifnot(s$status=="NEEDS_CHECKS",s$self_opponent_games==1L)
invisible(parse("scripts/chess/prepare_identity_rebuild.R",encoding="UTF-8"))
invisible(parse("scripts/chess/run_two_pass_rebuild.R",encoding="UTF-8"))
invisible(parse("scripts/chess/legacy/Chess Ratings - Calculation.R",encoding="UTF-8"))
cat("PASS: alias application is idempotent; unresolved names and game counts preserved; self-opponents and introduced duplicates block rating runs; syntax checks pass.\n")
