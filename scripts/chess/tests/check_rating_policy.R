# Tiny fixtures only; no saved data or rating outputs are read/written.
suppressPackageStartupMessages({library(data.table);library(dplyr)})
source("scripts/chess/rating_policy.R")
source("scripts/chess/two_pass_helpers.R")
stopifnot(identical(chess_listing_minimum(as.Date(c("1949-12-31","1950-01-01",NA))),c(10L,50L,50L)))
stopifnot(all(chess_is_nn(c("NN","N.N.","n n","NN (wh)","N.N. (bl)"))),!any(chess_is_nn(c("Nielsen, NN","NN1",NA_character_))))
parsed <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R",encoding="UTF-8")
e<-new.env();eval(parsed[[1]],e)
names_needed<-c("K_NORMAL","K_NEW","K_NEW_GAMES","START_R","OPP_WEIGHT_GAMES","OPP_WEIGHT_FLOOR","OPP_WEIGHT_MODE",
                "expected_score","opponent_weight","run_elo_checkpoint_category")
for(x in as.list(body(e$run_chess_calculation))[-1]) if(is.call(x)&&identical(x[[1]],as.name('<-'))&&is.symbol(x[[2]])&&as.character(x[[2]]) %in% names_needed)eval(x,e)
g<-data.table(Date=as.Date(c("1900-01-01","1900-01-02")),Event="Fixture",White=c("Human","NN"),Black=c("NN","Human"),
  Result=c("1-0","1/2-1/2"),WhiteElo=2500,BlackElo=2000,WhiteScore=c(1,.5),BlackScore=c(0,.5),GameKey=c("a","b"))
result<-e$run_elo_checkpoint_category(g,"Classical",start_map=c(NN=5000))
stopifnot(result$state$ratings[['NN']]==2000,result$state$entry_rating[['NN']]==2000,
 result$history$Rb_Before[1]==2000,result$history$Rb_After[1]==2000,
 result$history$Rw_Before[2]==2000,result$history$Rw_After[2]==2000,
 result$history$Kb_Base[1]==0,result$history$Kw_Base[2]==0,
 result$history$WhiteOppWeight[1]==1,result$history$BlackOppWeight[2]==1)
first<-e$run_elo_checkpoint_category(g[1],"Classical")
second<-e$run_elo_checkpoint_category(g[2],"Classical",first$state)
stopifnot(identical(second$state,result$state))
h<-as.data.table(result$history);h[,`:=`(Gw_Before=0L,Gb_Before=100L)]
stopifnot(nrow(chess_first_games_evidence(h))==0L)
starts<-chess_retro_starts(data.table(name="NN",opponent_rating=3000,score=1),c("NN","Human"))
stopifnot(starts$map[['NN']]==2000,starts$map[['Human']]==2450,result$history$WhiteStartRating[1]==2450)
invisible(parse("scripts/chess/legacy/Chess Ratings - Write json.R",encoding="UTF-8"))
cat("PASS: pre-1950 eligibility boundaries; fixed NN in both colours and resumed states; NN excluded from performance starts; export syntax.\n")
