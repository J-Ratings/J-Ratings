suppressPackageStartupMessages(library(data.table))
source('scripts/chess/rating_policy.R')
source('scripts/chess/career_gap_policy.R')
g <- data.table(Date=as.Date(c('1926-01-01','1927-01-01','1928-01-01','1960-01-01','1961-01-01')),
 White='Player',Black='NN',Category='Classical')
x <- chess_apply_career_gap_rule(g)
stopifnot(nrow(x$games)==3L,nrow(x$excluded)==2L,x$affected_players==1L)
# Exactly five years splits; one day less does not. Tie keeps earlier.
g <- data.table(Date=as.Date(c('2000-01-01','2005-01-01')),White='Player',Black='NN')
stopifnot(nrow(chess_apply_career_gap_rule(g)$games)==1L)
g$Date[2] <- as.Date('2004-12-31')
stopifnot(nrow(chess_apply_career_gap_rule(g)$games)==2L)
stopifnot(chess_fifth_anniversary(as.Date('2000-02-29'))==as.Date('2005-02-28'))
# All pools contribute to segment counts; a shared excluded game counted once.
g <- data.table(Date=as.Date(c('2000-01-01','2000-02-01','2010-01-01')),
 White='A',Black='B',Category=c('Classical','Rapid','Blitz'))
x <- chess_apply_career_gap_rule(g)
stopifnot(nrow(x$games)==2L,nrow(x$excluded)==1L,x$affected_players==2L)
cat('PASS: five calendar years, exact boundary, leap day, ties, all pools, anonymous exemption, unique excluded games.\n')
