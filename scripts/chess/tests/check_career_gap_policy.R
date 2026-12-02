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
# Verified identities preserve separated careers; unresolved returns are review holds.
policy<-list(career_gap_rule=list(verified_fide_exempt=TRUE),identities=data.table(
 name=c('A','A alias','B','B alias','C'),canonical_name=c('A','A','B','B','C'),fide_id=c('1','1','2','3','')))
verified<-chess_verified_career_names(policy)
stopifnot(identical(verified,'A'))
g<-data.table(Date=as.Date(c('2000-01-01','2026-01-01')),White='A',Black='NN')
keep<-chess_apply_career_gap_rule(g,verified_names=verified)
stopifnot(nrow(keep$games)==2L,nrow(keep$excluded)==0L,min(keep$windows$first)==as.Date('2000-01-01'))
stopifnot(nrow(chess_apply_career_gap_rule(g)$excluded)==1L)
w<-data.table(name=c('A','B','C'),first=as.Date(c('2000-01-01','2000-01-01','2024-01-01')),last=as.Date(c('2000-01-01','2000-01-01','2024-01-01')),games=c(1L,1L,1L))
pending<-data.table(Date=as.Date(c('2026-11-01','2026-11-01','2026-11-01','1999-01-01')),White=c('A','B','C','B'),Black='NN')
held<-chess_uncertain_career_returns(pending,w,verified)
stopifnot(identical(sort(unique(held$row)),c(2L,4L)))
cat('PASS: verified FIDE returns survive gaps, conflicting/missing IDs stay unverified, uncertain past/future segments are held and ordinary new games continue.\n')
