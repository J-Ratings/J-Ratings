# Tiny fixtures only; first argument is a saved pre-optimisation helper file.
args<-commandArgs(trailingOnly=TRUE);stopifnot(length(args)==1L)
old<-new.env();new<-new.env()
sys.source(args[[1]],envir=old)
sys.source("scripts/chess/broadcast_dates.R",envir=new)
g<-data.frame(SourceFile=c("Ajedrez Data - OTB.pgn","lichess_db_broadcast_2026-05.pgn",
 "lichess_db_broadcast_2026-02.pgn","lichess_db_broadcast_2024-02.pgn",
 "lichess_db_broadcast_2026-05.pgn","lichess_db_broadcast_2026-06.pgn",NA,"lichess_db_broadcast_2026-06.pgn"),
 Date=as.Date(c("1900-01-01","2025-03-16","2026-03-31","2023-03-31","2026-03-16","2026-06-01","1900-01-01",NA)),
 DateRaw=c("1900.01.01","2025.03.16","2026.03.31","2023.03.31","2026.03.16","2026.06.01","1900.01.01",NA),
 White=c("A","A","A","A","Bauer, Christian","A","A","A"),
 Black=c("B","B","B","B","Georgiadis, Ioannis","B","B","B"),
 BroadcastURL=c("","","","","https://lichess.org/broadcast/x/PJby1ERQ","","",""))
stopifnot(identical(old$normalise_broadcast_dates(g),new$normalise_broadcast_dates(g)))
stopifnot(identical(old$normalise_broadcast_dates(g[0,]),new$normalise_broadcast_dates(g[0,])))
stopifnot(identical(old$normalise_broadcast_dates(g[1,,drop=FALSE]),new$normalise_broadcast_dates(g[1,,drop=FALSE])))
cat("PASS: identical date alignment, year correction, month-end clamping, leap years, verified correction, historical-only and empty inputs.\n")
