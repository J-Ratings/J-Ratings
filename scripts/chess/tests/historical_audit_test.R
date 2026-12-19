source("scripts/chess/historical_audit.R")
local({
  root <- tempfile()
  dir.create(file.path(root,"Elo"),recursive=TRUE)
  cache <- file.path(root,"cache","extracted_pgn_rds_v2")
  dir.create(cache,recursive=TRUE)
  pairs <- combn(LETTERS[1:5],2)[,-1]
  x <- data.table(White=c(pairs[1,],"P","P","Q","Q"),
                  Black=c(pairs[2,],"R","R","S","S"))
  x[, `:=`(Seq=.I,Date="1950-07-01",Event="Open",Round="",Result="1-0",
           Rw_Before=2400,Rb_Before=2300,GameKey=paste0(.I,"|Ajedrez Data - OTB.pgn"))]
  x[10:11,`:=`(Event="Match",Result=c("0-1","1-0"))]
  x[12:13,`:=`(Event="Test",Round="1",Result=c("0-1","1-0"))]
  fwrite(x,file.path(root,"Elo","game_history_classical.csv"))
  raw <- x[,.(White,Black,Event,Result,DateRaw="1950.06.??")]
  raw[1,DateRaw:="1950.07.01"]
  saveRDS(raw,file.path(cache,"Ajedrez Data - OTB.rds"))
  out <- audit_history(root=root)
  read <- function(name) fread(file.path(out,paste0(name,".csv")))
  stopifnot(read("summary")$ConfirmedPartial==12,
            identical(read("duplicate_review")$Seq,12:13),
            identical(read("ambiguous_repeats")$Seq,10:11),
            read("summary")$ConflictingRows==2,
            nrow(read("possible_pair_gaps"))==1,
            read("possible_pair_gaps")$PlayerA=="A",
            read("possible_pair_gaps")$PlayerB=="B")
})
