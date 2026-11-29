suppressPackageStartupMessages(library(stringr))
source("scripts/chess/performance_helpers.R")
p<-parse("scripts/chess/legacy/Chess Ratings - Calculation.R",encoding="UTF-8")
e<-new.env();eval(p[[1]],e)
for(x in as.list(body(e$run_chess_calculation))[-1]) {
  if(is.call(x)&&identical(x[[1]],as.name("<-"))&&is.symbol(x[[2]])&&
      as.character(x[[2]])=="normalise_player")eval(x,e)
}
names<-c(NA,"  Wang ,   Yiye. ","N.N.","O ' Brien","X (wh)"," A  B ","Polgár, Judit")
stopifnot(identical(unname(vapply(names,e$normalise_player,character(1))),chess_normalise_names_vector(names)))
invisible(parse("scripts/chess/prepare_unmerged_identity_inputs.R",encoding="UTF-8"))
cat("PASS: vector normalization exactly matches scalar rules; recovery runner syntax.\n")
