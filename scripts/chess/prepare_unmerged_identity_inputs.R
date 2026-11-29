# Recover original identities from existing extraction caches, not old histories.
# This prepares/audits data only. It NEVER runs rating passes or installs outputs.
local({
  suppressPackageStartupMessages({library(data.table);library(jsonlite)})
  parsed <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R",encoding="UTF-8")
  for(expr in parsed) if(is.call(expr)&&identical(expr[[1]],as.name("<-"))&&is.symbol(expr[[2]])&&
     as.character(expr[[2]]) %in% c("run_chess_calculation","chess_failure_sound"))eval(expr)
  execute <- function() {
    base <- file.path(normalizePath(getwd(),winslash="/",mustWork=TRUE),"Chess/pipeline_data")
    work <- file.path(base,"rebuilds/unmerged_identity_inputs_v1")
    dir.create(work,recursive=TRUE,showWarnings=FALSE)
    log <- file.path(work,paste0("prepare_",format(Sys.time(),"%Y%m%d_%H%M%S"),".log"))
    sink(log,split=TRUE);on.exit(sink(),add=TRUE)
    started <- proc.time()[["elapsed"]]
    cat("UNMERGED INPUT PREPARATION ONLY. No ratings, live outputs or website files will be calculated/replaced.\n")
    source("scripts/chess/two_pass_helpers.R",local=TRUE,encoding="UTF-8")
    fingerprint <- chess_rebuild_fingerprint(base)
    receipt_path <- file.path(work,"input_receipt.rds")
    prepared_path <- file.path(work,"prepared_games.rds")
    if(file.exists(receipt_path)&&file.exists(prepared_path)&&identical(readRDS(receipt_path),fingerprint)) {
      cat("Reusing completed unmerged preparation.\n")
    } else {
      run_chess_calculation(prepare_only_dir=work,safe_names=TRUE)
      saveRDS(chess_rebuild_fingerprint(base),receipt_path)
    }
    prepared <- readRDS(prepared_path)
    stopifnot(isTRUE(prepared$legacy_name_merges_disabled),is.null(prepared$identity_policy))
    g <- as.data.table(prepared$games)
    universe <- file.path(work,"universe")
    dir.create(universe,showWarnings=FALSE)
    counts <- list()
    for(catg in c("Blitz","Rapid","Classical","Freestyle")) {
      one <- g[Category==catg]
      # These files provide identity context only; rating=0 is NOT an Elo result.
      players <- rbindlist(list(one[,.(name=White)],one[,.(name=Black)]))[,.(games=.N),by=name]
      players[,`:=`(rating=0L,category=catg)]
      fwrite(players,file.path(universe,paste0("final_ratings_",tolower(catg),".csv")))
      fwrite(one[,.(Date,Event,White,Black,WhiteElo,BlackElo,Result)],
             file.path(universe,paste0("game_history_",tolower(catg),".csv")))
      counts[[catg]] <- nrow(one)
    }
    write_json(list(kind="unrated_identity_context",games=nrow(g),pool_counts=counts,
      legacy_manual_fuzzy_merges=FALSE,ratings_calculated=FALSE),file.path(work,"summary.json"),auto_unbox=TRUE,pretty=TRUE)
    cat("Resolving recovered identities; proposals remain separate from the live policy.\n")
    out <- file.path(base,"reference/identity_resolution_unmerged")
    status <- system2("python",c(shQuote("scripts/chess/07_resolve_identities.py"),
      "--inputs",shQuote(universe),"--output",shQuote(out)))
    if(status!=0L)stop("Recovered-name resolver failed. Prepared inputs remain saved for reuse.")
    cat(sprintf("UNMERGED PREPARATION + IDENTITY AUDIT COMPLETE: %.1fs. No ratings calculated.\n",proc.time()[["elapsed"]]-started))
    cat("Reports:",out,"\n")
    beepr::beep(1)
  }
  withCallingHandlers(execute(),error=chess_failure_sound,interrupt=chess_failure_sound)
})
