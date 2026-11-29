local({
  library(tictoc)
  tic("Identity source evidence analysis")
  withCallingHandlers({
    parsed <- parse("scripts/chess/legacy/Chess Ratings - Calculation.R", encoding="UTF-8")
    definitions <- new.env(); eval(parsed[[1]], definitions)
    for (expr in as.list(body(definitions$run_chess_calculation))[-1]) {
      if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
          identical(as.character(expr[[2]]), "manual_alias_raw")) eval(expr, definitions)
    }
    aliases <- definitions$manual_alias_raw
    aliases <- aliases[!duplicated(names(aliases), fromLast=TRUE)]
    directory <- "Chess/pipeline_data/rebuilds/full_two_pass_identities_v1/source_analysis"
    dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    write.csv(data.frame(alias=names(aliases),canonical=unname(aliases)),
              file.path(directory,"manual_aliases.csv"),row.names=FALSE,fileEncoding="UTF-8")
    status <- system2("python",shQuote("scripts/chess/10_analyze_source_audit.py"))
    if(status!=0L) stop("Source evidence analysis failed.")
    toc();beepr::beep(1)
  },error=function(e){cat("SOURCE ANALYSIS STOPPED:",conditionMessage(e),"\n");try(beepr::beep("sword"),silent=TRUE)})
})
