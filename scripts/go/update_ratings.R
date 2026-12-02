# Normal Go ratings refresh. Historical GoGoD calculation is not repeated.
# Network scraping may take over five minutes; completed profiles are cached.
local({
  execute <- function() {
    started <- proc.time()[['elapsed']]
    if (!dir.exists('Go/pipeline_data')) stop('Run from the J-Ratings repository root.')
    mode <- getOption('go.update.mode','weekly')
    if (!mode %in% c('weekly','full','top')) stop('Unsupported Go update mode.')
    previous <- Sys.getenv('GORATINGS_SCRAPE_MODE',unset=NA_character_)
    on.exit(if (is.na(previous)) Sys.unsetenv('GORATINGS_SCRAPE_MODE') else Sys.setenv(GORATINGS_SCRAPE_MODE=previous),add=TRUE)
    Sys.setenv(GORATINGS_SCRAPE_MODE=mode)
    rscript <- file.path(R.home('bin'),if (.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
    scripts <- c('04_scrape_goratings.R','05_build_games.R','06_build_player_map.R',
                 '07_calculate_live_elo.R','08_build_combined_ratings.R',
                 '09_build_combined_history.R','02_write_json.R')
    cat('Go ratings update:',mode,'mode. This may take more than five minutes.\n')
    for (i in seq_along(scripts)) {
      step_started <- proc.time()[['elapsed']]
      cat(sprintf('\n[%d/%d] %s\n',i,length(scripts),scripts[i]))
      status <- system2(rscript,shQuote(file.path('scripts/go',scripts[i])))
      if (status != 0L) stop('Go update stopped at ',scripts[i],'. Check the output before continuing.')
      cat(sprintf('Step time: %.1fs; elapsed total: %.1fs\n',proc.time()[['elapsed']]-step_started,proc.time()[['elapsed']]-started))
    }
    cat(sprintf('\nGO RATINGS UPDATE COMPLETE. TOTAL TIME: %.1f minutes.\n',(proc.time()[['elapsed']]-started)/60))
    try(beepr::beep(1),silent=TRUE)
  }
  withCallingHandlers(execute(),error=function(e)try(beepr::beep('sword'),silent=TRUE),
    interrupt=function(e)try(beepr::beep('sword'),silent=TRUE))
})
