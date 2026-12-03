# Finish locally from cached schedules. No API requests and no Git operations.
# An error in any stage prevents the subsequent stages from running.
local({
 started<-Sys.time()
 stages<-c('scripts/chess/audit_cached_2020_2026_schedules.R',
           'scripts/chess/prepare_schedule_dates.R',
           'scripts/chess/run_two_pass_rebuild.R')
 labels<-c('Combine cached 2020–October 2026 schedules',
           'Prepare corrected dates','Rebuild ratings and export the website')
 for(i in seq_along(stages)){
  cat(sprintf('\nSCHEDULE UPDATE %d/3: %s\n',i,labels[i]))
  source(stages[i],local=TRUE,encoding='UTF-8')
 }
 cat(sprintf('\nLOCAL SCHEDULE UPDATE COMPLETE: %.1f minutes. No Git operations performed.\n',
             as.numeric(difftime(Sys.time(),started,units='mins'))))
})
