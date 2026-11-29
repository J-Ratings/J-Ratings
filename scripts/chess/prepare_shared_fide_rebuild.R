# Reuse validated source preparation, then reconcile shared-FIDE-ID careers.
# This prepares the merge only; the user runs the two rating passes afterwards.
local({
 execute <- function() {
  # Rscript can start in the plain C locale on Windows, which breaks exact
  # matching of accented registry names read from the saved preparation.
  if (.Platform$OS.type=='windows' && !l10n_info()[['UTF-8']]) {
    previous_ctype <- Sys.getlocale('LC_CTYPE')
    if (!nzchar(Sys.setlocale('LC_CTYPE','English_United States.utf8'))) stop('A UTF-8 locale is required for identity preparation.')
    on.exit(Sys.setlocale('LC_CTYPE',previous_ctype),add=TRUE)
  }
  status <- system2('python',shQuote('scripts/chess/prepare_shared_fide_draft.py'))
  if (status!=0L) stop('Shared FIDE ID draft failed. Live ratings unchanged.')
  summary <- jsonlite::fromJSON('Chess/pipeline_data/reference/shared_fide_identity_draft/summary.json')
  if (summary$merge_groups==0L) {
    cat('No unmerged shared FIDE IDs. Preparation unchanged.\n')
  } else {
    path <- 'Chess/pipeline_data/reference/shared_fide_identity_draft/identity_policy_draft.json'
    draft <- jsonlite::fromJSON(path)
    prior <- options(chess.identity.rebuild_work=draft$rebuild_work,chess.identity.draft_policy=path)
    on.exit(options(prior),add=TRUE)
    source('scripts/chess/prepare_consolidated_identity_rebuild.R',local=TRUE,encoding='UTF-8')
  }
 }
 execute()
})
