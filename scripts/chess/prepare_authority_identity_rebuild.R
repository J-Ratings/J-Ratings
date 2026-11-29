# Prepare all authority-linked name variants together. No rating passes.
local({
  execute <- function() {
    active <- jsonlite::fromJSON('Chess/pipeline_data/reference/identity_resolution/active_policy.json')
    work <- 'full_two_pass_authority_identities_v4'
    if (identical(active$rebuild_work,work)) {
      cat('Authority identity preparation already active. Use run_two_pass_rebuild.R.\n')
      return(invisible(NULL))
    }
    status <- system2('python',shQuote('scripts/chess/investigate_name_quality.py'))
    if (status!=0L) stop('Name-quality investigation failed. Nothing activated.')
    status <- system2('python',shQuote('scripts/chess/build_authority_identity_draft.py'))
    if (status!=0L) stop('Authority identity draft failed. Nothing activated.')
    previous <- options(chess.identity.rebuild_work=work,
      chess.identity.draft_policy='Chess/pipeline_data/reference/authority_identity_draft/identity_policy_draft.json')
    on.exit(options(previous),add=TRUE)
    source('scripts/chess/prepare_consolidated_identity_rebuild.R',local=TRUE,encoding='UTF-8')
  }
  execute()
})
