# Build the consolidated collection/reference evidence draft. No rating passes.
local({
  started <- proc.time()[['elapsed']]
  status <- system2('python', shQuote('scripts/chess/consolidate_identity_profiles.py'))
  if (status != 0L) stop('Consolidated identity evidence failed. Live policy and ratings unchanged.')
  cat(sprintf('Consolidated identity evidence: %.1f seconds\n', proc.time()[['elapsed']] - started))
  try(beepr::beep(1), silent=TRUE)
})
