# Offline profile proposals only. Does not calculate ratings or activate merges.
local({
  started <- proc.time()[['elapsed']]
  status <- system2('python', shQuote('scripts/chess/12_match_identity_profiles.py'))
  if (status != 0L) stop('Profile matching failed; live ratings unchanged.')
  cat(sprintf('Profile matching: %.1f seconds\n', proc.time()[['elapsed']] - started))
})
