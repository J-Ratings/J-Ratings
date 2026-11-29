# Draft internal player IDs; no rating calculation, scraping or activation.
local({
  started <- proc.time()[['elapsed']]
  status <- system2('python', shQuote('scripts/chess/13_build_player_registry.py'))
  if (status != 0L) stop('Draft player registry failed. Live ratings unchanged.')
  cat(sprintf('Draft player registry: %.1f seconds\n', proc.time()[['elapsed']] - started))
})
