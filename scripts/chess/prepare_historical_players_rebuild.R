# Combine complete player collections with all previously staged event PGNs.
local({
  previous <- getOption('chess.pgnmentor.include_players')
  options(chess.pgnmentor.include_players=TRUE)
  tryCatch(source('scripts/chess/prepare_pgnmentor_rebuild.R',local=TRUE,encoding='UTF-8'),
    finally=options(chess.pgnmentor.include_players=previous))
})
