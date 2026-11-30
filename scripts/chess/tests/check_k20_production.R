suppressPackageStartupMessages(library(data.table))
source('scripts/chess/two_pass_helpers.R',encoding='UTF-8')
base <- file.path(normalizePath(getwd(),winslash='/'),'Chess/pipeline_data')
p <- file.path(base,'reference/identity_resolution/active_policy.json')
m <- readRDS(file.path(base,'reference/k20_production_migration.rds'))
current <- chess_rebuild_fingerprint(base,p)
stopifnot(chess_start_window_preparation_matches(m$original_fingerprint,current))
changed <- current;changed$identity_policy <- 'different'
stopifnot(!chess_start_window_preparation_matches(m$original_fingerprint,changed))
changed <- current;changed$caches[1] <- 'different'
stopifnot(!chess_start_window_preparation_matches(m$original_fingerprint,changed))
changed <- current;changed$code['scripts/chess/source_cleanup.R'] <- 'different'
stopifnot(!chess_start_window_preparation_matches(m$original_fingerprint,changed))
invisible(parse('scripts/chess/publish_constant_k20.R',encoding='UTF-8'))
cat('Approved K-only preparation reuse passes; identity, cache and cleanup changes rejected.\n')
