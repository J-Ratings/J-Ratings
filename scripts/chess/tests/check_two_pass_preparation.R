# Fresh miniature PGN/cache fixture. Never reads/writes live rating outputs.
repo <- normalizePath(getwd(),winslash="/",mustWork=TRUE)
fixture<-tempfile("chess_preparation_fixture_");dir.create(fixture)
fixture<-normalizePath(fixture,winslash="/",mustWork=TRUE)
for(name in c("scripts/chess/legacy/Chess Ratings - Calculation.R","scripts/chess/broadcast_dates.R","scripts/chess/performance_helpers.R","scripts/chess/identity_helpers.R","scripts/chess/rating_policy.R")) {
  dir.create(dirname(file.path(fixture,name)),recursive=TRUE,showWarnings=FALSE)
  stopifnot(file.copy(name,file.path(fixture,name)))
}
base<-file.path(fixture,"Chess/pipeline_data")
dir.create(file.path(base,"source"),recursive=TRUE)
dir.create(file.path(base,"Elo"))
work<-file.path(base,"rebuilds/test");dir.create(work,recursive=TRUE)
saveRDS(list(sentinel="unchanged"),file.path(base,"Elo/checkpoint_latest_chess.rds"))
lines<-unlist(lapply(1:4,function(i)c(
  sprintf('[Event "Fixture event %d"]',i),sprintf('[Date "2026.06.%02d"]',i),
  '[White "Example, Alice"]','[Black "Example, Bob"]','[WhiteElo "2600"]','[BlackElo "2600"]',
  '[Result "1-0"]','[TimeControl "7200+30"]','', '1. e4 e5 1-0','')))
writeLines(lines,file.path(base,"source/lichess_db_broadcast_2026-06.pgn"))
oldwd<-getwd();setwd(fixture)
p<-parse('scripts/chess/legacy/Chess Ratings - Calculation.R',encoding='UTF-8')
e<-new.env();eval(p[[1]],e)
dir.create(file.path(base,"cache"),showWarnings=FALSE)
write.csv(data.frame(raw="Example, Alice",canonical="Example, Bob",version="v1"),
          file.path(base,"cache/alias_map_cache.csv"),row.names=FALSE)
e$run_chess_calculation(prepare_only_dir=work,safe_names=TRUE)
prepared<-readRDS(file.path(work,"prepared_games.rds"))
stopifnot(nrow(prepared$games)==4L,length(prepared$settings)==7L,
 isTRUE(prepared$legacy_name_merges_disabled),all(prepared$games$White!=prepared$games$Black),
 identical(readRDS(file.path(base,"Elo/checkpoint_latest_chess.rds")),list(sentinel="unchanged")))
setwd(oldwd)
cat("PASS: full preparation from a fresh PGN/cache produces reusable games without modifying live outputs or requiring broadcast lookups.\n")
