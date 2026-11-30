# Read-only diagnostic of actual classical starts against established opponents.
# Uses installed output only. Does not change starts, calculate Elo, or export the site.
local({
  suppressPackageStartupMessages(library(data.table))
  source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
  started <- proc.time()[['elapsed']]
  old_threads <- getDTthreads();setDTthreads(min(8L,old_threads))
  on.exit(setDTthreads(old_threads),add=TRUE)
  base <- 'Chess/pipeline_data'
  out <- file.path(base,'reports/starting_rating_bias');dir.create(out,recursive=TRUE,showWarnings=FALSE)
  columns <- c('Date','White','Black','WhiteStartRating','BlackStartRating','Gw_Before','Gb_Before',
    'Rw_Before','Rb_Before','Rw_After','Rb_After','WhiteScore','BlackScore','ExpectedWhite','ExpectedBlack')
  h <- fread(file.path(base,'Elo/game_history_classical.csv'),select=columns)
  h[,Date:=as.Date(Date)]
  debut <- rbindlist(list(
    h[Gw_Before==0L,.(name=White,debut=Date,start_rating=WhiteStartRating)],
    h[Gb_Before==0L,.(name=Black,debut=Date,start_rating=BlackStartRating)]))
  stopifnot(!anyDuplicated(debut$name))
  evidence <- rbindlist(list(
    h[Gw_Before<50L & Gb_Before>=50L & !chess_is_nn(White) & !chess_is_nn(Black),
      .(name=White,date=Date,opponent_rating=Rb_Before,score=WhiteScore,expected=ExpectedWhite,
        entrant_change=Rw_After-Rw_Before,opponent_change=Rb_After-Rb_Before)],
    h[Gb_Before<50L & Gw_Before>=50L & !chess_is_nn(White) & !chess_is_nn(Black),
      .(name=Black,date=Date,opponent_rating=Rw_Before,score=BlackScore,expected=ExpectedBlack,
        entrant_change=Rb_After-Rb_Before,opponent_change=Rw_After-Rw_Before)]))
  summary <- evidence[,.(established_opponent_games=.N,mean_opponent_rating=mean(opponent_rating),
    score_rate=mean(score),expected_score_rate=mean(expected),
    entrant_rating_change=sum(entrant_change),established_opponent_gain=sum(opponent_change),
    net_rating_change=sum(entrant_change+opponent_change),last_evidence_game=max(date)),by=name]
  starts <- fread(file.path(base,'Elo/retro_start_ratings.csv'))[category=='Classical',.(name,start_basis)]
  report <- merge(debut,summary,by='name',all.x=TRUE)
  report <- merge(report,starts,by='name',all.x=TRUE)
  report <- report[!chess_is_nn(name)]
  report[,`:=`(debut_decade=10L*(as.integer(format(debut,'%Y'))%/%10L),
    start_minus_opponents=start_rating-mean_opponent_rating,
    fallback=start_basis=='2500_fallback')]
  listed <- jsonlite::fromJSON('Chess/data/classical/players.json')$name
  report[,published:=trimws(name) %in% listed]
  report[,evidence_spans_over_three_years:=last_evidence_game>=chess_start_window_end(debut)]
  fwrite(report,file.path(out,'players.csv'))
  cohorts <- report[!is.na(established_opponent_games),.(players=.N,
    median_start=median(start_rating),mean_opponents=mean(mean_opponent_rating),
    mean_start_gap=mean(start_minus_opponents),median_start_gap=median(start_minus_opponents),
    games=sum(established_opponent_games),score_rate=weighted.mean(score_rate,established_opponent_games),
    expected_score_rate=weighted.mean(expected_score_rate,established_opponent_games),
    established_opponent_gain=sum(established_opponent_gain),net_rating_change=sum(net_rating_change)),
    by=.(debut_decade,fallback)]
  setorder(cohorts,debut_decade,fallback)
  fwrite(cohorts,file.path(out,'decade_summary.csv'))
  # Calendar-year flow is separate from debut-cohort totals.
  flows <- evidence[,.(qualifying_games=.N,established_opponent_gain=sum(opponent_change),
    entrant_change=sum(entrant_change),net_rating_change=sum(entrant_change+opponent_change)),
    by=.(year=as.integer(format(date,'%Y')))]
  setorder(flows,year);fwrite(flows,file.path(out,'annual_early_game_flows.csv'))
  cat('Actual installed classical ratings; first 50 games against opponents with >=50 prior games.\n')
  cat('Positive gaps alone are not proof of inflation: early scores and point flows are reported too.\n')
  print(cohorts[debut_decade>=1900 & debut_decade%%20L==0L,
    .(debut_decade,fallback,players,mean_start_gap=round(mean_start_gap,1),
      score_rate=round(score_rate,3),expected_score_rate=round(expected_score_rate,3))])
  cat(sprintf('Finished in %.1fs. Reports: %s\n',proc.time()[['elapsed']]-started,out))
})
