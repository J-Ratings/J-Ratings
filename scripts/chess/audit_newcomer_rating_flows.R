# Read-only point-flow audit. No rating calculation or public export.
local({
 suppressPackageStartupMessages(library(data.table))
 previous_threads <- getDTthreads();setDTthreads(min(8L,previous_threads))
 on.exit(setDTthreads(previous_threads),add=TRUE)
 source('scripts/chess/two_pass_helpers.R',local=TRUE,encoding='UTF-8')
 started <- proc.time()[['elapsed']]
 out <- 'Chess/pipeline_data/reports/newcomer_rating_flows'
 dir.create(out,recursive=TRUE,showWarnings=FALSE)
 cols <- c('Date','White','Black','Gw_Before','Gb_Before','Gw_After','Gb_After',
           'Rw_Before','Rb_Before','Rw_After','Rb_After','WhiteScore','BlackScore','ExpectedWhite','ExpectedBlack','Kw','Kb')
 h <- fread('Chess/pipeline_data/Elo/game_history_classical.csv',select=cols)
 h[,Date:=as.Date(Date)]
 career <- rbindlist(list(h[,.(name=White,games=Gw_After,date=Date)],h[,.(name=Black,games=Gb_After,date=Date)]))[
   ,.(career_games=max(games),debut=min(date)),by=name]
 career <- career[!chess_is_nn(name)]
 career[,career_band:=fifelse(career_games<10L,'1-9 total games',fifelse(career_games<50L,'10-49 total games','50+ total games'))]
 evidence <- rbindlist(list(
  h[Gw_Before<50 & Gb_Before>=50 & !chess_is_nn(White) & !chess_is_nn(Black),
    .(name=White,recipient=Black,date=Date,prior_games=Gw_Before,recipient_prior=Gb_Before,
      recipient_change=Rb_After-Rb_Before,newcomer_change=Rw_After-Rw_Before,
      recipient_k=Kb,newcomer_score=WhiteScore,newcomer_expected=ExpectedWhite)],
  h[Gb_Before<50 & Gw_Before>=50 & !chess_is_nn(White) & !chess_is_nn(Black),
    .(name=Black,recipient=White,date=Date,prior_games=Gb_Before,recipient_prior=Gw_Before,
      recipient_change=Rw_After-Rw_Before,newcomer_change=Rb_After-Rb_Before,
      recipient_k=Kw,newcomer_score=BlackScore,newcomer_expected=ExpectedBlack)]))
 evidence <- merge(evidence,career,by='name',all.x=TRUE)
 evidence[,`:=`(decade=10L*(as.integer(format(date,'%Y'))%/%10L),
                recipient_stage=fifelse(recipient_prior>=100L,'100+ prior games','50-99 prior games'))]
 flows <- evidence[,.(games=.N,newcomers=uniqueN(name),recipients=uniqueN(recipient),
   positive_points=sum(pmax(recipient_change,0)),negative_points=sum(pmin(recipient_change,0)),
   net_established_gain=sum(recipient_change),mean_gain=mean(recipient_change),
   mean_effective_k=mean(recipient_k),newcomer_points=sum(newcomer_change),
   net_both_sides=sum(recipient_change+newcomer_change),
   newcomer_score=mean(newcomer_score),newcomer_expected=mean(newcomer_expected)),
   by=.(decade,career_band,recipient_stage)]
 setorder(flows,decade,career_band,recipient_stage)
 fwrite(flows,file.path(out,'decade_flows.csv'))
 annual <- evidence[,.(games=.N,net_established_gain=sum(recipient_change)),
   by=.(year=as.integer(format(date,'%Y')),career_band,recipient_stage)]
 fwrite(annual,file.path(out,'annual_flows.csv'))
 individual <- evidence[,.(games=.N,net_established_gain=sum(recipient_change)),
   by=.(decade,recipient,career_band,recipient_stage)]
 fwrite(individual,file.path(out,'recipients.csv'))
 cohorts <- career[,.(players=.N),by=.(debut_decade=10L*(as.integer(format(debut,'%Y'))%/%10L),career_band)]
 fwrite(cohorts,file.path(out,'debut_cohorts.csv'))
 summary <- evidence[,.(games=.N,net_gain=sum(recipient_change),mean_gain=mean(recipient_change),
   recipients=uniqueN(recipient),mean_k=mean(recipient_k)),by=.(decade,career_band)]
 setorder(summary,decade,career_band)
 cat('Recipient >=50 prior games; newcomer in first 50 games; actual installed point changes.\n')
 print(summary[decade>=1950],nrows=100)
 cat('\nEstablished recipients >=100 prior games, 1980s:\n')
 print(flows[decade==1980 & recipient_stage=='100+ prior games'])
 cat('\nDebut career sizes, 1970s onwards:\n');print(cohorts[debut_decade>=1970])
 cat('\nLargest net recipients from <50-game careers in the 1980s:\n')
 print(individual[decade==1980 & career_band!='50+ total games',.(net_gain=sum(net_established_gain),games=sum(games)),by=recipient][order(-net_gain)][1:10])
 writeLines(c('Read-only audit of installed classical history.',
  'Calendar-decade flows; career sizes count all recorded classical games through the dataset cutoff, not only games against established players.',
  'Established opponent has at least 50 prior games; separate 100+ category has normal base K=20.',
  'Newcomer is in their first 50 recorded games. 50+ career group reports only their first 50 games against established opponents.',
  'Net established gains include losses. Net gains divided by recipients are descriptive cumulative flows, not changes to everyone in the population.',
  'These are direct historical point flows, not a counterfactual replay or proof of downstream inflation. Recent careers may still grow.',
  'Unnamed NN opponents excluded. No public files or ratings changed.'),file.path(out,'method.txt'))
 cat(sprintf('\nCompleted in %.1fs. Reports: %s\n',proc.time()[['elapsed']]-started,out))
})
