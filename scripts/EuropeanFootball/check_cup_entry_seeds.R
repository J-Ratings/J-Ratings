# Regression for the January 2025 cup debut that spread NA ratings across Europe.
local({
 suppressPackageStartupMessages(library(data.table))
 source('scripts/EuropeanFootball/club_entry_seeds.R',local=TRUE)
 env<-new.env(parent=environment())
 for(name in c('K_NORMAL','K_NEW'))assign(name,20,envir=env)
 env$K_SAME_CONFED<-40;env$K_INTERCONFED<-60;env$K_NEW_GAMES<-100
 env$CHECKPOINT_DATE<-as.Date('2024-12-31')
 ast<-parse('scripts/EuropeanFootball/02_calculate_elo.R',encoding='UTF-8')
 ast<-as.list(ast[[2]][[2]])[-1]
 for(e in ast)if(is.call(e)&&identical(e[[1]],as.name('<-'))&&is.symbol(e[[2]])&&
  as.character(e[[2]]) %in% c('expected_score','run_elo','first_domestic_dates'))eval(e,env)
 stopifnot(identical(club_competition_type(c('cup','Domestic_Cup','league','Continental')),
   c('domestic_cup','domestic_cup','league','continental')))
 keys<-c('Israel\rMaccabi Tel Aviv','Israel\rMaccabi Bnei Raina','Israel\rNordia Jerusalem','Israel\rFC Ashdod','Norway\rBodo')
 domestic<-data.table(CompetitionType='league',HomeKey=keys,AwayKey='Israel\rOther club',
   Date=as.Date('2024-12-01'),League=c(rep('Israeli league',4),'Norwegian league'),Tier=c(1L,1L,2L,1L,1L),
   SeedRatingForTier=c(2220,2220,2020,2220,2175))
 env$DOMESTIC_ENTRY_SEEDS<-club_domestic_entry_seeds(domestic)
 g<-data.table(HomeKey=keys[c(1,3,5)],AwayKey=keys[c(2,4,1)],League=c('State Cup','State Cup','Europa League'),
  Tier=NA_integer_,SeedRatingForTier=NA_real_,Date=as.Date(c('2025-01-15','2025-01-15','2025-01-23')),
  HomeScore=c(0,0,1),AwayScore=c(1,1,0),KClass=c('same_country','same_country','same_confederation'))
 named<-function(x)setNames(list(x),keys[1])
 state<-list(ratings=named(2497.6),games=named(100L),first_league=named('Israeli league'),first_tier=named(1L),
   first_date=named(as.Date('2020-01-01')),entry_rating=named(2220))
 out<-env$run_elo(g,entry_mode='seed',initial_state=state)
 stopifnot(all(is.finite(out$final$Rating)),out$dt$AwayStartRating[1]==2220,
   out$dt$HomeStartRating[2]==2020,out$dt$AwayStartRating[2]==2220)
 # A valid retro estimate takes priority over the domestic seed.
 retro<-env$run_elo(g,entry_mode='retro',initial_state=state,retro_start_map=setNames(list(2300),keys[2]))
 stopifnot(retro$dt$AwayStartRating[1]==2300,all(is.finite(retro$final$Rating)))
 # Missing domestic evidence must stop before it can corrupt an opponent.
 bad<-copy(g[1]);bad[,AwayKey:='Israel\rUncovered club']
 failure<-tryCatch(env$run_elo(bad,entry_mode='seed',initial_state=state),error=function(e)e)
 stopifnot(inherits(failure,'error'))
 # Real source records: the Jan 15 cup name has no earlier covered league
 # appearance. Both cup spellings must therefore reach the eligibility filter.
 path<-'EuropeanFootball/pipeline_data/Elo/israel_entry_debug.csv'
 if(file.exists(path)){
  actual<-fread(path,encoding='UTF-8')
  actual[,CompetitionType:=club_competition_type(CompetitionType)]
  cup<-actual[CompetitionType=='domestic_cup'&Date=='2025-01-15'&Away=='Maccabi Bnei Raina']
  league<-actual[CompetitionType=='league'&(Home=='Maccabi Bnei Raina'|Away=='Maccabi Bnei Raina')]
  stopifnot(nrow(cup)==1L,nrow(league)>0L,min(as.Date(league$Date))>as.Date(cup$Date))
 }
 # The sound handler must alert once, propagate the original error, and stay
 # silent on success. Inject a test alert so this check makes no actual sound.
 source('scripts/EuropeanFootball/club_error_alerts.R',local=TRUE)
 alerts<-0L;original<-simpleError('test failure')
 failure<-tryCatch(club_with_error_sound(stop(original),alert=function(){alerts<<-alerts+1L}),error=function(e)e)
 stopifnot(alerts==1L,identical(failure,original))
 value<-club_with_error_sound(42L,alert=function(){alerts<<-alerts+1L})
 stopifnot(value==42L,alerts==1L)
 # Exercise the actual export guard, without running the export.
 lines<-readLines('scripts/EuropeanFootball/03_write_json.R',encoding='UTF-8')
 guard<-grep('^if\\(any\\(!is.finite\\(final\\$Rating',lines,value=TRUE)
 stopifnot(length(guard)==1L)
 final<-data.frame(Rating=c(2800,NA_real_))
 failure<-tryCatch(eval(parse(text=guard)),error=function(e)e)
 stopifnot(inherits(failure,'error'))
 cat('PASS: both cup labels, real Israeli source case, entry preflight, engine seeds, invalid-export guard and error sound handler. No production ratings written.\n')
})
