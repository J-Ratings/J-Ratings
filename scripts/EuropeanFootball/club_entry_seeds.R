# A new cup/continental entrant has no tier on that fixture. Resolve its own
# first covered domestic league instead of using the cup's missing tier.
club_competition_type <- function(x) {
 x<-tolower(trimws(as.character(x)))
 x[x=='cup']<-'domestic_cup'
 x
}

club_domestic_entry_seeds <- function(games) {
 g<-data.table::as.data.table(games)
 domestic<-g[CompetitionType=='league'&!is.na(Date)&is.finite(SeedRatingForTier)]
 entries<-data.table::rbindlist(list(
  domestic[,.(key=HomeKey,Date,League,Tier,Seed=SeedRatingForTier)],
  domestic[,.(key=AwayKey,Date,League,Tier,Seed=SeedRatingForTier)]))
 data.table::setorder(entries,Date,key)
 entries<-entries[!duplicated(key)]
 list(rating=setNames(entries$Seed,entries$key),league=setNames(entries$League,entries$key),
      tier=setNames(entries$Tier,entries$key),date=setNames(entries$Date,entries$key))
}

club_resolve_entry <- function(key,date,seed,league,tier,domestic,entry_mode,retro_start_map=NULL) {
 has_domestic<-key %in% names(domestic$rating)&&!is.na(domestic$date[key])&&domestic$date[key]<=date
 if(has_domestic){
  seed<-unname(domestic$rating[key]);league<-unname(domestic$league[key]);tier<-unname(domestic$tier[key])
 }
 if(entry_mode=='retro'&&!is.null(retro_start_map)&&key %in% names(retro_start_map))seed<-as.numeric(retro_start_map[[key]])
 if(length(seed)!=1L||!is.finite(seed))stop('No finite starting rating for ',gsub('\r',' / ',key),' on ',date,
  '. A covered domestic seed or valid performance start is required; no rating outputs written.')
 list(rating=seed,league=league,tier=tier)
}

club_validate_entries <- function(games,domestic,existing=character(),entry_mode='seed',retro_start_map=NULL) {
 g<-data.table::as.data.table(games)
 entries<-data.table::rbindlist(list(
  g[,.(key=HomeKey,date=Date,seed=SeedRatingForTier,league=League,tier=Tier,row=seq_len(.N),side=0L)],
  g[,.(key=AwayKey,date=Date,seed=SeedRatingForTier,league=League,tier=Tier,row=seq_len(.N),side=1L)]))
 data.table::setorder(entries,row,side)
 entries<-entries[!key %in% existing&!duplicated(key)]
 failures<-character()
 for(i in seq_len(nrow(entries))){
  x<-entries[i]
  error<-tryCatch({club_resolve_entry(x$key,x$date,x$seed,x$league,x$tier,domestic,entry_mode,retro_start_map);NULL},error=function(e)conditionMessage(e))
  if(!is.null(error))failures<-c(failures,error)
 }
 if(length(failures))stop('Starting-rating preflight found ',length(failures),' unsupported new entrants:\n',paste(head(failures,20L),collapse='\n'))
 invisible(TRUE)
}
