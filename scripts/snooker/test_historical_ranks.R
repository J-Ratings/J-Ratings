# Run from the project root. Uses synthetic matches and a disposable cache.
source("scripts/snooker/timed_run.R", local=TRUE)
snooker_timed("Snooker ranking tests", local({
  library(data.table)
  source("scripts/snooker/historical_ranks.R", local=TRUE)
  cache <- tempfile(fileext=".rds")
  # Independent reference: rebuild the entire field at each timestamp.
  reference <- function(x, minimum=200L, years=2L) {
    result <- rep(NA_integer_,nrow(x))
    for (t in unique(as.numeric(x$datetime))) {
      field <- x[as.numeric(datetime)<=t]
      setorder(field,datetime,match_id,PlayerID)
      field <- field[!duplicated(PlayerID,fromLast=TRUE)]
      field <- field[is.finite(rating) & is.finite(cum_frames) &
        cum_frames>=minimum & as.numeric(date)>=floor(t/86400)-round(years*365.25)]
      rows <- which(as.numeric(x$datetime)==t)
      ranks <- as.integer(rank(-field$rating,ties.method="min"))
      result[rows] <- ranks[match(x$PlayerID[rows],field$PlayerID)]
    }
    result
  }
  check <- function(x, minimum=200L, years=2L) {
    actual <- snooker_ranks(x,minimum,years,cache)
    stopifnot(identical(actual,reference(x,minimum,years)))
    actual
  }
  x <- data.table(PlayerID=c(LETTERS[1:12],"A","B","C","D","A"),
    rating=c(3000,3000,2900,2800,2700,2600,2500,2400,2300,2200,2100,2000,
             2800,NA_real_,2700,2600,3100),
    cum_frames=c(199,rep(200,16)),match_id=sprintf("%02d",1:17),
    date=as.Date("2020-01-01")+c(rep(0,12),1,1,730,731,731))
  x[,datetime:=as.POSIXct(date,tz="UTC")]
  check(x[1:12])
  check(x[1:16])
  check(x) # append within previous final timestamp
  check(x[17:1]) # unchanged timeline, different input order
  check(x[-17]) # remove just part of a timestamp
  x[3,rating:=3000]
  check(x)
  check(x[-8])
  check(x,199L,1L)
  x[17,PlayerID:="D"]
  check(x) # same player twice at one timestamp
  writeLines("broken cache",cache)
  check(x)
  stopifnot(identical(snooker_ranks(x,200L,2L),reference(x)))
  unlink(cache)
  message("All rank checks passed")
}))
