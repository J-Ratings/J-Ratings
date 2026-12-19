# One rank per input row. All matches at one timestamp see the same final state.
snooker_ranks <- function(history, min_frames, active_years, cache = NULL) {
  x <- data.table::data.table(
    id = as.character(history$PlayerID), time = as.numeric(history$datetime),
    day = as.numeric(history$date), match = history$match_id,
    rating = history$rating, frames = history$cum_frames,
    row = seq_len(nrow(history)))
  if (!nrow(x)) return(integer())
  stopifnot(!anyNA(x$id), all(is.finite(x$time)))
  data.table::setorder(x, time, match, id)
  rules <- list(version = 1L, frames = min_frames,
                days = as.integer(round(active_years * 365.25)))
  inputs <- as.list(x[, .(time, id, day, rating, frames)])
  previous <- if (!is.null(cache) && file.exists(cache))
    tryCatch(readRDS(cache), error = function(e) NULL)
  n <- nrow(x)
  times <- x$time
  starts <- which(!duplicated(times))
  ends <- c(starts[-1L] - 1L, n)
  ranks <- rep.int(NA_integer_, n)
  prefix <- 0L
  if (is.list(previous) && identical(previous$rules, rules) &&
      identical(names(previous$inputs), names(inputs)) &&
      is.integer(previous$ranks) &&
      all(lengths(previous$inputs) == length(previous$ranks))) {
    # Reuse only whole timestamp groups. A late match at the last timestamp
    # changes ranks for earlier matches at that same time too.
    old <- previous$inputs
    prefix <- min(n, length(previous$ranks))
    for (field in names(inputs)) {
      ix <- seq_len(prefix)
      a <- inputs[[field]][ix]
      b <- old[[field]][ix]
      different <- which(xor(is.na(a), is.na(b)) | a != b)
      if (length(different)) prefix <- different[1L] - 1L
    }
    if (prefix > 0L && (isTRUE(times[prefix+1L] == times[prefix]) ||
                        isTRUE(old$time[prefix+1L] == times[prefix]))) {
      prefix <- starts[findInterval(prefix, starts)] - 1L
    }
    ranks[seq_len(prefix)] <- previous$ranks[seq_len(prefix)]
  }
  todo <- which(ends > prefix)
  message("Historical ranks: ",length(starts)-length(todo)," timestamps reused, ",
          length(todo)," to calculate")
  if (length(todo)) {
    id <- match(x$id, unique(x$id))
    rating <- x$rating
    day <- x$day
    eligible <- is.finite(rating) & is.finite(x$frames) &
      x$frames >= min_frames & !is.na(day)
    # Index each player's latest row. Repeated indices keep the last match.
    last <- integer(max(id))
    ix <- seq_len(prefix)
    last[id[ix]] <- ix
    for (k in todo) {
      rows <- starts[k]:ends[k]
      players <- id[rows]
      last[players] <- rows
      cutoff <- floor(times[starts[k]] / 86400) - rules$days
      seen <- last[last != 0L]
      current <- seen[eligible[seen] & day[seen] >= cutoff]
      played <- last[players]
      ok <- eligible[played] & day[played] >= cutoff
      if (!any(ok)) next
      # Competition ranks (1,1,3). For large groups sort the field once.
      field <- rating[current]
      values <- rating[played[ok]]
      ranks[rows[ok]] <- if (length(values) <= 8L) {
        vapply(values, function(v) 1L + sum(field > v), integer(1))
      } else {
        match(values, sort(field, decreasing=TRUE))
      }
    }
  }
  if (!is.null(cache) && (length(todo) || length(previous$ranks) != n)) {
    # Cache failure must not prevent the export. Never store it in site data.
    tryCatch({
      dir.create(dirname(cache), recursive=TRUE, showWarnings=FALSE)
      tmp <- tempfile(tmpdir=dirname(cache))
      on.exit(unlink(tmp), add=TRUE)
      saveRDS(list(rules=rules, inputs=inputs, ranks=ranks), tmp, compress=FALSE)
      if (!file.rename(tmp, cache)) stop("could not replace rank cache")
    }, error=function(e) message("Rank cache not saved: ",conditionMessage(e)))
  }
  result <- integer(n)
  result[x$row] <- ranks
  result
}
