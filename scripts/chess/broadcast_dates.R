# Monthly broadcast filenames determine the year and month of incoming games.
# Raw PGNs and extraction caches remain unchanged; corrections are auditable.
normalise_broadcast_dates <- function(games, audit_dir = NULL) {
  if (!nrow(games)) return(games)
  required <- c("SourceFile", "Date", "DateRaw", "White", "Black")
  stopifnot(all(required %in% names(games)))
  files <- as.character(games$SourceFile)
  monthly <- !is.na(files) & grepl("^lichess_db_broadcast_[0-9]{4}-[0-9]{2}\\.pgn$", files)
  original <- as.Date(games$Date)
  corrected <- original
  reason <- rep(NA_character_, nrow(games))
  # Historical rows never need monthly alignment. Format broadcast dates once,
  # rather than formatting the entire multi-million-row history per PGN file.
  monthly_idx <- which(monthly)
  monthly_files <- files[monthly_idx]
  monthly_dates <- original[monthly_idx]
  monthly_date_keys <- format(monthly_dates, "%Y-%m")
  for (filename in unique(files[monthly])) {
    month <- sub("^lichess_db_broadcast_([0-9]{4}-[0-9]{2})\\.pgn$", "\\1", filename)
    first <- as.Date(paste0(month, "-01"))
    if (is.na(first)) stop("Invalid broadcast month in filename: ", filename)
    last <- seq(first, by = "month", length.out = 2L)[2L] - 1
    idx <- monthly_idx[which(monthly_files == filename & !is.na(monthly_dates) & monthly_date_keys != month)]
    if (!length(idx)) next
    day <- as.integer(format(original[idx], "%d"))
    # Preserve the day where possible, clamping e.g. 31 to February's last day.
    day <- pmin(day, as.integer(format(last, "%d")))
    corrected[idx] <- as.Date(sprintf("%s-%02d", month, day))
    reason[idx] <- "Year/month aligned to monthly broadcast filename; day preserved or clamped"
  }
  # Verified Swiss National League A round 3: Bauer-Georgiadis, 31 May 2026.
  verified <- monthly & files == "lichess_db_broadcast_2026-05.pgn" &
    games$White == "Bauer, Christian" & games$Black == "Georgiadis, Ioannis" &
    games$DateRaw == "2026.03.16"
  if ("BroadcastURL" %in% names(games)) {
    verified <- verified & grepl("/PJby1ERQ$", games$BroadcastURL)
  }
  verified[is.na(verified)] <- FALSE
  corrected[verified] <- as.Date("2026-05-31")
  reason[verified] <- "Verified Swiss National League A round 3 date: 31 May 2026"
  changed <- which(!is.na(original) & !is.na(corrected) & original != corrected)
  games$Date <- corrected
  if (length(changed)) {
    report <- data.frame(SourceFile = files[changed], DateRaw = games$DateRaw[changed],
      OriginalDate = original[changed], CorrectedDate = corrected[changed],
      White = games$White[changed], Black = games$Black[changed], Reason = reason[changed])
    if (!is.null(audit_dir)) {
      dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)
      for (filename in unique(report$SourceFile)) {
        readr::write_csv(report[report$SourceFile == filename, ],
          file.path(audit_dir, paste0(sub("\\.pgn$", "", filename), "_date_corrections.csv")))
      }
    }
    cat("[DATES] Corrected", length(changed), "dates to their broadcast month; raw source preserved.\n")
  }
  games
}
