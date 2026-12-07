source(file.path(Sys.getenv("J_RATINGS_REPO", "C:/Users/stjuk/Documents/GitHub/J-Ratings"),
  "scripts/EuropeanFootball/club_error_alerts.R"),local=TRUE,encoding="UTF-8")
club_with_error_sound({
stage03_started <- proc.time()[["elapsed"]]
# scripts/EuropeanFootball/03_write_json.R

library(dplyr)
library(readr)
library(jsonlite)
library(stringi)
library(stringr)

# Local completion sound only. Kept inside interactive() so CI does not
# require beepr to be installed.
if (interactive()) {
  library(beepr)
}

options(stringsAsFactors = FALSE)


# -----------------------------
# Paths
# -----------------------------

repo_dir <- normalizePath(
  Sys.getenv("J_RATINGS_REPO", "C:/Users/stjuk/Documents/GitHub/J-Ratings"),
  winslash = "/",
  mustWork = FALSE
)

src_dir <- file.path(
  repo_dir,
  "EuropeanFootball",
  "pipeline_data",
  "Elo"
)

base_data_dir <- file.path(repo_dir, "EuropeanFootball", "data")
source(file.path(repo_dir,"scripts/EuropeanFootball/club_identity_resolution.R"))
history_out   <- file.path(base_data_dir, "history")
games_out     <- file.path(base_data_dir, "games")

dir.create(base_data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(history_out,   recursive = TRUE, showWarnings = FALSE)
dir.create(games_out,     recursive = TRUE, showWarnings = FALSE)

# -----------------------------
# Helpers
# -----------------------------

# Windows can briefly lock an existing JSON file while the local site,
# antivirus, indexing, or sync software reads it. Retrying prevents one
# transient lock from aborting a run containing thousands of output files.
write_json_retry <- function(x, path, ..., attempts = 10L) {
  last_error <- NULL

  for (attempt in seq_len(attempts)) {
    last_error <- tryCatch(
      {
        jsonlite::write_json(x, path, ...)
        NULL
      },
      error = function(e) e
    )

    if (is.null(last_error)) return(invisible(path))

    if (attempt < attempts) {
      Sys.sleep(min(0.25 * attempt, 2))
    }
  }

  stop(
    "Could not write JSON after ", attempts, " attempts: ", path,
    "\nLast error: ", conditionMessage(last_error),
    call. = FALSE
  )
}

slug <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- tolower(trimws(x))
  x <- gsub("[^a-z0-9]+", "-", x)
  gsub("(^-+|-+$)", "", x)
}

season_label <- function(d) {
  d <- as.Date(d)
  y <- as.integer(format(d, "%Y"))
  m <- as.integer(format(d, "%m"))
  
  start_year <- ifelse(m >= 7L, y, y - 1L)
  end_short <- substr(as.character(start_year + 1L), 3, 4)
  
  paste0(start_year, "-", end_short)
}

elo_expected <- function(team_elo, opponent_elo) {
  1 / (1 + 10 ^ ((opponent_elo - team_elo) / 400))
}

clamp <- function(x, lo, hi) {
  pmax(lo, pmin(hi, x))
}

draw_rate_from_tier_gap <- function(tier, abs_gap) {
  tier <- as.integer(tier)
  
  # Calibrated from English football match data, 2005 onwards.
  # The model is intentionally simple:
  # draw_rate = base + slope * abs_elo_gap, clamped by tier.
  base <- dplyr::case_when(
    tier == 1L ~ 0.302,
    tier == 2L ~ 0.291,
    tier == 3L ~ 0.282,
    tier == 4L ~ 0.284,
    tier == 5L ~ 0.274,
    TRUE       ~ 0.282
  )
  
  slope <- dplyr::case_when(
    tier == 1L ~ -0.00048,
    tier == 2L ~ -0.00022,
    tier == 3L ~ -0.00018,
    tier == 4L ~ -0.00018,
    tier == 5L ~ -0.00025,
    TRUE       ~ -0.00018
  )
  
  min_draw <- dplyr::case_when(
    tier == 1L ~ 0.13,
    tier == 2L ~ 0.18,
    tier == 3L ~ 0.17,
    tier == 4L ~ 0.17,
    tier == 5L ~ 0.16,
    TRUE       ~ 0.17
  )
  
  max_draw <- dplyr::case_when(
    tier == 1L ~ 0.31,
    tier == 2L ~ 0.30,
    tier == 3L ~ 0.29,
    tier == 4L ~ 0.29,
    tier == 5L ~ 0.28,
    TRUE       ~ 0.29
  )
  
  clamp(base + slope * abs_gap, min_draw, max_draw)
}

# -----------------------------
# Load CSVs
# -----------------------------

final_csv    <- file.path(src_dir, "football_elo_final_ratings.csv")
hist_csv     <- file.path(src_dir, "football_elo_game_history.csv")
fixtures_csv <- file.path(src_dir, "football_upcoming_fixtures.csv")

if (!file.exists(final_csv))    stop("Missing file: ", final_csv)
if (!file.exists(hist_csv))     stop("Missing file: ", hist_csv)
if (!file.exists(fixtures_csv)) stop("Missing file: ", fixtures_csv)

final    <- read_csv(final_csv, show_col_types = FALSE)
ghist    <- read_csv(hist_csv, show_col_types = FALSE)
fixtures <- read_csv(fixtures_csv, show_col_types = FALSE)


# -----------------------------
# Validate columns
# -----------------------------

required_final <- c("Team", "TeamKey", "Rating", "Games")

required_hist <- c(
  "Country", "Competition", "CompetitionType", "League", "Tier", "Date", "Home", "Away", "Result", "Score",
  "HomeRating_Before", "AwayRating_Before",
  "HomeRating_After", "AwayRating_After", "HomeKey", "AwayKey"
)

miss_final <- setdiff(required_final, names(final))
miss_hist  <- setdiff(required_hist, names(ghist))

if (length(miss_final) > 0) {
  stop("Missing columns in final CSV: ", paste(miss_final, collapse = ", "))
}

if (length(miss_hist) > 0) {
  stop("Missing columns in history CSV: ", paste(miss_hist, collapse = ", "))
}

# Membership checks alone cannot detect invalid ratings: those clubs would
# remain in teams.json but disappear from the displayed numeric ranking.
if(any(!is.finite(final$Rating)))stop('Non-finite club ratings in calculation output. Recalculate before exporting; website files not changed.')
for(column in c('HomeRating_Before','AwayRating_Before','HomeRating_After','AwayRating_After')){
  if(any(!is.finite(ghist[[column]])))stop('Non-finite ',column,' in match history. Recalculate before exporting; website files not changed.')
}

# -----------------------------
# Prepare history
# -----------------------------

ghist <- ghist %>%
  mutate(
    Date   = as.Date(Date),
    Home            = trimws(as.character(Home)),
    Away            = trimws(as.character(Away)),
    Country         = trimws(as.character(Country)),
    Competition     = trimws(as.character(Competition)),
    CompetitionType = trimws(as.character(CompetitionType)),
    League          = trimws(as.character(League)),
    Source          = if ("Source" %in% names(ghist)) trimws(as.character(Source)) else NA_character_,
    Score           = trimws(as.character(Score)),
    Tier            = as.integer(Tier)
  ) %>%
  filter(!is.na(Date), Home != "", Away != "")

final <- final %>%
  mutate(
    TeamKey = trimws(as.character(TeamKey)),
    Team = trimws(as.character(Team))
  )

# Domestic fixtures identify teams through Country + name. Continental fixture
# rows use a confederation label (for example Europe), so resolve those names to
# their unique Elo identity instead. Ambiguous names remain unresolved rather
# than being attached to the wrong club.
unique_fixture_keys <- final %>%
  filter(Team != "", TeamKey != "") %>%
  group_by(Team) %>%
  filter(n_distinct(TeamKey) == 1L) %>%
  slice_head(n = 1L) %>%
  ungroup() %>%
  select(Team, TeamKey)
fixture_key_lookup <- setNames(unique_fixture_keys$TeamKey, unique_fixture_keys$Team)
valid_team_keys <- unique(final$TeamKey)

fixtures <- fixtures %>%
  mutate(
    Date   = as.Date(Date),
    Home            = trimws(as.character(Home)),
    Away            = trimws(as.character(Away)),
    Country         = trimws(as.character(Country)),
    Competition     = trimws(as.character(Competition)),
    CompetitionType = trimws(as.character(CompetitionType)),
    League          = trimws(as.character(League)),
    Source          = if ("Source" %in% names(fixtures)) trimws(as.character(Source)) else NA_character_,
    Tier            = as.integer(Tier),
    # Upcoming fixtures do not pass through the completed-match Elo loop, so
    # 02 has no reason to write its internal identity keys to their CSV.
    DomesticHomeKey = paste(club_association(Country,Home), Home, sep = "\r"),
    DomesticAwayKey = paste(club_association(Country,Away), Away, sep = "\r"),
    HomeKey = if_else(
      DomesticHomeKey %in% valid_team_keys,
      DomesticHomeKey,
      unname(fixture_key_lookup[Home])
    ),
    AwayKey = if_else(
      DomesticAwayKey %in% valid_team_keys,
      DomesticAwayKey,
      unname(fixture_key_lookup[Away])
    )
  ) %>%
  filter(!is.na(Date), Home != "", Away != "")

unresolved_fixture_teams <- fixtures %>%
  filter(is.na(HomeKey) | HomeKey == "" | is.na(AwayKey) | AwayKey == "")
if (nrow(unresolved_fixture_teams) > 0L) {
  stop(
    "Could not resolve Elo identity for ", nrow(unresolved_fixture_teams),
    " upcoming fixture rows. First example: ",
    unresolved_fixture_teams$Home[[1L]], " v ", unresolved_fixture_teams$Away[[1L]],
    " (", unresolved_fixture_teams$Country[[1L]], ")."
  )
}

ghist <- ghist %>% mutate(HomeKey = trimws(as.character(HomeKey)), AwayKey = trimws(as.character(AwayKey)))

if (any(ghist$Date > Sys.Date(), na.rm=TRUE)) stop("Elo history contains future-dated completed games. Rerun corrected 01 and 02 before exporting.")
asof_date <- max(ghist$Date, na.rm = TRUE)

# -----------------------------
# meta.json
# -----------------------------

meta <- list(
  asof = format(asof_date, "%Y-%m-%d"),
  games = nrow(ghist)
)

write_json_retry(
  meta,
  file.path(base_data_dir, "meta.json"),
  auto_unbox = TRUE,
  pretty = FALSE
)

cat("Wrote meta.json (asof =", meta$asof, ")\n")

# -----------------------------
# Current league membership per team
# -----------------------------
#
# IMPORTANT:
# Current league membership must NOT depend only on completed matches.
# At the start of a season, some clubs may not have played yet, but they are
# still current members of their league and must remain in teams.json.
#
# Completed league matches provide the most recent played date. Upcoming league
# fixtures provide current-season membership/division information before a club
# has played its first match.

completed_league_appearances <- bind_rows(
  ghist %>% transmute(
    team = HomeKey,
    status_date = Date,
    Country, Competition, CompetitionType, Tier, League,
    membership_source = "completed"
  ),
  ghist %>% transmute(
    team = AwayKey,
    status_date = Date,
    Country, Competition, CompetitionType, Tier, League,
    membership_source = "completed"
  )
) %>%
  filter(
    !is.na(status_date),
    team != "",
    CompetitionType == "league"
  )

# Only treat genuinely current/future fixtures as evidence of current league
# membership. This avoids an old historical blank-result row overriding a
# club's modern division.
current_league_fixtures <- fixtures %>%
  filter(
    CompetitionType == "league",
    !is.na(Date),
    Date >= asof_date
  )

fixture_league_appearances <- bind_rows(
  current_league_fixtures %>% transmute(
    team = paste(club_association(Country,Home), Home, sep = "\r"),
    status_date = Date,
    Country, Competition, CompetitionType, Tier, League,
    membership_source = "fixture"
  ),
  current_league_fixtures %>% transmute(
    team = paste(club_association(Country,Away), Away, sep = "\r"),
    status_date = Date,
    Country, Competition, CompetitionType, Tier, League,
    membership_source = "fixture"
  )
) %>%
  filter(team != "")

# For current division metadata, prefer the latest available league evidence.
# A future fixture will normally be later than the latest completed match and
# therefore correctly identifies the club's current-season league before it
# has played.
team_membership <- bind_rows(
  completed_league_appearances,
  fixture_league_appearances
) %>%
  mutate(
    source_priority = if_else(membership_source == "fixture", 1L, 0L)
  ) %>%
  arrange(team, status_date, source_priority) %>%
  group_by(team) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  transmute(
    name = team,
    country = sub("\r.*$", "", team),
    competition = as.character(Competition),
    tier = as.integer(Tier),
    division = as.character(League),
    membership_source = as.character(membership_source)
  )

# Last PLAYED league date is kept separately. It is useful for fallback
# activity checks, but it no longer determines current league membership.
team_last_played <- completed_league_appearances %>%
  arrange(team, status_date) %>%
  group_by(team) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  transmute(
    name = team,
    last_played = as.Date(status_date)
  )

fixture_members <- fixture_league_appearances %>%
  distinct(team) %>%
  transmute(name = team, has_current_fixture = TRUE)

# -----------------------------
# teams.json
# -----------------------------

teams_all <- final %>%
  transmute(
    key = TeamKey,
    name = trimws(as.character(Team)),
    rating = as.integer(round(Rating)),
    games = as.integer(Games)
  ) %>%
  left_join(team_membership, by = c("key" = "name")) %>%
  left_join(team_last_played, by = c("key" = "name")) %>%
  left_join(fixture_members, by = c("key" = "name")) %>%
  mutate(
    has_current_fixture = coalesce(has_current_fixture, FALSE),
    id = slug(paste(country, name, sep = "-"))
  ) %>%
  select(
    key, id, name, rating, games, last_played,
    country, competition, tier, division,
    membership_source, has_current_fixture
  ) %>%
  arrange(desc(rating), name)

if (anyDuplicated(teams_all$id)) {
  teams_all <- teams_all %>%
    group_by(id) %>%
    mutate(
      n = row_number(),
      id = if_else(n == 1L, id, paste0(id, "-", n - 1L))
    ) %>%
    ungroup() %>%
    select(-n)
}

cutoff_date <- as.Date(asof_date) - 730L

# A club is active if either:
#   1) it appears in a current/future covered league fixture, OR
#   2) it has played a covered league match in the last year.
#
# Condition (1) is the crucial early-season protection: clubs that have not
# played yet remain visible with their existing Elo and profile.
teams_tbl <- teams_all %>%
  filter(
    has_current_fixture |
      (!is.na(last_played) & last_played >= cutoff_date)
  ) %>%
  select(id, name, rating, games, country, competition, tier, division) %>%
  arrange(desc(rating), name)

# -----------------------------
# Current-membership QA
# -----------------------------
# Every club appearing in a current/future league fixture must survive into
# teams.json. Refuse to write if that invariant is broken.

fixture_expected <- fixture_league_appearances %>%
  distinct(
    key = team,
    country = Country,
    competition = Competition,
    tier = Tier,
    division = League
  ) %>%
  mutate(name = sub("^.*\\r", "", key))

missing_fixture_teams <- setdiff(
  fixture_expected$key,
  teams_all$key
)

if (length(missing_fixture_teams) > 0L) {
  stop(
    "Current league members are missing from teams.json: ",
    paste(sort(missing_fixture_teams), collapse = ", ")
  )
}

write_json_retry(
  teams_tbl,
  file.path(base_data_dir, "teams.json"),
  auto_unbox = TRUE,
  pretty = FALSE
)

cat(
  "Wrote teams.json (n =",
  nrow(teams_tbl),
  ", recent-play cutoff =",
  format(cutoff_date, "%Y-%m-%d"),
  ")\n"
)

cat("\nCurrent league membership check:\n")

if (nrow(fixture_expected) > 0L) {
  membership_summary <- fixture_expected %>%
    count(country, competition, tier, division, name = "Teams") %>%
    arrange(country, tier, competition, division)
  print(membership_summary, n = Inf)
} else {
  cat("  No current/future league fixtures found; using recent-play fallback.\n")
}

pl_members <- fixture_expected %>%
  filter(
    country == "England",
    competition == "premier_league"
  ) %>%
  distinct(name) %>%
  arrange(name)

if (nrow(pl_members) > 0L) {
  pl_fixture_rows <- current_league_fixtures %>%
    filter(
      Country == "England",
      Competition == "premier_league"
    )
  
  pl_current_seasons <- unique(season_label(pl_fixture_rows$Date))
  pl_current_season <- if (length(pl_current_seasons) > 0L) {
    sort(pl_current_seasons, decreasing = TRUE)[1]
  } else {
    NA_character_
  }
  
  pl_completed_matches <- ghist %>%
    filter(
      Country == "England",
      Competition == "premier_league",
      CompetitionType == "league",
      if (!is.na(pl_current_season)) season_label(Date) == pl_current_season else FALSE
    )
  
  pl_in_teams_json <- teams_tbl %>%
    filter(
      country == "England",
      competition == "premier_league"
    ) %>%
    distinct(name)
  
  cat(
    "\nPremier League QA",
    if (!is.na(pl_current_season)) paste0(" (", pl_current_season, ")") else "",
    ":\n",
    "  Current members from fixtures: ", nrow(pl_members), "\n",
    "  Members present in teams.json: ", nrow(pl_in_teams_json), "\n",
    "  Completed matches: ", nrow(pl_completed_matches), "\n",
    "  Upcoming fixtures: ", nrow(pl_fixture_rows), "\n",
    "  Missing current members: ",
    length(setdiff(pl_members$name, pl_in_teams_json$name)),
    "\n",
    sep = ""
  )
  
  cat("  Clubs: ", paste(pl_members$name, collapse = ", "), "\n", sep = "")
  
  if (nrow(pl_members) != 20L) {
    warning(
      "Premier League fixture membership is ",
      nrow(pl_members),
      " teams, expected 20. Check the current OpenFootball fixture source."
    )
  }
  
  if (nrow(pl_in_teams_json) != nrow(pl_members)) {
    stop(
      "Premier League teams.json membership does not match the current fixture list."
    )
  }
}

cat(
  "\nCurrent fixture teams missing from teams.json: ",
  length(missing_fixture_teams),
  "\n",
  sep = ""
)

if (length(missing_fixture_teams) == 0L) {
  cat("Current-membership QA: PASS\n")
}

name_to_id <- setNames(teams_all$id, teams_all$key)
EXPORT_CUTOFF <- as.Date("2024-12-31")
EXPORT_CHECKPOINT_FILE <- file.path(src_dir, "json_export_checkpoint_2024_12_31.rds")
elo_checkpoint_file <- file.path(src_dir, "checkpoint_2024_12_31.rds")
elo_checkpoint_hash <- if (file.exists(elo_checkpoint_file)) unname(tools::md5sum(elo_checkpoint_file)) else ""
export_checkpoint <- if (file.exists(EXPORT_CHECKPOINT_FILE)) readRDS(EXPORT_CHECKPOINT_FILE) else NULL
export_name_ids <- name_to_id
if (!is.null(export_checkpoint) &&
    (!identical(export_checkpoint$version, 1L) || !nzchar(elo_checkpoint_hash) ||
     !identical(export_checkpoint$elo_hash, elo_checkpoint_hash) ||
     !identical(unname(name_to_id[names(export_checkpoint$name_ids)]), unname(export_checkpoint$name_ids)))) {
  message("Export checkpoint no longer matches Elo checkpoint or club IDs; doing a full export.")
  export_checkpoint <- NULL
}
active_export_keys <- unique(c(
  ghist$HomeKey[ghist$Date > EXPORT_CUTOFF], ghist$AwayKey[ghist$Date > EXPORT_CUTOFF],
  fixtures$HomeKey[fixtures$Date > EXPORT_CUTOFF], fixtures$AwayKey[fixtures$Date > EXPORT_CUTOFF]))
current_active_export_keys <- active_export_keys
if (!is.null(export_checkpoint)) active_export_keys <- unique(c(active_export_keys, export_checkpoint$active_keys))
if (!is.null(export_checkpoint)) message("Reusing frozen export history through 2024-12-31.")

rating_lookup <- setNames(
  as.numeric(final$Rating),
  trimws(as.character(final$TeamKey))
)

# -----------------------------
# Long rating history
# -----------------------------
# -----------------------------
# Long rating history
# -----------------------------

hist_long <- bind_rows(
  ghist %>%
    transmute(
      team = HomeKey,
      date = Date,
      season = season_label(Date),
      rating = HomeRating_After,
      country = sub("\r.*$", "", HomeKey),
      competition = as.character(Competition),
      competition_type = as.character(CompetitionType),
      tier = as.integer(Tier),
      division = if_else(CompetitionType == "league", as.character(League), NA_character_)
    ),
  ghist %>%
    transmute(
      team = AwayKey,
      date = Date,
      season = season_label(Date),
      rating = AwayRating_After,
      country = sub("\r.*$", "", AwayKey),
      competition = as.character(Competition),
      competition_type = as.character(CompetitionType),
      tier = as.integer(Tier),
      division = if_else(CompetitionType == "league", as.character(League), NA_character_)
    )
) %>%
  filter(!is.na(rating), team != "") %>%
  arrange(team, date) %>%
  group_by(team, date) %>%
  slice_tail(n = 1) %>%
  ungroup()

# -----------------------------
# season_starts.json
# -----------------------------

season_starts_long <- bind_rows(
  ghist %>%
    transmute(
      team = HomeKey,
      date = Date,
      season = season_label(Date),
      elo = HomeRating_Before,
      country = as.character(Country),
      competition = as.character(Competition),
      competition_type = as.character(CompetitionType),
      tier = as.integer(Tier),
      division = if_else(CompetitionType == "league", as.character(League), NA_character_)
    ),
  ghist %>%
    transmute(
      team = AwayKey,
      date = Date,
      season = season_label(Date),
      elo = AwayRating_Before,
      country = as.character(Country),
      competition = as.character(Competition),
      competition_type = as.character(CompetitionType),
      tier = as.integer(Tier),
      division = if_else(CompetitionType == "league", as.character(League), NA_character_)
    )
) %>%
  filter(team != "", !is.na(date), !is.na(elo), !is.na(season)) %>%
  arrange(team, season, date) %>%
  group_by(team, season) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  mutate(
    id = unname(name_to_id[team]),
    elo = as.integer(round(elo))
  ) %>%
  filter(!is.na(id)) %>%
  transmute(
    season = as.character(season),
    id = as.character(id),
    name = sub("^.*\\r", "", as.character(team)),
    elo = as.integer(elo),
    country = as.character(country),
    competition = as.character(competition),
    competition_type = as.character(competition_type),
    tier = as.integer(tier),
    division = as.character(division)
  ) %>%
  arrange(desc(season), desc(elo), name)

write_json_retry(
  season_starts_long,
  file.path(base_data_dir, "season_starts.json"),
  auto_unbox = TRUE,
  pretty = FALSE
)

cat("Wrote season_starts.json (rows =", nrow(season_starts_long), ")\n")

# -----------------------------
# Per-team rating history JSON
# -----------------------------

# Build row indexes once; avoid scanning every historical row for each club.
history_rows_by_team <- split(seq_len(nrow(hist_long)), hist_long$team)
match_rows_by_team <- split(
  rep(seq_len(nrow(ghist)), 2L), c(ghist$HomeKey, ghist$AwayKey))
fixture_rows_by_team <- split(
  rep(seq_len(nrow(fixtures)), 2L), c(fixtures$HomeKey, fixtures$AwayKey))
cat("Built club indexes; elapsed:", round(proc.time()[["elapsed"]] - stage03_started, 1), "seconds\n")

n_hist_written <- 0L

for (tm in names(name_to_id)) {
  id <- name_to_id[[tm]]
  if (!is.null(export_checkpoint) && !tm %in% active_export_keys &&
      file.exists(file.path(history_out, paste0(id, ".json")))) next
  
  df <- hist_long[history_rows_by_team[[tm]], , drop = FALSE] %>%
    arrange(date) %>%
    transmute(
      date = format(date, "%Y-%m-%d"),
      season = as.character(season),
      rating = as.integer(round(rating)),
      country = as.character(country),
      competition = as.character(competition),
      competitionType = as.character(competition_type),
      tier = as.integer(tier),
      division = as.character(division)
    )
  
  if (nrow(df) > 0) {
    write_json_retry(
      df,
      file.path(history_out, paste0(id, ".json")),
      auto_unbox = TRUE,
      pretty = FALSE
    )
    
    n_hist_written <- n_hist_written + 1L
  }
}

cat("Wrote rating history files:", n_hist_written, "\n")

# -----------------------------
# Historical country Top 5 snapshots
# -----------------------------
# Used by Compare > Top Teams. A snapshot is written only when that country's
# Top 5 changes (membership, order or rating), keeping the JSON compact while
# still allowing the browser to resolve the latest ranking on or before any
# selected date. Rankings begin at 2000-01-01.

TOP_TEAMS_START <- as.Date("2000-01-01")
TOP_TEAMS_N <- 5L
TOP_TEAMS_ACTIVE_DAYS <- 365L

team_country_for_rankings <- bind_rows(
  completed_league_appearances %>%
    transmute(
      team = as.character(team),
      status_date = as.Date(status_date),
      country = as.character(Country),
      source_priority = 0L
    ),
  fixture_league_appearances %>%
    transmute(
      team = as.character(team),
      status_date = as.Date(status_date),
      country = as.character(Country),
      source_priority = 1L
    )
) %>%
  filter(
    team != "",
    !is.na(status_date),
    !is.na(country),
    country != "",
    country != "Europe"
  ) %>%
  arrange(team, status_date, source_priority) %>%
  group_by(team) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  transmute(team, country)

ranking_events <- hist_long %>%
  select(team, date, rating) %>%
  inner_join(team_country_for_rankings, by = "team") %>%
  filter(!is.na(date), !is.na(rating), date <= asof_date) %>%
  arrange(date, team) %>%
  group_by(team, date) %>%
  slice_tail(n = 1) %>%
  ungroup()

country_lookup <- setNames(
  team_country_for_rankings$country,
  team_country_for_rankings$team
)

baseline_rows <- ranking_events %>%
  filter(date < TOP_TEAMS_START) %>%
  arrange(team, date) %>%
  group_by(team) %>%
  slice_tail(n = 1) %>%
  ungroup()

rating_state <- setNames(
  as.numeric(baseline_rows$rating),
  baseline_rows$team
)

last_seen_state <- setNames(
  as.Date(baseline_rows$date),
  baseline_rows$team
)

ranking_events_live <- ranking_events %>%
  filter(date >= TOP_TEAMS_START) %>%
  arrange(date, team)

ranking_snapshots <- list()
snapshot_i <- 0L
last_signature <- new.env(parent = emptyenv())
ranking_boundary <- NULL
if (!is.null(export_checkpoint)) {
  old_countries <- export_checkpoint$ranking$country_lookup
  if (!identical(unname(country_lookup[names(old_countries)]), unname(old_countries))) {
    message("Country assignments changed; rebuilding country rankings.")
  } else {
    ranking_boundary <- export_checkpoint$ranking
    rating_state <- ranking_boundary$ratings
    last_seen_state <- ranking_boundary$last_seen
    list2env(ranking_boundary$signatures, envir=last_signature)
    ranking_snapshots <- list(ranking_boundary$snapshots)
    snapshot_i <- 1L
    ranking_events_live <- ranking_events_live %>% filter(date > EXPORT_CUTOFF)
  }
}
capture_ranking_boundary <- function() list(
  ratings=rating_state, last_seen=last_seen_state,
  signatures=as.list(last_signature, all.names=TRUE),
  snapshots=bind_rows(ranking_snapshots), country_lookup=country_lookup)

append_country_snapshot <- function(snapshot_date, country) {
  country_teams <- names(country_lookup)[country_lookup == country]
  country_teams <- intersect(country_teams, names(rating_state))
  
  if (length(country_teams) == 0L) return(invisible(NULL))
  
  ratings <- as.numeric(rating_state[country_teams])
  last_seen <- as.Date(last_seen_state[country_teams], origin = "1970-01-01")
  
  eligible <-
    is.finite(ratings) &
    !is.na(last_seen) &
    last_seen >= (as.Date(snapshot_date) - TOP_TEAMS_ACTIVE_DAYS)
  
  if (!any(eligible)) return(invisible(NULL))
  
  country_teams <- country_teams[eligible]
  ratings <- ratings[eligible]
  
  ord <- order(-ratings, country_teams)
  keep <- head(ord, TOP_TEAMS_N)
  
  top_names <- country_teams[keep]
  top_ratings <- ratings[keep]
  
  sig <- paste(
    paste(top_names, as.integer(round(top_ratings)), sep = "="),
    collapse = "|"
  )
  
  old_sig <- if (exists(country, envir = last_signature, inherits = FALSE)) {
    get(country, envir = last_signature, inherits = FALSE)
  } else {
    NA_character_
  }
  
  if (identical(sig, old_sig)) return(invisible(NULL))
  
  assign(country, sig, envir = last_signature)
  
  ids <- unname(name_to_id[top_names])
  valid <- !is.na(ids) & ids != ""
  
  if (!any(valid)) return(invisible(NULL))
  
  snapshot_i <<- snapshot_i + 1L
  ranking_snapshots[[snapshot_i]] <<- tibble(
    date = format(as.Date(snapshot_date), "%Y-%m-%d"),
    country = country,
    rank = seq_along(top_names)[valid],
    id = as.character(ids[valid]),
    name = as.character(top_names[valid]),
    rating = as.integer(round(top_ratings[valid]))
  )
  
  invisible(NULL)
}

# Baseline snapshot at 2000-01-01 for every country with an active rated club.
if (is.null(ranking_boundary)) {
  for (country in sort(unique(unname(country_lookup)))) {
    append_country_snapshot(TOP_TEAMS_START, country)
  }
}

if (nrow(ranking_events_live) > 0L) {
  events_by_date <- split(
    ranking_events_live,
    format(ranking_events_live$date, "%Y-%m-%d")
  )
  
  for (date_key in names(events_by_date)) {
    snapshot_date <- as.Date(date_key)
    if (is.null(ranking_boundary) && snapshot_date > EXPORT_CUTOFF)
      ranking_boundary <- capture_ranking_boundary()
    day_rows <- events_by_date[[date_key]]
    
    for (j in seq_len(nrow(day_rows))) {
      tm <- day_rows$team[[j]]
      rating_state[tm] <- as.numeric(day_rows$rating[[j]])
      last_seen_state[tm] <- as.Date(snapshot_date)
    }
    
    affected_countries <- sort(unique(unname(country_lookup[day_rows$team])))
    affected_countries <- affected_countries[
      !is.na(affected_countries) & affected_countries != ""
    ]
    
    for (country in affected_countries) {
      append_country_snapshot(snapshot_date, country)
    }
  }
}
if (is.null(ranking_boundary)) ranking_boundary <- capture_ranking_boundary()

top_teams_tbl <- bind_rows(ranking_snapshots) %>%
  arrange(date, country, rank)

if (nrow(top_teams_tbl) == 0L) {
  stop("No historical Top 5 ranking snapshots were generated.")
}

# Small static JSON parts keep the published data below GitHub's file limit.
top_parts_dir <- file.path(base_data_dir, "top_teams")
dir.create(top_parts_dir, recursive=TRUE, showWarnings=FALSE)
top_part_files <- character()
for (first_row in seq.int(1L, nrow(top_teams_tbl), by=25000L)) {
  part_name <- sprintf("part-%04d.json", length(top_part_files) + 1L)
  last_row <- min(first_row + 24999L, nrow(top_teams_tbl))
  write_json_retry(top_teams_tbl[first_row:last_row, ], file.path(top_parts_dir, part_name), auto_unbox=TRUE, pretty=FALSE)
  top_part_files <- c(top_part_files, part_name)
}
write_json_retry(list(version=1L, files=as.list(top_part_files)), file.path(top_parts_dir,"manifest.json"), auto_unbox=TRUE, pretty=FALSE)

cat(
  "Wrote top_teams.json (rows =",
  nrow(top_teams_tbl),
  "| countries =",
  n_distinct(top_teams_tbl$country),
  ")\n"
)

# -----------------------------
# Per-team games JSON
# -----------------------------

n_games_written <- 0L

for (tm in names(name_to_id)) {
  id <- name_to_id[[tm]]
  if (!is.null(export_checkpoint) && !tm %in% active_export_keys &&
      file.exists(file.path(games_out, paste0(id, ".json")))) next
  
  # -----------------------------
  # Next five fixtures
  # -----------------------------
  
  future_df <- fixtures[unique(fixture_rows_by_team[[tm]]), , drop = FALSE] %>%
    filter(
      HomeKey == tm | AwayKey == tm,
      Date > asof_date
    ) %>%
    arrange(Date) %>%
    slice_head(n = 5) %>%
    mutate(
      season = season_label(Date),
      division = if_else(CompetitionType == "league", as.character(League), NA_character_),
      
      home_elo = unname(rating_lookup[HomeKey]),
      away_elo = unname(rating_lookup[AwayKey]),
      
      home_expected = elo_expected(home_elo, away_elo),
      away_expected = 1 - home_expected,
      
      abs_elo_gap = abs(home_elo - away_elo),
      draw_prob = draw_rate_from_tier_gap(
        as.integer(Tier),
        abs_elo_gap
      ),
      
      home_win_prob = home_expected - draw_prob / 2,
      away_win_prob = away_expected - draw_prob / 2,
      
      home_win_prob = clamp(
        home_win_prob,
        0,
        1 - draw_prob
      ),
      
      away_win_prob = 1 - draw_prob - home_win_prob
    ) %>%
    transmute(
      date = format(Date, "%Y-%m-%d"),
      season = as.character(season),
      country = as.character(Country),
      competition = as.character(Competition),
      competitionType = as.character(CompetitionType),
      league = as.character(League),
      tier = as.integer(Tier),
      division = as.character(division),
      source = as.character(Source),
      
      home = as.character(Home),
      homeElo = as.integer(round(home_elo)),
      
      away = as.character(Away),
      awayElo = as.integer(round(away_elo)),
      
      result = NA_character_,
      score = NA_character_,
      delta = NA_character_,
      
      homeWinPct = as.integer(round(100 * home_win_prob)),
      drawPct = as.integer(round(100 * draw_prob)),
      awayWinPct = as.integer(round(100 * away_win_prob)),
      
      upcoming = TRUE
    )
  
  # -----------------------------
  # Completed matches
  # -----------------------------
  
  past_df <- ghist[unique(match_rows_by_team[[tm]]), , drop = FALSE] %>%
    arrange(desc(Date)) %>%
    mutate(
      season = season_label(Date),
      
      delta_num = case_when(
        HomeKey == tm ~ HomeRating_After - HomeRating_Before,
        AwayKey == tm ~ AwayRating_After - AwayRating_Before,
        TRUE ~ NA_real_
      ),
      
      delta = ifelse(
        !is.na(delta_num),
        sprintf("%+0.1f", round(delta_num, 1)),
        NA_character_
      ),
      
      division = if_else(CompetitionType == "league", as.character(League), NA_character_),
      
      home_expected = elo_expected(
        HomeRating_Before,
        AwayRating_Before
      ),
      
      away_expected = 1 - home_expected,
      
      abs_elo_gap = abs(
        HomeRating_Before - AwayRating_Before
      ),
      
      draw_prob = draw_rate_from_tier_gap(
        as.integer(Tier),
        abs_elo_gap
      ),
      
      home_win_prob = home_expected - draw_prob / 2,
      away_win_prob = away_expected - draw_prob / 2,
      
      home_win_prob = clamp(
        home_win_prob,
        0,
        1 - draw_prob
      ),
      
      away_win_prob = 1 - draw_prob - home_win_prob
    ) %>%
    transmute(
      date = format(Date, "%Y-%m-%d"),
      season = as.character(season),
      country = as.character(Country),
      competition = as.character(Competition),
      competitionType = as.character(CompetitionType),
      league = as.character(League),
      tier = as.integer(Tier),
      division = as.character(division),
      source = as.character(Source),
      
      home = as.character(Home),
      homeElo = as.integer(round(HomeRating_Before)),
      
      away = as.character(Away),
      awayElo = as.integer(round(AwayRating_Before)),
      
      result = as.character(Result),
      score = as.character(Score),
      delta,
      
      homeWinPct = as.integer(round(100 * home_win_prob)),
      drawPct = as.integer(round(100 * draw_prob)),
      awayWinPct = as.integer(round(100 * away_win_prob)),
      
      upcoming = FALSE
    )
  
  # Upcoming games first, followed by historical games
  df <- bind_rows(
    future_df,
    past_df
  )
  
  if (nrow(df) > 0) {
    write_json_retry(
      df,
      file.path(games_out, paste0(id, ".json")),
      auto_unbox = TRUE,
      pretty = FALSE
    )
    
    n_games_written <- n_games_written + 1L
  }
}


# -----------------------------
# Premier League tournament files
# -----------------------------
#
# Premier League is currently the only European Football tournament family
# published by this pipeline. Historical results come from completed Elo
# history; the current season also includes future fixtures.
#
# The same season files are retained under data/simulations/premier-league
# because 04_simulate_premier_league_test.R uses that existing path.
#
# Proper tournament output:
#   EuropeanFootball/data/tournaments/premier-league/editions.json
#   EuropeanFootball/data/tournaments/premier-league/YYYY-YY.json

premier_league_season_label <- function(d) {
  d <- as.Date(d)
  y <- as.integer(format(d, "%Y"))
  m <- as.integer(format(d, "%m"))

  # Premier League seasons begin in August or later. Using an August cutover,
  # rather than the site's generic July cutover, also keeps the July 2020
  # matches correctly inside 2019-20.
  start_year <- ifelse(m >= 8L, y, y - 1L)
  end_short <- substr(as.character(start_year + 1L), 3, 4)

  paste0(start_year, "-", end_short)
}

premier_league_points_adjustment <- function(season, team) {
  key <- paste(season, team, sep = "\r")

  adjustments <- c(
    "1996-97\rMiddlesbrough" = -3L,
    "2009-10\rPortsmouth" = -9L,
    "2023-24\rEverton" = -8L,
    "2023-24\rNottingham Forest" = -4L
  )

  out <- unname(adjustments[key])
  out[is.na(out)] <- 0L
  as.integer(out)
}

simulation_root <- file.path(
  base_data_dir,
  "simulations",
  "premier-league"
)

tournament_root <- file.path(
  base_data_dir,
  "tournaments",
  "premier-league"
)

dir.create(
  simulation_root,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  tournament_root,
  recursive = TRUE,
  showWarnings = FALSE
)

pl_past <- ghist %>%
  filter(
    Country == "England",
    Competition == "premier_league",
    CompetitionType == "league",
    Tier == 1L
  ) %>%
  mutate(
    season = premier_league_season_label(Date),
    homeScore = suppressWarnings(
      as.integer(
        stringr::str_match(
          as.character(Score),
          "^(\\d+)\\s*-\\s*(\\d+)"
        )[, 2]
      )
    ),
    awayScore = suppressWarnings(
      as.integer(
        stringr::str_match(
          as.character(Score),
          "^(\\d+)\\s*-\\s*(\\d+)"
        )[, 3]
      )
    )
  ) %>%
  transmute(
    season = as.character(season),
    date = as.Date(Date),
    home = as.character(Home),
    away = as.character(Away),
    homeScore = as.integer(homeScore),
    awayScore = as.integer(awayScore),
    played = TRUE,
    homeEloBefore = as.numeric(HomeRating_Before),
    awayEloBefore = as.numeric(AwayRating_Before),
    homeEloAfter = as.numeric(HomeRating_After),
    awayEloAfter = as.numeric(AwayRating_After)
  )

pl_future <- fixtures %>%
  filter(
    Country == "England",
    Competition == "premier_league",
    CompetitionType == "league",
    Tier == 1L
  ) %>%
  mutate(
    season = premier_league_season_label(Date)
  ) %>%
  transmute(
    season = as.character(season),
    date = as.Date(Date),
    home = as.character(Home),
    away = as.character(Away),
    homeScore = NA_integer_,
    awayScore = NA_integer_,
    played = FALSE,
    homeEloBefore = NA_real_,
    awayEloBefore = NA_real_,
    homeEloAfter = NA_real_,
    awayEloAfter = NA_real_
  )

pl_all <- bind_rows(
  pl_past,
  pl_future
) %>%
  filter(
    !is.na(date),
    home != "",
    away != "",
    as.integer(substr(season, 1, 4)) >= 1992L
  ) %>%
  distinct(
    season,
    date,
    home,
    away,
    .keep_all = TRUE
  ) %>%
  arrange(
    season,
    date,
    home,
    away
  )

pl_seasons <- sort(
  unique(pl_all$season),
  decreasing = TRUE
)

# The newest Premier League season can legitimately have an incomplete
# published fixture list early in the season. Historical seasons remain strict.
current_pl_season <- if (length(pl_seasons) > 0L) pl_seasons[1] else NA_character_

season_manifest <- list()

for (season_id in pl_seasons) {
  season_matches <- pl_all %>%
    filter(
      season == season_id
    ) %>%
    arrange(
      date,
      home,
      away
    )

  if (nrow(season_matches) == 0) next

  season_teams <- sort(
    unique(
      c(
        season_matches$home,
        season_matches$away
      )
    )
  )

  team_tbl <- tibble(
    id = slug(season_teams),
    name = season_teams,
    pointsAdjustment = premier_league_points_adjustment(
      season_id,
      season_teams
    )
  )

  if (anyDuplicated(team_tbl$id)) {
    stop(
      "Team slug collision in Premier League season ",
      season_id
    )
  }

  name_to_id <- setNames(
    team_tbl$id,
    team_tbl$name
  )

  matches_tbl <- season_matches %>%
    transmute(
      date = format(date, "%Y-%m-%d"),
      home = unname(name_to_id[home]),
      away = unname(name_to_id[away]),
      homeScore = as.integer(homeScore),
      awayScore = as.integer(awayScore),
      played = as.logical(played),
      homeEloBefore = as.numeric(homeEloBefore),
      awayEloBefore = as.numeric(awayEloBefore),
      homeEloAfter = as.numeric(homeEloAfter),
      awayEloAfter = as.numeric(awayEloAfter)
    )

  first_date <- min(
    season_matches$date,
    na.rm = TRUE
  )

  last_date <- max(
    season_matches$date,
    na.rm = TRUE
  )

  played_count <- sum(season_matches$played, na.rm = TRUE)
  complete_season <- played_count == nrow(season_matches)

  expected_teams <- if (substr(season_id, 1, 4) %in% c("1992", "1993", "1994")) 22L else 20L
  expected_matches <- if (expected_teams == 22L) 462L else 380L

  if (length(season_teams) != expected_teams) {
    stop(
      "Premier League ", season_id, " has ",
      length(season_teams), " teams; expected ", expected_teams, "."
    )
  }

  if (nrow(season_matches) != expected_matches) {
    has_unplayed_fixtures <- any(season_matches$played == FALSE, na.rm = TRUE)

    if (has_unplayed_fixtures && nrow(season_matches) < expected_matches) {
      warning(
        "Premier League ", season_id, " currently has ",
        nrow(season_matches), " published fixtures; full schedule is ",
        expected_matches, ". Writing the incomplete live tournament edition."
      )
    } else {
      stop(
        "Premier League ", season_id, " has ",
        nrow(season_matches), " fixtures; expected ", expected_matches, "."
      )
    }
  }

  tournament <- list(
    tournamentId = "premier-league",
    editionId = season_id,
    id = paste0(
      "premier-league-",
      season_id
    ),
    competition = "premier-league",
    name = "Premier League",
    event = paste(
      "Premier League",
      gsub("-", "/", season_id, fixed = TRUE)
    ),
    country = "England",
    season = season_id,
    format = "league",
    status = if (complete_season) "completed" else "in_progress",
    rules = list(
      winPoints = 3L,
      drawPoints = 1L,
      lossPoints = 0L,
      relegationPlaces = 3L,
      tiebreakers = c("points", "goalDifference", "goalsFor")
    ),
    summary = list(
      teams = as.integer(
        length(season_teams)
      ),
      matches = as.integer(
        nrow(season_matches)
      ),
      playedMatches = as.integer(
        played_count
      ),
      remainingMatches = as.integer(
        nrow(season_matches) - played_count
      ),
      firstDate = format(
        first_date,
        "%Y-%m-%d"
      ),
      lastDate = format(
        last_date,
        "%Y-%m-%d"
      )
    ),
    teams = team_tbl,
    matches = matches_tbl
  )

  # Proper tournament data.
  write_json_retry(
    tournament,
    file.path(
      tournament_root,
      paste0(
        season_id,
        ".json"
      )
    ),
    auto_unbox = TRUE,
    pretty = FALSE,
    na = "null"
  )

  # Keep the existing simulation input path working.
  write_json_retry(
    tournament,
    file.path(
      simulation_root,
      paste0(
        season_id,
        ".json"
      )
    ),
    auto_unbox = TRUE,
    pretty = FALSE,
    na = "null"
  )

  season_manifest[[length(season_manifest) + 1L]] <- list(
    id = season_id,
    label = gsub(
      "-",
      "/",
      season_id,
      fixed = TRUE
    ),
    status = if (complete_season) "completed" else "in_progress",
    firstDate = format(
      first_date,
      "%Y-%m-%d"
    ),
    lastDate = format(
      last_date,
      "%Y-%m-%d"
    ),
    teams = as.integer(
      length(season_teams)
    ),
    matches = as.integer(
      nrow(season_matches)
    ),
    playedMatches = as.integer(
      played_count
    ),
    remainingMatches = as.integer(
      nrow(season_matches) - played_count
    )
  )
}

write_json_retry(
  season_manifest,
  file.path(
    tournament_root,
    "editions.json"
  ),
  auto_unbox = TRUE,
  pretty = FALSE,
  na = "null"
)

write_json_retry(
  season_manifest,
  file.path(
    simulation_root,
    "seasons.json"
  ),
  auto_unbox = TRUE,
  pretty = FALSE,
  na = "null"
)

cat(
  "Wrote Premier League tournament seasons:",
  length(season_manifest),
  "\n"
)

cat("Wrote games files:", n_games_written, "\n")
cat("Done.\n")
if (nzchar(elo_checkpoint_hash)) {
  export_state <- list(version=1L, cutoff=EXPORT_CUTOFF, elo_hash=elo_checkpoint_hash,
    name_ids=export_name_ids, ranking=ranking_boundary, active_keys=current_active_export_keys)
  export_tmp <- paste0(EXPORT_CHECKPOINT_FILE, ".tmp")
  saveRDS(export_state, export_tmp, compress=FALSE)
  if (file.exists(EXPORT_CHECKPOINT_FILE)) {
    if (!file.copy(export_tmp, EXPORT_CHECKPOINT_FILE, overwrite=TRUE)) stop("Cannot update export checkpoint.")
    unlink(export_tmp)
  } else if (!file.rename(export_tmp, EXPORT_CHECKPOINT_FILE)) stop("Cannot save export checkpoint.")
  cat("Saved end-of-2024 export checkpoint.\n")
}

stage03_seconds <- proc.time()[["elapsed"]] - stage03_started
cat("03 total elapsed:", round(stage03_seconds, 1), "seconds\n")
writeLines(paste(format(Sys.time()), "elapsed_seconds", stage03_seconds), file.path(src_dir, "stage_03_latest_timing.txt"))
# Local completion sound.
if (interactive()) beep()


# Preserve explicit shootout decisions, including frozen historical exports.
source(file.path(repo_dir, "scripts/football/export_decisions.R"))
enrich_football_export_decisions(repo_dir, "EuropeanFootball")

})
