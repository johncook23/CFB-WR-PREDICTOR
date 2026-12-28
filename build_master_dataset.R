# Builds a master player-season dataset from CollegeFootballData (via cfbfastR):
# one row per FBS player per season, combining production, PPA, usage,
# recruiting, transfer portal, draft, WR Elo and team-strength data.
#
# Input:   wr_elo.csv (created by wr_elo.R)
# Outputs: master_cfb_v5.csv    (all seasons pulled)
#          master_train_v5.csv  (2013-2025)
#          master_test_v5.csv   (2026)
#
# Year windows are set in the YEARS block below (start_year / end_year).

library(cfbfastR)
library(dplyr)
library(purrr)
library(stringr)
library(tidyr)

# A free CollegeFootballData API key is required. Add this line to ~/.Renviron,
# then restart R:  CFBD_API_KEY=your_key_here
if (!nzchar(Sys.getenv("CFBD_API_KEY"))) stop("Set CFBD_API_KEY in ~/.Renviron first.")

# ---------------------------------------------------------------------------
# YEARS: as far back as each endpoint allows
# ---------------------------------------------------------------------------
start_year <- 2013   # first season used (needs both PPA and usage data)
end_year   <- 2026   # latest season; held out as the test file

# Earliest season each endpoint accepts. Uses cfbfastR's min_year_map_df when your
# installed version has it; otherwise falls back to the minimums from the docs.
min_year_for <- function(fn, fallback) {
  m <- tryCatch(cfbfastR::min_year_map_df, error = function(e) NULL)
  if (is.null(m) || !fn %in% m$function_name) return(fallback)
  v <- suppressWarnings(as.integer(m$min_year[m$function_name == fn][1]))
  if (is.na(v)) fallback else v
}
yrs <- function(fn, fallback = 0L, from = start_year, to = end_year) {
  seq.int(max(from, min_year_for(fn, fallback)), to)
}

years        <- yrs("cfbd_metrics_ppa_players_season", 2013)       # season stats, PPA, usage
hs_years     <- yrs("cfbd_recruiting_player", 2000, from = start_year - 6)  # HS classes: recruited years earlier
portal_years <- yrs("cfbd_recruiting_transfer_portal", 2021, to = end_year + 1)  # portal only exists 2021+; +1 for the last season's "leaving" flag
draft_years  <- yrs("cfbd_draft_picks", 0, from = start_year + 1, to = end_year + 1)  # draft year = season + 1
team_years   <- yrs("cfbd_game_info")                              # games / Elo / adjusted ratings
ats_years    <- yrs("cfbd_betting_ats", 2019)                      # ATS starts 2019
sp_years     <- yrs("cfbd_ratings_sp")
talent_years <- yrs("cfbd_team_talent")

cat("Season window:", min(years), "-", max(years), "\n",
    "Portal window:", min(portal_years), "-", max(portal_years), "\n",
    "ATS window:   ", min(ats_years), "-", max(ats_years), "\n")

pull_year <- function(fn, year, ...) {
  out <- tryCatch(fn(year = year, ...), error = function(e) {
    message(sprintf("  [skip] %s year %s: %s", deparse(substitute(fn)), year, e$message))
    NULL
  })
  Sys.sleep(0.5)
  out
}

# Adds any column the API response is missing (used by the team-level pulls below)
ensure_cols <- function(df, cols) {
  for (cl in cols) if (!cl %in% names(df)) df[[cl]] <- rep(NA, nrow(df))
  df
}

# High school recruiting rating (wider window than the season pulls)
hs_recruits <- map_dfr(hs_years, ~ pull_year(cfbd_recruiting_player, .x,
                                             recruit_type = "HighSchool"))

# Transfer portal entries + portal rating
portal <- map_dfr(portal_years, ~ pull_year(cfbd_recruiting_transfer_portal, .x))

# Season-level raw production (passing/rushing/receiving/defense/etc.)
season_stats <- map_dfr(years, ~ pull_year(cfbd_stats_season_player, .x))

# Opponent-adjusted efficiency (PPA)
ppa_season <- map_dfr(years, ~ pull_year(cfbd_metrics_ppa_players_season, .x))

# Usage / snap share (opportunity)
usage <- map_dfr(years, ~ pull_year(cfbd_player_usage, .x))

# Draft outcome
draft <- map_dfr(draft_years, ~ pull_year(cfbd_draft_picks, .x))

# Check that every season came back, since a skipped year would break next-season features
table(portal$season)
table(draft$year)
table(hs_recruits$year)

# We need to convert each API pull to a data frame in order to run merge functions
ppa_season   <- as.data.frame(ppa_season)
season_stats <- as.data.frame(season_stats)
usage        <- as.data.frame(usage)
portal       <- as.data.frame(portal)
draft        <- as.data.frame(draft)
hs_recruits  <- as.data.frame(hs_recruits)

# We merge on athlete id's, so they all need to be consistent as characters
draft$college_athlete_id <- as.character(draft$college_athlete_id)
hs_recruits$athlete_id   <- as.character(hs_recruits$athlete_id)
ppa_season$athlete_id    <- as.character(ppa_season$athlete_id)
season_stats$athlete_id  <- as.character(season_stats$athlete_id)
usage$athlete_id         <- as.character(usage$athlete_id)

# Remove duplicate player-seasons: keep the copy with a conference filled in
dedupe <- function(df) {
  df %>%
    arrange(athlete_id, season, is.na(conference) | conference == "") %>%
    distinct(athlete_id, season, .keep_all = TRUE)
}

ppa_season <- dedupe(ppa_season)
usage      <- dedupe(usage)

# season_stats uses "year" and "player" where the others use "season" and
# "name" - rename so the join keys and identity columns line up.
season_stats <- season_stats %>% rename(season = year, name = player)

season_level <- merge(
  ppa_season, season_stats,
  by = c("athlete_id", "season"),
  all = TRUE,
  suffixes = c("_ppa", "_stats")
)

season_level <- merge(
  season_level, usage,
  by = c("athlete_id", "season"),
  all = TRUE,
  suffixes = c("", "_usage")
)

# Check for repeated player-season rows after the joins. Any repeats are removed
# further down (one row per player-season).
nrow(season_level) == length(unique(paste(season_level$athlete_id, season_level$season)))


# ---------------------------------------------------------------------------
# CAREER-LEVEL TABLES (one row per athlete)
# ---------------------------------------------------------------------------

# DRAFT: rename the columns that would collide with season-level columns.
# (name_draft, position_draft, year_draft, ...)
draft_clean <- draft %>%
  filter(!is.na(college_athlete_id)) %>%
  rename_with(~ paste0(.x, "_draft"),
              any_of(c("year", "name", "position", "height", "weight",
                       "hometown_info_latitude", "hometown_info_longitude"))) %>%
  distinct(college_athlete_id, .keep_all = TRUE)

# HIGH SCHOOL: one row per athlete, best rating kept, columns prefixed hs_.
# Joined straight onto the season table below (NOT through the draft table).
hs_small <- hs_recruits %>%
  filter(!is.na(athlete_id)) %>%
  arrange(athlete_id, desc(rating)) %>%         # NA ratings sort last
  distinct(athlete_id, .keep_all = TRUE) %>%
  select(athlete_id,
         any_of(c(hs_class    = "year",
                  hs_ranking  = "ranking",
                  hs_stars    = "stars",
                  hs_rating   = "rating",
                  hs_height   = "height",
                  hs_weight   = "weight",
                  hs_position = "position",
                  hs_state    = "state_province")))

master <- merge(
  season_level, draft_clean,
  by.x = "athlete_id", by.y = "college_athlete_id",
  all.x = TRUE
)

master <- merge(master, hs_small, by = "athlete_id", all.x = TRUE)

# Draft after THIS season => no season t+1 exists for the player.
# (year_draft is the draft's calendar year, i.e. season + 1 for a player who declares after season t)
master$drafted_after_season <- as.integer(!is.na(master$year_draft) &
                                            master$year_draft == master$season + 1)

# Players listed for two schools in one season: keep one row per player-season
stat_cols <- grep("^(passing_|rushing_|receiving_|defensive_|kicking_|punting_|kick_returns_|punt_returns_|interceptions_|fumbles_)",
                  names(master), value = TRUE)

master <- master %>%
  mutate(team_match = as.integer(!is.na(team_ppa) & team_stats == team_ppa),
         n_stats    = rowSums(!is.na(across(all_of(stat_cols))))) %>%
  arrange(athlete_id, season, desc(team_match), desc(n_stats)) %>%
  distinct(athlete_id, season, .keep_all = TRUE) %>%
  select(-team_match, -n_stats)

master$team_clean <- dplyr::coalesce(master$team_ppa, master$team_stats)


# ---------------------------------------------------------------------------
# TRANSFER PORTAL (name-based: the portal has no athlete_id)
# ---------------------------------------------------------------------------

clean_name <- function(x) {
  x %>% tolower() %>%
    gsub("\\.", "", .) %>%
    gsub("\\b(jr|sr|ii|iii|iv|v)\\b", "", .) %>%
    gsub("[^a-z\\s'-]", "", .) %>%
    trimws()
}

master$name_clean <- clean_name(
  dplyr::coalesce(master$name_ppa, master$name_stats, master$name)
)

# Guard against a column being absent from the API response
for (col in c("origin", "destination", "stars", "rating")) {
  if (!col %in% names(portal)) portal[[col]] <- NA
}

portal_clean <- portal %>%
  mutate(name_clean = clean_name(paste(first_name, last_name))) %>%
  filter(!is.na(name_clean), nzchar(name_clean)) %>%
  arrange(desc(rating)) %>%
  distinct(name_clean, season, .keep_all = TRUE)       # one row per player-season

# (a) ARRIVED this season: portal season == the season played at the new school.
portal_arrive <- portal_clean %>%
  transmute(name_clean, season,
            transferred     = 1L,
            transfer_rating = rating,
            transfer_stars  = stars,
            transfer_origin = origin)

# (b) LEAVING after this season: portal season t+1 -> attach to the player's season-t row.
#     Known before the next season starts, so it is usable as a feature for t -> t+1.
portal_next <- portal_clean %>%
  transmute(name_clean,
            season             = season - 1L,
            portal_next        = 1L,
            portal_next_rating = rating,
            portal_next_stars  = stars,
            portal_next_origin = origin,
            portal_next_dest   = destination)

n_before <- nrow(master)

master <- merge(master, portal_arrive, by = c("name_clean", "season"), all.x = TRUE)
master <- merge(master, portal_next,   by = c("name_clean", "season"), all.x = TRUE)

stopifnot(nrow(master) == n_before)    # the portal tables are one-row-per-key, so this must hold

# No portal match = did not transfer (0). Ratings stay NA for non-transfers.
master$transferred <- ifelse(is.na(master$transferred), 0L, master$transferred)
master$portal_next <- ifelse(is.na(master$portal_next), 0L, master$portal_next)

# The portal endpoint starts in 2021, so earlier seasons have NO portal data at all.
# Mark them NA (unknown) instead of 0 (did not transfer); XGBoost handles NA natively.
master$transferred[master$season < min(portal_years)]      <- NA_integer_
master$portal_next[master$season < min(portal_years) - 1L] <- NA_integer_

# The winter 2027 transfer window runs January 4 - February 8, 2027. Until it
# closes, who is leaving after 2026 is unknown, so those fields are left NA.
# After it closes, set this to TRUE and re-run.
portal_2027_complete <- FALSE
if (!portal_2027_complete) {
  next_cols <- grep("^portal_next", names(master), value = TRUE)
  master[master$season == end_year, next_cols] <- NA
}

# Diagnostic for name collisions: does the portal's origin school match the team we have?
# (A low rate can mean naming differences like "Ole Miss" vs "Mississippi" OR false name matches.)
master$portal_next_origin_match <- ifelse(
  master$portal_next == 1,
  as.integer(tolower(master$portal_next_origin) == tolower(master$team_clean)),
  NA_integer_
)

# Countable plays: total PPA divided by average PPA recovers the number of plays
master$countable_plays <- ifelse(master$avg_PPA_all == 0, NA,
                                 round(master$total_PPA_all / master$avg_PPA_all))
# PPA FLAG
master$has_ppa <- as.integer(!is.na(master$avg_PPA_all))
table(master$has_ppa, master$transferred)

# POSITION: take the first available position across sources
pos_cols <- intersect(
  c("position_ppa", "position_stats", "position",
    "position_draft", "hs_position"),
  names(master)
)
master$position_clean <- do.call(dplyr::coalesce, master[pos_cols])

# WR FLAG
master$is_wr <- as.integer(master$position_clean == "WR")
master$is_wr[is.na(master$is_wr)] <- 0L


# ---------------------------------------------------------------------------
# WR ELO (from wr_elo.R; available 2021-2026), matched on name, season and team
# ---------------------------------------------------------------------------

wr_elo <- read.csv("wr_elo.csv") %>%
  select(name_clean, season, team, elo_wr, wr_games, wr_targets) %>%
  group_by(name_clean, season, team) %>%
  slice_max(wr_games, n = 1, with_ties = FALSE) %>%
  ungroup()

n_before <- nrow(master)

master <- merge(master, wr_elo,
                by.x = c("name_clean", "season", "team_clean"),
                by.y = c("name_clean", "season", "team"),
                all.x = TRUE)

stopifnot(nrow(master) == n_before)

# ---------------------------------------------------------------------------
# 1. GAME RESULTS  (cfbd_game_info) -> one row per team per game
# ---------------------------------------------------------------------------
games_raw <- map_dfr(team_years, ~ pull_year(cfbd_game_info, .x, season_type = "both"))
games_raw <- ensure_cols(games_raw, c("game_id", "season", "week", "start_date", "completed",
                                      "neutral_site", "conference_game",
                                      "home_team", "home_division", "home_points",
                                      "home_pregame_elo", "home_postgame_elo",
                                      "away_team", "away_division", "away_points",
                                      "away_pregame_elo", "away_postgame_elo"))

games <- games_raw %>%
  filter(!is.na(home_points), !is.na(away_points), completed %in% TRUE)

team_games <- bind_rows(
  games %>% transmute(game_id, season, start_date,
                      team = home_team, opp = away_team,
                      pf = home_points, pa = away_points,
                      site = ifelse(neutral_site %in% TRUE, "neutral", "home"),
                      conf_game = conference_game %in% TRUE,
                      opp_div = away_division,
                      elo_pre = home_pregame_elo, elo_post = home_postgame_elo,
                      opp_elo_pre = away_pregame_elo),
  games %>% transmute(game_id, season, start_date,
                      team = away_team, opp = home_team,
                      pf = away_points, pa = home_points,
                      site = ifelse(neutral_site %in% TRUE, "neutral", "away"),
                      conf_game = conference_game %in% TRUE,
                      opp_div = home_division,
                      elo_pre = away_pregame_elo, elo_post = away_postgame_elo,
                      opp_elo_pre = home_pregame_elo)
) %>%
  distinct(game_id, team, .keep_all = TRUE) %>%
  mutate(win    = as.integer(pf > pa),
         tie    = as.integer(pf == pa),
         margin = pf - pa) %>%
  arrange(season, team, start_date)

# ---------------------------------------------------------------------------
# 2. OPPONENT-ADJUSTED OFFENSE / DEFENSE
# Ridge regression fit separately for each season: points scored are explained by
# the offense, the opposing defense and home field. Higher adj_off / adj_def = better.
# ---------------------------------------------------------------------------
fit_adjusted_ratings <- function(tg, lambda = 5) {
  teams <- sort(unique(c(tg$team, tg$opp)))
  n     <- length(teams)
  m     <- nrow(tg)
  X <- matrix(0, nrow = m, ncol = 2 * n + 1)
  X[cbind(seq_len(m), match(tg$team, teams))]    <- 1    # offense of the scoring team
  X[cbind(seq_len(m), n + match(tg$opp, teams))] <- 1    # defense of the opponent
  X[, 2 * n + 1] <- ifelse(tg$site == "home", 1, ifelse(tg$site == "away", -1, 0))
  y    <- tg$pf - mean(tg$pf)
  pen  <- diag(c(rep(lambda, 2 * n), 0))                 # no penalty on home field
  beta <- solve(crossprod(X) + pen, crossprod(X, y))
  out <- data.frame(team    = teams,
                    adj_off = as.numeric(beta[1:n]),
                    adj_def = -as.numeric(beta[(n + 1):(2 * n)]),
                    stringsAsFactors = FALSE)
  out$adj_net  <- out$adj_off + out$adj_def
  out$adj_rank <- rank(-out$adj_net, ties.method = "min")
  out
}

adj_ratings <- map_dfr(sort(unique(team_games$season)), function(s) {
  r <- fit_adjusted_ratings(team_games %>% filter(season == s))
  r$season <- s
  r
})


# ---------------------------------------------------------------------------
# 3. TEAM-SEASON SUMMARY: record, scoring, Elo
# ---------------------------------------------------------------------------
team_summary <- team_games %>%
  group_by(season, team) %>%
  summarise(
    games         = n(),
    wins          = sum(win),
    losses        = sum(pf < pa),
    win_pct       = mean(win + 0.5 * tie),
    win_pct_fbs   = mean((win + 0.5 * tie)[opp_div %in% "fbs"]),   # ignores FCS games
    ppg           = mean(pf),
    papg          = mean(pa),
    margin_pg     = mean(margin),
    conf_win_pct  = ifelse(sum(conf_game) > 0, mean(win[conf_game]), NA_real_),
    elo_start     = dplyr::first(elo_pre[!is.na(elo_pre)]),
    elo_end       = dplyr::last(elo_post[!is.na(elo_post)]),
    .groups = "drop"
  ) %>%
  mutate(elo_change = elo_end - elo_start)


# ---------------------------------------------------------------------------
# 4. STRENGTH OF OPPONENTS (averages over the opponents each team actually played)
#    win_pct / margin : averaged over FBS opponents only
#    adj_*            : all opponents, so a soft schedule with FCS games shows up as weaker
# ---------------------------------------------------------------------------
opp_info <- team_summary %>%
  select(season, opp = team, opp_win_pct = win_pct, opp_margin_pg = margin_pg) %>%
  left_join(adj_ratings %>%
              select(season, opp = team, opp_adj_off = adj_off, opp_adj_def = adj_def,
                     opp_adj_net = adj_net, opp_adj_rank = adj_rank),
            by = c("season", "opp"))

sos <- team_games %>%
  left_join(opp_info, by = c("season", "opp")) %>%
  group_by(season, team) %>%
  summarise(
    sos_opp_win_pct = mean(opp_win_pct[opp_div %in% "fbs"], na.rm = TRUE),
    sos_opp_margin  = mean(opp_margin_pg[opp_div %in% "fbs"], na.rm = TRUE),
    sos_opp_elo     = mean(opp_elo_pre, na.rm = TRUE),
    sos_opp_adj_net = mean(opp_adj_net, na.rm = TRUE),
    sos_opp_adj_off = mean(opp_adj_off, na.rm = TRUE),    # quality of the offenses faced
    sos_opp_adj_def = mean(opp_adj_def, na.rm = TRUE),    # quality of the DEFENSES faced (key for WRs)
    games_vs_top25  = sum(opp_adj_rank <= 25, na.rm = TRUE),
    games_vs_fcs    = sum(opp_div %in% "fcs"),
    .groups = "drop"
  )


# ---------------------------------------------------------------------------
# 5. AGAINST THE SPREAD  (cfbd_betting_ats, available 2019+; earlier seasons stay NA)
# ---------------------------------------------------------------------------
ats <- map_dfr(ats_years, ~ pull_year(cfbd_betting_ats, .x))
ats <- ensure_cols(ats, c("year", "team", "games", "ats_wins", "ats_losses",
                          "ats_pushes", "avg_cover_margin")) %>%
  transmute(season = year, team,
            ats_games = games, ats_wins, ats_losses, ats_pushes,
            ats_cover_pct = ifelse(ats_wins + ats_losses > 0,
                                   ats_wins / (ats_wins + ats_losses), NA_real_),
            ats_avg_cover_margin = avg_cover_margin) %>%
  distinct(season, team, .keep_all = TRUE)


# ---------------------------------------------------------------------------
# 6. SP+ (cfbd_ratings_sp): opponent-adjusted efficiency, offense/defense split
#    If a season is not published yet, those rows are simply NA.
# ---------------------------------------------------------------------------
sp <- map_dfr(sp_years, ~ pull_year(cfbd_ratings_sp, .x))
sp <- ensure_cols(sp, c("year", "team", "rating", "sos", "second_order_wins",
                        "offense_rating", "defense_rating", "offense_success",
                        "offense_explosiveness", "offense_passing", "offense_run_rate",
                        "offense_pace", "special_teams_rating")) %>%
  filter(!(team %in% "nationwide")) %>%               # the API adds a league-average row
  transmute(season = year, team,
            sp_rating = rating, sp_sos = sos, sp_second_order_wins = second_order_wins,
            sp_off_rating = offense_rating, sp_def_rating = defense_rating,
            sp_off_success = offense_success, sp_off_explosiveness = offense_explosiveness,
            sp_off_passing = offense_passing, sp_off_run_rate = offense_run_rate,
            sp_off_pace = offense_pace, sp_st_rating = special_teams_rating) %>%
  distinct(season, team, .keep_all = TRUE)


# ---------------------------------------------------------------------------
# 7. ROSTER TALENT (cfbd_team_talent, 247Sports composite)
# ---------------------------------------------------------------------------
talent <- map_dfr(talent_years, ~ pull_year(cfbd_team_talent, .x))
talent <- ensure_cols(talent, c("year", "school", "talent")) %>%
  transmute(season = year, team = school, team_talent = talent) %>%
  distinct(season, team, .keep_all = TRUE)


# ---------------------------------------------------------------------------
# 8. ASSEMBLE (one row per team-season) AND MERGE ONTO MASTER
# ---------------------------------------------------------------------------
team_strength <- team_summary %>%
  left_join(sos, by = c("season", "team")) %>%
  left_join(adj_ratings %>% select(season, team, adj_off, adj_def, adj_net, adj_rank),
            by = c("season", "team")) %>%
  left_join(ats,    by = c("season", "team")) %>%
  left_join(sp,     by = c("season", "team")) %>%
  left_join(talent, by = c("season", "team")) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA_real_, .x))) %>%   # all-NA means -> NA
  rename_with(~ paste0("tm_", .x), .cols = -c(season, team))

stopifnot(!any(duplicated(team_strength[, c("season", "team")])))

n_before <- nrow(master)
master <- merge(master, team_strength,
                by.x = c("team_clean", "season"),
                by.y = c("team", "season"),
                all.x = TRUE)
stopifnot(nrow(master) == n_before)


# ---------------------------------------------------------------------------
# 9. STRENGTH OF THE PORTAL DESTINATION (ties to portal_next_dest)
# ---------------------------------------------------------------------------
dest_strength <- team_strength %>%
  select(season, portal_next_dest = team,
         dest_adj_off = tm_adj_off, dest_adj_def = tm_adj_def, dest_adj_net = tm_adj_net,
         dest_talent = tm_team_talent, dest_sp_rating = tm_sp_rating)

n_before <- nrow(master)
master <- merge(master, dest_strength, by = c("portal_next_dest", "season"), all.x = TRUE)
stopifnot(nrow(master) == n_before)

master$dest_adj_net_change <- master$dest_adj_net - master$tm_adj_net
master$dest_talent_change  <- master$dest_talent  - master$tm_team_talent

# ---------------------------------------------------------------------------
# FBS FILTER
# ---------------------------------------------------------------------------

fbs_stats <- c("ACC", "Big Ten", "SEC", "Big 12", "American Athletic",
               "Sun Belt", "Mid-American", "Conference USA",
               "Mountain West", "Pac-12", "FBS Independents")
fbs_ppa   <- c("ACC", "B1G", "SEC", "B12", "AAC", "SBC", "MAC",
               "CUSA", "MWC", "PAC", "Ind")

# Use the stats conference; fall back to the PPA one when stats is blank
master$is_fbs <- master$conference_stats %in% fbs_stats |
  (is.na(master$conference_stats) & master$conference_ppa %in% fbs_ppa)

table(master$is_fbs)                       # how many rows will be removed

master <- master[master$is_fbs, ]
master$is_fbs <- NULL


# ---------------------------------------------------------------------------
# CHECKS
# ---------------------------------------------------------------------------

table(master$season)
sum(duplicated(master[, c("athlete_id", "season")]))     # should be 0
nrow(master)                                             # total player-season rows
table(master$is_wr, master$has_ppa, master$transferred)

rel <- which(master$is_wr == 1 & master$has_ppa == 1 & master$usg_overall >= 0.05)

# Elo coverage among the modeling population
table(season = master$season[rel], has_elo = !is.na(master$elo_wr[rel]))

# High school recruiting coverage among modeled receivers
mean(!is.na(master$hs_stars[rel]))
mean(!is.na(master$hs_rating[rel]))
table(season = master$season[rel], has_hs = !is.na(master$hs_rating[rel]))
# Recruits without an athlete_id cannot be matched and are left as NA.

# Next-season portal flag by season (2026 rows stay NA until the 2027 window is complete)
table(season = master$season[rel], portal_next = master$portal_next[rel])
mean(master$portal_next_origin_match[master$portal_next == 1], na.rm = TRUE)

# Does portal_next line up with a team change the following season?
nxt_team <- master %>%
  filter(has_ppa == 1) %>%
  transmute(athlete_id, season = season - 1L, team_next = team_clean)

chk <- master %>%
  filter(has_ppa == 1) %>%
  select(athlete_id, season, team_clean, portal_next) %>%
  inner_join(nxt_team, by = c("athlete_id", "season")) %>%
  mutate(moved = team_clean != team_next)

table(portal_next = chk$portal_next, moved = chk$moved)

# Draft flag by season
table(season = master$season, drafted_after = master$drafted_after_season)


# ---------------------------------------------------------------------------
# WRITE OUTPUTS: full master + train/test split
# ---------------------------------------------------------------------------

# Full dataset
write.csv(master, "master_cfb_v5.csv", row.names = FALSE)

# Split by season: train = 2013-2025, test = 2026
master_train <- master[master$season < end_year, ]
master_test  <- master[master$season == end_year, ]

write.csv(master_train, "master_train_v5.csv", row.names = FALSE)
write.csv(master_test,  "master_test_v5.csv",  row.names = FALSE)

# Checks
nrow(master)
nrow(master_train) + nrow(master_test) == nrow(master)   # should be TRUE
table(master_train$season)
table(master_test$season)                                # should show only 2026
identical(names(master_train), names(master_test))       # should be TRUE


table(master$season)
table(master_test$season)
table(season = master$season[rel], has_elo = !is.na(master$elo_wr[rel]))
table(season = master$season[rel], portal_next = master$portal_next[rel], useNA = "ifany")
