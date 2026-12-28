# Builds a season-long Elo rating for each FBS wide receiver / pass catcher
# from play-by-play data (2021-2026). Output: wr_elo.csv, which
# build_master_dataset.R reads. Run this script first.
#
# Each receiver-game is treated as a matchup between the receiver and the
# opposing defense. The receiver "wins" if their EPA per target in that game
# is above the average of all receiver-games.

library(cfbfastR)
library(dplyr)

# ---- Settings ----
seasons     <- 2021:2026   # seasons of play-by-play to rate
K          <- 20     # Elo step size
START       <- 1500   # starting rating, resets each season
MIN_TARGETS <- 1      # minimum targets for a game to count
MIN_GAMES   <- 3      # minimum games for a receiver-season to count

clean_name <- function(x) {
  x %>% tolower() %>%
    gsub("\\.", "", .) %>%
    gsub("\\b(jr|sr|ii|iii|iv|v)\\b", "", .) %>%
    gsub("[^a-z\\s'-]", "", .) %>%
    trimws()
}

# ---- 1. Load and clean play-by-play ----
pbp <- as.data.frame(load_cfb_pbp(seasons)) %>%
  distinct(game_id, id_play, .keep_all = TRUE)

# In the 2026 data receiver_player_name is almost entirely blank, so the name is
# taken from reception_player (completions) or target_player (incompletions).
pbp <- pbp %>%
  mutate(receiver_player_name = if_else(
    year == 2026 & is.na(receiver_player_name),
    coalesce(as.character(reception_player), as.character(target_player)),
    as.character(receiver_player_name)
  ))

fbs_conf <- c("ACC", "Big Ten", "SEC", "Big 12", "Sun Belt",
              "American Athletic", "Mid-American", "Conference USA",
              "Mountain West", "Pac-12", "FBS Independents")
pbp <- pbp %>% filter(offense_conference %in% fbs_conf)

# ---- 2. Receiver-vs-defense table (one row per receiver per game) ----
# Built from every player named as the receiver on a play, so it can include
# tight ends and running backs. The master dataset identifies positions later.
wr_def <- pbp %>%
  filter(!is.na(receiver_player_name), !is.na(def_pos_team)) %>%
  group_by(year, week, game_id, receiver_player_name, pos_team, def_pos_team) %>%
  summarise(targets = n(),
            epa_sum = sum(EPA, na.rm = TRUE),
            epa_pp  = epa_sum / targets,
            .groups = "drop") %>%
  filter(!grepl("^[0-9]+$", receiver_player_name),
         !grepl("^#", receiver_player_name),
         !receiver_player_name %in% c("N/A", "", "intended", "TEAM",
                                      "pass. Pass incomplete intended"),
         targets >= MIN_TARGETS) %>%
  group_by(receiver_player_name, pos_team, year) %>%
  filter(n() >= MIN_GAMES) %>%
  ungroup()

# "Win" = EPA per target above the average
wr_def$win <- as.integer(wr_def$epa_pp > ave(wr_def$epa_pp, wr_def$year))

# ---- Data checks before rating ----
nrow(wr_def)
n_distinct(wr_def$receiver_player_name, wr_def$pos_team, wr_def$year)
table(pmin(wr_def$targets, 6))
mean(wr_def$win)
set.seed(2); sample(unique(wr_def$receiver_player_name), 15)

# ---- 3. Elo ----
# Receivers and defenses both start at START each season. After each game the
# points gained by one side are lost by the other. Games are processed in order
# of season, week and game ID.
wr_def  <- wr_def %>% arrange(year, week, game_id)
wr_key  <- paste(wr_def$receiver_player_name, wr_def$pos_team, wr_def$year, sep = "|")
def_key <- paste(wr_def$def_pos_team, wr_def$year, sep = "|")

env   <- new.env()
get_r <- function(k) { v <- env[[k]]; if (is.null(v)) START else v }

for (i in seq_len(nrow(wr_def))) {
  r_wr     <- get_r(wr_key[i])
  r_def    <- get_r(def_key[i])
  expected <- 1 / (1 + 10^((r_def - r_wr) / 400))
  delta    <- K * (wr_def$win[i] - expected)
  env[[wr_key[i]]]  <- r_wr + delta
  env[[def_key[i]]] <- r_def - delta
}

# ---- 4. One row per receiver-season (rating at the end of the season) ----
wr_elo <- wr_def %>%
  group_by(season = year, receiver_player_name, team = pos_team) %>%
  summarise(wr_games = n(), wr_targets = sum(targets), .groups = "drop")

wr_elo$elo_wr     <- vapply(paste(wr_elo$receiver_player_name, wr_elo$team, wr_elo$season, sep = "|"),
                            function(k) env[[k]], numeric(1))
wr_elo$name_clean <- clean_name(wr_elo$receiver_player_name)

write.csv(wr_elo, "wr_elo.csv", row.names = FALSE)

# ---- Data checks after rating ----
table(wr_elo$season)   # every season, including the latest, should appear
summary(wr_elo$elo_wr)
head(wr_elo[order(-wr_elo$elo_wr), c("receiver_player_name", "team", "wr_games", "elo_wr")], 10)
sum(duplicated(wr_elo[, c("name_clean", "season")]))
wr_def %>%
  group_by(year) %>%
  summarise(receivers = n_distinct(receiver_player_name, pos_team),
            teams     = n_distinct(pos_team),
            games     = n_distinct(game_id),
            per_team_game = round(n() / n_distinct(game_id, pos_team), 2),
            targets_per_receiver_game = round(mean(targets), 2))
