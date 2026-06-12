########################################################################
# Description: Create the dataset for the analysis 
# Input: boxscore_raw e games_raw
# Output: boxscore_final
########################################################################

# Clean Environments
rm(list = ls())
source_paths <- vapply(sys.frames(), function(frame) {
  if (!is.null(frame$ofile)) frame$ofile else NA_character_
}, character(1))
source_paths <- source_paths[!is.na(source_paths)]
script_path <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))

if (length(source_paths) > 0) {
  script_dir <- dirname(normalizePath(tail(source_paths, 1)))
} else if (length(script_path) > 0) {
  script_dir <- dirname(normalizePath(script_path))
} else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_dir <- dirname(rstudioapi::getActiveDocumentContext()$path)
} else {
  script_dir <- getwd()
}
setwd(script_dir)
files <- list.files(path = "../output", full.names = TRUE)
print(files)
packages <- c('tidyverse', 'openxlsx', 'dplyr')

# Install & load each package
for (pkg in packages) {
  # Check if the package is installed
  if (!requireNamespace(pkg, quietly = TRUE)) {
    # If not installed, install it
    install.packages(pkg, dependencies = TRUE, repos = "https://cloud.r-project.org")
  }
  # Load the package
  library(pkg, character.only = TRUE)
}

# set season, do it for multiple years also as an option
years <- c(2024)

read_teams_data <- function(year) {
  df = read.xlsx(paste0("../data/raw/teams_with_coach_RS_", year, ".xlsx"))
  df$Year <- year
  return(df)
}

read_players_data <- function(year) {
  df = read.xlsx(paste0("../data/raw/players_stats_RS_", year, ".xlsx"))
  df$Year <- year
  return(df)
}

read_teams_summary <- function(year) {
  df = read.xlsx(paste0("../data/raw/team_season_summary_raw_RS_", year, ".xlsx"))
  df$Year <- year
  return(df)
}

# Read and combine datasets for multiple years
teams_data_raw <- bind_rows(lapply(years, read_teams_data))
teams_data_raw <- teams_data_raw %>%
  mutate(across(c(TeamCode), ~ paste0(.x, "_", Year)))

teams_data_raw_unique <- teams_data_raw %>%
  group_by(PersonName) %>%
  slice_max(
    order_by = as.integer(PositionName == "Forward"),
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

players_raw <- bind_rows(lapply(years, read_players_data))
team_summary <- bind_rows(lapply(years, read_teams_summary))

# add player's role
players_raw <- players_raw %>%
  left_join(
    teams_data_raw_unique %>% select(PersonName, PositionName) %>% distinct(),
    by = c("PlayerName" = "PersonName")
  )

players_raw <- players_raw %>%
  mutate(n_teams = str_count(TeamCode, ";") + 1) %>%
  separate_rows(TeamCode, sep = ";") %>%
  mutate(
    across(
      .cols = c(where(is.numeric), -Year),    # all numeric except Year
      .fns  = ~ .x / n_teams
    )
  ) %>%
  select(-n_teams)

# necessario aggiungere Year dopo aver separato le righe per i giocatori che hanno giocato in più squadre
players_raw <- players_raw %>%
  mutate(across(c(TeamCode), ~ paste0(.x, "_", Year)))

players_raw <- players_raw %>%
  select(-Player_ID, -StatisticMode, -TeamTvCodes, -TeamImageUrl, -ImageUrl, -PlayerAge) %>%
  relocate(PositionName, .after = PlayerName)

#Define Missed Shots (similar to MFG, MFT in NBA code)
players_raw$MFG <- (players_raw$`2PA` + players_raw$`3PA`) - (players_raw$`2PM` + players_raw$`3PM`)
players_raw$MFT <- players_raw$FTA - players_raw$FTM

players_raw$W_scor <- (players_raw$`3PM` * 0.059) +
  (players_raw$`2PM` * 0.027) +
  (players_raw$FTM  * 0.016) -
  (players_raw$MFG  * 0.036) -
  (players_raw$MFT  * 0.016)

#Possession/steals component
players_raw$W_pos_st <- 0.036 * (players_raw$OREB - players_raw$TO + players_raw$DREB + players_raw$STL)

#Blocks/fouls component
players_raw$W_pfblk <- (players_raw$BLK * 0.017) - (players_raw$FC * 0.016)

# Total 'W_all'
players_raw$W_all <- players_raw$W_scor + players_raw$W_pos_st + players_raw$W_pfblk

TOTAL_EUROLEAGUE_MINUTES <- 40 * 34

#fraction of full-season minutes
players_raw$MP_share <- players_raw$MIN / TOTAL_EUROLEAGUE_MINUTES

# W_all_100: "contribution to wins in the hypothetical case you always play"
players_raw$W_all_100 <- players_raw$W_all / players_raw$MP_share

# Adjust by position
players_pos <- players_raw %>%
  group_by(PositionName)

Wmeanxpos <- players_pos %>%
  summarise(WTmeanxpos = mean(W_all_100, na.rm = TRUE))

# Then subtract the relevant baseline from each player, rescaled by how many “shares” of the season they played
players_raw <- players_raw %>%
  left_join(Wmeanxpos, by = "PositionName") %>%
  mutate(
    adj1 = MP_share * WTmeanxpos,
    adj2 = mean(
      players_raw$W_all[
        players_raw$PositionName == PositionName & 
          players_raw$MIN >= 0.9 * MIN & 
          players_raw$MIN <= 1.1 * MIN
      ],
      na.rm = TRUE),
    avg_player = MP_share * (0.5 * 34 / 5),
    W_all_ua = W_all - adj1 + avg_player,
    W_40_ua = (W_all_ua / MIN) * 40,
    W_all_ua1 = W_all - adj2 + avg_player,
    W_40_ua1 = (W_all_ua1 / MIN) * 40
  )

# Table Monaco 
MCO_table <- subset(
  players_raw,
  TeamCode == "MCO_2024",
  select = c(PlayerName, PositionName, W_scor, W_pos_st, W_pfblk, W_all, W_all_ua, W_all_ua1)) %>%
  mutate(
    PositionName = factor(
      PositionName,
      levels = c("Guard", "Forward", "Center")
    )
  ) %>%
  arrange(PositionName)

# Replication Table 5: Model Predictions vs.~Actual Wins by Team
team_predicted_wins <- players_raw %>%
  group_by(TeamCode) %>%
  summarize(ws_predicted = sum(W_all_ua, na.rm = TRUE),
            new_ws_predicted = sum(W_all_ua1, na.rm = TRUE),
            team_pir = sum(PIR, na.rm = TRUE))

team_wins <- team_summary %>%
  select(TeamCode, pred_eff, linearized_ws, total_wins)

team_predicted_wins <- team_predicted_wins %>%
  left_join(team_wins, by = "TeamCode")

players_raw <- players_raw %>%
  left_join(team_wins, by = "TeamCode")

result <- players_raw %>%
  # 1) sum W_all by team and position
  group_by(TeamCode, PositionName) %>%
  summarize(sum_W_all = sum(W_all), .groups="drop") %>%
  # 2) pivot so that each PositionName becomes its own column
  pivot_wider(
    names_from   = PositionName,
    values_from  = sum_W_all,
    values_fill  = 0
  ) %>%
  # 3) bring in the total_wins for each team
  left_join(
    team_predicted_wins %>% 
      select(TeamCode, pred_eff, linearized_ws, ws_predicted, new_ws_predicted, total_wins) %>% 
      rename(Wins = total_wins),
    by = "TeamCode"
  ) %>%
  select(TeamCode, Wins, pred_eff, linearized_ws, ws_predicted, new_ws_predicted)
