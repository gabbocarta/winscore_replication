########################################################################
# Description: Create the dataset for the analysis 
# Input: boxscore_raw e games_raw
# Output: boxscore_final
########################################################################

# Clean Environments
rm(list = ls())
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
files <- list.files(path = "../output", full.names = TRUE)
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

read_teams_summary <- function(year) {
  df = read.xlsx(paste0("../data/raw/team_season_summary_raw_RS_", year, ".xlsx"))
  df$Year <- year
  return(df)
}

# Read and combine datasets for multiple years
teams_data_raw <- bind_rows(lapply(years, read_teams_data))
teams_data_raw <- teams_data_raw %>%
  mutate(across(c(TeamCode), ~ paste0(.x, "_", Year)))

team_summary <- bind_rows(lapply(years, read_teams_summary))
barca_virtus_raw = read.xlsx(paste0("../data/raw/boxscore_barcellona_virtus.xlsx"))

# add player's role
barca_virtus_raw <- barca_virtus_raw %>%
  left_join(
    teams_data_raw %>% select(PersonCode, PositionName) %>% distinct(),
    by = c("Player_ID" = "PersonCode")
  )

barca_virtus_raw <- barca_virtus_raw %>%
  #select(-Player_ID, -IsStarter, -IsPlaying) %>%
  # Move PositionName right after PlayerName
  relocate(PositionName, .after = Player)

#Define Missed Shots (similar to MFG, MFT in NBA code)
barca_virtus_raw$MFG <- (barca_virtus_raw$`2PA` + barca_virtus_raw$`3PA`) - (barca_virtus_raw$`2PM` + barca_virtus_raw$`3PM`)
barca_virtus_raw$MFT <- barca_virtus_raw$FTA - barca_virtus_raw$FTM

barca_virtus_raw$W_scor <- (barca_virtus_raw$`3PM` * 0.059) +
  (barca_virtus_raw$`2PM` * 0.027) +
  (barca_virtus_raw$FTM  * 0.016) -
  (barca_virtus_raw$MFG  * 0.036) -
  (barca_virtus_raw$MFT  * 0.016)

#Possession/steals component
barca_virtus_raw$W_pos_st <- 0.036 * (barca_virtus_raw$OREB - barca_virtus_raw$TO + barca_virtus_raw$DREB + barca_virtus_raw$STL)

#Blocks/fouls component
barca_virtus_raw$W_pfblk <- (barca_virtus_raw$BLK * 0.017) - ((barca_virtus_raw$FC - barca_virtus_raw$FD) * 0.016)

# Total 'W_all'
barca_virtus_raw$W_all <- barca_virtus_raw$W_scor + barca_virtus_raw$W_pos_st + barca_virtus_raw$W_pfblk + 0.018*barca_virtus_raw$AST

# add Seconds
barca_virtus_raw <- barca_virtus_raw %>%
  mutate(Minutes = Seconds / 60)

# aggiustamenti barcellona - virtus
team1 <- barca_virtus_raw %>% filter(TeamCode == 'VIR')
team2 <- barca_virtus_raw %>% filter(TeamCode == 'BAR')

team2 <- team2 %>%
  mutate(Seconds = if_else(Player == "ALEX ABRINES #21",
                           Seconds / 2,
                           Seconds)) %>%
  bind_rows(filter(., Player == "ALEX ABRINES #21"))

team1 <- team1 %>%
  mutate(
    PositionName = case_when(
      Player == "WILL CLYBURN #8" ~ 'Guard',
      Player == "JUSTIN HOLIDAY #1"     ~ 'Guard',
      Player == 'ANTE ZIZIC #41'  ~ 'Forward',
      Player == 'MOUHAMET DIOUF #35'  ~ 'Forward',
      TRUE                            ~ PositionName  # default: unchanged
    )
  )


team2 <- team2 %>%
  mutate(
    PositionName = case_when(
      Player == "JUSTIN ANDERSON #1" ~ 'Guard',
      Player == 'ALEX ABRINES #21'  ~ 'Guard',
      Player == "YOUSSOUPHA FALL #19"     ~ 'Forward',
      Player == 'WILLY HERNANGOMEZ #14'  ~ 'Forward',
      Player == 'JAN VESELY #6'  ~ 'Forward',
            TRUE                            ~ PositionName  # default: unchanged
    )
  )

team1_g <- team1 %>% filter(PositionName == "Guard") 
# team1_g <- team1_g %>%
#   arrange(Seconds) %>%
#   slice(-(1))

team2_g <- team2 %>% filter(PositionName == "Guard")
team2_g$Seconds_adj = team2_g$Seconds * (sum(team1_g$Seconds)/ sum(team2_g$Seconds))

team2_g_temp <- team2_g %>%
  bind_rows( tail(team2_g, 1) )

# team2_g <- team2_g %>%
#   arrange(Seconds) %>%        
#   slice(-(1:2))   

team1_f <- team1 %>% filter(PositionName == "Forward")
team2_f <- team2 %>% filter(PositionName == "Forward")
team2_f$Seconds_adj = team2_f$Seconds * (sum(team1_f$Seconds)/ sum(team2_f$Seconds))

#team1_c <- team1 %>% filter(PositionName == "Center")
# team1_c <- team1_c %>%
#   arrange(Seconds) %>%        
#   slice(-(1))           
# 
#team2_c <- team2 %>% filter(PositionName == "Center")
# team2_c <- team2_c %>%
#   arrange(Seconds) %>%        
#   slice(-(1))           

# match_players_by_role <- function(df1, df2) {
#   # For each row in df1, find the row in df2 with minimum absolute difference in 'Seconds'
#   df1 %>%
#     rowwise() %>%
#     mutate(
#       # Identify the name (or ID) of the player in df2 with the minimal |Seconds - df1$Seconds|
#       closest_player_id = {
#         diffs <- abs(df2$Seconds - Seconds)
#         #diffs <- mean(df2$Seconds)
#         idx_min <- which.min(diffs)
#         df2$Player[idx_min]
#       },
#       # Keep the 'closest' player's Seconds
#       closest_player_Seconds = {
#         diffs <- abs(df2$Seconds - Seconds)
#         #diffs <- mean(df2$Seconds)
#         idx_min <- which.min(diffs)
#         df2$Seconds[idx_min]
#         #df2$avg_player_Seconds = mean(df2$Seconds)
#       },
#       # Keep the 'closest' player's W_all
#       closest_player_w_all = {
#         diffs <- abs(df2$Seconds - Seconds)
#         #diffs <- mean(df2$Seconds)
#         idx_min <- which.min(diffs)
#         df2$W_all[idx_min]
#       }
#     ) %>%
#     ungroup()
# }

match_players_by_role <- function(df1, df2) {
  # Rank both data frames by Seconds (descending: most Seconds = rank 1)
  df1_ranked <- df1 %>% arrange(desc(Seconds)) %>% mutate(rank = row_number())
  df2_ranked <- df2 %>% arrange(desc(Seconds)) %>% mutate(rank = row_number())

  # Match players directly by their ranks
  matched_df <- df1_ranked %>%
    left_join(df2_ranked %>% select(rank, closest_player_id = Player,
                                    closest_player_Seconds = Seconds,
                                    closest_player_w_all = W_all),
              by = "rank") %>%
    select(-rank)

  return(matched_df)
}

team1_g_matched <- match_players_by_role(team1_g, team2_g_temp)
team1_f_matched <- match_players_by_role(team1_f, team2_f)
#team1_c_matched <- match_players_by_role(team1_c, team2_c)

team1_g_matched <- team1_g_matched %>%
  mutate(
    opp_player_adj = closest_player_w_all * (Seconds / closest_player_Seconds),
    avg_adj        = (Seconds/2400)*(0.5/5),
    #WINSCORE_40 = (W_all/Seconds)*40 - (closest_player_w_all * (40/ closest_player_Seconds) + (Seconds/40)*(0.5/5)),
    #WINSCORE_mean = ((W_all / Seconds) * 40) - 
    #  (mean(closest_player_w_all, na.rm = TRUE) * (40 / mean(closest_player_Seconds, na.rm = TRUE)) + 
    #     (Seconds / 40) * (0.5 / 5)),
    mean_role = mean(closest_player_w_all, na.rm = TRUE),
    mean_Seconds = mean(closest_player_Seconds, na.rm = TRUE),
    WINSCORE_mean = W_all - (mean(closest_player_w_all, na.rm = TRUE) * (Seconds / mean(closest_player_Seconds, na.rm = TRUE)) + (Seconds/2400)*(0.5/5)),
    WINSCORE = W_all - closest_player_w_all * (Seconds / closest_player_Seconds) + (Seconds/2400)*(0.5/5),
    WINSCORE_40 = (W_all/Seconds)*2400 - (closest_player_w_all * (2400/ closest_player_Seconds) + (Seconds/2400)*(0.5/5))
    )

team1_f_matched <- team1_f_matched %>%
  mutate(
    opp_player_adj = closest_player_w_all * (Seconds / closest_player_Seconds),
    avg_adj        = (Seconds/2400)*(0.5/5),
    mean_role = mean(closest_player_w_all, na.rm = TRUE),
    mean_Seconds = mean(closest_player_Seconds, na.rm = TRUE),
    WINSCORE_mean = W_all - (mean(closest_player_w_all, na.rm = TRUE) * (Seconds / mean(closest_player_Seconds, na.rm = TRUE)) + (Seconds/2400)*(0.5/5)),
    WINSCORE = W_all - closest_player_w_all * (Seconds / closest_player_Seconds) + (Seconds/2400)*(0.5/5),
    WINSCORE_40 = (W_all/Seconds)*2400 - (closest_player_w_all * (2400/ closest_player_Seconds) + (Seconds/2400)*(0.5/5))
  )

# team1_c_matched <- team1_c_matched %>%
#   mutate(
#     opp_player_adj = closest_player_w_all * (Seconds / closest_player_Seconds),
#     avg_adj        = (Seconds/40)*(0.5/5),
#     WINSCORE_40 = (W_all/Seconds)*40 - (closest_player_w_all * (40/ closest_player_Seconds) + (Seconds/40)*(0.5/5)),
#     #WINSCORE_mean = ((W_all / Seconds) * 40) - 
#     #  (mean(closest_player_w_all, na.rm = TRUE) * (40 / mean(closest_player_Seconds, na.rm = TRUE)) + 
#     #     (Seconds / 40) * (0.5 / 5)),
#     WINSCORE_mean = W_all - (mean(closest_player_w_all, na.rm = TRUE) * (Seconds / mean(closest_player_Seconds, na.rm = TRUE)) + (Seconds/40)*(0.5/5)),
#     WINSCORE = W_all - closest_player_w_all * (Seconds / closest_player_Seconds) + (Seconds/40)*(0.5/5)
#     )

team1_all_matched <- bind_rows(
  team1_g_matched,
  team1_f_matched
  #team1_c_matched
) %>%
  select(Player, Seconds, PositionName, closest_player_id, closest_player_Seconds, WINSCORE, WINSCORE_40, PIR)

# Print the resulting data frame
team1_all_matched

team2_g_matched <- match_players_by_role(team2_g, team1_g)
team2_f_matched <- match_players_by_role(team2_f, team1_f)
#team2_c_matched <- match_players_by_role(team2_c, team1_c)

team2_g_matched <- team2_g_matched %>%
  mutate(
    opp_player_adj = closest_player_w_all * (Seconds / closest_player_Seconds),
    avg_adj        = (Seconds/2400)*(0.5/5),
    #WINSCORE_40 = (W_all/Seconds)*40 - (closest_player_w_all * (40/ closest_player_Seconds) + (Seconds/40)*(0.5/5)),
    #WINSCORE_mean = ((W_all / Seconds) * 40) - 
    #  (mean(closest_player_w_all, na.rm = TRUE) * (40 / mean(closest_player_Seconds, na.rm = TRUE)) + 
    #     (Seconds / 40) * (0.5 / 5)),
    mean_role = mean(closest_player_w_all, na.rm = TRUE),
    mean_Seconds = mean(closest_player_Seconds, na.rm = TRUE),
    WINSCORE_mean = W_all - (mean(closest_player_w_all, na.rm = TRUE) * (Seconds / mean(closest_player_Seconds, na.rm = TRUE)) + (Seconds/2400)*(0.5/5)),
    WINSCORE = W_all - closest_player_w_all * (Seconds / closest_player_Seconds) + (Seconds/2400)*(0.5/5),
    WINSCORE_40 = (W_all/Seconds)*2400 - (closest_player_w_all * (2400/ closest_player_Seconds) + (Seconds/2400)*(0.5/5))
    )

team2_f_matched <- team2_f_matched %>%
  mutate(
    opp_player_adj = closest_player_w_all * (Seconds / closest_player_Seconds),
    avg_adj        = (Seconds/2400)*(0.5/5),
    #WINSCORE_40 = (W_all/Seconds)*40 - (closest_player_w_all * (40/ closest_player_Seconds) + (Seconds/40)*(0.5/5)),
    #WINSCORE_mean = ((W_all / Seconds) * 40) - 
    #  (mean(closest_player_w_all, na.rm = TRUE) * (40 / mean(closest_player_Seconds, na.rm = TRUE)) + 
    #     (Seconds / 40) * (0.5 / 5)),
    mean_role = mean(closest_player_w_all, na.rm = TRUE),
    mean_Seconds = mean(closest_player_Seconds, na.rm = TRUE),
    WINSCORE_mean = W_all - (mean(closest_player_w_all, na.rm = TRUE) * (Seconds / mean(closest_player_Seconds, na.rm = TRUE)) + (Seconds/2400)*(0.5/5)),
    WINSCORE = W_all - closest_player_w_all * (Seconds / closest_player_Seconds) + (Seconds/2400)*(0.5/5),
    WINSCORE_40 = (W_all/Seconds)*2400 - (closest_player_w_all * (2400/ closest_player_Seconds) + (Seconds/2400)*(0.5/5))
  )

# team2_c_matched <- team2_c_matched %>%
#   mutate(
#     opp_player_adj = closest_player_w_all * (Seconds / closest_player_Seconds),
#     avg_adj        = (Seconds/40)*(0.5/5),
#     #WINSCORE = (W_all/Seconds)*40 - (closest_player_w_all * (40/ closest_player_Seconds) + (Seconds/40)*(0.5/5)),
#     #WINSCORE_mean = ((W_all / Seconds) * 40) - 
#     #  (mean(closest_player_w_all, na.rm = TRUE) * (40 / mean(closest_player_Seconds, na.rm = TRUE)) + 
#     #     (Seconds / 40) * (0.5 / 5)),
#     WINSCORE_mean = W_all - (mean(closest_player_w_all, na.rm = TRUE) * (Seconds / mean(closest_player_Seconds, na.rm = TRUE)) + (Seconds/40)*(0.5/5)),
#     WINSCORE = W_all - closest_player_w_all * (Seconds / closest_player_Seconds) + (Seconds/40)*(0.5/5)
#   )

team2_all_matched <- bind_rows(
  team2_g_matched,
  team2_f_matched,
  #team2_c_matched
) %>%
  select(Player, Seconds, PositionName, closest_player_id, closest_player_Seconds, WINSCORE, WINSCORE_40, PIR)

team2_all_matched

sum(team1_all_matched$WINSCORE)
sum(team2_all_matched$WINSCORE)
