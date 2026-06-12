########################################################################
# Description: Scrape the play-by-play and box-score data from Euroleague website
# Input: euroleague website
# Output: PBP dataset
########################################################################

# Clean Environments
rm(list = ls()) 
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

packages <- c('tidyverse', 'euroleaguer', 'openxlsx', 'dplyr')
  
# Install & load each package
for (pkg in packages) {
  # Check if the package is installed
  if (!requireNamespace(pkg, quietly = TRUE)) {
    # If not installed, install it
    install.packages(pkg, dependencies = TRUE)
  }
  # Load the package
  library(pkg, character.only = TRUE)
}

years <- c(2024)
year = 2024

for (year in years) {
  
  # 1. Construct season code
  season <- paste0("E", year)
  
  # 2. Extract rounds (only RS phase)
  rounds <- getCompetitionRounds(season_code = season)$Round[
    getCompetitionRounds(season_code = season)$PhaseTypeCode == "RS"
  ]
  
  # 3. Retrieve competition games
  games <- getCompetitionGames(season_code = season, round = 1:length(rounds))
  write.xlsx(
    games, 
    file = paste0("../data/raw/games_raw_RS_", year, ".xlsx"), 
    na.string = "NA"
  )
  
  # 4. Extract valid game codes (exclude cancelled)
  games_code <- unique(games$GameCode[games$Status != "cancelled"])
  
  pbp <- getGamePlayByPlay(season, game_code = games_code)
  write.xlsx(
    pbp$PlayByPlay, 
    file = paste0("../data/raw/pbp_raw_RS_", year, ".xlsx"), 
    na.string = "NA"
  )
  
  # 6. Get Box Score (team-level) for all valid game codes
  boxscore <- getGameBoxScore(season_code = season, game_code = games_code)
  boxscore_teams <- boxscore$TeamStats
  write.xlsx(
    boxscore_teams, 
    file = paste0("../data/raw/boxscore_raw_RS_", year, ".xlsx"), 
    na.string = "NA"
  )
  
  # 7. Retrieve Teams (though not needed for now)
  teams <- getCompetitionTeams(season)
  teams_code <- unique(teams$TeamCode)
  
  # 8. Retrieve all Team People (including coaches)
  teams_with_coach <- getTeamPeople(season_code = season, team_code = teams_code)
  write.xlsx(
    teams_with_coach, 
    file = paste0("../data/raw/teams_with_coach_RS_", year, ".xlsx"), 
    na.string = "NA"
  )
  
  # You can print out progress messages if you like
  cat("Finished season:", season, "\n")
}

playerstats = getPlayerStats(season_code = "E2024", statistic_mode = "accumulated")
write.xlsx(
   playerstats, 
   file = paste0("../data/raw/players_stats_", year, ".xlsx"), 
   na.string = "NA"
)

# download 1 single game 
boxscore <- getGameBoxScore(season_code = season, game_code = 305)
boxscore_teams <- boxscore$PlayerStats
write.xlsx(
  boxscore_teams, 
  file = paste0("../data/raw/boxscore_barcellona_virtus.xlsx"), 
  na.string = "NA"
)










