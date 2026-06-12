########################################################################
# Description: Replicate Berri analysis on teams
# Input: boxscore_raw
# Output: single stats' coefficient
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
packages <- c('tidyverse', 'openxlsx', 'dplyr', 'ggplot2')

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
years <- c(2022, 2023, 2024)

read_boxscore_data <- function(year) {
  df = read.xlsx(paste0("../data/raw/boxscore_raw_RS_", year, ".xlsx"))
  df$Year <- year
  return(df)
}

# Read and combine datasets for multiple years
boxscore_raw <- bind_rows(lapply(years, read_boxscore_data))

# Modify pbp_raw by appending "_Year" to TeamCode
boxscore_raw <- boxscore_raw %>%
  mutate(across(c(GameCode, TeamCode), ~ paste0(.x, "_", Year)))

boxscore_step1 <- boxscore_raw %>%
  mutate(
    FGA         = `2PA` + `3PA`,
    FGM         = `2PM` + `3PM`,
    eFG         = (FGM + 0.5 * `3PM`) / FGA, 
    Possessions = FGA - OREB + TO + 0.44 * FTA,
    TOVpct      = TO / Possessions,
    ORBpct      = OREB / (FGA - FGM),
    FTR         = FTA / FGA
  )

# Summarize how many times the difference < 2 or < 3
df_diff <- boxscore_step1 %>%
  group_by(GameCode) %>%
  summarize(point_diff = abs(diff(PTS))) %>%
  ungroup()

df_diff %>%
  summarize(
    total_games = n(),
    n_lt_2 = sum(point_diff < 2),
    pct_lt_2 = mean(point_diff < 2) * 100,
    n_lt_3 = sum(point_diff < 3),
    pct_lt_3 = mean(point_diff < 3) * 100
  )

boxscore_opponent <- boxscore_step1 %>%
  # Rename the columns we want from the opponent
  rename_with(
    ~ paste0("Opp_", .),
    c("TeamCode", "Seconds", "PTS", "2PM", "2PA", "3PM", "3PA", 
      "FTM", "FTA", "OREB", "DREB", "REB", "AST", "STL", "TO", 
      "BLK", "BLKA", "FC", "FD", "PIR", "FG%", "2P%", "3P%", "FT%", 
      'FGA', "FGM", "eFG", "Possessions", "TOVpct", "ORBpct", "FTR")
  ) %>%
  select(SeasonCode, GameCode, starts_with("Opp_"))

boxscore_with_opponent <- boxscore_step1 %>%
  left_join(
    boxscore_opponent,
    by = c("SeasonCode", "GameCode")
  ) %>%
  
  # Keep only the rows where the team is different from the Opp_team
  filter(TeamCode != Opp_TeamCode) %>%
  distinct(SeasonCode, GameCode, TeamCode, .keep_all = TRUE)

boxscore_with_opponent <- boxscore_with_opponent %>%
  mutate(
    ORBpct = OREB / (FGA - FGM),
    DRPpct     = 1 - (Opp_OREB / (Opp_FGA - Opp_FGM)),
    FGAD = FGA - Opp_FGM - Opp_TO - REB + TO,
    TeamRebounds = FGAD - 0.45 * Opp_FTM + 0.45 * FTA,
    AcquiredPossession = Opp_TO + DREB + Opp_FGM + 0.45 * Opp_FTM,
    Opp_TOVpct= (Opp_TO)/(AcquiredPossession),
    win = if_else(PTS > Opp_PTS, 1, 0)
  )

df <- boxscore_with_opponent %>%
  mutate(
    D_AST  = AST   - Opp_AST,
    D_3PM  = `3PM` - Opp_3PM
  )

team_season_summary <- boxscore_with_opponent %>%
  group_by(SeasonCode, TeamCode) %>%
  summarize(
    total_FTA                 = sum(FTA, na.rm = TRUE),
    total_Opp_FTA             = sum(Opp_FTA, na.rm = TRUE),
    total_Opp_AST             = sum(Opp_AST, na.rm = TRUE),
    total_AST                 = sum(AST, na.rm = TRUE),
    total_TOV                 = sum(TO, na.rm = TRUE),
    total_OREB                = sum(OREB, na.rm = TRUE),
    total_Opp_OREB            = sum(Opp_OREB, na.rm = TRUE),
    total_3PM                 = sum(`3PM`, na.rm = TRUE),
    total_2PM                 = sum(`2PM`, na.rm = TRUE),
    total_FGA                 = sum(FGA, na.rm = TRUE),
    total_Opp_FGA             = sum(Opp_FGA, na.rm = TRUE),
    total_FGM                 = sum(FGM, na.rm = TRUE),
    total_FTM                 = sum(FTM, na.rm = TRUE),
    total_OTOV                = sum(Opp_TO, na.rm = TRUE),
    total_DREB                = sum(DREB, na.rm = TRUE),
    total_Opp_DREB            = sum(Opp_DREB, na.rm = TRUE),
    total_TEAM_R              = sum(TeamRebounds, na.rm = TRUE),
    total_OFGM                = sum(Opp_FGM, na.rm = TRUE),
    total_OFTM                = sum(Opp_FTM, na.rm = TRUE),
    total_OX3P                = sum(Opp_3PM, na.rm = TRUE),
    total_OX2P                = sum(Opp_2PM, na.rm = TRUE),
    total_O2PA                = sum(Opp_2PA, na.rm = TRUE),
    total_FC                  = sum(FC, na.rm = TRUE),
    total_Opp_FC              = sum(Opp_FC, na.rm = TRUE),
    total_BLK                 = sum(BLK, na.rm = TRUE),
    total_Opp_BLK             = sum(Opp_BLK, na.rm = TRUE),
    total_STL                 = sum(STL, na.rm = TRUE),
    total_Opp_STL             = sum(Opp_STL, na.rm = TRUE),
    total_wins                = sum(win, na.rm = TRUE),
    total_points_for          = sum(PTS, na.rm = TRUE),
    total_points_against      = sum(Opp_PTS, na.rm = TRUE),
    total_possessions_for     = sum(Possessions, na.rm = TRUE),
    total_possessions_against = sum(AcquiredPossession, na.rm = TRUE),
    total_PIR                 = sum(PIR, na.rm = TRUE),
    total_PIR_against         = sum(Opp_PIR, na.rm = TRUE),
    games_played              = n()
  ) %>%
  mutate(
    W. = total_wins/34, 
    total_FGMISS = total_FGA - total_FGM,
    total_Opp_FGMISS = total_Opp_FGA - total_OFGM,
    total_FTMISS = total_FTA - total_FTM,
    total_Opp_FTMISS = total_Opp_FTA - total_OFTM,
    offensive_eff = total_points_for / total_possessions_for,
    defensive_eff = total_points_against / total_possessions_against,
    pir_factor = total_PIR - total_PIR_against,
    eff = offensive_eff - defensive_eff,
    W_scor = (total_3PM * 0.059) +
      (total_2PM * 0.027) +
      (total_FTM  * 0.016) -
      (total_FGMISS  * 0.036) -
      (total_FTMISS  * 0.016),
    W_pos_st =  0.036 * (total_OREB - total_OTOV + total_DREB + total_STL),
    W_pfblk = (total_BLK * 0.017) - (total_FC * 0.016),
    W_all = W_scor + W_pos_st + W_pfblk,
    Opp_W_scor = (total_OX3P * 0.059) +
      (total_OX2P * 0.027) +
      (total_OFTM  * 0.016) -
      (total_Opp_FGMISS  * 0.036) -
      (total_Opp_FTMISS  * 0.016),
    Opp_W_pos_st =  0.036 * (total_Opp_OREB - total_TOV + total_Opp_DREB + total_Opp_STL),
    Opp_W_pfblk = (total_Opp_BLK * 0.017) - (total_Opp_FC * 0.016),
    Opp_W_all = Opp_W_scor + Opp_W_pos_st + Opp_W_pfblk, 
    linearized_ws = 34/2 + W_all - Opp_W_all
  )

## ------------------------------------------------------------------------
#CORRELATION ANALYSIS 
## ------------------------------------------------------------------------
# Correlationo matrix for NBA seasons 2022-2025
# Subset and calculate correlation matrix

datacor00 = subset(team_season_summary,select=c(W.,total_DREB, total_FGMISS, total_AST, total_points_for,total_TOV,total_FC,
                                                total_OREB, total_STL, total_BLK, total_FTMISS))
colnames(datacor00) <- c("W.", "DRB", "FGMISS", "AST", "PTS", "TOV","PF", "ORB", "STL", "BLK", "FTMISS") # same name as NBA file
datacor00 = na.omit(datacor00)
datacor00 <- na.omit(datacor00)
cor.datacor <- round(cor(datacor00, use = "complete.obs"), 2)

# Melt the matrix and keep factor levels
melted_cor <- as.data.frame(as.table(cor.datacor))
colnames(melted_cor) <- c("Var1", "Var2", "value")
melted_cor$Var1 <- factor(melted_cor$Var1, levels = rownames(cor.datacor))
melted_cor$Var2 <- factor(melted_cor$Var2, levels = colnames(cor.datacor))

# Add matrix coordinates
melted_cor$row <- as.numeric(melted_cor$Var1)
melted_cor$col <- as.numeric(melted_cor$Var2)

# Keep only the lower triangle
lower_tri <- subset(melted_cor, row > col)

# Plot: heatmap + value labels on the same tiles (cleaner layout)
cor_plot <- ggplot(lower_tri, aes(x = Var2, y = Var1, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = value), color = "black", size = 4) +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1), space = "Lab",
                       name = "Pearson\nCorrelation") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12)
  ) +
  coord_fixed() +
  labs(x = "", y = "") +
  scale_y_discrete(limits = rev(levels(factor(melted_cor$Var1))))

#ggsave("cor_heatmap_EL.pdf", cor_plot, width = 8, height = 6)
#ggsave("../output/figure_3.png", plot = cor_plot,
#       width = 7, height = 5, dpi = 800, device = "png", bg = "white")

## ------------------------------------------------------------------------
# Results for EuroLeague seasons 2022-2025

team_season_summary$demeaned_eff = team_season_summary$eff - mean(team_season_summary$eff)

eff_model <- lm(total_wins ~ demeaned_eff, data = team_season_summary)
summary(eff_model)

eff_model1 <- lm(W. ~ demeaned_eff, data = team_season_summary)
summary(eff_model1)

pir_model_wins <- lm(total_wins ~ pir_factor, data = team_season_summary)
summary(pir_model_wins)

team_season_summary$pred_eff <- predict(eff_model)
team_season_summary$pred_pir <- predict(pir_model_wins)

encompassing_model <- lm(total_wins ~ - 1 + pred_eff + pred_pir, 
                          data = team_season_summary)
summary(encompassing_model)

## ------------------------------------------------------------------------
# REGRESSIONS WS with FOULS and AST
## ------------------------------------------------------------------------
reg_op1 <- lm(
  total_wins ~ demeaned_eff + I(total_AST - total_Opp_AST) + I(total_FC - total_Opp_FC),
  data = team_season_summary
)
summary(reg_op1)

## ------------------------------------------------------------------------
# MODEL INTEPRETATION
## ------------------------------------------------------------------------
pred_vs_linearizedws = team_season_summary %>%
  select(TeamCode, total_wins, pred_eff, linearized_ws)

lims <- range(
  c(
    pred_vs_linearizedws$linearized_ws,
    pred_vs_linearizedws$pred_eff,
    subset(pred_vs_linearizedws, grepl("^VIR_", TeamCode))$total_wins
  ),
  na.rm = TRUE
)

## FIGURE: PREDICTED WINSCORE VS LINEARIZED WINSCORE -----------------------
lin_plot <- ggplot(pred_vs_linearizedws, aes(x = linearized_ws)) +
  geom_point(aes(y = pred_eff), color = "blue", alpha = 1, size = 5) +
  geom_point(
    data = subset(pred_vs_linearizedws, grepl("^VIR_", TeamCode)),
    aes(y = total_wins),
    color = "darkgreen",
    size = 3
  ) +
  geom_text(
    data = subset(pred_vs_linearizedws, grepl("^VIR_", TeamCode)),
    aes(y = total_wins, label = "VIR"),
    color = "darkgreen",
    vjust = -1,
    size = 3
  ) +
  xlim(lims) +
  ylim(lims) +
  coord_fixed(ratio = 1) +
  labs(
    title = "WINSCORE vs Linearized Model Values",
    y = "WINSCORE",
    x = "LINEARIZED",
    caption = "Green Dots: Virtus Bologna (VIR)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

#print(lin_plot)

#ggsave("../output/el_winscore_linearized.png", plot = lin_plot,
#       width = 7, height = 5, dpi = 800, device = "png", bg = "white")

## ------------------------------------------------------------------------
# DETERMINISTIC  SIMULATION
## ------------------------------------------------------------------------
#baseline no shock, specify values for each stats 
 
TOV <- mean(team_season_summary$total_TOV, na.rm=TRUE)
ORB <- mean(team_season_summary$total_OREB, na.rm=TRUE)
X3P <- mean(team_season_summary$total_3PM, na.rm=TRUE)
X2P <- mean(team_season_summary$total_2PM, na.rm=TRUE)
FGMISS <- mean(team_season_summary$total_FGA, na.rm=TRUE) - mean(team_season_summary$total_FGM, na.rm=TRUE)
FGA <- X3P + X2P + FGMISS
FTM <- mean(team_season_summary$total_FTM, na.rm=TRUE)
FTA <- mean(team_season_summary$total_FTA, na.rm=TRUE)
OTOV <- mean(team_season_summary$total_OTOV, na.rm=TRUE)
DRB <- mean(team_season_summary$total_DREB, na.rm=TRUE)
TEAM_R <- mean(team_season_summary$total_TEAM_R, na.rm=TRUE)
OFGM <- mean(team_season_summary$total_OFGM, na.rm=TRUE)
OFTM <- mean(team_season_summary$total_OFTM, na.rm=TRUE)
OX3P <- mean(team_season_summary$total_OX3P, na.rm=TRUE)
OX2P <- mean(team_season_summary$total_OX2P, na.rm=TRUE)

# identities
PTS=3*X3P+2*X2P+1*FTM
empl_poss=FGA + 0.44*FTA + TOV - ORB
pts_poss=PTS/empl_poss
OPTS=3*OX3P+2*OX2P+1*OFTM
acq_poss=OTOV + DRB+TEAM_R+ OFGM + 0.45*OFTM
ptsall_poss=OPTS/acq_poss

# ALTERNATIVE scenario
TOV_AL <- TOV 
ORB_AL <- ORB 
X3P_AL <- X3P 
X2P_AL <- X2P
FGMISS_AL <- FGMISS 
FGA_AL <- X3P_AL + X2P_AL + FGMISS_AL
FTM_AL <- FTM
FTA_AL <- FTA
OTOV_AL <- OTOV + 1
DRB_AL <- DRB
TEAM_R_AL <- TEAM_R
OFGM_AL <- OFGM
OFTM_AL <- OFTM
OX3P_AL <- OX3P
OX2P_AL <- OX2P

# identities
PTS_AL=3*X3P_AL+2*X2P_AL+1*FTM_AL
empl_poss_AL=FGA_AL + 0.44*FTA_AL + TOV_AL - ORB_AL
pts_poss_AL=PTS_AL/empl_poss_AL
OPTS_AL=3*OX3P_AL+2*OX2P_AL+1*OFTM_AL
acq_poss_AL=OTOV_AL + DRB_AL + TEAM_R_AL + OFGM_AL + 0.45*OFTM_AL
ptsall_poss_AL=OPTS_AL/acq_poss_AL

# now add the last equation and simulate WINS under the two scenarios 
W_BL <- eff_model$coefficients[1] + eff_model$coefficients[2]*(pts_poss-ptsall_poss)
W_AL <- eff_model$coefficients[1] + eff_model$coefficients[2]*(pts_poss_AL-ptsall_poss_AL)
VAL=W_AL-W_BL
VAL 

## ------------------------------------------------------------------------
# MODEL REFINEMENTS 
## ------------------------------------------------------------------------

#PERSONAL FOULS AND BLOCKED SHOTS
Reg_PF_OLS <- lm(total_OFTM ~ total_FC, data = team_season_summary)
summary(Reg_PF_OLS)

Reg_PF_OLS <- lm(total_OX2P ~ total_O2PA + total_BLK, data = team_season_summary)
summary(Reg_PF_OLS)

# Need this dataset to replicate Table 5 in code WS_Players_EL.R
write.xlsx(
  team_season_summary, 
  file = paste0("../data/raw/team_season_summary_raw_RS_2024", ".xlsx"), 
  na.string = "NA"
)
