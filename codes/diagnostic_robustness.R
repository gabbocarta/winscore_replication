########################################################################
# Diagnostics and robustness checks
#
# This script centralizes the diagnostics reported in the appendix.
# Step 1 covers the equality between employed and acquired possessions
# for NBA and Euroleague team-season observations.
########################################################################

## ------------------------------------------------------------------------
# PATH SETUP
## ------------------------------------------------------------------------

# Make the script work both when sourced from RStudio and when run with Rscript.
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

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Package 'ggplot2' is required for diagnostic plots.")
}
if (!requireNamespace("openxlsx", quietly = TRUE)) {
  stop("Package 'openxlsx' is required to read Euroleague team-season data.")
}
if (!requireNamespace("dplyr", quietly = TRUE)) {
  stop("Package 'dplyr' is required for edge-case diagnostics.")
}
if (!requireNamespace("tidyr", quietly = TRUE)) {
  stop("Package 'tidyr' is required for edge-case diagnostics.")
}
if (!requireNamespace("stringr", quietly = TRUE)) {
  stop("Package 'stringr' is required for edge-case diagnostics.")
}

output_dir <- "../output"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

## ------------------------------------------------------------------------
# HELPER FUNCTIONS
## ------------------------------------------------------------------------

# Keep a compact numerical diagnostic behind each possession-symmetry plot.
summarize_possession_symmetry <- function(data, employed_col, acquired_col,
                                          sample_name, games_col = NULL) {
  employed <- data[[employed_col]]
  acquired <- data[[acquired_col]]
  ok <- is.finite(employed) & is.finite(acquired)
  diff <- acquired[ok] - employed[ok]
  games <- if (!is.null(games_col)) data[[games_col]][ok] else rep(NA_real_, length(diff))
  per_game_diff <- if (all(is.na(games))) rep(NA_real_, length(diff)) else diff / games
  relative_diff <- diff / employed[ok]

  data.frame(
    sample = sample_name,
    observations = sum(ok),
    mean_difference = mean(diff),
    mean_difference_per_game = mean(per_game_diff, na.rm = TRUE),
    mean_relative_difference = mean(relative_diff, na.rm = TRUE),
    sd_difference = stats::sd(diff),
    min_difference = min(diff),
    median_difference = stats::median(diff),
    max_difference = max(diff),
    correlation = stats::cor(employed[ok], acquired[ok]),
    stringsAsFactors = FALSE
  )
}

# Use the same visual convention for NBA and Euroleague possession checks.
make_possession_plot <- function(data, employed_col, acquired_col) {
  plot_data <- data[
    is.finite(data[[employed_col]]) & is.finite(data[[acquired_col]]),
  ]

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = .data[[employed_col]], y = .data[[acquired_col]])
  ) +
    ggplot2::geom_point(size = 1.8, color = "#5a9ecf") +
    ggplot2::geom_abline(
      intercept = 0,
      slope = 1,
      linetype = "dashed",
      color = "gray45"
    ) +
    ggplot2::geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = FALSE,
      color = "darkblue",
      linewidth = 0.7
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::labs(x = NULL, y = NULL)
}

# Jarque-Bera normality test implemented directly to avoid extra dependencies.
jarque_bera_test <- function(residuals) {
  residuals <- stats::na.omit(residuals)
  residual_mean <- mean(residuals)
  residual_m2 <- mean((residuals - residual_mean)^2)
  residual_m3 <- mean((residuals - residual_mean)^3)
  residual_m4 <- mean((residuals - residual_mean)^4)
  residual_skewness <- residual_m3 / residual_m2^(3 / 2)
  residual_kurtosis <- residual_m4 / residual_m2^2
  jb_statistic <- length(residuals) / 6 *
    (residual_skewness^2 + (residual_kurtosis - 3)^2 / 4)

  c(
    jb_statistic = jb_statistic,
    jb_p_value = stats::pchisq(jb_statistic, df = 2, lower.tail = FALSE)
  )
}

# Metrics reported in the residual-diagnostics appendix table.
residual_metrics <- function(model, residuals) {
  jb <- jarque_bera_test(residuals)
  data.frame(
    model = model,
    observations = length(stats::na.omit(residuals)),
    mean_residual = mean(residuals, na.rm = TRUE),
    sd_residual = stats::sd(residuals, na.rm = TRUE),
    rmse = sqrt(mean(residuals^2, na.rm = TRUE)),
    mae = mean(abs(residuals), na.rm = TRUE),
    min_residual = min(residuals, na.rm = TRUE),
    median_residual = stats::median(residuals, na.rm = TRUE),
    max_residual = max(residuals, na.rm = TRUE),
    jb_statistic = jb[["jb_statistic"]],
    jb_p_value = jb[["jb_p_value"]],
    stringsAsFactors = FALSE
  )
}

# Box/jitter plot comparing residual distributions for WinScore and PIR.
make_residual_comparison_plot <- function(plot_data) {
  ggplot2::ggplot(plot_data, ggplot2::aes(x = model, y = residual)) +
    ggplot2::geom_hline(yintercept = 0, color = "gray45", linetype = "dashed") +
    ggplot2::geom_boxplot(fill = "gray90", color = "gray35", outlier.shape = NA) +
    ggplot2::geom_jitter(width = 0.12, color = "blue", alpha = 0.35, size = 1.8) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = NULL, x = "", y = "")
}

# Q-Q plot comparing residual normality visually for WinScore and PIR.
make_residual_qq_plot <- function(data, winscore_resid_col, pir_resid_col) {
  ggplot2::ggplot() +
    ggplot2::stat_qq(
      data = data,
      ggplot2::aes(sample = .data[[winscore_resid_col]], color = "WinScore efficiency"),
      alpha = 0.45,
      size = 1.2,
      shape = 16
    ) +
    ggplot2::stat_qq(
      data = data,
      ggplot2::aes(sample = .data[[pir_resid_col]], color = "PIR"),
      alpha = 0.45,
      size = 1.2,
      shape = 17
    ) +
    ggplot2::stat_qq_line(color = "gray45", linetype = "dashed") +
    ggplot2::scale_color_manual(values = c("WinScore efficiency" = "blue", "PIR" = "red")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = c(0.82, 0.18),
      legend.background = ggplot2::element_rect(fill = "white", color = "gray80"),
      legend.title = ggplot2::element_blank()
    ) +
    ggplot2::labs(title = NULL, x = NULL, y = NULL, color = NULL)
}

# Estimate residual diagnostics for one sample and write the two appendix plots.
run_residual_analysis <- function(data, sample_label, file_prefix,
                                  wins_col, eff_col, pir_col,
                                  comparison_figure, qq_figure) {
  winscore_model <- lm(data[[wins_col]] ~ data[[eff_col]])
  pir_model <- lm(data[[wins_col]] ~ data[[pir_col]])

  data$fitted_winscore_residual_model <- stats::fitted(winscore_model)
  data$resid_winscore <- stats::residuals(winscore_model)
  data$fitted_pir_residual_model <- stats::fitted(pir_model)
  data$resid_pir <- stats::residuals(pir_model)

  residual_summary <- rbind(
    residual_metrics(
      paste(sample_label, "WinScore efficiency model"),
      data$resid_winscore
    ),
    residual_metrics(
      paste(sample_label, "PIR model"),
      data$resid_pir
    )
  )

  residual_long <- rbind(
    data.frame(model = "WinScore efficiency", residual = data$resid_winscore),
    data.frame(model = "PIR", residual = data$resid_pir)
  )

  residual_comparison_plot <- make_residual_comparison_plot(residual_long)
  residual_qq_plot <- make_residual_qq_plot(data, "resid_winscore", "resid_pir")

  ggplot2::ggsave(
    file.path(output_dir, comparison_figure),
    plot = residual_comparison_plot,
    width = 7,
    height = 5,
    dpi = 800,
    device = "png",
    bg = "white"
  )

  ggplot2::ggsave(
    file.path(output_dir, qq_figure),
    plot = residual_qq_plot,
    width = 7,
    height = 5,
    dpi = 800,
    device = "png",
    bg = "white"
  )

  list(
    data = data,
    winscore_model = winscore_model,
    pir_model = pir_model,
    summary = residual_summary,
    comparison_plot = residual_comparison_plot,
    qq_plot = residual_qq_plot
  )
}

## ------------------------------------------------------------------------
# 1. EQUALITY BETWEEN EMPLOYED AND ACQUIRED POSSESSIONS
## ------------------------------------------------------------------------

## NBA --------------------------------------------------------------------

# Load team-season NBA data.
NBAdata <- read.csv(
  "../data/cleaned/Teams_overall2026.csv",
  header = TRUE,
  stringsAsFactors = FALSE,
  sep = ","
)

# Recreate the possession variables used in the Winscore team regressions.
NBAdata$empl_poss <- NBAdata$FGA + 0.44 * NBAdata$FTA + NBAdata$TOV - NBAdata$ORB
NBAdata$FGAD <- NBAdata$FGA - NBAdata$OFG - NBAdata$OTOV - NBAdata$TRB + NBAdata$TOV
NBAdata$TEAM_R <- NBAdata$FGAD - 0.45 * NBAdata$OFT + 0.45 * NBAdata$FTA
NBAdata$acq_poss <- NBAdata$OTOV + NBAdata$DRB + NBAdata$TEAM_R +
  NBAdata$OFG + 0.45 * NBAdata$OFT
NBAdata$ptsxposs <- NBAdata$PTS / NBAdata$empl_poss
NBAdata$ptsall_poss <- NBAdata$OPTS / NBAdata$acq_poss
NBAdata$eff <- NBAdata$ptsxposs - NBAdata$ptsall_poss
NBAdata$W. <- NBAdata$W / (NBAdata$W + NBAdata$L)
NBAdata$FGMISS <- NBAdata$FGA - NBAdata$FG
NBAdata$FTMISS <- NBAdata$FTA - NBAdata$FT
NBAdata$OFGMISS <- NBAdata$OFGA - NBAdata$OFG
NBAdata$OFTMISS <- NBAdata$OFTA - NBAdata$OFT
NBAdata$MISS <- NBAdata$FGMISS + NBAdata$FTMISS
NBAdata$OMISS <- NBAdata$OFGMISS + NBAdata$OFTMISS
NBAdata$PIR_eff <- NBAdata$PTS + NBAdata$TRB + NBAdata$STL + NBAdata$BLK -
  NBAdata$MISS - NBAdata$TOV
NBAdata$PIR_eff_o <- NBAdata$OPTS + NBAdata$OTRB + NBAdata$OSTL + NBAdata$OBLK -
  NBAdata$OMISS - NBAdata$OTOV
NBAdata$PIR_d <- NBAdata$PIR_eff - NBAdata$PIR_eff_o

# Store the numerical diagnostic and save the appendix figure.
nba_possession_summary <- summarize_possession_symmetry(
  NBAdata,
  "empl_poss",
  "acq_poss",
  "NBA 1980-2025",
  "G"
)

nba_empl_acq_poss_plot <- make_possession_plot(
  NBAdata,
  "empl_poss",
  "acq_poss"
)

ggplot2::ggsave(
  file.path(output_dir, "figure_5.png"),
  plot = nba_empl_acq_poss_plot,
  width = 7,
  height = 5,
  dpi = 800,
  device = "png",
  bg = "white"
)

## Euroleague --------------------------------------------------------------

# Load the already aggregated Euroleague team-season data created by
# WS_Teams_EL.R. It contains employed and acquired possessions by team-season.
team_season_summary <- openxlsx::read.xlsx(
  "../data/raw/team_season_summary_raw_RS_2024.xlsx"
)

# Store the numerical diagnostic and save the appendix figure.
el_possession_summary <- summarize_possession_symmetry(
  team_season_summary,
  "total_possessions_for",
  "total_possessions_against",
  "Euroleague 2022-2024",
  "games_played"
)

el_empl_acq_poss_plot <- make_possession_plot(
  team_season_summary,
  "total_possessions_for",
  "total_possessions_against"
)

ggplot2::ggsave(
  file.path(output_dir, "figure_6.png"),
  plot = el_empl_acq_poss_plot,
  width = 7,
  height = 5,
  dpi = 800,
  device = "png",
  bg = "white"
)

# No appendix table is reported for the possession-symmetry diagnostic.
# The relevant appendix outputs are the two figures:
#   Figure label: fig:nba_empl_acq_poss -> output/figure_5.png
#   Figure label: fig:el_empl_acq_poss  -> output/figure_6.png
# This dataframe is kept only as an internal numerical check behind the plots.
possession_symmetry_summary <- rbind(
  nba_possession_summary,
  el_possession_summary
)

## ------------------------------------------------------------------------
# 2. STABILITY OF THE WINSCORE EFFICIENCY COEFFICIENT ACROSS LEAGUES
## ------------------------------------------------------------------------

# The appendix compares the slope linking efficiency per game to win
# percentage across NBA and Euroleague samples. The restricted model imposes
# a common slope. The unrestricted model adds the interaction between
# efficiency and the NBA dummy, allowing the NBA slope to differ.

# Prepare the two NBA subsamples used in the paper.
SUBSET_2022_2025 <- subset(NBAdata, Season <= 2025 & Season > 2021)
SUBSET_2022_2025$effdm <- SUBSET_2022_2025$eff -
  mean(SUBSET_2022_2025$eff, na.rm = TRUE)
SUBSET_2022_2025$eff_pg <- SUBSET_2022_2025$effdm / SUBSET_2022_2025$G

SUBSET_1994_2005 <- subset(NBAdata, Season > 1993 & Season < 2006 & Season != 1999)
SUBSET_1994_2005$effdm <- SUBSET_1994_2005$eff -
  mean(SUBSET_1994_2005$eff, na.rm = TRUE)
SUBSET_1994_2005$eff_pg <- SUBSET_1994_2005$effdm / SUBSET_1994_2005$G

# Prepare Euroleague efficiency per game using the already demeaned
# efficiency variable from the team-season dataset.
team_season_summary$eff_pg <- team_season_summary$demeaned_eff /
  team_season_summary$games_played

# Run the nested-model F-test for one NBA sample against the Euroleague sample.
run_efficiency_slope_test <- function(nba_sample, sample_label) {
  pooled_data <- rbind(
    data.frame(
      win_pct = nba_sample$W.,
      efficiency_pg = nba_sample$eff_pg,
      nba_dummy = 1
    ),
    data.frame(
      win_pct = team_season_summary$W.,
      efficiency_pg = team_season_summary$eff_pg,
      nba_dummy = 0
    )
  )

  restricted_model <- lm(win_pct ~ efficiency_pg + nba_dummy, data = pooled_data)
  unrestricted_model <- lm(win_pct ~ efficiency_pg * nba_dummy, data = pooled_data)
  test <- anova(restricted_model, unrestricted_model)

  data.frame(
    comparison = sample_label,
    restricted_residual_df = test$Res.Df[1],
    unrestricted_residual_df = test$Res.Df[2],
    numerator_df = test$Df[2],
    denominator_df = test$Res.Df[2],
    rss_restricted = test$RSS[1],
    rss_unrestricted = test$RSS[2],
    f_statistic = test$F[2],
    p_value = test$`Pr(>F)`[2],
    stringsAsFactors = FALSE
  )
}

# Appendix Table: tab:chow_efficiency_slopes
# This dataframe contains the Chow-type F-tests for equality of efficiency
# slopes between each NBA sample and the Euroleague sample.
efficiency_slope_tests <- rbind(
  run_efficiency_slope_test(
    SUBSET_1994_2005,
    "NBA 1994-2005 vs Euroleague 2022-2024"
  ),
  run_efficiency_slope_test(
    SUBSET_2022_2025,
    "NBA 2022-2025 vs Euroleague 2022-2024"
  )
)

## ------------------------------------------------------------------------
# 3. RESIDUAL ANALYSIS
## ------------------------------------------------------------------------

# The appendix residual diagnostics compare win-percentage residuals from:
#   1. WinScore efficiency regressions;
#   2. PIR regressions.
# For consistency with the appendix, the NBA models use demeaned efficiency
# and demeaned PIR. The Euroleague models use demeaned efficiency and PIR.

## NBA 1994-2005, excluding 1999 -----------------------------------------

SUBSET_1994_2005$PIR_d_dm <- SUBSET_1994_2005$PIR_d -
  mean(SUBSET_1994_2005$PIR_d, na.rm = TRUE)

nba_residual_1994_2005 <- run_residual_analysis(
  SUBSET_1994_2005,
  "NBA 1994-2005 excluding 1999",
  "nba_1994_2005_excl_1999",
  "W.",
  "effdm",
  "PIR_d_dm",
  "figure_7.png",
  "figure_8.png"
)

## NBA 2022-2025 ----------------------------------------------------------

SUBSET_2022_2025$PIR_d_dm <- SUBSET_2022_2025$PIR_d -
  mean(SUBSET_2022_2025$PIR_d, na.rm = TRUE)

nba_residual_2022_2025 <- run_residual_analysis(
  SUBSET_2022_2025,
  "NBA 2022-2025",
  "nba_2022_2025",
  "W.",
  "effdm",
  "PIR_d_dm",
  "figure_9.png",
  "figure_10.png"
)

## Euroleague 2022-2024 ---------------------------------------------------

team_season_summary$demeaned_pir_factor <- team_season_summary$pir_factor -
  mean(team_season_summary$pir_factor, na.rm = TRUE)

el_residual_analysis <- run_residual_analysis(
  team_season_summary,
  "Euroleague",
  "el",
  "W.",
  "demeaned_eff",
  "demeaned_pir_factor",
  "figure_11.png",
  "figure_12.png"
)

# Appendix Table: tab:residual_diagnostics
# Appendix Figures:
#   fig:residual_nba_1994_2005 -> output/figure_7.png and output/figure_8.png
#   fig:residual_nba_2022_2025 -> output/figure_9.png and output/figure_10.png
#   fig:residual_el_2022_2025  -> output/figure_11.png and output/figure_12.png
# This dataframe contains the residual diagnostics for the WinScore efficiency
# and PIR models in the two NBA samples and the Euroleague sample.
residual_diagnostics <- rbind(
  nba_residual_1994_2005$summary,
  nba_residual_2022_2025$summary,
  el_residual_analysis$summary
)

## ------------------------------------------------------------------------
# 4. ALTERNATIVE EFFICIENCY MEASURES
## ------------------------------------------------------------------------

# This section reproduces the robustness checks against alternative
# performance measures:
#   1. Four Factors: eFG%, TOV%, ORB%, FTr;
#   2. OBPM, DBPM, BPM, VORP aggregated from player-level data.
#
# For NBA, OBPM/DBPM/BPM/VORP are read from local Basketball-Reference
# advanced-stat CSV files stored in data/raw/nba_bref_advanced.
# For Euroleague, they are read from the local Hack a Stat CSV file stored
# in data/raw/hackastat. In both cases, OBPM, DBPM, and BPM are aggregated
# as minutes-weighted team averages, while VORP is summed because it is a
# cumulative value measure.

## Helper functions --------------------------------------------------------

significance_stars <- function(p_value) {
  ifelse(
    p_value < 0.001, "***",
    ifelse(p_value < 0.01, "**",
           ifelse(p_value < 0.05, "*",
                  ifelse(p_value < 0.1, ".", "")))
  )
}

weighted_mean <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

simple_regression_row <- function(sample, measure, model) {
  model_summary <- summary(model)
  coef_table <- coef(model_summary)
  main_coef <- coef_table[2, ]

  data.frame(
    sample = sample,
    measure = measure,
    reg_coefficient = unname(main_coef[["Estimate"]]),
    reg_se = unname(main_coef[["Std. Error"]]),
    reg_p_value = unname(main_coef[["Pr(>|t|)"]]),
    reg_stars = significance_stars(unname(main_coef[["Pr(>|t|)"]])),
    adj_r_squared = model_summary$adj.r.squared,
    observations = stats::nobs(model),
    stringsAsFactors = FALSE
  )
}

model_fit_row <- function(sample, measure, model) {
  model_summary <- summary(model)
  data.frame(
    sample = sample,
    measure = measure,
    adj_r_squared = model_summary$adj.r.squared,
    f_statistic = unname(model_summary$fstatistic[["value"]]),
    f_num_df = unname(model_summary$fstatistic[["numdf"]]),
    f_den_df = unname(model_summary$fstatistic[["dendf"]]),
    observations = stats::nobs(model),
    stringsAsFactors = FALSE
  )
}

encompassing_row <- function(sample, measure, model) {
  model_summary <- summary(model)
  coef_table <- coef(model_summary)
  alt_name <- setdiff(rownames(coef_table), "fit_WS1")[1]

  data.frame(
    sample = sample,
    measure = measure,
    winscore_fit = coef_table["fit_WS1", "Estimate"],
    winscore_fit_se = coef_table["fit_WS1", "Std. Error"],
    winscore_fit_p_value = coef_table["fit_WS1", "Pr(>|t|)"],
    winscore_fit_stars = significance_stars(coef_table["fit_WS1", "Pr(>|t|)"]),
    alternative_fit = coef_table[alt_name, "Estimate"],
    alternative_fit_se = coef_table[alt_name, "Std. Error"],
    alternative_fit_p_value = coef_table[alt_name, "Pr(>|t|)"],
    alternative_fit_stars = significance_stars(coef_table[alt_name, "Pr(>|t|)"]),
    adj_r_squared_encompassing = model_summary$adj.r.squared,
    stringsAsFactors = FALSE
  )
}

## Four Factors ------------------------------------------------------------

# Compute Four Factors for the NBA team-season data and copy them into the
# already-created NBA subsamples.
NBAdata$eFG_pct <- (NBAdata$FG + 0.5 * NBAdata$X3P) / NBAdata$FGA
NBAdata$TOV_pct <- NBAdata$TOV / (NBAdata$FGA + 0.44 * NBAdata$FTA + NBAdata$TOV)
NBAdata$ORB_pct <- NBAdata$ORB / (NBAdata$ORB + NBAdata$ODRB)
NBAdata$FTr <- NBAdata$FTA / NBAdata$FGA

SUBSET_2022_2025 <- subset(NBAdata, Season <= 2025 & Season > 2021)
SUBSET_2022_2025$effdm <- SUBSET_2022_2025$eff -
  mean(SUBSET_2022_2025$eff, na.rm = TRUE)
reg_WS1dm_2022_2025 <- lm(W ~ effdm, data = SUBSET_2022_2025)
SUBSET_2022_2025$fit_WS1 <- stats::fitted(reg_WS1dm_2022_2025)

SUBSET_1994_2005 <- subset(NBAdata, Season > 1993 & Season < 2006 & Season != 1999)
SUBSET_1994_2005$effdm <- SUBSET_1994_2005$eff -
  mean(SUBSET_1994_2005$eff, na.rm = TRUE)
reg_WS1_1994_2005 <- lm(W ~ effdm, data = SUBSET_1994_2005)
SUBSET_1994_2005$fit_WS1 <- stats::fitted(reg_WS1_1994_2005)

# Compute Four Factors for the Euroleague team-season data.
team_season_summary$eFG_pct <- (
  team_season_summary$total_FGM + 0.5 * team_season_summary$total_3PM
) / team_season_summary$total_FGA
team_season_summary$TOV_pct <- team_season_summary$total_TOV / (
  team_season_summary$total_FGA +
    0.44 * team_season_summary$total_FTA +
    team_season_summary$total_TOV
)
team_season_summary$ORB_pct <- team_season_summary$total_OREB / (
  team_season_summary$total_OREB + team_season_summary$total_Opp_DREB
)
team_season_summary$FTr <- team_season_summary$total_FTA /
  team_season_summary$total_FGA

reg_WS1_EL <- lm(total_wins ~ demeaned_eff, data = team_season_summary)
team_season_summary$fit_WS1 <- stats::fitted(reg_WS1_EL)

# Simple Four Factors models.
reg_four_factors_2022_2025 <- lm(
  W ~ eFG_pct + TOV_pct + ORB_pct + FTr,
  data = SUBSET_2022_2025
)
SUBSET_2022_2025$fit_four_factors <- stats::fitted(reg_four_factors_2022_2025)
reg_enc_four_factors_2022_2025 <- lm(
  W ~ fit_WS1 + fit_four_factors - 1,
  data = SUBSET_2022_2025
)

reg_four_factors_1994_2005 <- lm(
  W ~ eFG_pct + TOV_pct + ORB_pct + FTr,
  data = SUBSET_1994_2005
)
SUBSET_1994_2005$fit_four_factors <- stats::fitted(reg_four_factors_1994_2005)
reg_enc_four_factors_1994_2005 <- lm(
  W ~ fit_WS1 + fit_four_factors - 1,
  data = SUBSET_1994_2005
)

four_factors_model_EL <- lm(
  total_wins ~ eFG_pct + TOV_pct + ORB_pct + FTr,
  data = team_season_summary
)
team_season_summary$pred_four_factors <- stats::fitted(four_factors_model_EL)
encompassing_four_factors_model_EL <- lm(
  total_wins ~ fit_WS1 + pred_four_factors - 1,
  data = team_season_summary
)

# Appendix Tables:
#   tab:four_factors_nba_results
#   tab:four_factors_euroleague_results
# This dataframe contains the coefficient rows in the Four Factors regressions.
four_factors_coefficients <- rbind(
  data.frame(
    sample = "NBA 2022-2025",
    variable = rownames(coef(summary(reg_four_factors_2022_2025))),
    coef(summary(reg_four_factors_2022_2025)),
    row.names = NULL
  ),
  data.frame(
    sample = "NBA 1994-2005",
    variable = rownames(coef(summary(reg_four_factors_1994_2005))),
    coef(summary(reg_four_factors_1994_2005)),
    row.names = NULL
  ),
  data.frame(
    sample = "Euroleague 2022-2024",
    variable = rownames(coef(summary(four_factors_model_EL))),
    coef(summary(four_factors_model_EL)),
    row.names = NULL
  )
)

# Appendix Tables:
#   tab:four_factors_nba_results
#   tab:four_factors_euroleague_results
# This dataframe contains the model-level fit statistics for the Four Factors
# regressions.
four_factors_model_fit <- rbind(
  model_fit_row("NBA 2022-2025", "Four Factors", reg_four_factors_2022_2025),
  model_fit_row("NBA 1994-2005", "Four Factors", reg_four_factors_1994_2005),
  model_fit_row("Euroleague 2022-2024", "Four Factors", four_factors_model_EL)
)

# Appendix Tables:
#   tab:four_factors_nba_results
#   tab:four_factors_euroleague_results
# This dataframe contains the encompassing-test coefficients comparing
# WinScore fitted wins with Four Factors fitted wins.
four_factors_encompassing_results <- rbind(
  encompassing_row("NBA 2022-2025", "Four Factors", reg_enc_four_factors_2022_2025),
  encompassing_row("NBA 1994-2005", "Four Factors", reg_enc_four_factors_1994_2005),
  encompassing_row("Euroleague 2022-2024", "Four Factors", encompassing_four_factors_model_EL)
)

## NBA Basketball-Reference BPM-family measures ---------------------------

nba_team_from_bref_abbrev <- function(tm, season) {
  static_map <- c(
    ATL = "Atlanta Hawks",
    BOS = "Boston Celtics",
    BRK = "Brooklyn Nets",
    NJN = "New Jersey Nets",
    CHH = "Charlotte Hornets",
    CHO = "Charlotte Hornets",
    CHI = "Chicago Bulls",
    CLE = "Cleveland Cavaliers",
    DAL = "Dallas Mavericks",
    DEN = "Denver Nuggets",
    DET = "Detroit Pistons",
    GSW = "Golden State Warriors",
    HOU = "Houston Rockets",
    IND = "Indiana Pacers",
    LAC = "Los Angeles Clippers",
    LAL = "Los Angeles Lakers",
    MEM = "Memphis Grizzlies",
    VAN = "Vancouver Grizzlies",
    MIA = "Miami Heat",
    MIL = "Milwaukee Bucks",
    MIN = "Minnesota Timberwolves",
    NYK = "New York Knicks",
    OKC = "Oklahoma City Thunder",
    ORL = "Orlando Magic",
    PHI = "Philadelphia 76ers",
    PHO = "Phoenix Suns",
    POR = "Portland Trail Blazers",
    SAC = "Sacramento Kings",
    SAS = "San Antonio Spurs",
    SEA = "Seattle SuperSonics",
    TOR = "Toronto Raptors",
    UTA = "Utah Jazz",
    WAS = "Washington Wizards",
    WSB = "Washington Bullets"
  )

  if (tm == "CHA" && season <= 2005) return("Charlotte Bobcats")
  if (tm == "CHA" && season > 2005) return("Charlotte Hornets")
  if (tm == "NOH" || tm == "NOK") return("New Orleans Hornets")
  if (tm == "NOP") return("New Orleans Pelicans")

  unname(static_map[tm])
}

read_bref_advanced_players <- function(season) {
  cache_dir <- "../data/raw/nba_bref_advanced"
  cache_file <- file.path(cache_dir, paste0("nba_", season, "_advanced.csv"))

  if (!file.exists(cache_file)) {
    stop(
      "Missing local Basketball-Reference file: ",
      cache_file,
      ". Add the cached CSV before running this diagnostic."
    )
  }

  read.csv(cache_file, stringsAsFactors = FALSE, check.names = FALSE)
}

aggregate_bref_bpm_by_team <- function(seasons) {
  player_tables <- lapply(seasons, function(season) {
    df <- read_bref_advanced_players(season)
    df$Season <- season
    df
  })
  players <- do.call(rbind, player_tables)
  if (!"Tm" %in% names(players) && "Team" %in% names(players)) {
    names(players)[names(players) == "Team"] <- "Tm"
  }

  players <- players[players$Player != "Player" & players$Tm != "TOT", ]
  numeric_cols <- c("MP", "OBPM", "DBPM", "BPM", "VORP")
  players[numeric_cols] <- lapply(players[numeric_cols], function(x) {
    suppressWarnings(as.numeric(gsub(",", "", x)))
  })
  players$Team <- mapply(nba_team_from_bref_abbrev, players$Tm, players$Season)
  players <- players[!is.na(players$Team) & is.finite(players$MP) & players$MP > 0, ]

  team_split <- split(players, list(players$Season, players$Team), drop = TRUE)
  team_bpm <- do.call(rbind, lapply(team_split, function(df) {
    data.frame(
      Season = df$Season[1],
      Team = df$Team[1],
      team_OBPM = weighted_mean(df$OBPM, df$MP),
      team_DBPM = weighted_mean(df$DBPM, df$MP),
      team_BPM = weighted_mean(df$BPM, df$MP),
      team_VORP = sum(df$VORP, na.rm = TRUE)
    )
  }))
  rownames(team_bpm) <- NULL
  team_bpm
}

fit_single_measure_models <- function(data, sample, outcome, measure_specs) {
  rows <- list()
  data_out <- data

  for (measure in names(measure_specs)) {
    raw_col <- measure_specs[[measure]]
    dm_col <- paste0(raw_col, "_dm")
    fit_col <- paste0("fit_", raw_col)

    data_out[[dm_col]] <- data_out[[raw_col]] - mean(data_out[[raw_col]], na.rm = TRUE)
    simple_model <- lm(stats::as.formula(paste(outcome, "~", dm_col)), data = data_out)
    data_out[[fit_col]] <- stats::fitted(simple_model)
    enc_model <- lm(stats::as.formula(paste(outcome, "~ fit_WS1 +", fit_col, "- 1")), data = data_out)

    rows[[measure]] <- cbind(
      simple_regression_row(sample, measure, simple_model),
      encompassing_row(sample, measure, enc_model)[
        c(
          "winscore_fit",
          "winscore_fit_se",
          "winscore_fit_p_value",
          "winscore_fit_stars",
          "alternative_fit",
          "alternative_fit_se",
          "alternative_fit_p_value",
          "alternative_fit_stars",
          "adj_r_squared_encompassing"
        )
      ]
    )
  }

  list(
    data = data_out,
    results = do.call(rbind, rows)
  )
}

nba_bpm_team_2022_2025 <- aggregate_bref_bpm_by_team(2022:2025)
SUBSET_2022_2025 <- merge(
  SUBSET_2022_2025,
  nba_bpm_team_2022_2025,
  by = c("Season", "Team"),
  all.x = TRUE
)

nba_bpm_team_1994_2005 <- aggregate_bref_bpm_by_team(c(1994:1998, 2000:2005))
SUBSET_1994_2005 <- merge(
  SUBSET_1994_2005,
  nba_bpm_team_1994_2005,
  by = c("Season", "Team"),
  all.x = TRUE
)

missing_bpm_2022_2025 <- SUBSET_2022_2025[
  !is.finite(SUBSET_2022_2025$team_BPM),
  c("Season", "Team")
]
missing_bpm_1994_2005 <- SUBSET_1994_2005[
  !is.finite(SUBSET_1994_2005$team_BPM),
  c("Season", "Team")
]
if (nrow(missing_bpm_2022_2025) > 0) {
  warning("Missing NBA 2022-2025 BPM data for some teams.")
}
if (nrow(missing_bpm_1994_2005) > 0) {
  warning("Missing NBA 1994-2005 BPM data for some teams.")
}

nba_measure_specs <- c(
  OBPM = "team_OBPM",
  DBPM = "team_DBPM",
  BPM = "team_BPM",
  VORP = "team_VORP"
)

nba_single_2022_2025 <- fit_single_measure_models(
  SUBSET_2022_2025,
  "NBA 2022-2025",
  "W",
  nba_measure_specs
)

nba_single_1994_2005 <- fit_single_measure_models(
  SUBSET_1994_2005,
  "NBA 1994-2005",
  "W",
  nba_measure_specs
)

# Appendix Table: tab:single_alternative_nba_results
# This dataframe contains the simple-regression and encompassing-test results
# for NBA OBPM, DBPM, BPM, and VORP.
single_alternative_nba_results <- rbind(
  nba_single_2022_2025$results,
  nba_single_1994_2005$results
)

## Euroleague Hack a Stat BPM-family measures -----------------------------

read_hackastat_euroleague_players <- function() {
  data_file <- "../data/raw/hackastat/euroleague_players_stats_2022_2024.csv"

  if (!file.exists(data_file)) {
    stop(
      "Missing local Hack a Stat file: ",
      data_file,
      ". Add the cached CSV before running this diagnostic."
    )
  }

  read.csv(data_file, stringsAsFactors = FALSE, check.names = FALSE)
}

hackastat_team_code <- function(team_name) {
  team_map <- c(
    "ALBA Berlin" = "BER",
    "Anadolu Efes Istanbul" = "IST",
    "AS Monaco Basket" = "MCO",
    "ASVEL Villeurbanne" = "ASV",
    "Baskonia Vitoria-Gasteiz" = "BAS",
    "BC Zalgiris" = "ZAL",
    "FC Barcelona" = "BAR",
    "FC Bayern Munich" = "MUN",
    "Fenerbahçe SK" = "ULK",
    "KK Crvena zvezda" = "RED",
    "KK Partizan" = "PAR",
    "Maccabi Tel Aviv BC" = "TEL",
    "Olimpia Milano" = "MIL",
    "Olympiacos Piraeus" = "OLY",
    "Panathinaikos Athlitikos Omilos" = "PAN",
    "Paris Basketball" = "PRS",
    "Real Madrid" = "MAD",
    "Valencia Basket" = "PAM",
    "Virtus Bologna" = "VIR"
  )
  unname(team_map[team_name])
}

aggregate_hackastat_bpm_by_team <- function() {
  players <- read_hackastat_euroleague_players()
  numeric_cols <- c("MIN", "OBPM", "DBPM", "BPM", "VORP")
  players[numeric_cols] <- lapply(players[numeric_cols], function(x) {
    suppressWarnings(as.numeric(gsub("[,%]", "", x)))
  })
  players$TeamPrefix <- hackastat_team_code(players$TEAM)
  players$SeasonYear <- substr(players$SEASON, 1, 4)
  players$TeamCode <- paste0(players$TeamPrefix, "_", players$SeasonYear)
  players <- players[
    !is.na(players$TeamPrefix) &
      is.finite(players$MIN) &
      players$MIN > 0,
  ]

  team_split <- split(players, players$TeamCode, drop = TRUE)
  team_bpm <- do.call(rbind, lapply(team_split, function(df) {
    data.frame(
      TeamCode = df$TeamCode[1],
      team_OBPM_EL = weighted_mean(df$OBPM, df$MIN),
      team_DBPM_EL = weighted_mean(df$DBPM, df$MIN),
      team_BPM_EL = weighted_mean(df$BPM, df$MIN),
      team_VORP_EL = sum(df$VORP, na.rm = TRUE)
    )
  }))
  rownames(team_bpm) <- NULL
  team_bpm
}

hackastat_bpm_team_EL <- aggregate_hackastat_bpm_by_team()
team_season_summary <- merge(
  team_season_summary,
  hackastat_bpm_team_EL,
  by = "TeamCode",
  all.x = TRUE
)

missing_bpm_EL <- team_season_summary[
  !is.finite(team_season_summary$team_BPM_EL),
  c("TeamCode")
]
if (length(missing_bpm_EL) > 0) {
  warning("Missing Euroleague BPM data for some teams.")
}

el_measure_specs <- c(
  OBPM = "team_OBPM_EL",
  DBPM = "team_DBPM_EL",
  BPM = "team_BPM_EL",
  VORP = "team_VORP_EL"
)

el_single_alternative <- fit_single_measure_models(
  team_season_summary,
  "Euroleague 2022-2024",
  "total_wins",
  el_measure_specs
)

# Appendix Table: tab:single_alternative_euroleague_results
# This dataframe contains the simple-regression and encompassing-test results
# for Euroleague OBPM, DBPM, BPM, and VORP.
single_alternative_euroleague_results <- el_single_alternative$results

## Compact outputs behind appendix tables ---------------------------------

print(efficiency_slope_tests)
print(residual_diagnostics)
print(four_factors_coefficients)
print(four_factors_model_fit)
print(four_factors_encompassing_results)
print(single_alternative_nba_results)
print(single_alternative_euroleague_results)

## ------------------------------------------------------------------------
# 5. ASSISTS AND PERSONAL FOULS
## ------------------------------------------------------------------------

# Appendix Table: tab:win_eff_ast_pf
# This dataframe contains the robustness regressions that augment the
# possession-based WinScore efficiency model with assist and personal-foul
# differentials. These variables are not part of the baseline possession
# accounting model, but this check verifies whether adding them directly
# changes the core efficiency relationship.

fit_ast_pf_model <- function(data, sample, outcome, efficiency,
                             ast_for, ast_against, pf_for, pf_against) {
  model_data <- data.frame(
    wins = data[[outcome]],
    efficiency = data[[efficiency]],
    assist_diff = data[[ast_for]] - data[[ast_against]],
    foul_diff = data[[pf_for]] - data[[pf_against]]
  )

  model <- lm(wins ~ efficiency + assist_diff + foul_diff, data = model_data)
  coef_table <- coef(summary(model))
  model_summary <- summary(model)

  data.frame(
    sample = sample,
    term = rownames(coef_table),
    estimate = coef_table[, "Estimate"],
    std_error = coef_table[, "Std. Error"],
    p_value = coef_table[, "Pr(>|t|)"],
    stars = significance_stars(coef_table[, "Pr(>|t|)"]),
    observations = stats::nobs(model),
    r_squared = model_summary$r.squared,
    adj_r_squared = model_summary$adj.r.squared,
    f_statistic = unname(model_summary$fstatistic[["value"]]),
    f_num_df = unname(model_summary$fstatistic[["numdf"]]),
    f_den_df = unname(model_summary$fstatistic[["dendf"]]),
    row.names = NULL
  )
}

ast_pf_results <- rbind(
  fit_ast_pf_model(
    SUBSET_1994_2005,
    "NBA 1994-2005",
    "W",
    "effdm",
    "AST",
    "OAST",
    "PF",
    "OPF"
  ),
  fit_ast_pf_model(
    SUBSET_2022_2025,
    "NBA 2022-2025",
    "W",
    "effdm",
    "AST",
    "OAST",
    "PF",
    "OPF"
  ),
  fit_ast_pf_model(
    team_season_summary,
    "Euroleague 2022-2024",
    "total_wins",
    "demeaned_eff",
    "total_AST",
    "total_Opp_AST",
    "total_FC",
    "total_Opp_FC"
  )
)
print(ast_pf_results)

## ------------------------------------------------------------------------
# 6. PROJECTED WINSEFF EDGE CASES
## ------------------------------------------------------------------------

# Appendix Table: tab:ws_projection_edge_cases
# This block reproduces the three dataframes behind the appendix table:
#   1. ws_role_average_table: average projected WINSEFF by role;
#   2. ws_elite_by_role_table: best full-season projected player by role;
#   3. ws_edge_cases_table: five high and five low projected low-minute cases.
#
# The objective is to document why low-minute players can distort the
# standard player-level adjustment when observed contributions are projected
# to full-season minutes.

## Load and prepare the 2024-2025 Euroleague player dataset ---------------

edge_case_year <- 2024
TOTAL_EUROLEAGUE_MINUTES <- 40 * 34

teams_data_raw <- openxlsx::read.xlsx(
  paste0("../data/raw/teams_with_coach_RS_", edge_case_year, ".xlsx")
)
teams_data_raw$Year <- edge_case_year
teams_data_raw <- dplyr::mutate(
  teams_data_raw,
  dplyr::across(c(TeamCode), ~ paste0(.x, "_", Year))
)

# Some players appear multiple times in the team/coaches file. Keep one role
# per player, prioritizing "Forward" in the same way as WS_Players_EL.R.
teams_data_raw_unique <- teams_data_raw |>
  dplyr::group_by(PersonName) |>
  dplyr::slice_max(
    order_by = as.integer(PositionName == "Forward"),
    n = 1,
    with_ties = FALSE
  ) |>
  dplyr::ungroup()

players_edge_raw <- openxlsx::read.xlsx(
  paste0("../data/raw/players_stats_RS_", edge_case_year, ".xlsx")
)
players_edge_raw$Year <- edge_case_year

# Attach player roles.
players_edge_raw <- players_edge_raw |>
  dplyr::left_join(
    teams_data_raw_unique |>
      dplyr::select(PersonName, PositionName) |>
      dplyr::distinct(),
    by = c("PlayerName" = "PersonName")
  )

# Split players traded across multiple teams. Their box-score totals are
# divided equally across listed teams, matching the existing player script.
players_edge_raw <- players_edge_raw |>
  dplyr::mutate(n_teams = stringr::str_count(TeamCode, ";") + 1) |>
  tidyr::separate_rows(TeamCode, sep = ";") |>
  dplyr::mutate(
    dplyr::across(
      .cols = c(where(is.numeric), -Year),
      .fns = ~ .x / n_teams
    )
  ) |>
  dplyr::select(-n_teams) |>
  dplyr::mutate(dplyr::across(c(TeamCode), ~ paste0(.x, "_", Year)))

# Compute the player-level WinScore components used for Euroleague players.
players_edge_raw$MFG <- (
  players_edge_raw$`2PA` + players_edge_raw$`3PA`
) - (
  players_edge_raw$`2PM` + players_edge_raw$`3PM`
)
players_edge_raw$MFT <- players_edge_raw$FTA - players_edge_raw$FTM

players_edge_raw$W_scor <- (players_edge_raw$`3PM` * 0.059) +
  (players_edge_raw$`2PM` * 0.027) +
  (players_edge_raw$FTM * 0.016) -
  (players_edge_raw$MFG * 0.036) -
  (players_edge_raw$MFT * 0.016)

players_edge_raw$W_pos_st <- 0.036 * (
  players_edge_raw$OREB - players_edge_raw$TO +
    players_edge_raw$DREB + players_edge_raw$STL
)

players_edge_raw$W_pfblk <- (players_edge_raw$BLK * 0.017) -
  (players_edge_raw$FC * 0.016)

players_edge_raw$W_all <- players_edge_raw$W_scor +
  players_edge_raw$W_pos_st +
  players_edge_raw$W_pfblk

# WINSEFF_proj: player contribution projected to full-season minutes.
players_edge_raw$MP_share <- players_edge_raw$MIN / TOTAL_EUROLEAGUE_MINUTES
players_edge_raw$W_all_100 <- players_edge_raw$W_all / players_edge_raw$MP_share

## Build the edge-case diagnostics ----------------------------------------

role_mean_projected <- players_edge_raw |>
  dplyr::group_by(PositionName) |>
  dplyr::summarise(
    role_mean_projected_WS = mean(W_all_100, na.rm = TRUE),
    .groups = "drop"
  )

elite_by_role <- players_edge_raw |>
  dplyr::filter(MIN >= 600, !is.na(PositionName)) |>
  dplyr::group_by(PositionName) |>
  dplyr::slice_max(order_by = W_all_100, n = 1, with_ties = FALSE) |>
  dplyr::ungroup() |>
  dplyr::transmute(
    PositionName,
    elite_same_role = PlayerName,
    elite_Team = sub("_.*", "", TeamCode),
    elite_MIN = MIN,
    elite_projected_WS = W_all_100
  )

low_minute_ws_edge_cases <- players_edge_raw |>
  dplyr::left_join(role_mean_projected, by = "PositionName") |>
  dplyr::rowwise() |>
  dplyr::mutate(
    standard_adjustment = MP_share * role_mean_projected_WS,
    local_peer_adjustment = mean(
      players_edge_raw$W_all[
        players_edge_raw$PositionName == PositionName &
          players_edge_raw$MIN >= 0.9 * MIN &
          players_edge_raw$MIN <= 1.1 * MIN
      ],
      na.rm = TRUE
    ),
    local_peer_n = sum(
      players_edge_raw$PositionName == PositionName &
        players_edge_raw$MIN >= 0.9 * MIN &
        players_edge_raw$MIN <= 1.1 * MIN,
      na.rm = TRUE
    ),
    local_peer_mean_MIN = mean(
      players_edge_raw$MIN[
        players_edge_raw$PositionName == PositionName &
          players_edge_raw$MIN >= 0.9 * MIN &
          players_edge_raw$MIN <= 1.1 * MIN
      ],
      na.rm = TRUE
    ),
    adjustment_gap = standard_adjustment - local_peer_adjustment
  ) |>
  dplyr::ungroup() |>
  dplyr::filter(MIN <= 100, !is.na(PositionName)) |>
  dplyr::left_join(elite_by_role, by = "PositionName") |>
  dplyr::arrange(dplyr::desc(abs(adjustment_gap))) |>
  dplyr::transmute(
    PlayerName,
    TeamCode,
    PositionName,
    GP,
    MIN = round(MIN, 3),
    W_all = round(W_all, 3),
    W_all_100 = round(W_all_100, 3),
    role_mean_projected_WS = round(role_mean_projected_WS, 3),
    standard_adjustment = round(standard_adjustment, 3),
    local_peer_adjustment = round(local_peer_adjustment, 3),
    adjustment_gap = round(adjustment_gap, 3),
    local_peer_n,
    local_peer_mean_MIN = round(local_peer_mean_MIN, 3),
    elite_same_role,
    elite_MIN = round(elite_MIN, 3),
    elite_projected_WS = round(elite_projected_WS, 3)
  ) |>
  dplyr::slice_head(n = 12)

# Appendix Table: tab:ws_projection_edge_cases, subtable A.
ws_role_average_table <- players_edge_raw |>
  dplyr::group_by(PositionName) |>
  dplyr::summarise(
    mean_W_all_100 = mean(W_all_100, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::left_join(
    players_edge_raw |>
      dplyr::filter(!PlayerName %in% low_minute_ws_edge_cases$PlayerName) |>
      dplyr::group_by(PositionName) |>
      dplyr::summarise(
        mean_W_all_100_without_edge_cases = mean(W_all_100, na.rm = TRUE),
        .groups = "drop"
      ),
    by = "PositionName"
  ) |>
  dplyr::mutate(
    mean_W_all_100 = round(mean_W_all_100, 3),
    mean_W_all_100_without_edge_cases = round(mean_W_all_100_without_edge_cases, 3)
  ) |>
  dplyr::arrange(match(PositionName, c("Guard", "Forward", "Center")))

# Appendix Table: tab:ws_projection_edge_cases, subtable B.
ws_elite_by_role_table <- elite_by_role |>
  dplyr::arrange(match(PositionName, c("Guard", "Forward", "Center"))) |>
  dplyr::transmute(
    PositionName,
    PlayerName = elite_same_role,
    Team = elite_Team,
    MIN = round(elite_MIN, 1),
    W_all_100 = round(elite_projected_WS, 2)
  )

# Appendix Table: tab:ws_projection_edge_cases, subtable C.
ws_edge_cases_table <- dplyr::bind_rows(
  low_minute_ws_edge_cases |>
    dplyr::arrange(dplyr::desc(W_all_100)) |>
    dplyr::slice_head(n = 5) |>
    dplyr::mutate(edge_group = "Highest W_all_100"),
  low_minute_ws_edge_cases |>
    dplyr::arrange(W_all_100) |>
    dplyr::slice_head(n = 5) |>
    dplyr::arrange(dplyr::desc(W_all_100)) |>
    dplyr::mutate(edge_group = "Lowest W_all_100")
) |>
  dplyr::transmute(
    PositionName,
    PlayerName,
    Team = sub("_.*", "", TeamCode),
    MIN = round(MIN, 1),
    W_all_100 = round(W_all_100, 3)
  )

print(ws_role_average_table)
print(ws_elite_by_role_table)
print(ws_edge_cases_table)
