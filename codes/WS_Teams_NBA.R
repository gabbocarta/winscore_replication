#setwd(path)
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
#clear the environment
rm(list=ls())

# install and load the relevant packages
# packages used
listofpackages <- c("reshape2","ggplot2")

for (j in listofpackages){
  if(sum(installed.packages()[, 1] == j) == 0) {
    install.packages(j, repos = "https://cloud.r-project.org")
  }
  library(j, character.only = T)
}

NBAdata=read.csv("../data/cleaned/Teams_overall2026.csv", header = T, stringsAsFactors = F, sep = ",")
head(NBAdata)
typeof(NBAdata) #to check the type of data

#remember that season 2004/2005 is coded as 2005 and Oklahoma City Thunder were Seattle Supersonics until 2007

## ------------------------------------------------------------------------
#DATA TRANSFORMATION 
## ------------------------------------------------------------------------

NBAdata$FGMISS=NBAdata$FGA-NBAdata$FG
NBAdata$FTMISS=NBAdata$FTA-NBAdata$FT
NBAdata$OFGMISS=NBAdata$OFGA-NBAdata$OFG
NBAdata$OFTMISS=NBAdata$OFTA-NBAdata$OFT
NBAdata$MISS=NBAdata$FGMISS+NBAdata$FTMISS
NBAdata$OMISS=NBAdata$OFGMISS+NBAdata$OFTMISS
NBAdata$W.=NBAdata$W/(NBAdata$W+NBAdata$L)

#EMPLOYED POSSESSIONS
NBAdata$empl_poss=NBAdata$FGA + 0.44*NBAdata$FTA + NBAdata$TOV - NBAdata$ORB
NBAdata$empl_poss_O=NBAdata$OFGA + 0.44*NBAdata$OFTA + NBAdata$OTOV - NBAdata$OORB
NBAdata$ptsxgame=NBAdata$PTS/NBAdata$G
NBAdata$ptsxposs=NBAdata$PTS/NBAdata$empl_poss
NBAdata$ptsxposs_O=NBAdata$OPTS/NBAdata$empl_poss_O

#ACQUIRED POSSESSIONS
#Field goal attempt differenced
NBAdata$FGAD=NBAdata$FGA-NBAdata$OFG-NBAdata$OTOV-NBAdata$TRB+NBAdata$TOV
NBAdata$TEAM_R=NBAdata$FGAD-0.45*NBAdata$OFT+0.45*NBAdata$FTA
NBAdata$acq_poss=NBAdata$OTOV + NBAdata$DRB+NBAdata$TEAM_R+ NBAdata$OFG + 0.45*NBAdata$OFT
NBAdata$ptsaxgame=NBAdata$OPTS/NBAdata$G
NBAdata$ptsall_poss=NBAdata$OPTS/NBAdata$acq_poss

# WINSCORE EFFICIENCY 
NBAdata$eff=(NBAdata$ptsxposs-NBAdata$ptsall_poss)
NBAdata$eff1=(NBAdata$ptsxposs-NBAdata$ptsxposs_O)

#PIR EFFICIENCY MEASURES 

NBAdata$PIR_eff=NBAdata$PTS+NBAdata$TRB+NBAdata$STL+NBAdata$BLK-NBAdata$MISS-NBAdata$TOV
NBAdata$PIR_eff_o=NBAdata$OPTS+NBAdata$OTRB+NBAdata$OSTL+NBAdata$OBLK-NBAdata$OMISS-NBAdata$OTOV
NBAdata$PIR_d=NBAdata$PIR_eff-NBAdata$PIR_eff_o

#FOUR FACTORS 
NBAdata$F1=NBAdata$X1_OF-NBAdata$X1_DEF
NBAdata$F2=0.01*(NBAdata$X2_OF-NBAdata$X2_DEF)
NBAdata$F3=0.01*(NBAdata$X3_OF+NBAdata$X3_DEF)-1
NBAdata$F4=NBAdata$X4_OF-NBAdata$X4_DEF

## ------------------------------------------------------------------------
#CORRELATION ANALYSIS 
## ------------------------------------------------------------------------
# Correlationo matrix for NBA seasons 2022-2025
# Subset and calculate correlation matrix

datacor00 <- subset(NBAdata, Season <= 2025 & Season > 2021, 
                   select = c(W., DRB, FGMISS, AST, PTS, TOV, PF, ORB, STL, BLK, FTMISS))

datacor00 <- na.omit(datacor00)
cor.datacor <- round(cor(datacor00, use = "complete.obs"), 2)

# Melt the matrix and keep factor levels
melted_cor <- melt(cor.datacor)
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

# Display
#ggsave("cor_heatmap_NBA_22-25.pdf", cor_plot, width = 8, height = 6)
#ggsave("../output/figure_1.png", plot = cor_plot,
#       width = 7, height = 5, dpi = 800, device = "png", bg = "white")

## ------------------------------------------------------------------------
# Correlationo matrix for NBA seasons 1994-2005
# Subset and calculate correlation matrix

datacor00 <- subset(NBAdata,(Season>1993 & Season<2006 & Season!=1999), 
                    select = c(W., DRB, FGMISS, AST, PTS, TOV, PF, ORB, STL, BLK, FTMISS))

datacor00 <- na.omit(datacor00)
cor.datacor <- round(cor(datacor00, use = "complete.obs"), 2)

# Melt the matrix and keep factor levels
melted_cor <- melt(cor.datacor)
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

# Display
#ggsave("cor_heatmap_NBA_93-06.pdf", cor_plot, width = 8, height = 6)
#ggsave("../output/figure_2.png", plot = cor_plot,
#       width = 7, height = 5, dpi = 800, device = "png", bg = "white")

## ------------------------------------------------------------------------
# MODEL ESTIMATION 
## ------------------------------------------------------------------------
# Results for NBA seasons 1994-2005
reg_berri = subset(NBAdata,(Season>1993 & Season<2006 & Season!=1999))
reg_berri$Season_dum=as.character(reg_berri$Season)

reg_WS = lm(reg_berri$W ~  reg_berri$eff)
summary(reg_WS)

reg_berri$effdm=reg_berri$eff-mean(reg_berri$eff)

reg_WSdm = lm(reg_berri$W ~  reg_berri$effdm )
summary(reg_WSdm)

reg_WSdm1 = lm(reg_berri$W. ~  reg_berri$effdm )
reg_berri$reg_WSdm1 <- fitted(reg_WSdm1)
summary(reg_WSdm1)

# Results for NBA seasons 2022-2025 (to obtain figure 4 of the paper uncomment 176 and comment 175)
#SUBSET = subset(NBAdata,(Season<2025 & Season>2021))
SUBSET = subset(NBAdata,(Season>1993 & Season<2006 & Season!=1999))

SUBSET$Season_dum=as.character(SUBSET$Season)

SUBSET$effdm=SUBSET$eff-mean(SUBSET$eff)
reg_WS1 = lm(SUBSET$W ~  SUBSET$eff)
summary(reg_WS1)

reg_WSdm_1 = lm(SUBSET$W ~  SUBSET$effdm)
summary(reg_WSdm_1)
SUBSET$fit_WSdm_1 <- fitted(reg_WSdm_1)

reg_WSdm_pc1 = lm(SUBSET$W. ~  SUBSET$effdm)
summary(reg_WSdm_pc1)

## ------------------------------------------------------------------------
# ENCOPASSING TESTS: evaluating the model against the PIR  model
## ------------------------------------------------------------------------

reg_PIR_wins = lm(SUBSET$W ~  SUBSET$PIR_d )
summary(reg_PIR_wins)
SUBSET$fit_PIR <- fitted(reg_PIR_wins)

reg_complete =  lm(SUBSET$W ~  SUBSET$PIR_d +  SUBSET$effdm)
summary(reg_complete)

reg_enc1= lm(SUBSET$W ~  SUBSET$fit_WSdm_1 + SUBSET$fit_PIR -1)
summary(reg_enc1)

## ------------------------------------------------------------------------
# REGRESSIONS WITHOUT A MODEL 
## ------------------------------------------------------------------------
reg_op1 = lm(W~ PTS+ORB+DRB+AST+STL+BLK+FGMISS+FTMISS+TOV,SUBSET)
summary(reg_op1)

reg_op2 = lm(W~ PTS+ORB+DRB+AST+STL+BLK+FGMISS+FTMISS+TOV+OPTS+OORB+ODRB+OAST+OSTL+OBLK+OFGMISS+OFTMISS+OTOV,SUBSET )
summary(reg_op2)

## ------------------------------------------------------------------------
# MODEL SIMULATION
## ------------------------------------------------------------------------

#baseline no shock, specify values for each stats 

FTA=mean(SUBSET$FTA)
TOV=mean(SUBSET$TOV)
ORB=mean(SUBSET$ORB)
X3P=mean(SUBSET$X3P)
X2P=mean(SUBSET$X2P)
FGMISS=mean(SUBSET$FGMISS)
FGA=X3P+X2P+FGMISS
FT=mean(SUBSET$FT)
OTOV=mean(SUBSET$OTOV)
DRB=mean(SUBSET$DRB)
TEAM_R=mean(SUBSET$TEAM_R)
OFG=mean(SUBSET$OFG)
OFT=mean(SUBSET$OFT)
OX3P=mean(SUBSET$O3P)
OX2P=mean(SUBSET$O2P)
OFT=mean(SUBSET$OFT)

# identities
PTS=3*X3P+2*X2P+1*FT
empl_poss=FGA + 0.44*FTA + TOV - ORB
pts_poss=PTS/empl_poss
OPTS=3*OX3P+2*OX2P+1*OFT
acq_poss=OTOV + DRB+TEAM_R+ OFG + 0.45*OFT
ptsall_poss=OPTS/acq_poss

#ALTERNATIVE SCENARIO CHOOSE the SHOCK

FTA_AL=mean(SUBSET$FTA)
TOV_AL=mean(SUBSET$TOV)
ORB_AL=mean(SUBSET$ORB)
X3P_AL=mean(SUBSET$X3P) + 1
X2P_AL=mean(SUBSET$X2P)
FGMISS_AL=mean(SUBSET$FGMISS)
FGA_AL=X3P_AL+X2P_AL+FGMISS_AL
FT_AL=mean(SUBSET$FT)
OTOV_AL=mean(SUBSET$OTOV)
DRB_AL=mean(SUBSET$DRB)
TEAM_R_AL=mean(SUBSET$TEAM_R)
OFG_AL=mean(SUBSET$OFG)
OFT_AL=mean(SUBSET$OFT)
OX3P_AL=mean(SUBSET$O3P)
OX2P_AL=mean(SUBSET$O2P)
OFT_AL=mean(SUBSET$OFT)

# identities
PTS_AL=3*X3P_AL+2*X2P_AL+1*FT_AL
empl_poss_AL=FGA_AL + 0.44*FTA_AL + TOV_AL - ORB_AL
pts_poss_AL=PTS_AL/empl_poss_AL
OPTS_AL=3*OX3P_AL+2*OX2P_AL+1*OFT_AL
acq_poss_AL=OTOV_AL + DRB_AL+TEAM_R_AL+ OFG_AL + 0.45*OFT_AL
ptsall_poss_AL=OPTS_AL/acq_poss_AL

# now add the last equation and simulate WINS under the two scenarios 
W_BL <- reg_WS1$coefficients[1] +reg_WS1$coefficients[2]*(pts_poss-ptsall_poss)
W_AL <- reg_WS1$coefficients[1] +reg_WS1$coefficients[2]*(pts_poss_AL-ptsall_poss_AL)
VAL=W_AL-W_BL
VAL 


# Create a copy of the data for the shock scenario
SUBSET_AL <- SUBSET

# Apply shocks to individual observations
SUBSET_AL$FT  <- SUBSET$FT + 1
SUBSET_AL$FTA <- SUBSET$FTA + 1

# Recompute simulated PTS and possessions for each team
SUBSET_AL$PTS        <- 3*SUBSET_AL$X3P + 2*SUBSET_AL$X2P + SUBSET_AL$FT
SUBSET_AL$empl_poss  <- SUBSET_AL$X3P + SUBSET_AL$X2P + SUBSET_AL$FGMISS +
  0.44*SUBSET_AL$FTA + SUBSET_AL$TOV - SUBSET_AL$ORB
SUBSET_AL$pts_poss   <- SUBSET_AL$PTS / SUBSET_AL$empl_poss

SUBSET_AL$OPTS       <- 3*SUBSET_AL$O3P + 2*SUBSET_AL$O2P + SUBSET_AL$OFT
SUBSET_AL$acq_poss   <- SUBSET_AL$OTOV + SUBSET_AL$DRB + SUBSET_AL$TEAM_R +
  SUBSET_AL$OFG + 0.45*SUBSET_AL$OFT
SUBSET_AL$ptsall_poss <- SUBSET_AL$OPTS / SUBSET_AL$acq_poss

# New efficiency difference per team
SUBSET_AL$eff_shock <- SUBSET_AL$pts_poss - SUBSET_AL$ptsall_poss

# Simulated wins under the shock scenario
W_AL <- reg_WS1$coefficients[1] + reg_WS1$coefficients[2] * mean(SUBSET_AL$eff_shock)

# Baseline wins (now corrected for non-linearity too)
W_BL <- reg_WS1$coefficients[1] + reg_WS1$coefficients[2] * mean(SUBSET$eff)

# Value added from shock
VAL <- W_AL - W_BL
VAL

## ------------------------------------------------------------------------
# MODEL REFINEMENTS 
## ------------------------------------------------------------------------

#PERSONAL FOULS AND BLOCKED SHOTS
Reg_PF_OLS = lm(SUBSET$OFT ~ SUBSET$PF)
summary(Reg_PF_OLS)
Reg_PF = lm(SUBSET$OFT ~ SUBSET$PF + SUBSET$Team+SUBSET$Season_dum)
summary(Reg_PF)

## ------------------------------------------------------------------------
# MODEL INTEPRETATION
## ------------------------------------------------------------------------

SUBSET$W_scor = SUBSET$X3P*0.066+SUBSET$X2P*0.033+SUBSET$FT*0.018 - (SUBSET$FGA-SUBSET$FG)*0.034 - (SUBSET$FTA-SUBSET$FT)*0.015
SUBSET$W_pos_st = 0.034*(SUBSET$ORB - SUBSET$TOV + SUBSET$DRB + SUBSET$STL)
SUBSET$W_pfblk = SUBSET$BLK*0.021 - SUBSET$PF*0.018
SUBSET$W_all = SUBSET$W_scor+SUBSET$W_pos_st+SUBSET$W_pfblk

SUBSET$OW_scor = SUBSET$O3P*0.066+SUBSET$O2P*0.033+SUBSET$OFT*0.018 - (SUBSET$OFGA-SUBSET$OFG)*0.034 - (SUBSET$OFTA-SUBSET$OFT)*0.015
SUBSET$OW_pos_st = 0.034*(SUBSET$OORB - SUBSET$OTOV + SUBSET$ODRB + SUBSET$OSTL)
SUBSET$OW_pfblk = SUBSET$OBLK*0.021 - SUBSET$OPF*0.018
SUBSET$OW_all = SUBSET$OW_scor+SUBSET$OW_pos_st+SUBSET$OW_pfblk
SUBSET$W_allc = SUBSET$W_all -SUBSET$OW_all+41

# Determine shared limits
lims <- range(c(SUBSET$W_allc, SUBSET$fit_WSdm_1), na.rm = TRUE)

## FIGURE 4 ----------------------------------------------------------------
# Create the plot
lin_plot <-ggplot(SUBSET, aes(x = W_allc)) +
#  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed", size = 1) +
  geom_point(aes(y = fit_WSdm_1), color = "blue", alpha = 1, size = 3) +
  geom_point(data = subset(SUBSET, Team == "Boston Celtics"),
             aes(y = W), color = "darkgreen", size = 3) +
  geom_text(data = subset(SUBSET, Team == "Boston Celtics"),
            aes(y = W, label = "BC"), color = "darkgreen", vjust = -1, size = 3) +
  
  # Set same limits AND lock the aspect ratio
  xlim(lims) +
  ylim(lims) +
  coord_fixed(ratio = 1) +
  
  labs(title = "",
       y = "WINSCORE",
       x = "LINEARIZED",
       caption = "Green Dots: Boston Celtics (BC)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))
#print(lin_plot)
#ggsave("../output/figure_4.png", plot = lin_plot,
#       width = 7, height = 5, dpi = 800, device = "png", bg = "white")
