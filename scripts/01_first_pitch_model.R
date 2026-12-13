# ============================================================
# Part 1: first-pitch swing rate & strike rate vs. wOBA (SDS 320E class project)
# Author:  Ian Denning
# Project: To Take or Not to Take (MLB first-pitch decisions & wOBA)
#
# 2025 hitters with 400+ PA. Multiple regression:
# wOBA ~ FP_Swing_PCT + FPK_Median, assumption checks, counterfactuals.
#
# Inputs:
#   data/raw/first_pitch_2025.csv
# Outputs:
#   plots in viewer (saved versions in figures/part1_first_pitch/)
# Run from the project root (open mlb-woba-first-pitch.Rproj).
# ============================================================

library(readr)
wOBA <- read_csv("data/raw/first_pitch_2025.csv", show_col_types = FALSE)

# Marginal Distribution for Response Variable (wOBA)
hist(wOBA$wOBA,
     main = "Distribution of wOBA for MLB Hitters 2025
(≥ 400 Plate Appearances)",
     xlab = "wOBA",
     ylab = "Frequency")
mean(wOBA$wOBA)
median(wOBA$wOBA)
sd(wOBA$wOBA)
IQR(wOBA$wOBA)
min(wOBA$wOBA)
max(wOBA$wOBA)


# Marginal Distribution of Numeric Variable
hist(wOBA$FP_Swing_PCT,
     main = "Distribution of First Pitch Swing Percentage for MLB
Hitters in 2025 (≥ 400 Plate Appearances)",
     xlab = "First Pitch Swing Percentage (%)",
     ylab = "Frequency")
mean(wOBA$FP_Swing_PCT)
median(wOBA$FP_Swing_PCT)
sd(wOBA$FP_Swing_PCT)
IQR(wOBA$FP_Swing_PCT)
min(wOBA$FP_Swing_PCT)
max(wOBA$FP_Swing_PCT)


# Bivariate Graph between Numeric Variable and Response Variable
plot(wOBA$FP_Swing_PCT, wOBA$wOBA,
     main = "Scatterplot Relationship between First Pitch Swing %
and wOBA for MLB Hitters in 2025 (≥ 400 Plate Appearances)",
     xlab = "First Pitch Swing Percentage (%)",
     ylab = "wOBA")


# Marginal Distribution of Binary Variable
table(wOBA$FPK_Median)
barplot(table(wOBA$FPK_Median),
        main = "Distribution of First Pitch Strike Rate for MLB Hitters in
2025 (≥ 400 Plate Appearances)",
        xlab = "First Pitch Strike Rate (0 = Below Median, 1 = Above Median)",
        ylab = "Frequency")


# Bivariate Graph between Binary Variable and Response Variable
boxplot(wOBA~FPK_Median, data = wOBA,
        main = "Distribution of wOBA organized by First Pitch Strike Rate Group
for MLB Hitters in 2025 (≥ 400 Plate Appearances)",
        xlab = "First Pitch Strike Rate (0 = Below Median, 1 = Above Median)",
        ylab = "wOBA")


# Define Multiple Regression Model 
wOBA_model <- lm(wOBA ~ FP_Swing_PCT + FPK_Median, data = wOBA)
summary(wOBA_model)

# Make ggplot 
library(ggplot2)

# Add Predicted values (yhat) into wOBA Data Frame 
wOBA$yhat <- wOBA_model$fitted.values

# Create Multivariate Plot 
ggplot(wOBA, aes(x = FP_Swing_PCT, y = wOBA, col = factor(FPK_Median),
                 shape = factor(FPK_Median))) + 
  geom_point() + 
  xlab("First Pitch Swing Percentage %") + 
  ylab("wOBA") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.001)) + 
  labs(col = "First Pitch Strike Rate (0 = Below Median, 1 = Above Median)",
       shape = "First Pitch Strike Rate (0 = Below Median, 1 = Above Median)") +
  ggtitle("wOBA by First Pitch Swing % and First Pitch Strike Rate Group") + 
  theme_classic() + 
  scale_color_manual(values = c("dodgerblue", "darkorange")) +
  geom_line(aes(y = yhat)) 

'Assess Asumptions'

# Confirm normality of residuals 
hist(wOBA_model$residuals,
     main = "Distribution of wOBA Model Residuals",
     xlab = "Residuals",
     ylab = "Frequency",
     col = "dodgerblue", right = F)
qqnorm(wOBA_model$residuals,
       main = "Normal Q-Q Plot of Residuals",
       col = "dodgerblue",
       pch = 16)
qqline(wOBA_model$residuals,
       col = "darkorange",
       lwd = 2)

# Confirm equal variance and linearity
plot(wOBA_model$fitted.values, wOBA_model$residuals,
     main = "Residual Plot",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 16,
     col = "dodgerblue")
abline(h = 0, col = "darkorange", lwd = 2)


# ── Counterfactual Predictions ──────────────────────────────────────────────

# What would Judge's predicted wOBA be at Friedl's FP Swing % (12.79%)?
# Judge is below median FP strike rate → FPK_Median = 0
judge_counterfactual <- data.frame(FP_Swing_PCT = 12.79, FPK_Median = 0)
predict(wOBA_model, newdata = judge_counterfactual)

# What would Friedl's predicted wOBA be at Judge's FP Swing % (34%)?
# Friedl is also below median FP strike rate → FPK_Median = 0
friedl_counterfactual <- data.frame(FP_Swing_PCT = 34, FPK_Median = 0)
predict(wOBA_model, newdata = friedl_counterfactual)

# What would Harper's predicted wOBA be at Friedl's FP Swing % (12.79%)?
# Harper is below median FP strike rate → FPK_Median = 0
harper_counterfactual <- data.frame(FP_Swing_PCT = 12.79, FPK_Median = 0)
predict(wOBA_model, newdata = harper_counterfactual)





