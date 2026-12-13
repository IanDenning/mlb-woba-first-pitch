# ============================================================
# Part 2: the cost of chasing
# Author:  Ian Denning
# Project: To Take or Not to Take (MLB first-pitch decisions & wOBA)
#
# Shadow-zone chase rate when ahead in the count vs. wOBA diff and wOBA
# (hitters with 100+ shadow-zone pitches), plus Soto/Ohtani counterfactuals.
#
# Inputs:
#   data/raw/shadow_zone_chase_hitter_ahead_2021_2025.csv
# Outputs:
#   figures/part2_counts_and_skills/slr_shadow_*.png
# Run from the project root (open mlb-woba-first-pitch.Rproj).
# ============================================================

library(readr)
library(dplyr)
ShadowZone_HitterAhead <- read_csv("data/raw/shadow_zone_chase_hitter_ahead_2021_2025.csv", show_col_types = FALSE)

ShadowZone_HitterAhead |>
  filter(!is.na(chase_rate_ahead)) |>
  summarise(
    n_50  = sum(pitches >= 50),
    n_100 = sum(pitches >= 100),
    n_150 = sum(pitches >= 150),
    n_200 = sum(pitches >= 200)
  )

library(ggplot2)

# Filter the data
shadow_filtered <- ShadowZone_HitterAhead |>
  filter(
    !is.na(wobadiff),
    !is.na(chase_rate_ahead),
    !is.na(pitches),
    pitches >= 100
  )

# Run the regression
slr_shadow <- lm(wobadiff ~ chase_rate_ahead, data = shadow_filtered)

# Pull R-squared for annotation
r2 <- summary(slr_shadow)$r.squared
r2_label <- paste0("R² = ", round(r2, 3))

# Add residuals and fitted values to the dataframe
shadow_filtered$residuals <- slr_shadow$residuals
shadow_filtered$fitted <- slr_shadow$fitted.values

# 1. LINEARITY / MAIN VISUAL — Scatterplot with regression line
plot_scatter <- ggplot(shadow_filtered, aes(x = chase_rate_ahead, y = wobadiff)) +
  geom_point(pch = 20) +
  geom_smooth(method = "lm", col = "red", se = FALSE) +
  annotate("text", x = Inf, y = Inf, label = r2_label,
           hjust = 1.1, vjust = 1.5, size = 4) +
  annotate("text", x = Inf, y = -Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = -0.5, size = 3, color = "grey50") +
  xlab("Chase Rate in Shadow Zone — Hitter Ahead (%)") +
  ylab("wOBA Diff (wOBA − xwOBA)") +
  ggtitle("Shadow Zone Chase Rate vs wOBA Diff (Hitter Ahead, ≥100 Pitches)") +
  theme_classic()

# 2. NORMALITY OF RESIDUALS — Histogram
plot_hist <- ggplot(shadow_filtered, aes(x = residuals)) +
  geom_histogram(binwidth = 0.01, fill = "grey70", col = "black") +
  annotate("text", x = Inf, y = Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = 1.5, size = 3, color = "grey50") +
  xlab("Residuals") +
  ylab("Frequency") +
  ggtitle("Distribution of Shadow Zone Model Residuals") +
  theme_classic()

# 3. NORMALITY OF RESIDUALS — Q-Q Plot
plot_qq <- ggplot(shadow_filtered, aes(sample = residuals)) +
  stat_qq(pch = 20) +
  stat_qq_line(col = "red") +
  annotate("text", x = Inf, y = -Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = -0.5, size = 3, color = "grey50") +
  xlab("Theoretical Quantiles") +
  ylab("Sample Quantiles") +
  ggtitle("Q-Q Plot of Shadow Zone Model Residuals") +
  theme_classic()

# 4. HOMOSCEDASTICITY — Residuals vs Fitted
plot_resid <- ggplot(shadow_filtered, aes(x = fitted, y = residuals)) +
  geom_point(pch = 20) +
  geom_hline(yintercept = 0, col = "red") +
  annotate("text", x = Inf, y = -Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = -0.5, size = 3, color = "grey50") +
  xlab("Fitted Values") +
  ylab("Residuals") +
  ggtitle("Shadow Zone Model — Residuals vs Fitted Values") +
  theme_classic()

# Print all plots
plot_scatter
plot_hist
plot_qq
plot_resid

# Export as PNG
ggsave("figures/part2_counts_and_skills/slr_shadow_chase_scatter.png",   plot = plot_scatter, width = 8, height = 6, dpi = 300)
ggsave("figures/part2_counts_and_skills/slr_shadow_chase_histogram.png", plot = plot_hist,    width = 8, height = 6, dpi = 300)
ggsave("figures/part2_counts_and_skills/slr_shadow_chase_qq.png",        plot = plot_qq,      width = 8, height = 6, dpi = 300)
ggsave("figures/part2_counts_and_skills/slr_shadow_chase_residuals.png", plot = plot_resid,   width = 8, height = 6, dpi = 300)

# Regression summary
summary(slr_shadow)

# Sample size check
nrow(shadow_filtered)

# _____________________________________________________________________________
# Run the regression fo real wOBA 

slr_shadow_woba <- lm(woba ~ chase_rate_ahead, data = shadow_filtered)

# Pull R-squared for annotation
r2_woba <- summary(slr_shadow_woba)$r.squared
r2_label_woba <- paste0("R² = ", round(r2_woba, 3))

# Add residuals and fitted values
shadow_filtered$residuals_woba <- slr_shadow_woba$residuals
shadow_filtered$fitted_woba <- slr_shadow_woba$fitted.values

# 1. LINEARITY / MAIN VISUAL — Scatterplot with regression line
plot_scatter_woba <- ggplot(shadow_filtered, aes(x = chase_rate_ahead, y = woba)) +
  geom_point(pch = 20) +
  geom_smooth(method = "lm", col = "red", se = FALSE) +
  annotate("text", x = Inf, y = Inf, label = r2_label_woba,
           hjust = 1.1, vjust = 1.5, size = 4) +
  annotate("text", x = Inf, y = -Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = -0.5, size = 3, color = "grey50") +
  xlab("Chase Rate in Shadow Zone — Hitter Ahead (%)") +
  ylab("wOBA") +
  ggtitle("Shadow Zone Chase Rate vs wOBA (Hitter Ahead, ≥100 Pitches)") +
  theme_classic()

# 2. NORMALITY OF RESIDUALS — Histogram
plot_hist_woba <- ggplot(shadow_filtered, aes(x = residuals_woba)) +
  geom_histogram(binwidth = 0.01, fill = "grey70", col = "black") +
  annotate("text", x = Inf, y = Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = 1.5, size = 3, color = "grey50") +
  xlab("Residuals") +
  ylab("Frequency") +
  ggtitle("Distribution of Shadow Zone wOBA Model Residuals") +
  theme_classic()

# 3. NORMALITY OF RESIDUALS — Q-Q Plot
plot_qq_woba <- ggplot(shadow_filtered, aes(sample = residuals_woba)) +
  stat_qq(pch = 20) +
  stat_qq_line(col = "red") +
  annotate("text", x = Inf, y = -Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = -0.5, size = 3, color = "grey50") +
  xlab("Theoretical Quantiles") +
  ylab("Sample Quantiles") +
  ggtitle("Q-Q Plot of Shadow Zone wOBA Model Residuals") +
  theme_classic()

# 4. HOMOSCEDASTICITY — Residuals vs Fitted
plot_resid_woba <- ggplot(shadow_filtered, aes(x = fitted_woba, y = residuals_woba)) +
  geom_point(pch = 20) +
  geom_hline(yintercept = 0, col = "red") +
  annotate("text", x = Inf, y = -Inf, label = "wOBA Project (Part 2) - Ian Denning",
           hjust = 1.1, vjust = -0.5, size = 3, color = "grey50") +
  xlab("Fitted Values") +
  ylab("Residuals") +
  ggtitle("Shadow Zone wOBA Model — Residuals vs Fitted Values") +
  theme_classic()

# Print all plots
plot_scatter_woba
plot_hist_woba
plot_qq_woba
plot_resid_woba

# Export as PNG
ggsave("figures/part2_counts_and_skills/slr_shadow_woba_scatter.png",   plot = plot_scatter_woba, width = 8, height = 6, dpi = 300)
ggsave("figures/part2_counts_and_skills/slr_shadow_woba_histogram.png", plot = plot_hist_woba,    width = 8, height = 6, dpi = 300)
ggsave("figures/part2_counts_and_skills/slr_shadow_woba_qq.png",        plot = plot_qq_woba,      width = 8, height = 6, dpi = 300)
ggsave("figures/part2_counts_and_skills/slr_shadow_woba_residuals.png", plot = plot_resid_woba,   width = 8, height = 6, dpi = 300)

# Regression summary
summary(slr_shadow_woba)

# _____________________________________________________________________________
# Counterfactual predictions — Soto and Ohtani
soto_actual    <- data.frame(chase_rate_ahead = 8.83)
ohtani_actual  <- data.frame(chase_rate_ahead = 19.03)

soto_predicted_at_ohtani_rate <- predict(slr_shadow_woba, 
                                         newdata = data.frame(chase_rate_ahead = 19.03))

ohtani_predicted_at_soto_rate <- predict(slr_shadow_woba, 
                                         newdata = data.frame(chase_rate_ahead = 8.83))

soto_actual_pred    <- predict(slr_shadow_woba, newdata = soto_actual)
ohtani_actual_pred  <- predict(slr_shadow_woba, newdata = ohtani_actual)

cat("Soto actual chase rate (8.83%) — model predicted wOBA:         ", round(soto_actual_pred, 3), "\n")
cat("Soto bumped to Ohtani chase rate (19.03%) — model predicted wOBA:", round(soto_predicted_at_ohtani_rate, 3), "\n")
cat("\n")
cat("Ohtani actual chase rate (19.03%) — model predicted wOBA:      ", round(ohtani_actual_pred, 3), "\n")
cat("Ohtani dropped to Soto chase rate (8.83%) — model predicted wOBA:", round(ohtani_predicted_at_soto_rate, 3), "\n")

mean(ShadowZone_HitterAhead$chase_rate_ahead)
