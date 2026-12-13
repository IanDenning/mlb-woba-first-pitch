# ============================================================
# Part 2: what predicts wOBA? Six correlation matrices + top predictors
# Author:  Ian Denning
# Project: To Take or Not to Take (MLB first-pitch decisions & wOBA)
#
# Qualified hitters 2021-2025. wOBA and xwOBA vs. batted-ball and swing metrics,
# split before/after the 2023 pitch clock & shift ban.
#
# Inputs:
#   data/raw/qualified_hitters_2021_2025.csv
# Outputs:
#   data/processed/correlation_matrices/matrix1-6_*.csv
#   figures/part2_counts_and_skills/slr_*_wOBA.png
# Run from the project root (open mlb-woba-first-pitch.Rproj).
# ============================================================

library(readr)
wOBA_Matrix <- read_csv("data/raw/qualified_hitters_2021_2025.csv", show_col_types = FALSE)

library(dplyr)

# ── Helper: compute correlations of all predictors vs a response ──────────────
cor_table <- function(df, response, predictors) {
  results <- data.frame(
    Variable  = predictors,
    r         = NA_real_,
    r_squared = NA_real_,
    p_value   = NA_real_,
    n         = NA_integer_
  )
  for (i in seq_along(predictors)) {
    tmp <- df[, c(response, predictors[i])] |> na.omit()
    if (nrow(tmp) > 2) {
      test                  <- cor.test(tmp[[response]], tmp[[predictors[i]]])
      results$r[i]          <- round(test$estimate, 3)
      results$r_squared[i]  <- round(test$estimate^2, 3)
      results$p_value[i]    <- round(test$p.value, 4)
      results$n[i]          <- nrow(tmp)
    }
  }
  results <- results[order(abs(results$r), decreasing = TRUE), ]
  rownames(results) <- NULL
  results
}

# ── Variable sets ─────────────────────────────────────────────────────────────
vars_base <- c(
  "k_percent", "exit_velocity_avg", "launch_angle_avg",
  "sweet_spot_percent", "barrel_batted_rate", "hard_hit_percent",
  "whiff_percent", "swing_percent", "pull_percent",
  "straightaway_percent", "opposite_percent", "f_strike_percent",
  "groundballs_percent", "flyballs_percent", "linedrives_percent",
  "popups_percent"
)

vars_post <- c(vars_base, "avg_swing_speed", "attack_angle")

# ── Split dataset ─────────────────────────────────────────────────────────────
full  <- wOBA_Matrix                            # 2021–2025
pre   <- wOBA_Matrix |> filter(year %in% c(2021, 2022))
post  <- wOBA_Matrix |> filter(year %in% c(2023, 2024, 2025))

# ═══════════════════════════════════════════════════════════════════════════════
# wOBA AS RESPONSE
# ═══════════════════════════════════════════════════════════════════════════════

# Matrix 1 — Full 2021–2025, wOBA
cat("\n===== MATRIX 1: wOBA | Full 2021-2025 =====\n")
matrix1 <- cor_table(full, "woba", vars_base)
print(matrix1)

# Matrix 2 — Pre-restriction 2021–2022, wOBA
cat("\n===== MATRIX 2: wOBA | Pre-Restriction 2021-2022 =====\n")
matrix2 <- cor_table(pre, "woba", vars_base)
print(matrix2)

# Matrix 3 — Post-restriction 2023–2025, wOBA (includes bat tracking)
cat("\n===== MATRIX 3: wOBA | Post-Restriction 2023-2025 =====\n")
matrix3 <- cor_table(post, "woba", vars_post)
print(matrix3)

# ═══════════════════════════════════════════════════════════════════════════════
# xwOBA AS RESPONSE
# ═══════════════════════════════════════════════════════════════════════════════

# Matrix 4 — Full 2021–2025, xwOBA
cat("\n===== MATRIX 4: xwOBA | Full 2021-2025 =====\n")
matrix4 <- cor_table(full, "xwoba", vars_base)
print(matrix4)

# Matrix 5 — Pre-restriction 2021–2022, xwOBA
cat("\n===== MATRIX 5: xwOBA | Pre-Restriction 2021-2022 =====\n")
matrix5 <- cor_table(pre, "xwoba", vars_base)
print(matrix5)

# Matrix 6 — Post-restriction 2023–2025, xwOBA (includes bat tracking)
cat("\n===== MATRIX 6: xwOBA | Post-Restriction 2023-2025 =====\n")
matrix6 <- cor_table(post, "xwoba", vars_post)
print(matrix6)


# ── Export all 6 matrices to CSV ──────────────────────────────────────────────
write.csv(matrix1, "matrix1_wOBA_full_2021_2025.csv",       row.names = FALSE)
write.csv(matrix2, "matrix2_wOBA_pre_2021_2022.csv",        row.names = FALSE)
write.csv(matrix3, "matrix3_wOBA_post_2023_2025.csv",       row.names = FALSE)
write.csv(matrix4, "matrix4_xwOBA_full_2021_2025.csv",      row.names = FALSE)
write.csv(matrix5, "matrix5_xwOBA_pre_2021_2022.csv",       row.names = FALSE)
write.csv(matrix6, "matrix6_xwOBA_post_2023_2025.csv",      row.names = FALSE)

cat("\nAll 6 matrices exported to CSV.\n")


# ═══════════════════════════════════════════════════════════════════════════════
# SIMPLE LINEAR REGRESSIONS — Top 3 predictors vs wOBA (Full 2021–2025)
# ═══════════════════════════════════════════════════════════════════════════════

library(ggplot2)

watermark <- "Updated wOBA Project - Ian Denning"

# ── 1. Barrel Rate vs wOBA ────────────────────────────────────────────────────
slr_barrel <- lm(woba ~ barrel_batted_rate, data = full)
cat("\n===== SLR: Barrel Rate vs wOBA =====\n")
print(summary(slr_barrel))

r2_barrel <- round(summary(slr_barrel)$r.squared, 3)

p1 <- ggplot(full, aes(x = barrel_batted_rate, y = woba)) +
  geom_point(color = "dodgerblue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5,
           label = paste0("R² = ", r2_barrel), size = 4, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -2.5,
           label = watermark, size = 3, color = "gray60", fontface = "italic") +
  labs(title = "Barrel Rate vs wOBA (2021–2025)",
       x = "Barrel Rate (%)",
       y = "wOBA") +
  theme_minimal()

print(p1)
ggsave("figures/part2_counts_and_skills/slr_barrel_rate_wOBA.png", plot = p1, width = 8, height = 6, dpi = 300)

# ── 2. Exit Velocity vs wOBA ──────────────────────────────────────────────────
slr_ev <- lm(woba ~ exit_velocity_avg, data = full)
cat("\n===== SLR: Exit Velocity vs wOBA =====\n")
print(summary(slr_ev))

r2_ev <- round(summary(slr_ev)$r.squared, 3)

p2 <- ggplot(full, aes(x = exit_velocity_avg, y = woba)) +
  geom_point(color = "#BF5700", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5,
           label = paste0("R² = ", r2_ev), size = 4, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -2.5,
           label = watermark, size = 3, color = "gray60", fontface = "italic") +
  labs(title = "Exit Velocity vs wOBA (2021–2025)",
       x = "Average Exit Velocity (mph)",
       y = "wOBA") +
  theme_minimal()

print(p2)
ggsave("figures/part2_counts_and_skills/slr_exit_velocity_wOBA.png", plot = p2, width = 8, height = 6, dpi = 300)

# ── 3. Hard Hit % vs wOBA ─────────────────────────────────────────────────────
slr_hh <- lm(woba ~ hard_hit_percent, data = full)
cat("\n===== SLR: Hard Hit % vs wOBA =====\n")
print(summary(slr_hh))

r2_hh <- round(summary(slr_hh)$r.squared, 3)

p3 <- ggplot(full, aes(x = hard_hit_percent, y = woba)) +
  geom_point(color = "#0C8B8B", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5,
           label = paste0("R² = ", r2_hh), size = 4, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -2.5,
           label = watermark, size = 3, color = "gray60", fontface = "italic") +
  labs(title = "Hard Hit % vs wOBA (2021–2025)",
       x = "Hard Hit % (%)",
       y = "wOBA") +
  theme_minimal()

print(p3)
ggsave("figures/part2_counts_and_skills/slr_hard_hit_wOBA.png", plot = p3, width = 8, height = 6, dpi = 300)

# ── 4. Avg Swing Speed vs wOBA (Post-2023 only) ───────────────────────────────
slr_ss <- lm(woba ~ avg_swing_speed, data = post)
cat("\n===== SLR: Avg Swing Speed vs wOBA (2023–2025) =====\n")
print(summary(slr_ss))

r2_ss <- round(summary(slr_ss)$r.squared, 3)

p4 <- ggplot(post, aes(x = avg_swing_speed, y = woba)) +
  geom_point(color = "#551C8C", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.5,
           label = paste0("R² = ", r2_ss), size = 4, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -2.5,
           label = watermark, size = 3, color = "gray60", fontface = "italic") +
  labs(title = "Avg Swing Speed vs wOBA (2023–2025)",
       x = "Average Swing Speed (mph)",
       y = "wOBA") +
  theme_minimal()

print(p4)
ggsave("figures/part2_counts_and_skills/slr_swing_speed_wOBA.png", plot = p4, width = 8, height = 6, dpi = 300)

cat("\nAll 4 plots exported as PNG.\n")

