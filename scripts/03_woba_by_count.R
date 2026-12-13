# ============================================================
# Part 2: wOBA and xwOBA by ball-strike count
# Author:  Ian Denning
# Project: To Take or Not to Take (MLB first-pitch decisions & wOBA)
#
# Reshapes the 12-count table to long format, then charts mean wOBA,
# xwOBA and their gap by count (hitters with 25+ PA in that count).
#
# Inputs:
#   data/raw/woba_by_count_2021_2025_wide.csv
# Outputs:
#   data/processed/woba_by_count_long.csv
#   data/processed/pa_summary_by_count.csv
#   figures/part2_counts_and_skills/barchart_*.png
# Run from the project root (open mlb-woba-first-pitch.Rproj).
# ============================================================

library(readr)
library(ggplot2)
wOBA_All_Counts <- read_csv("data/raw/woba_by_count_2021_2025_wide.csv", show_col_types = FALSE)

library(dplyr)
library(tidyr)

# ── Step 1: Reshape each count block into its own dataframe, then stack ────────

counts <- c("00", "01", "02", "10", "11", "12", "20", "21", "22", "30", "31", "32")

long_list <- lapply(counts, function(ct) {
  df <- data.frame(
    player   = wOBA_All_Counts[[paste0("player_names", ct)]],
    count    = paste0(substr(ct, 1, 1), "-", substr(ct, 2, 2)),
    woba     = wOBA_All_Counts[[paste0("woba_", ct)]],
    xwoba    = wOBA_All_Counts[[paste0("xwoba_", ct)]],
    wobadiff = wOBA_All_Counts[[paste0("wobadiff_", ct)]],
    pa       = wOBA_All_Counts[[paste0("pa_", ct)]]
  )
  df <- df[!is.na(df$player) & df$player != "", ]
  df
})

wOBA_Long <- bind_rows(long_list)

# ── Step 2: Clean PA column (remove commas if present) ────────────────────────
wOBA_Long$pa <- as.numeric(gsub(",", "", wOBA_Long$pa))

# ── Step 3: Export long format to CSV ─────────────────────────────────────────
write.csv(wOBA_Long, "data/processed/woba_by_count_long.csv", row.names = FALSE)
cat("Long format CSV exported.\n")

# ── Step 4: PA summary statistics by count ────────────────────────────────────
cat("\n===== PA Summary by Count =====\n")

pa_summary <- wOBA_Long %>%
  group_by(count) %>%
  summarise(
    n      = n(),
    min    = min(pa,    na.rm = TRUE),
    q1     = quantile(pa, 0.25, na.rm = TRUE),
    median = median(pa, na.rm = TRUE),
    mean   = round(mean(pa, na.rm = TRUE), 1),
    q3     = quantile(pa, 0.75, na.rm = TRUE),
    max    = max(pa,    na.rm = TRUE)
  ) %>%
  arrange(count)

print(pa_summary)

# ── Export PA summary to CSV ───────────────────────────────────────────────────
write.csv(pa_summary, "data/processed/pa_summary_by_count.csv", row.names = FALSE)
cat("PA summary CSV exported.\n")

# Create the wOBA Bar Charts
# ── Filter to PA >= 25 ────────────────────────────────────────────────────────
wOBA_Filtered <- wOBA_Long %>%
  filter(pa >= 25)

# ── Compute mean wOBA and xwOBA per count ─────────────────────────────────────
count_summary <- wOBA_Filtered %>%
  group_by(count) %>%
  summarise(
    mean_woba  = round(mean(woba,  na.rm = TRUE), 3),
    mean_xwoba = round(mean(xwoba, na.rm = TRUE), 3),
    n          = n()
  )

# ── Order counts from pitcher-friendly to hitter-friendly ─────────────────────
count_order <- c("0-2", "1-2", "2-2", "0-1", "1-1", "3-2",
                 "0-0", "2-1", "1-0", "2-0", "3-1", "3-0")

count_summary$count <- factor(count_summary$count, levels = count_order)

# ── Bar chart: mean wOBA by count ─────────────────────────────────────────────
p_woba <- ggplot(count_summary, aes(x = count, y = mean_woba)) +
  geom_bar(stat = "identity", fill = "dodgerblue", alpha = 0.85) +
  geom_text(aes(label = mean_woba), vjust = -0.5, size = 3.5, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -1.5,
           label = "Updated wOBA Project - Ian Denning",
           size = 3, color = "gray60", fontface = "italic") +
  labs(title = "Mean wOBA by Count (2021–2025)",
       subtitle = "Qualified hitters with ≥ 25 PA at each count | Ordered pitcher-friendly → hitter-friendly",
       x = "Count",
       y = "Mean wOBA") +
  theme_minimal() +
  theme(plot.subtitle = element_text(size = 9, color = "gray40"))

print(p_woba)
ggsave("figures/part2_counts_and_skills/barchart_wOBA_by_count.png", plot = p_woba, width = 10, height = 6, dpi = 300)

# ── Bar chart: mean xwOBA by count ────────────────────────────────────────────
p_xwoba <- ggplot(count_summary, aes(x = count, y = mean_xwoba)) +
  geom_bar(stat = "identity", fill = "#BF5700", alpha = 0.85) +
  geom_text(aes(label = mean_xwoba), vjust = -0.5, size = 3.5, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -1.5,
           label = "Updated wOBA Project - Ian Denning",
           size = 3, color = "gray60", fontface = "italic") +
  labs(title = "Mean xwOBA by Count (2021–2025)",
       subtitle = "Qualified hitters with ≥ 25 PA at each count | Ordered pitcher-friendly → hitter-friendly",
       x = "Count",
       y = "Mean xwOBA") +
  theme_minimal() +
  theme(plot.subtitle = element_text(size = 9, color = "gray40"))

print(p_xwoba)
ggsave("figures/part2_counts_and_skills/barchart_xwOBA_by_count.png", plot = p_xwoba, width = 10, height = 6, dpi = 300)

# ── Bar chart: mean wobadiff by count ─────────────────────────────────────────
count_summary$mean_wobadiff <- round(count_summary$mean_woba - count_summary$mean_xwoba, 3)

p_diff <- ggplot(count_summary, aes(x = count, y = mean_wobadiff,
                                    fill = mean_wobadiff > 0)) +
  geom_bar(stat = "identity", alpha = 0.85) +
  scale_fill_manual(values = c("TRUE" = "#0C8B8B", "FALSE" = "#C0392B"),
                    labels = c("TRUE" = "Outperforming", "FALSE" = "Underperforming"),
                    name = "") +
  geom_text(aes(label = mean_wobadiff),
            vjust = ifelse(count_summary$mean_wobadiff > 0, -0.5, 1.5),
            size = 3.5, fontface = "bold") +
  annotate("text", x = Inf, y = -Inf, hjust = 1.05, vjust = -1.5,
           label = "Updated wOBA Project - Ian Denning",
           size = 3, color = "gray60", fontface = "italic") +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +
  labs(title = "Mean wOBA vs xwOBA Difference by Count (2021–2025)",
       subtitle = "Positive = hitters outperforming expected | Negative = underperforming expected",
       x = "Count",
       y = "wOBA − xwOBA") +
  theme_minimal() +
  theme(plot.subtitle = element_text(size = 9, color = "gray40"))

print(p_diff)
ggsave("figures/part2_counts_and_skills/barchart_wobadiff_by_count.png", plot = p_diff, width = 10, height = 6, dpi = 300)

cat("\nAll 3 count bar charts exported as PNG.\n")


