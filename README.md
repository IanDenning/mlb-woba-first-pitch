# To Take or Not to Take: First-Pitch Decisions, the Count, and wOBA

Does swinging at the first pitch help or hurt a hitter? This project started as a class project (SDS 320E, UT Austin, Fall 2025) and then expanded to five seasons of Statcast data to find what actually drives a hitter's wOBA.

**Ian Denning** · Built in R

📄 **[Read the full write-up (PDF)](reports/portfolio_article.pdf)**

---

## Key Findings

**1. Swinging or taking the first pitch doesn't matter. The result of that pitch does.**
For 215 hitters in 2025 (400+ PA), first-pitch swing rate had no relationship with wOBA (p = 0.980). Hitters with above-median first-pitch strike rates had slightly lower wOBA (−.011, p = 0.017), but the model explains under 2% of the variation (adjusted R² = 0.017).

| Term | Estimate | t | p |
|---|---|---|---|
| Intercept | 0.332 | 37.24 | < 0.001 |
| First-pitch swing % | −0.0000066 | −0.03 | 0.980 |
| Above-median first-pitch strike rate | −0.0105 | −2.41 | 0.017 |

**2. The count changes everything.** Across 2021-2025, average wOBA ranges from .163 in 0-2 counts to .671 in 3-0, a 4x difference. Winning the first pitch matters: hitters average **.394 after going 1-0 versus .354 after falling behind 0-1**, a 40-point gap.

![Mean wOBA by count](figures/part2_counts_and_skills/barchart_wOBA_by_count.png)

**3. Barrels are the skill that matters most.** Among batted-ball and swing metrics for qualified hitters, barrel rate is the strongest predictor of both wOBA (r = 0.59) and xwOBA (r = 0.72), ahead of exit velocity and hard-hit rate. Bat speed, tracked from 2023 on, ranks only fourth. "Just swing harder" is half an answer.

**4. Chasing when ahead is expensive.** Hitters underperform their xwOBA in almost every count, even favorable ones like 2-0 and 3-1. Shadow-zone chase rate when ahead in the count explains **43% of the variation in wOBA** (R² = 0.428, n = 511). Each extra percentage point of chasing costs about 5 points of wOBA. Bumping Juan Soto's chase rate (8.8%) to Shohei Ohtani's (19.0%) would cost him about 51 points.

![Shadow zone chase rate vs wOBA](figures/part2_counts_and_skills/slr_shadow_woba_scatter.png)

## Data

All data comes from [Baseball Savant](https://baseballsavant.mlb.com), MLB's public Statcast database.

| File | Contents |
|---|---|
| `data/raw/first_pitch_2025.csv` | 215 hitters, 2025, 400+ PA: wOBA, first-pitch swing %, first-pitch strike rate group |
| `data/raw/qualified_hitters_2021_2025.csv` | Qualified hitter-seasons, 2021-2025: wOBA, xwOBA and batted-ball and swing metrics |
| `data/raw/woba_by_count_2021_2025_wide.csv` | wOBA, xwOBA and PA for every hitter in each of the 12 counts |
| `data/raw/shadow_zone_chase_hitter_ahead_2021_2025.csv` | Shadow-zone pitches, swings and chase rate when the hitter is ahead |
| `data/processed/` | Long-format count data, PA summaries and all six correlation matrices |

## How to Run

1. Clone the repo and open `mlb-woba-first-pitch.Rproj` in RStudio.
2. Install packages: `install.packages("tidyverse")`
3. Run the scripts in any order. Each one loads its own data:

| Script | What it does |
|---|---|
| `scripts/01_first_pitch_model.R` | Part 1: multiple regression, assumption checks, counterfactuals |
| `scripts/02_correlation_matrices.R` | Six correlation matrices (wOBA and xwOBA; full, pre-2023 and post-2023) and top-predictor regressions |
| `scripts/03_woba_by_count.R` | wOBA, xwOBA and their gap by count |
| `scripts/04_chase_rate_regression.R` | Shadow-zone chase rate vs. wOBA when ahead, with Soto/Ohtani counterfactuals |

## Repository Structure

```
mlb-woba-first-pitch/
├── data/
│   ├── raw/          # Baseball Savant exports
│   └── processed/    # Reshaped data and correlation matrices
├── scripts/          # 01–04
├── figures/
│   ├── part1_first_pitch/
│   └── part2_counts_and_skills/
└── reports/          # Write-up, plus the original class poster, proposal and report
```

## Methods Notes

- **wOBA** weights each way of reaching base by its run value, making it a better single measure of offense than AVG, OBP or OPS.
- **Pre- and post-2023 splits** account for the pitch clock and shift restrictions introduced in 2023.
- Count-level averages use hitters with at least 25 PA in that count. Chase-rate models use hitters with at least 100 shadow-zone pitches while ahead.
- Part 1's design (one numeric and one binary predictor, one season) was set by the class requirements. Part 2 removes those limits.

## Next Steps

Flip the analysis to pitchers: which pitch types, and which traits like velocity, spin, extension and movement, best suppress wOBA in each count.

---

© 2026 Ian Denning. Code and write-ups shared for viewing; please ask before reusing.
