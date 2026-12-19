# Scouting model v2: code review and findings

Data: Driveline OpenBiomechanics `hp_obp.csv` (1,934 tests, 1,162 athletes). Script: `R/scouting_model.R`.
All numbers below are out-of-fold (repeated 5x5 cross-validation, preprocessing inside folds).

## Headline findings

1. **A coach doesn't need force plates.** Body weight + a counter-movement jump height (jump mat or phone app),
   plus playing level, gets essentially all of the predictive signal the full lab battery does.

   | Outcome | Free (level + weight) | Low cost (T1) | Full lab (T2) |
   |---|---|---|---|
   | Pitch velo R² / RMSE | 0.63 / 7.5 mph | **0.81 / 5.3 mph** | 0.82 / 5.3 mph |
   | Bat speed R² / RMSE | 0.59 / 5.3 mph | **0.75 / 4.2 mph** | 0.76 / 4.1 mph |

   The key derived metric is **estimated peak power** (Sayers equation:
   `60.7 x jump height(cm) + 45.3 x mass(kg) - 2055`), which correlates 0.97 with force-plate peak power
   and is the #1 feature for both outcomes.

2. **Physical screening works best at the high-school level.** Within-level R² of the low-cost model:
   HS 0.79 (pitch) / 0.74 (bat); College 0.37 / 0.49; Pro 0.21 / 0.45. Once athletes are physically mature,
   skill and mechanics separate them, so the tool is most useful exactly where a resource-limited coach scouts.

3. **Identifying "elite for level" (top 25% within level):** AUC ≈ 0.72 (pitch) and 0.77 (bat).
   Good enough to prioritise who gets a closer look; not good enough to rule anyone out.

4. **Asymmetry is not a differentiator.** The earlier conclusion came from a % difference of means on
   signed L-R asymmetry columns that are centred near 0 (dividing by ~0 inflates the %). Using absolute
   asymmetry and adjusting for level, weight and power, none of the 12 asymmetry tests is meaningful
   (one p = 0.02 out of 12, negative direction, does not survive multiple-testing correction).

5. **Shoulder mobility and T-spine add little** once size and power are known (permutation importance < 8/100).

## Issues found in `high_performance_analysis.R`

| # | Issue | Impact | Fix in v2 |
|---|---|---|---|
| 1 | `playing_level` dropped | Level is the biggest confounder (HS 71 vs College/Pro 83 mph); "elite" thresholds ignored level | Kept as a feature; elite = top 25% within level |
| 2 | Dedup keeps most recent test overall | Discards earlier tests that had a velo reading when the latest didn't | Most recent test *with* that outcome |
| 3 | `pitch_speed_mph == 0` rows kept | Invalid outcomes | Removed |
| 4 | k-means on unscaled variables | Clusters driven by Newton/Watt-scale columns; one cluster had 1 athlete | Clustering replaced by supervised model + benchmarks |
| 5 | % difference on signed asymmetry | Spurious "asymmetry separates elite" finding | Absolute asymmetry, adjusted regression |
| 6 | t-tests between groups defined by velo | Circular: significance is guaranteed | Removed |
| 7 | Upper-30% vs lower-70% correlations | Lower correlation in a truncated range is expected (range restriction), not evidence of non-linearity | Not used |
| 8 | mice and PCA fit on all data before split | Leakage into the test set | Median imputation/scaling inside CV folds |
| 9 | Single 80/20 split to compare models | Split noise (±0.1 R²) larger than model differences | Repeated 5-fold CV |
| 10 | `TrControl` typo in xgboost `train()` | Silently ignored; used bootstrap default | n/a |
| 11 | Index-based column reordering (`[,c(39,1:38)]`) and hard-coded `setwd()` | Breaks if columns change / on other machines | Named columns, relative paths |
| 12 | `rollapplyr` block has a stray `?` and doesn't run | Script errors | Removed |

## Coach-facing outputs (`outputs/`)

- `elite_thresholds_by_level.csv`: top-25% cut-offs (pitch HS 79.6, College 88.5, Pro 90.2 mph; bat HS 63.4, College 71.3, Pro 72.1 mph).
- `coach_benchmarks_by_level.csv`: median low-cost metrics for elite vs. rest at each level
  (e.g. HS elite throwers: 181 lb, 40 cm CMJ vs. 145 lb, 29 cm for the rest).
- `scouting_models.rds` + `score_athletes()`: fill in `athlete_input_template.csv`
  (only level, body weight and CMJ height are required) to get expected velo/bat speed, an 80% range,
  percentile vs. level peers, and an **upside gap** (expected minus radar reading: physically ready but not
  yet throwing to it, i.e. a mechanics/skill development candidate).
- `pitching_development_candidates.csv`: demo of that list on the Driveline data (31 athletes).

## Limits

- Cross-sectional: the model predicts *current* speed from *current* physical profile. It cannot prove an athlete
  *will become* elite. 253 pitchers have repeat tests (83 spanning more than 6 months), which is thin but enough
  for a first longitudinal check.
- No age or height in the data; within high school, maturation is likely doing a lot of the work.
- Driveline athletes are a selected population (people who pay for elite training), so benchmarks skew high.
