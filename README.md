# driveline_high_performance_analysis
leveraging Driveline's high performance training data to better understand strength and conditioning metrics to both throwing and swing speed

This data analysis observes the difference between performance metrics and swing and throwing difference.

This analysis involves initial data cleaning, leveraging the mice package within R to impute the missing values. In addition, EDA was done through correlation matrix, and k-means clustering to understand the relationships between performance related data, absent of the influence of speed. This was then validated by segmenting the data based on throwing speed, between the upper quartile of velicty (for throwing, greater than 85mph, with group 1 being split into  85 < 90 and group 2 being >= 90).

## v2: scouting model (`R/scouting_model.R`)

A rebuilt, leakage-free pipeline aimed at a coach with limited resources. Run `Rscript R/scouting_model.R`
from the repo root; results land in `outputs/`. See `docs/review_and_findings.md` for the code review and findings.
Short version: body weight + jump height (plus playing level) predict pitch velo with R² 0.81 and bat speed with
R² 0.75, essentially the same as the full force-plate battery, and the screen works best at the high-school level.

### Coach scoring page (`coach_tool/index.html`)

A single-file web page a coach can open in any browser. Enter playing level, body weight and CMJ jump height
(radar velo / bat speed optional) to get expected velo and bat speed, an 80% range, a percentile within level and an
upside gap, plus a roster that sorts, imports pasted rows and copies out as CSV. It uses `outputs/coach_model.json`,
built by `Rscript R/export_coach_model.R` (3-input polynomial regression, CV RMSE 5.3 mph pitch / 4.1 mph bat).

### Elite vs. rest (`R/elite_group_comparison.R`)

Compares 90+ mph throwers and 70+ mph hitters with everyone else on 31 performance metrics: raw, adjusted for level and
body weight, and adjusted for level, weight and jump height. Outputs: `outputs/elite_vs_rest_comparison.csv`,
`outputs/elite_vs_rest_effects.png`, `outputs/elite_floors.csv`. Findings in `docs/review_and_findings.md`.

## Data licence and attribution

Data: [Driveline OpenBiomechanics Project](https://github.com/drivelineresearch/openbiomechanics), high_performance module,
licensed [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). The files in `outputs/` and the model
embedded in `coach_tool/` are derived from it, so they are shared under the same licence, for non-commercial use only.
The OpenBiomechanics licence also forbids any use by employees, contractors or significant shareholders of professional
sports organisations without a commercial licence from Driveline.
