# driveline_high_performance_analysis

Leveraging Driveline's high performance training data to understand how strength and conditioning metrics relate to
throwing velocity and swing speed, and to help a coach with limited resources spot athletes with the physical
profile to become elite throwers or hitters.

**Read the full analysis: [WRITEUP.md](WRITEUP.md).** Coaches can go straight to the
[Application](WRITEUP.md#8-application) section: test, sort, train and retest.

Headlines:

- Playing level, body weight and countermovement jump height predict pitch velocity with R² 0.81 (±5.3 mph) and bat
  speed with R² 0.76 (±4.1 mph), the same as the full force-plate battery.
- The screen works best in high school (R² 0.79 / 0.74 within level).
- Elite athletes (90+ mph / 70+ mph) are mainly bigger and more powerful; per pound they still produce more concentric
  power, and elite throwers are stronger for their weight. Asymmetry, T-spine mobility and jump strategy don't separate them.
- In Driveline's motion-capture data, movement explains far more than size once athletes are mature: faster throwers block
  harder with the front leg, rotate the trunk faster and get more layback; faster swingers rotate the trunk and arms faster.

## Repository layout

```
WRITEUP.md                  consolidated write-up (start here)
run_all.R                   reproduces every output: Rscript run_all.R
R/
  01_scouting_model.R              weight-room prediction model, benchmarks, upside gap
  02_elite_group_comparison.R      90+ / 70+ mph elite vs. rest
  03_shoulder_strength_side_check.R shoulder strength, T-spine, throwing side
  04_biomechanics_elite_movement.R pitching / hitting motion-capture analysis
  05_export_coach_model.R          portable model + builds coach_tool/index.html
  06_application_checks.R          repeat-test changes + sorting rule for the Application section
coach_tool/
  template.html             coach page source
  index.html                built coach page (open in any browser)
outputs/
  figures/                  charts used in the write-up
  tables/                   result tables (CSV)
  models/                   coach_model.json (.rds model objects are regenerated, not committed)
archive/v1/                 original v1 analysis, kept unchanged for reference
```

## Running it

```
Rscript run_all.R
```

Takes about 2 minutes and downloads the Driveline data from GitHub. To use local copies instead, set
`HP_OBP_CSV=/path/to/hp_obp.csv` and `OBP_DIR=/path/to/openbiomechanics`. Packages: dplyr, tidyr, ggplot2, caret,
glmnet, ranger, jsonlite.

## Data licence and attribution

Data: [Driveline OpenBiomechanics Project](https://github.com/drivelineresearch/openbiomechanics), high_performance
module (plus the baseball_pitching and baseball_hitting modules), licensed [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). The files in `outputs/` and the
model embedded in `coach_tool/` are derived from it, so they are shared under the same licence, for non-commercial use
only. The OpenBiomechanics licence also forbids any use by employees, contractors or significant shareholders of
professional sports organisations without a commercial licence from Driveline.
