# driveline_high_performance_analysis

Leveraging Driveline's high performance training data to understand how strength and conditioning metrics relate to
throwing velocity and swing speed, and to help a coach with limited resources spot athletes with the physical
profile to become elite throwers or hitters.

**Read the full analysis: [WRITEUP.md](WRITEUP.md).**

Headlines:

- Playing level, body weight and countermovement jump height predict pitch velocity with R² 0.81 (±5.3 mph) and bat
  speed with R² 0.76 (±4.1 mph), the same as the full force-plate battery.
- The screen works best in high school (R² 0.79 / 0.74 within level).
- Elite athletes (90+ mph / 70+ mph) are mainly bigger and more powerful; per pound they still produce more concentric
  power, and elite throwers are stronger for their weight. Asymmetry, T-spine mobility and jump strategy don't separate them.

## Repository layout

| Path | Contents |
|---|---|
| `WRITEUP.md` | Consolidated write-up: data context, methods, results, coach guidance, limitations |
| `run_all.R` | Reproduces every output (`Rscript run_all.R`) |
| `R/` | Analysis scripts (prediction model, elite comparison, shoulder/side check, coach model export) |
| `outputs/` | Tables and figures used in the write-up |
| `coach_tool/index.html` | Coach scoring page, opens in any browser |
| `high_performance_analysis.R`, `Athletic Performance Analysis.Rmd` | Original (v1) analysis, kept for reference |

## Data licence and attribution

Data: [Driveline OpenBiomechanics Project](https://github.com/drivelineresearch/openbiomechanics), high_performance
module, licensed [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). The files in `outputs/` and the
model embedded in `coach_tool/` are derived from it, so they are shared under the same licence, for non-commercial use
only. The OpenBiomechanics licence also forbids any use by employees, contractors or significant shareholders of
professional sports organisations without a commercial licence from Driveline.
