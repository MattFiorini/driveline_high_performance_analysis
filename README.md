# driveline_high_performance_analysis
leveraging Driveline's high performance training data to better understand strength and conditioning metrics to both throwing and swing speed

This data analysis observes the difference between performance metrics and swing and throwing difference.

This analysis involves initial data cleaning, leveraging the mice package within R to impute the missing values. In addition, EDA was done through correlation matrix, and k-means clustering to understand the relationships between performance related data, absent of the influence of speed. This was then validated by segmenting the data based on throwing speed, between the upper quartile of velicty (for throwing, greater than 85mph, with group 1 being split into  85 < 90 and group 2 being >= 90).

## v2: scouting model (`R/scouting_model.R`)

A rebuilt, leakage-free pipeline aimed at a coach with limited resources. Run `Rscript R/scouting_model.R`
from the repo root; results land in `outputs/`. See `docs/review_and_findings.md` for the code review and findings.
Short version: body weight + jump height (plus playing level) predict pitch velo with R² 0.81 and bat speed with
R² 0.75, essentially the same as the full force-plate battery, and the screen works best at the high-school level.
