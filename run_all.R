# Reproduce every output used in WRITEUP.md. Run from the repo root:
#   Rscript run_all.R
# Optional: set HP_OBP_CSV to a local copy of hp_obp.csv to avoid re-downloading.
# Packages: dplyr, tidyr, ggplot2, caret, glmnet, ranger, jsonlite
scripts = c("R/scouting_model.R",               # prediction tiers, importance, benchmarks, scoring
            "R/elite_group_comparison.R",       # 90+ / 70+ mph elite vs. rest
            "R/shoulder_strength_side_check.R", # shoulder strength, T-spine, throwing side
            "R/export_coach_model.R")           # portable model for coach_tool/index.html
for (s in scripts) {
  message("\n==== ", s, " ====")
  set.seed(2026)
  source(s, echo = FALSE, local = new.env())
}
