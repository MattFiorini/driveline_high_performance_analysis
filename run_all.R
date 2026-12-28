# Reproduce every output used in WRITEUP.md. Run from the repo root:
#   Rscript run_all.R
# Optional: HP_OBP_CSV = local hp_obp.csv; OBP_DIR = local clone of drivelineresearch/openbiomechanics.
# Packages: dplyr, tidyr, ggplot2, caret, glmnet, ranger, jsonlite
scripts = c("R/01_scouting_model.R",               # prediction tiers, importance, benchmarks, scoring
            "R/02_elite_group_comparison.R",       # 90+ / 70+ mph elite vs. rest
            "R/03_shoulder_strength_side_check.R", # shoulder strength, T-spine, throwing side
            "R/04_biomechanics_elite_movement.R",  # pitching / hitting motion capture
            "R/05_export_coach_model.R",           # portable model for coach_tool/index.html
            "R/06_application_checks.R")           # repeat-test changes, sorting rule
for (s in scripts) {
  message("\n==== ", s, " ====")
  set.seed(2026)
  source(s, echo = FALSE, local = new.env())
}
