# =============================================================================
# Driveline High Performance -> Throwing / Swing Speed Scouting Model (v2)
#
# Goal: give a coach with limited resources a defensible way to flag athletes
# whose physical profile suggests they can become elite throwers / hitters.
#
# What changed vs. archive/v1/high_performance_analysis.R (see WRITEUP.md, section 10):
#   * playing_level is KEPT. It is the biggest confounder (HS avg 71 mph vs
#     College/Pro 83 mph) and the comparison a coach actually needs is
#     "elite for his level".
#   * De-duplication is done per outcome: each athlete's most recent test that
#     actually HAS a pitch (or bat) speed. Taking the most recent test overall
#     threw away valid velocity readings from earlier sessions.
#   * Invalid outcomes removed (pitch_speed_mph == 0).
#   * Asymmetry metrics are signed (L-R %), centred on 0, and the sign depends
#     on handedness, so they are converted to absolute magnitude. The old
#     "% difference between group means" on these columns divided by numbers
#     close to 0, which is why asymmetry looked like the top differentiator.
#   * All preprocessing (imputation, scaling) happens INSIDE cross-validation
#     folds, so the reported accuracy is honest. The old script ran mice and
#     PCA on the full data before splitting.
#   * Models are compared with repeated 5-fold CV instead of one 80/20 split,
#     whose noise (+/- 0.1 R^2) was larger than the differences being compared.
#   * Feature tiers answer the resource question directly:
#       T0 "free"      : playing level + body weight
#       T1 "low cost"  : T0 + jump-mat / phone-app jumps + T-spine mobility
#                        (incl. Sayers estimated peak power, r = 0.97 with the
#                        force-plate value)
#       T2 "full lab"  : T1 + every force-plate metric + shoulder IR/ER strength
#                        (handheld dynamometer). NOTE: per the Driveline
#                        README, ShoulderER*/IR* are supine rotation STRENGTH
#                        from a dynamometer, not range of motion.
#   * Coach-facing outputs: level-specific benchmark table, a saved model and
#     score_athletes() that returns expected velo, an 80% range, percentile
#     vs. level peers, and an "upside gap" for athletes who already have a
#     radar reading.
#
# Run from the repo root:  Rscript R/01_scouting_model.R
# Outputs are written to outputs/.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(caret)
  library(glmnet)
  library(ranger)
})

set.seed(2026)
for (d in c("outputs/figures", "outputs/tables", "outputs/models")) dir.create(d, recursive = TRUE, showWarnings = FALSE)

DATA_URL = "https://raw.githubusercontent.com/drivelineresearch/openbiomechanics/main/high_performance/data/hp_obp.csv"
raw = read.csv(Sys.getenv("HP_OBP_CSV", DATA_URL))

# -----------------------------------------------------------------------------
# 1. Clean + feature engineering
# -----------------------------------------------------------------------------
lb_to_kg = 1 / 2.20462

features = raw %>%
  transmute(
    athlete_uid,
    test_date = as.Date(test_date),
    playing_level = factor(playing_level, levels = c("High School", "College", "Pro")),
    pitch_speed_mph = ifelse(pitch_speed_mph > 0, pitch_speed_mph, NA),
    bat_speed_mph,

    # ---- T0: free -----------------------------------------------------------
    body_weight_lbs = body_weight_.lbs.,

    # ---- T1: low cost (scale, jump mat / phone app, T-spine ROM) ------------
    cmj_jump_height_cm = jump_height_.imp.mom._.cm._mean_cmj,
    sj_jump_height_cm  = jump_height_.imp.mom._.cm._mean_sj,
    # Sayers et al. (1999) peak power estimate from jump height + body mass
    est_peak_power_w   = 60.7 * jump_height_.imp.mom._.cm._mean_cmj +
                         45.3 * body_weight_.lbs. * lb_to_kg - 2055,
    hop_jump_height_cm = best_jump_height_.flight_time._.cm._mean_ht,
    hop_rsi            = best_rsi_.flight.contact_time._mean_ht,
    tspine_rom_avg     = rowMeans(cbind(TSpineRomL, TSpineRomR), na.rm = TRUE),

    # ---- T2: full force plate lab + dynamometer --------------------------------
    # shoulder rotation strength (dynamometer; units undocumented). Side is unknown,
    # so use the stronger side and the summed IR + ER strength.
    shoulder_er_strength_max = pmax(ShoulderERL, ShoulderERR, na.rm = TRUE),
    shoulder_ir_strength_max = pmax(ShoulderIRL, ShoulderIRR, na.rm = TRUE),
    shoulder_rot_strength_sum = pmax(ShoulderERL + ShoulderIRL, ShoulderERR + ShoulderIRR, na.rm = TRUE),
    cmj_peak_power_w        = peak_power_.w._mean_cmj,
    cmj_peak_power_wkg      = peak_power_._bm_.w.kg._mean_cmj,
    cmj_conc_peak_force_n   = concentric_peak_force_.n._mean_cmj,
    cmj_ecc_peak_force_n    = eccentric_peak_force_.n._mean_cmj,
    cmj_min_ecc_force_n     = minimum_eccentric_force_.n._mean_cmj,
    cmj_ecc_braking_rfd     = eccentric_braking_rfd_.n.s._mean_cmj,
    cmj_ecc_duration_ms     = eccentric_duration_.ms._mean_cmj,
    cmj_conc_duration_ms    = concentric_duration_.ms._mean_cmj,
    cmj_rsi_mod             = rsi.modified_.m.s._mean_cmj,
    cmj_depth_cm            = countermovement_depth_.cm._mean_cmj,
    cmj_stiffness           = lower.limb_stiffness_.n.m._mean_cmj,
    sj_peak_power_w         = peak_power_.w._mean_sj,
    imtp_peak_force_n       = peak_vertical_force_.n._max_imtp,
    imtp_net_peak_force_n   = net_peak_vertical_force_.n._max_imtp,
    imtp_force_100ms_n      = force_at_100ms_.n._max_imtp,
    imtp_force_200ms_n      = force_at_200ms_.n._max_imtp,
    imtp_relative_strength  = relative_strength,
    hop_active_stiffness    = best_active_stiffness_.n.m._mean_ht,
    # handedness unknown -> use magnitude of asymmetry, not its sign
    abs_asym_cmj_stiffness  = abs(cmj_stiffness_asymmetry_.._l.r._mean_cmj),
    abs_asym_cmj_ecc_decel  = abs(eccentric_deceleration_impulse_.asymmetry._.._l.r._mean_cmj),
    abs_asym_cmj_p1_conc    = abs(p1_concentric_impulse_asymmetry_.._l.r._mean_cmj),
    abs_asym_cmj_p2_conc    = abs(p2_concentric_impulse_asymmetry_.._l.r._mean_cmj),
    abs_asym_sj_p1_conc     = abs(p1_concentric_impulse_asymmetry_.._l.r._mean_sj),
    abs_asym_sj_p2_conc     = abs(p2_concentric_impulse_asymmetry_.._l.r._mean_sj)
    # peak_*_pp (plyo push-up) columns dropped: 77% missing
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x) | is.infinite(.x), NA, .x)),
         # shoulder strength > 150 is an entry error (one ER reading is 342; next highest ~100)
         across(c(shoulder_er_strength_max, shoulder_ir_strength_max), ~ ifelse(.x > 150, NA, .x)),
         shoulder_rot_strength_sum = ifelse(shoulder_rot_strength_sum > 300, NA, shoulder_rot_strength_sum))

T0 = c("playing_level", "body_weight_lbs")
T1 = c(T0, "cmj_jump_height_cm", "sj_jump_height_cm", "est_peak_power_w",
       "hop_jump_height_cm", "hop_rsi", "tspine_rom_avg")
T2 = c(T1, setdiff(names(features),
                   c(T1, "athlete_uid", "test_date", "pitch_speed_mph", "bat_speed_mph")))
TIERS = list(T0_free = T0, T1_low_cost = T1, T2_full_lab = T2)

# one row per athlete per outcome: most recent test that has that outcome
latest_with = function(df, outcome) {
  df %>%
    filter(!is.na(.data[[outcome]]), !is.na(body_weight_lbs), !is.na(cmj_jump_height_cm)) %>%
    group_by(athlete_uid) %>%
    slice_max(test_date, n = 1, with_ties = FALSE) %>%
    ungroup()
}
pitch_df = latest_with(features, "pitch_speed_mph")
hit_df   = latest_with(features, "bat_speed_mph")
cat(sprintf("Pitching athletes: %d | Hitting athletes: %d\n", nrow(pitch_df), nrow(hit_df)))

# -----------------------------------------------------------------------------
# 2. Elite definition: top quartile WITHIN playing level
# -----------------------------------------------------------------------------
elite_cut = function(df, outcome) {
  df %>% group_by(playing_level) %>%
    summarise(n = n(), median = median(.data[[outcome]]),
              elite_cut_p75 = quantile(.data[[outcome]], 0.75), .groups = "drop")
}
cuts = bind_rows(
  elite_cut(pitch_df, "pitch_speed_mph") %>% mutate(outcome = "pitch_speed_mph"),
  elite_cut(hit_df, "bat_speed_mph")     %>% mutate(outcome = "bat_speed_mph"))
print(cuts)
write.csv(cuts, "outputs/tables/elite_thresholds_by_level.csv", row.names = FALSE)

flag_elite = function(df, outcome) {
  df %>% left_join(cuts %>% filter(outcome == !!outcome) %>% select(playing_level, elite_cut_p75),
                   by = "playing_level") %>%
    mutate(elite = .data[[outcome]] >= elite_cut_p75)
}
pitch_df = flag_elite(pitch_df, "pitch_speed_mph")
hit_df   = flag_elite(hit_df, "bat_speed_mph")

# -----------------------------------------------------------------------------
# 3. Asymmetry re-check (replaces the % difference analysis)
#    Does |asymmetry| explain velo once level and body weight are accounted for?
# -----------------------------------------------------------------------------
asym_vars = grep("^abs_asym", names(features), value = TRUE)
asym_check = function(df, outcome) {
  base = lm(reformulate(c("playing_level", "body_weight_lbs", "est_peak_power_w"), outcome), data = df)
  bind_rows(lapply(asym_vars, function(v) {
    m = lm(reformulate(c("playing_level", "body_weight_lbs", "est_peak_power_w", v), outcome), data = df)
    co = summary(m)$coefficients[v, ]
    data.frame(outcome = outcome, variable = v, raw_cor = cor(df[[v]], df[[outcome]], use = "pair"),
               adj_coef_per_10pct = co[["Estimate"]] * 10, p_value = co[["Pr(>|t|)"]])
  }))
}
asym = bind_rows(asym_check(pitch_df, "pitch_speed_mph"), asym_check(hit_df, "bat_speed_mph"))
print(asym, digits = 3)
write.csv(asym, "outputs/tables/asymmetry_check.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Model comparison: tiers x models, repeated 5-fold CV, preprocessing in-fold
# -----------------------------------------------------------------------------
ctrl = trainControl(method = "repeatedcv", number = 5, repeats = 5,
                    savePredictions = "final", allowParallel = FALSE)

fit_one = function(df, outcome, vars, method) {
  x = df[, vars, drop = FALSE]
  if ("playing_level" %in% vars) {
    x = cbind(x[, setdiff(vars, "playing_level"), drop = FALSE],
              model.matrix(~ playing_level, df)[, -1, drop = FALSE])
  }
  x = as.data.frame(x)
  args = list(x = x, y = df[[outcome]], trControl = ctrl, metric = "RMSE")
  if (method == "glmnet") {
    args = c(args, list(method = "glmnet", tuneLength = 8,
                        preProcess = c("medianImpute", "center", "scale")))
  } else {
    p = ncol(x)
    args = c(args, list(method = "ranger", num.trees = 500, importance = "permutation",
                        preProcess = "medianImpute",
                        tuneGrid = expand.grid(mtry = unique(pmax(1, round(c(sqrt(p), p / 3, p / 2)))),
                                               splitrule = "variance", min.node.size = c(5, 20))))
  }
  do.call(train, args)
}

oof = function(m) {   # out-of-fold predictions averaged over repeats
  m$pred %>% group_by(rowIndex) %>% summarise(pred = mean(pred), obs = first(obs), .groups = "drop") %>%
    arrange(rowIndex)
}
auc = function(score, label) {  # Mann-Whitney AUC
  r = rank(score); n1 = sum(label); n0 = sum(!label)
  (sum(r[label]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

results = list(); models = list()
for (outcome in c("pitch_speed_mph", "bat_speed_mph")) {
  df = if (outcome == "pitch_speed_mph") pitch_df else hit_df
  for (tier in names(TIERS)) for (method in c("glmnet", "ranger")) {
    if (tier == "T0_free" && method == "ranger") next
    cat("Fitting", outcome, tier, method, "\n")
    m = fit_one(df, outcome, TIERS[[tier]], method)
    o = oof(m)
    best = m$results[which.min(m$results$RMSE), ]
    results[[length(results) + 1]] = data.frame(
      outcome, tier, method, n = nrow(df), n_features = length(TIERS[[tier]]),
      cv_RMSE = best$RMSE, cv_Rsq = best$Rsquared, cv_MAE = best$MAE,
      elite_AUC = auc(o$pred, df$elite))
    models[[paste(outcome, tier, method, sep = "|")]] = m
  }
}
results = bind_rows(results)
print(results, digits = 3)
write.csv(results, "outputs/tables/model_comparison.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 5. Which low-cost metrics matter? (permutation importance, T1 random forest)
# -----------------------------------------------------------------------------
imp = bind_rows(lapply(c("pitch_speed_mph", "bat_speed_mph"), function(outcome) {
  vi = varImp(models[[paste(outcome, "T1_low_cost", "ranger", sep = "|")]], scale = TRUE)$importance
  data.frame(outcome, feature = rownames(vi), importance = vi$Overall)
}))
write.csv(imp, "outputs/tables/feature_importance_low_cost.csv", row.names = FALSE)
g = ggplot(imp, aes(importance, reorder(feature, importance))) +
  geom_col(fill = "#2b6cb0") + facet_wrap(~outcome) +
  labs(x = "Permutation importance (scaled 0-100)", y = NULL,
       title = "Low-cost metrics: what drives predicted speed") + theme_minimal(base_size = 11)
ggsave("outputs/figures/feature_importance_low_cost.png", g, width = 9, height = 5, dpi = 150)

# -----------------------------------------------------------------------------
# 6. Coach benchmarks: low-cost metrics, elite vs. rest, by level
# -----------------------------------------------------------------------------
bench_vars = setdiff(T1, "playing_level")
benchmarks = function(df, outcome) {
  df %>% group_by(playing_level, group = ifelse(elite, "elite (top 25%)", "rest")) %>%
    summarise(n = n(), across(all_of(bench_vars), ~ round(median(.x, na.rm = TRUE), 1)), .groups = "drop") %>%
    mutate(outcome = outcome, .before = 1)
}
bench = bind_rows(benchmarks(pitch_df, "pitch_speed_mph"), benchmarks(hit_df, "bat_speed_mph"))
write.csv(bench, "outputs/tables/coach_benchmarks_by_level.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 7. Scouting tool: low-cost model + calibrated range + upside gap
# -----------------------------------------------------------------------------
build_scout = function(outcome) {
  df = if (outcome == "pitch_speed_mph") pitch_df else hit_df
  r = results %>% filter(outcome == !!outcome, tier == "T1_low_cost") %>% slice_min(cv_RMSE, n = 1)
  m = models[[paste(outcome, "T1_low_cost", r$method, sep = "|")]]
  o = oof(m)
  resid = o$obs - o$pred
  list(outcome = outcome, model = m, method = r$method,
       interval = quantile(resid, c(0.10, 0.90)),  # empirical 80% range from out-of-fold errors
       reference = df %>% mutate(oof_pred = o$pred) %>%
         select(playing_level, all_of(outcome), oof_pred),
       elite_cut = cuts %>% filter(outcome == !!outcome))
}
scouts = list(pitch = build_scout("pitch_speed_mph"), bat = build_scout("bat_speed_mph"))
saveRDS(scouts, "outputs/models/scouting_models.rds")

# score_athletes(): new_df needs playing_level + body_weight_lbs + cmj_jump_height_cm;
# every other T1 column is optional (median-imputed if missing).
# Optional observed pitch_speed_mph / bat_speed_mph gives the upside gap.
score_athletes = function(new_df, scouts) {
  for (v in setdiff(T1, names(new_df))) new_df[[v]] = NA_real_
  new_df$playing_level = factor(new_df$playing_level, levels = c("High School", "College", "Pro"))
  new_df$est_peak_power_w = with(new_df, ifelse(is.na(est_peak_power_w),
    60.7 * cmj_jump_height_cm + 45.3 * body_weight_lbs * lb_to_kg - 2055, est_peak_power_w))
  x = cbind(new_df[, setdiff(T1, "playing_level")], model.matrix(~ playing_level, new_df)[, -1, drop = FALSE])
  out = new_df
  for (s in scouts) {
    key = sub("_speed_mph", "", s$outcome)
    pred = predict(s$model, newdata = x)
    out[[paste0(key, "_expected")]] = round(pred, 1)
    out[[paste0(key, "_range80")]]  = sprintf("%.1f-%.1f", pred + s$interval[1], pred + s$interval[2])
    # percentile of the expected value among same-level athletes' actual speeds
    out[[paste0(key, "_pctile_in_level")]] = mapply(function(p, lvl) {
      ref = s$reference[[s$outcome]][s$reference$playing_level == lvl]
      round(100 * mean(ref <= p))
    }, pred, as.character(new_df$playing_level))
    cut = s$elite_cut$elite_cut_p75[match(as.character(new_df$playing_level), as.character(s$elite_cut$playing_level))]
    out[[paste0(key, "_elite_cut")]] = round(cut, 1)
    if (s$outcome %in% names(new_df)) {
      # positive gap = body says he should already be faster -> skill/mechanics upside
      out[[paste0(key, "_upside_gap")]] = round(pred - new_df[[s$outcome]], 1)
    }
  }
  out
}

# Demo: score the Driveline athletes themselves using out-of-fold predictions
# (so nobody is scored by a model that saw them) and list development candidates:
# physically projectable (expected >= level elite cut) but not there yet.
demo = pitch_df %>%
  mutate(expected = scouts$pitch$reference$oof_pred,
         upside_gap = expected - pitch_speed_mph) %>%
  filter(expected >= elite_cut_p75, !elite) %>%
  arrange(desc(upside_gap)) %>%
  select(athlete_uid, playing_level, body_weight_lbs, cmj_jump_height_cm,
         est_peak_power_w, pitch_speed_mph, expected, elite_cut_p75, upside_gap)
write.csv(demo, "outputs/tables/pitching_development_candidates.csv", row.names = FALSE)
cat(sprintf("\nPitching development candidates (projectable, not yet elite): %d\n", nrow(demo)))

template = data.frame(athlete = c("Example A", "Example B"),
                      playing_level = c("High School", "High School"),
                      body_weight_lbs = c(175, 160), cmj_jump_height_cm = c(42, 33),
                      hop_rsi = c(NA, NA), tspine_rom_avg = c(NA, NA),
                      pitch_speed_mph = c(78, NA))
write.csv(template, "outputs/tables/athlete_input_template.csv", row.names = FALSE)
print(score_athletes(template, scouts))

# Quick-look plot: expected vs actual, by level
p = scouts$pitch$reference %>%
  ggplot(aes(oof_pred, pitch_speed_mph, colour = playing_level)) +
  geom_abline(linetype = 2, colour = "grey50") + geom_point(alpha = 0.5, size = 1.4) +
  labs(x = "Expected velo from low-cost metrics (out-of-fold)", y = "Actual velo (mph)",
       colour = NULL, title = "Points below the line: body ahead of the arm (upside)") +
  theme_minimal(base_size = 11)
ggsave("outputs/figures/pitch_expected_vs_actual.png", p, width = 7, height = 5, dpi = 150)

# -----------------------------------------------------------------------------
# 8. Figures for the write-up: accuracy by tier, accuracy within level
# -----------------------------------------------------------------------------
OUT_LAB = c(pitch_speed_mph = "Throwing velocity", bat_speed_mph = "Bat speed")
COLS = c("Throwing velocity" = "#257de0", "Bat speed" = "#f47230")

tier_df = results %>% group_by(outcome, tier) %>% slice_min(cv_RMSE, n = 1, with_ties = FALSE) %>% ungroup() %>%
  mutate(outcome = factor(OUT_LAB[outcome], OUT_LAB),
         tier = factor(recode(tier, T0_free = "Free\n(level + weight)", T1_low_cost = "Low cost\n(+ jump mat / app)",
                              T2_full_lab = "Full lab\n(+ force plate, dynamometer)"),
                       c("Free\n(level + weight)", "Low cost\n(+ jump mat / app)", "Full lab\n(+ force plate, dynamometer)")))
g_tier = ggplot(tier_df, aes(tier, cv_Rsq, fill = outcome)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f\n+/- %.1f mph", cv_Rsq, cv_RMSE)), position = position_dodge(width = 0.75),
            vjust = -0.25, size = 3.2, lineheight = 0.9, colour = "#191919") +
  scale_fill_manual(values = COLS, name = NULL) +
  scale_y_continuous(limits = c(0, 1.02), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
  labs(x = NULL, y = "Cross-validated R-squared",
       title = "A scale and a jump test get almost all the accuracy of a full lab",
       caption = "Best model per tier, repeated 5-fold CV. Label: R-squared and typical error (RMSE).") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot", plot.caption = element_text(colour = "#666666"))
ggsave("outputs/figures/accuracy_by_tier.png", g_tier, width = 8, height = 5, dpi = 150, bg = "white")

by_level = bind_rows(lapply(scouts, function(sc) {
  r = sc$reference; y = r[[sc$outcome]]
  r %>% mutate(y = y) %>% group_by(playing_level) %>%
    summarise(n = n(), r2 = cor(y, oof_pred)^2, rmse = sqrt(mean((y - oof_pred)^2)), .groups = "drop") %>%
    mutate(outcome = sc$outcome)
}))
write.csv(by_level, "outputs/tables/accuracy_by_level.csv", row.names = FALSE)
g_lvl = by_level %>% mutate(outcome = factor(OUT_LAB[outcome], OUT_LAB)) %>%
  ggplot(aes(playing_level, r2, fill = outcome)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", r2)), position = position_dodge(width = 0.75), vjust = -0.4, size = 3.3, colour = "#191919") +
  scale_fill_manual(values = COLS, name = NULL) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
  labs(x = NULL, y = "R-squared within level (out-of-fold)",
       title = "The physical screen works best in high school",
       caption = "Low-cost model, predictions for athletes not used to fit it. n: HS 411/225, College 272/266, Pro 57/65 (pitch/bat).") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot", plot.caption = element_text(colour = "#666666"))
ggsave("outputs/figures/accuracy_by_level.png", g_lvl, width = 7, height = 4.5, dpi = 150, bg = "white")

sessionInfo()
