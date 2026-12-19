# =============================================================================
# Elite vs. rest: how do 90+ mph throwers and 70+ mph swingers differ physically?
#
# Elite (fixed thresholds, per Matt):  pitch_speed_mph >= 90 | bat_speed_mph >= 70
# One row per athlete per outcome (most recent test that has that outcome).
#
# For every performance metric we report:
#   * medians for elite and rest
#   * raw effect size (Hedges' g): difference in pooled-SD units
#   * adjusted effect: difference in SD units after controlling for playing
#     level and body weight (lm(scale(metric) ~ elite + level + body weight)).
#     This separates "elite athletes are just bigger / older" from "elite
#     athletes produce or use force differently for their size".
#   * Benjamini-Hochberg FDR-corrected p-values (many metrics are tested)
# Percent differences are NOT used: asymmetry metrics are centred near 0, so a
# % change of a mean near 0 is meaningless (this was the issue in v1).
#
# Also writes "floors": the 10th percentile of each low-cost metric among elite
# athletes, and the share of non-elite athletes already above it.
#
# Data: Driveline OpenBiomechanics (CC BY-NC-SA 4.0). Run from repo root:
#   Rscript R/02_elite_group_comparison.R
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(ggplot2) })

DATA_URL = "https://raw.githubusercontent.com/drivelineresearch/openbiomechanics/main/high_performance/data/hp_obp.csv"
raw = read.csv(Sys.getenv("HP_OBP_CSV", DATA_URL))
for (d in c("outputs/figures", "outputs/tables", "outputs/models")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
ELITE = c(pitch_speed_mph = 90, bat_speed_mph = 70)

# metric, label, group ---------------------------------------------------------
METRICS = tribble(
  ~metric,                    ~label,                               ~group,
  "body_weight_lbs",          "Body weight (lb)",                   "Size",
  "cmj_peak_power_w",         "CMJ peak power (W)",                 "Absolute output",
  "sj_peak_power_w",          "SJ peak power (W)",                  "Absolute output",
  "cmj_conc_peak_force_n",    "CMJ concentric peak force (N)",      "Absolute output",
  "cmj_ecc_peak_force_n",     "CMJ eccentric peak force (N)",       "Absolute output",
  "imtp_net_peak_force_n",    "IMTP net peak force (N)",            "Absolute output",
  "imtp_force_100ms_n",       "IMTP force at 100 ms (N)",           "Absolute output",
  "cmj_jump_height_cm",       "CMJ jump height (cm)",               "Relative output",
  "sj_jump_height_cm",        "SJ jump height (cm)",                "Relative output",
  "cmj_peak_power_wkg",       "CMJ peak power / BM (W/kg)",         "Relative output",
  "sj_peak_power_wkg",        "SJ peak power / BM (W/kg)",          "Relative output",
  "imtp_relative_strength",   "IMTP relative strength",             "Relative output",
  "cmj_rsi_mod",              "CMJ RSI-modified",                   "Reactive / elastic",
  "hop_rsi",                  "Hop test RSI",                       "Reactive / elastic",
  "hop_jump_height_cm",       "Hop test jump height (cm)",          "Reactive / elastic",
  "hop_active_stiffness",     "Hop active stiffness",               "Reactive / elastic",
  "cmj_stiffness",            "CMJ lower-limb stiffness",           "Reactive / elastic",
  "eur",                      "Eccentric utilisation (CMJ/SJ ht)",  "Reactive / elastic",
  "cmj_depth_cm",             "CMJ countermovement depth (cm)",     "Jump strategy",
  "cmj_ecc_duration_ms",      "CMJ eccentric duration (ms)",        "Jump strategy",
  "cmj_conc_duration_ms",     "CMJ concentric duration (ms)",       "Jump strategy",
  "cmj_ecc_braking_rfd",      "CMJ eccentric braking RFD (N/s)",    "Jump strategy",
  "abs_asym_cmj_stiffness",   "|CMJ stiffness asymmetry| (%)",      "Asymmetry",
  "abs_asym_cmj_ecc_decel",   "|CMJ ecc. decel. impulse asym.| (%)","Asymmetry",
  "abs_asym_cmj_p1_conc",     "|CMJ P1 concentric asym.| (%)",      "Asymmetry",
  "abs_asym_cmj_p2_conc",     "|CMJ P2 concentric asym.| (%)",      "Asymmetry",
  "abs_asym_sj_p1_conc",      "|SJ P1 concentric asym.| (%)",       "Asymmetry",
  "abs_asym_sj_p2_conc",      "|SJ P2 concentric asym.| (%)",       "Asymmetry",
  "shoulder_er_strength_max", "Shoulder ER strength (stronger side)","Shoulder strength / mobility",
  "shoulder_ir_strength_max", "Shoulder IR strength (stronger side)","Shoulder strength / mobility",
  "tspine_rom_avg",           "T-spine rotation ROM (avg)",         "Shoulder strength / mobility"
)

f = raw %>% transmute(
  athlete_uid, test_date = as.Date(test_date),
  playing_level = factor(playing_level, c("High School", "College", "Pro")),
  pitch_speed_mph = ifelse(pitch_speed_mph > 0, pitch_speed_mph, NA), bat_speed_mph,
  body_weight_lbs = body_weight_.lbs.,
  cmj_peak_power_w = peak_power_.w._mean_cmj, sj_peak_power_w = peak_power_.w._mean_sj,
  cmj_conc_peak_force_n = concentric_peak_force_.n._mean_cmj,
  cmj_ecc_peak_force_n = eccentric_peak_force_.n._mean_cmj,
  imtp_net_peak_force_n = net_peak_vertical_force_.n._max_imtp,
  imtp_force_100ms_n = force_at_100ms_.n._max_imtp,
  cmj_jump_height_cm = jump_height_.imp.mom._.cm._mean_cmj,
  sj_jump_height_cm = jump_height_.imp.mom._.cm._mean_sj,
  cmj_peak_power_wkg = peak_power_._bm_.w.kg._mean_cmj, sj_peak_power_wkg = peak_power_._bm_.w.kg._mean_sj,
  imtp_relative_strength = relative_strength,
  cmj_rsi_mod = rsi.modified_.m.s._mean_cmj,
  hop_rsi = best_rsi_.flight.contact_time._mean_ht,
  hop_jump_height_cm = best_jump_height_.flight_time._.cm._mean_ht,
  hop_active_stiffness = best_active_stiffness_.n.m._mean_ht,
  cmj_stiffness = lower.limb_stiffness_.n.m._mean_cmj,
  eur = jump_height_.imp.mom._.cm._mean_cmj / jump_height_.imp.mom._.cm._mean_sj,
  cmj_depth_cm = abs(countermovement_depth_.cm._mean_cmj),   # stored as negative; larger = deeper
  cmj_ecc_duration_ms = eccentric_duration_.ms._mean_cmj,
  cmj_conc_duration_ms = concentric_duration_.ms._mean_cmj,
  cmj_ecc_braking_rfd = eccentric_braking_rfd_.n.s._mean_cmj,
  abs_asym_cmj_stiffness = abs(cmj_stiffness_asymmetry_.._l.r._mean_cmj),
  abs_asym_cmj_ecc_decel = abs(eccentric_deceleration_impulse_.asymmetry._.._l.r._mean_cmj),
  abs_asym_cmj_p1_conc = abs(p1_concentric_impulse_asymmetry_.._l.r._mean_cmj),
  abs_asym_cmj_p2_conc = abs(p2_concentric_impulse_asymmetry_.._l.r._mean_cmj),
  abs_asym_sj_p1_conc = abs(p1_concentric_impulse_asymmetry_.._l.r._mean_sj),
  abs_asym_sj_p2_conc = abs(p2_concentric_impulse_asymmetry_.._l.r._mean_sj),
  shoulder_er_strength_max = pmax(ShoulderERL, ShoulderERR, na.rm = TRUE),
  shoulder_ir_strength_max = pmax(ShoulderIRL, ShoulderIRR, na.rm = TRUE),
  tspine_rom_avg = rowMeans(cbind(TSpineRomL, TSpineRomR), na.rm = TRUE)) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x) | is.infinite(.x), NA, .x)),
         across(c(shoulder_er_strength_max, shoulder_ir_strength_max), ~ ifelse(.x > 150, NA, .x)))

latest_with = function(outcome) {
  f %>% filter(!is.na(.data[[outcome]])) %>% group_by(athlete_uid) %>%
    slice_max(test_date, n = 1, with_ties = FALSE) %>% ungroup() %>%
    mutate(elite = .data[[outcome]] >= ELITE[[outcome]])
}

hedges_g = function(x, g) {
  a = x[g]; b = x[!g]; a = a[!is.na(a)]; b = b[!is.na(b)]
  sp = sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2))
  (mean(a) - mean(b)) / sp * (1 - 3 / (4 * (length(a) + length(b)) - 9))
}

compare = function(outcome) {
  df = latest_with(outcome)
  bind_rows(lapply(seq_len(nrow(METRICS)), function(i) {
    m = METRICS$metric[i]
    d = df %>% filter(!is.na(.data[[m]]), !is.na(body_weight_lbs))
    d$z = as.numeric(scale(d[[m]]))
    covs = if (m == "body_weight_lbs") "playing_level" else c("playing_level", "body_weight_lbs")
    fit = summary(lm(reformulate(c("elite", covs), "z"), d))$coefficients["eliteTRUE", ]
    tt = t.test(d[[m]][d$elite], d[[m]][!d$elite])
    # sensitivity: does the metric still separate elite once the cheap tests
    # (level + weight + CMJ jump height) are accounted for?
    d2 = d %>% filter(!is.na(cmj_jump_height_cm))
    fit2 = if (m %in% c("body_weight_lbs", "cmj_jump_height_cm")) c(Estimate = NA, "Pr(>|t|)" = NA) else
      summary(lm(reformulate(c("elite", "playing_level", "body_weight_lbs", "cmj_jump_height_cm"), "z"), d2))$coefficients["eliteTRUE", ]
    data.frame(outcome, metric = m, label = METRICS$label[i], group = METRICS$group[i],
               n_elite = sum(d$elite), n_rest = sum(!d$elite),
               median_elite = median(d[[m]][d$elite]), median_rest = median(d[[m]][!d$elite]),
               g_raw = hedges_g(d[[m]], d$elite), p_raw = tt$p.value,
               d_adj = fit[["Estimate"]], d_adj_lo = fit[["Estimate"]] - 1.96 * fit[["Std. Error"]],
               d_adj_hi = fit[["Estimate"]] + 1.96 * fit[["Std. Error"]], p_adj = fit[["Pr(>|t|)"]],
               d_adj_jump = fit2[["Estimate"]], p_adj_jump = fit2[["Pr(>|t|)"]])
  })) %>%
    mutate(q_raw = p.adjust(p_raw, "BH"), q_adj = p.adjust(p_adj, "BH"), q_adj_jump = p.adjust(p_adj_jump, "BH"))
}

res = bind_rows(compare("pitch_speed_mph"), compare("bat_speed_mph"))
write.csv(res, "outputs/tables/elite_vs_rest_comparison.csv", row.names = FALSE)

# who is elite? (fixed thresholds are mostly a college / pro group)
mix = bind_rows(lapply(names(ELITE), function(o) latest_with(o) %>%
  count(playing_level, elite) %>% group_by(playing_level) %>%
  mutate(share = n / sum(n), outcome = o) %>% ungroup()))
write.csv(mix, "outputs/tables/elite_level_mix.csv", row.names = FALSE)
print(mix %>% filter(elite))

# floors: 10th percentile of low-cost metrics among elite; share of rest above it
floor_vars = c("body_weight_lbs", "cmj_jump_height_cm", "sj_jump_height_cm", "cmj_peak_power_w",
               "cmj_peak_power_wkg", "hop_rsi")
floors = bind_rows(lapply(names(ELITE), function(o) {
  df = latest_with(o)
  bind_rows(lapply(floor_vars, function(v) {
    e = df[[v]][df$elite]; r = df[[v]][!df$elite]
    fl = quantile(e, 0.10, na.rm = TRUE)
    data.frame(outcome = o, metric = v, elite_p10_floor = unname(fl),
               elite_median = median(e, na.rm = TRUE),
               share_rest_at_or_above_floor = mean(r >= fl, na.rm = TRUE))
  }))
}))
write.csv(floors, "outputs/tables/elite_floors.csv", row.names = FALSE)
print(floors, digits = 3)

# -----------------------------------------------------------------------------
# Plot: raw vs size/level-adjusted effect size per metric
# -----------------------------------------------------------------------------
plot_df = res %>%
  mutate(outcome = recode(outcome, pitch_speed_mph = "Throwers: 90+ mph vs. rest",
                          bat_speed_mph = "Hitters: 70+ mph vs. rest"),
         outcome = factor(outcome, c("Throwers: 90+ mph vs. rest", "Hitters: 70+ mph vs. rest")),
         group = factor(group, unique(METRICS$group)),
         label = factor(label, rev(METRICS$label)),
         sig = ifelse(q_adj < 0.05, "Adjusted: significant (FDR < 5%)", "Adjusted: not significant"))
p = ggplot(plot_df, aes(y = label)) +
  geom_vline(xintercept = 0, colour = "#666666", linewidth = 0.4) +
  geom_segment(aes(x = g_raw, xend = d_adj, yend = label), colour = "#c9c9c9", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = d_adj_lo, xmax = d_adj_hi), height = 0, colour = "#f47230", alpha = 0.5) +
  geom_point(aes(x = g_raw, colour = "Raw difference"), size = 2.6) +
  geom_point(aes(x = d_adj, colour = "Adjusted for level + body weight", shape = sig), size = 2.6, stroke = 1) +
  scale_colour_manual(values = c("Raw difference" = "#257de0", "Adjusted for level + body weight" = "#f47230"), name = NULL) +
  scale_shape_manual(values = c("Adjusted: significant (FDR < 5%)" = 16, "Adjusted: not significant" = 1), name = NULL) +
  facet_grid(group ~ outcome, scales = "free_y", space = "free_y", switch = "y") +
  labs(x = "Elite minus rest, in standard deviations", y = NULL,
       title = "Elite athletes are bigger and more powerful, and per pound they still jump higher and produce more power",
       caption = "Data: Driveline OpenBiomechanics high_performance (CC BY-NC-SA 4.0). One test per athlete. Bars: 95% CI of adjusted effect.") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold", size = 11), plot.title.position = "plot", plot.caption = element_text(colour = "#666666"))
ggsave("outputs/figures/elite_vs_rest_effects.png", p, width = 11, height = 9.5, dpi = 150, bg = "white")

print(res %>% transmute(outcome = substr(outcome, 1, 5), label, n_e = n_elite, med_e = signif(median_elite, 4),
                        med_r = signif(median_rest, 4), g_raw = round(g_raw, 2), q_raw = signif(q_raw, 2),
                        d_adj = round(d_adj, 2), q_adj = signif(q_adj, 2), d_jump = round(d_adj_jump, 2), q_jump = signif(q_adj_jump, 2)), row.names = FALSE)
