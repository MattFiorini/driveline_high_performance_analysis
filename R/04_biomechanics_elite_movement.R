# =============================================================================
# How do elite throwers and swingers MOVE? Driveline OpenBiomechanics
# pitching and hitting point-of-interest (POI) data, tied back to the
# high-performance (force-plate) findings.
#
# Data (CC BY-NC-SA 4.0): baseball_pitching/data/{metadata.csv, poi/poi_metrics.csv}
#                         baseball_hitting/data/{metadata.csv, poi/poi_metrics.csv}
# These athletes are NOT linkable to the high-performance table (different IDs,
# no crosswalk), so the tie-back is at the level of findings, not individuals.
#
# Unit of analysis: the athlete (mean of their 2-9 trials from one session), so
# repeated trials don't inflate sample size. 100 pitchers (fastballs), 98 hitters.
#
# Outcomes / elite thresholds (same as R/02_elite_group_comparison.R):
#   pitch velo (mean fastball)  >= 90 mph
#   bat speed  (Blast sensor, mean) >= 70 mph   (marker-based max bat speed is
#              also reported; r = 0.74 with Blast at the swing level)
#
# Size scaling: kinetic metrics scale with body size, so before analysis
#   ground reaction forces -> x body weight; RFD -> body weights per second;
#   energy flow -> J/kg; joint moments -> Nm / (kg * m).
#
# For every mechanic we report
#   r_raw       correlation with speed
#   beta_size   standardized effect on speed after controlling body mass and
#               height (what a mechanic adds beyond size; the biomechanics
#               analogue of the force-plate "upside gap")
#   g_elite     elite minus rest (Hedges' g), and g_elite_adj adjusted for size
#   q values    Benjamini-Hochberg FDR across all mechanics in that sport
# and compare cross-validated accuracy of size-only vs size + mechanics, then
# test whether the lead-leg block works through trunk rotation / arm energy.
#
# Run from the repo root:  Rscript R/04_biomechanics_elite_movement.R
# Optional: OBP_DIR=/path/to/openbiomechanics to read a local clone.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(ggplot2); library(glmnet) })
set.seed(2026)
for (d in c("outputs/figures", "outputs/tables", "outputs/models")) dir.create(d, recursive = TRUE, showWarnings = FALSE)

OBP = Sys.getenv("OBP_DIR", "https://raw.githubusercontent.com/drivelineresearch/openbiomechanics/main")
rd = function(p) read.csv(file.path(OBP, p))

# -----------------------------------------------------------------------------
# 1. Pitching: athlete-level table
# -----------------------------------------------------------------------------
pmeta = rd("baseball_pitching/data/metadata.csv")
ppoi  = rd("baseball_pitching/data/poi/poi_metrics.csv")
p_trials = ppoi %>% select(-pitch_speed_mph) %>%
  inner_join(pmeta %>% select(session_pitch, user, mass_kg = session_mass_kg, height_m = session_height_m,
                              age = age_yrs, level = playing_level, speed = pitch_speed_mph), by = "session_pitch")
grf  = grep("_grf_(x|y|z|mag)_max$", names(p_trials), value = TRUE)
rfd  = grep("^peak_rfd", names(p_trials), value = TRUE)
enrg = grep("(transfer|generation|absorption)_", names(p_trials), value = TRUE)
mom  = c("elbow_varus_moment", "shoulder_internal_rotation_moment")
p_trials = p_trials %>% mutate(
  across(all_of(c(grf, rfd)), ~ .x / (mass_kg * 9.81)),
  across(all_of(enrg), ~ .x / mass_kg),
  across(all_of(mom), ~ .x / (mass_kg * height_m)))
p_mech = setdiff(names(ppoi), c("session_pitch", "session", "p_throws", "pitch_type", "pitch_speed_mph"))
pitch = p_trials %>% group_by(user) %>%
  summarise(across(c(speed, mass_kg, height_m, age, all_of(p_mech)), ~ mean(.x, na.rm = TRUE)),
            level = first(level), n_trials = n(), .groups = "drop") %>%
  mutate(elite = speed >= 90)

# -----------------------------------------------------------------------------
# 2. Hitting: athlete-level table
# -----------------------------------------------------------------------------
hmeta = rd("baseball_hitting/data/metadata.csv")
hpoi  = rd("baseball_hitting/data/poi/poi_metrics.csv")
drop_h = c("session_swing", "session", "exit_velo_mph_x", "blast_bat_speed_mph_x", "bat_speed_mph_contact_x",
           "bat_speed_mph_max_x", "bat_speed_xy_max_x", "sweet_spot_velo_mph_contact_x", "sweet_spot_velo_mph_contact_y",
           "sweet_spot_velo_mph_contact_z", "bat_max_x", "bat_min_x")   # bat-speed outputs and handedness tags, not mechanics
h_mech = setdiff(names(hpoi), drop_h)
h_trials = hpoi %>% select(session_swing, all_of(h_mech), bat_speed_mph_max_x) %>%
  inner_join(hmeta %>% transmute(session_swing, user, mass_kg = session_mass_lbs / 2.20462,
                                 height_m = session_height_in * 0.0254, age = athlete_age,
                                 level = highest_playing_level, speed = blast_bat_speed_mph_x,
                                 exit_velo = exit_velo_mph_x), by = "session_swing")
hit = h_trials %>% group_by(user) %>%
  summarise(across(c(speed, bat_speed_mph_max_x, exit_velo, mass_kg, height_m, age, all_of(h_mech)), ~ mean(.x, na.rm = TRUE)),
            level = first(level), n_trials = n(), .groups = "drop") %>%
  filter(!is.na(speed)) %>%
  mutate(elite = speed >= 70)

cat(sprintf("Pitchers: %d athletes, %d elite (90+ mph) | Hitters: %d athletes, %d elite (70+ mph Blast)\n",
            nrow(pitch), sum(pitch$elite), nrow(hit), sum(hit$elite)))

# -----------------------------------------------------------------------------
# 3. Per-mechanic statistics
# -----------------------------------------------------------------------------
hedges_g = function(x, g) {
  a = x[g & !is.na(x)]; b = x[!g & !is.na(x)]
  sp = sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2))
  (mean(a) - mean(b)) / sp * (1 - 3 / (4 * (length(a) + length(b)) - 9))
}
mech_stats = function(df, mechs, sport) {
  bind_rows(lapply(mechs, function(m) {
    d = df %>% filter(!is.na(.data[[m]]))
    if (sd(d[[m]]) == 0) return(NULL)
    d$z = as.numeric(scale(d[[m]])); d$ys = as.numeric(scale(d$speed))
    b = summary(lm(ys ~ z + mass_kg + height_m, d))$coefficients["z", ]
    e = summary(lm(z ~ elite + mass_kg + height_m, d))$coefficients["eliteTRUE", ]
    data.frame(sport, metric = m, n = nrow(d),
               r_raw = cor(d[[m]], d$speed), p_raw = cor.test(d[[m]], d$speed)$p.value,
               beta_size = b[["Estimate"]], beta_se = b[["Std. Error"]], p_size = b[["Pr(>|t|)"]],
               g_elite = hedges_g(d[[m]], d$elite), g_elite_adj = e[["Estimate"]], p_elite_adj = e[["Pr(>|t|)"]],
               median_elite = median(d[[m]][d$elite]), median_rest = median(d[[m]][!d$elite]))
  })) %>%
    mutate(q_raw = p.adjust(p_raw, "BH"), q_size = p.adjust(p_size, "BH"), q_elite_adj = p.adjust(p_elite_adj, "BH")) %>%
    arrange(p_size)
}
size_rows = function(df, sport) bind_rows(lapply(c("mass_kg", "height_m", "age"), function(v)
  data.frame(sport, metric = v, r_raw = cor(df[[v]], df$speed, use = "pair"), g_elite = hedges_g(df[[v]], df$elite),
             median_elite = median(df[[v]][df$elite], na.rm = TRUE), median_rest = median(df[[v]][!df$elite], na.rm = TRUE))))

ps = mech_stats(pitch, p_mech, "pitching")
hs = mech_stats(hit, h_mech, "hitting")
res = bind_rows(ps, hs)
write.csv(res, "outputs/tables/biomech_mechanics_vs_speed.csv", row.names = FALSE)
sz = bind_rows(size_rows(pitch, "pitching"), size_rows(hit, "hitting"))
write.csv(sz, "outputs/tables/biomech_size_vs_speed.csv", row.names = FALSE)
print(sz, digits = 3)

show = function(x, k = 15) print(x %>% head(k) %>% transmute(metric, r_raw = round(r_raw, 2), q_raw = signif(q_raw, 2),
  beta_size = round(beta_size, 2), q_size = signif(q_size, 2), g_elite = round(g_elite, 2), g_adj = round(g_elite_adj, 2),
  q_eadj = signif(q_elite_adj, 2), med_e = signif(median_elite, 3), med_r = signif(median_rest, 3)), row.names = FALSE)
cat("\n--- Pitching: mechanics ranked by effect beyond size ---\n"); show(ps, 25)
cat("\n--- Hitting: mechanics ranked by effect beyond size ---\n"); show(hs, 25)

# -----------------------------------------------------------------------------
# 4. How much do mechanics add beyond size? (repeated 10-fold CV, athlete level)
# -----------------------------------------------------------------------------
cv_compare = function(df, mechs, sport, R = 10) {
  X = df %>% select(all_of(mechs)) %>% mutate(across(everything(), ~ ifelse(is.na(.x), median(.x, na.rm = TRUE), .x)))
  X = as.matrix(X[, apply(X, 2, sd) > 0])
  S = as.matrix(df[, c("mass_kg", "height_m")]); y = df$speed
  e0 = e1 = c()
  for (r in 1:R) {
    fold = sample(rep(1:10, length.out = nrow(df)))
    for (k in 1:10) {
      tr = fold != k
      m0 = lm(y ~ ., data.frame(y = y[tr], S[tr, ]))
      e0 = c(e0, y[!tr] - predict(m0, data.frame(S[!tr, , drop = FALSE])))
      XX = cbind(S, X)
      m1 = cv.glmnet(XX[tr, ], y[tr], alpha = 0.5, penalty.factor = c(0, 0, rep(1, ncol(X))), nfolds = 5)
      e1 = c(e1, y[!tr] - as.numeric(predict(m1, XX[!tr, , drop = FALSE], s = "lambda.min")))
    }
  }
  data.frame(sport, model = c("Body mass + height", "Body mass + height + mechanics (elastic net)"),
             cv_RMSE = c(sqrt(mean(e0^2)), sqrt(mean(e1^2))),
             cv_Rsq = 1 - c(mean(e0^2), mean(e1^2)) / var(y))
}
# "Near-output" measures sit at the very end of the chain (energy arriving at the
# arm right before release; hand speed right before contact). They predict speed
# almost by construction, so the CV is also run without them.
NEAR_OUTPUT = c(grep("^(shoulder|elbow)_(transfer|generation|absorption)_fp_br$", p_mech, value = TRUE),
                "thorax_distal_transfer_fp_br", grep("^hand_speed", h_mech, value = TRUE))
cvres = bind_rows(cv_compare(pitch, p_mech, "pitching"), cv_compare(hit, h_mech, "hitting"),
                  cv_compare(pitch, setdiff(p_mech, NEAR_OUTPUT), "pitching") %>% slice(2) %>%
                    mutate(model = "Body mass + height + mechanics without near-output measures"),
                  cv_compare(hit, setdiff(h_mech, NEAR_OUTPUT), "hitting") %>% slice(2) %>%
                    mutate(model = "Body mass + height + mechanics without near-output measures")) %>%
  arrange(sport)
print(cvres, digits = 3)
write.csv(cvres, "outputs/tables/biomech_size_vs_mechanics_cv.csv", row.names = FALSE)

# -----------------------------------------------------------------------------
# 5. Figure: mechanics that relate to speed beyond body size
# -----------------------------------------------------------------------------
LABELS = c(
  elbow_transfer_fp_br = "Energy transfer into elbow (J/kg)*", shoulder_transfer_fp_br = "Energy transfer into shoulder (J/kg)*",
  thorax_distal_transfer_fp_br = "Energy transfer trunk to arm (J/kg)*", shoulder_internal_rotation_moment = "Shoulder IR moment (norm.)",
  shoulder_horizontal_abduction_fp = "Shoulder horiz. abduction at foot plant", max_torso_rotational_velo = "Peak torso rotation velocity",
  elbow_varus_moment = "Elbow varus moment (norm.)", max_shoulder_external_rotation = "Peak layback (shoulder ER)",
  lead_grf_mag_max = "Lead-leg peak GRF (x BW)", max_shoulder_internal_rotational_velo = "Peak shoulder IR velocity",
  max_shoulder_horizontal_abduction = "Peak shoulder horiz. abduction", lead_grf_z_max = "Lead-leg vertical GRF (x BW)",
  lead_grf_x_max = "Lead-leg braking GRF (x BW)", arm_slot = "Arm slot angle", rotation_hip_shoulder_separation_fp = "Hip-shoulder separation at foot plant",
  rear_grf_x_max = "Rear-leg push-off GRF (x BW)", stride_length = "Stride length (% height)", max_cog_velo_x = "Peak centre-of-mass velocity to plate",
  max_pelvis_rotational_velo = "Peak pelvis rotation velocity",
  hand_speed_mag_swing_max_velo_x = "Peak hand speed*", upper_arm_speed_mag_max_x = "Peak upper-arm speed",
  torso_angular_velocity_seq_max_x = "Peak torso rotation velocity", attack_angle_contact_x = "Attack angle at contact",
  pelvis_angular_velocity_seq_max_x = "Peak pelvis rotation velocity", pelvis_angular_velocity_fp_x = "Pelvis rotation velocity at foot plant",
  bat_torso_angle_ds_z = "Bat-torso angle at downswing (z)", lead_knee_launchpos_x = "Lead knee angle at foot plant",
  x_factor_fp_z = "X-factor (hip-shoulder sep.) at foot plant", max_cog_velo_x_h = "Peak centre-of-mass velocity")
pick = list(pitching = c("elbow_transfer_fp_br", "thorax_distal_transfer_fp_br", "max_torso_rotational_velo",
                         "shoulder_horizontal_abduction_fp", "max_shoulder_external_rotation", "lead_grf_mag_max",
                         "max_shoulder_internal_rotational_velo", "lead_grf_x_max", "rotation_hip_shoulder_separation_fp",
                         "arm_slot", "rear_grf_x_max", "stride_length", "max_cog_velo_x", "max_pelvis_rotational_velo"),
            hitting = c("hand_speed_mag_swing_max_velo_x", "upper_arm_speed_mag_max_x", "torso_angular_velocity_seq_max_x",
                        "attack_angle_contact_x", "pelvis_angular_velocity_seq_max_x", "pelvis_angular_velocity_fp_x",
                        "lead_knee_launchpos_x", "x_factor_fp_z", "max_cog_velo_x"))
fig = bind_rows(lapply(names(pick), function(sp) res %>% filter(sport == sp, metric %in% pick[[sp]]))) %>%
  mutate(label = ifelse(sport == "hitting" & metric == "max_cog_velo_x", LABELS[["max_cog_velo_x_h"]], unname(LABELS[metric])),
         sport = factor(ifelse(sport == "pitching", "Pitching: fastball velocity (100 pitchers)", "Hitting: Blast bat speed (97 hitters)"),
                        c("Pitching: fastball velocity (100 pitchers)", "Hitting: Blast bat speed (97 hitters)")),
         sig = ifelse(q_size < 0.05, "Significant (FDR < 5%)", "Not significant")) %>%
  group_by(sport) %>% mutate(label = reorder(paste(label, as.integer(sport)), beta_size)) %>% ungroup()
gp = ggplot(fig, aes(beta_size, label)) +
  geom_vline(xintercept = 0, colour = "#666666", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = beta_size - 1.96 * beta_se, xmax = beta_size + 1.96 * beta_se), height = 0, colour = "#257de0", alpha = 0.45) +
  geom_point(aes(shape = sig), colour = "#257de0", size = 2.6, stroke = 1) +
  scale_shape_manual(values = c("Significant (FDR < 5%)" = 16, "Not significant" = 1), name = NULL) +
  scale_y_discrete(labels = function(x) sub(" [0-9]+$", "", x)) +
  facet_wrap(~sport, ncol = 1, scales = "free_y") +
  labs(x = "Standardised effect on speed after controlling body mass and height (95% CI)", y = NULL,
       title = "Beyond body size, faster throwers and swingers rotate the trunk faster and move the arm harder",
       caption = "* near-output measure (energy or speed arriving at the arm or hands just before release/contact).\nAthlete means; GRF in body weights. Data: Driveline OpenBiomechanics (CC BY-NC-SA 4.0).") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        plot.title = element_text(face = "bold", size = 11), plot.title.position = "plot",
        strip.text = element_text(face = "bold", hjust = 0), plot.caption = element_text(colour = "#666666", hjust = 0))
ggsave("outputs/figures/biomech_mechanics_beyond_size.png", gp, width = 9, height = 8, dpi = 150, bg = "white")

# -----------------------------------------------------------------------------
# 6. Does the front-leg block work by driving energy up the chain?
#    If it did, a harder block (lead-leg GRF per body weight) should go with
#    faster trunk rotation and more energy into the arm, and its effect on
#    velocity should shrink once those are held equal. All size-controlled.
# -----------------------------------------------------------------------------
size_resid = function(v) resid(lm(reformulate(c("mass_kg", "height_m"), v), pitch, na.action = na.exclude))
chain_vars = c(max_torso_rotational_velo = "Peak torso rotation velocity",
               thorax_distal_transfer_fp_br = "Energy transfer trunk to arm",
               elbow_transfer_fp_br = "Energy transfer into elbow",
               pelvis_lumbar_transfer_fp_br = "Energy transfer pelvis to trunk",
               lead_hip_transfer_fp_br = "Energy transfer across lead hip",
               max_shoulder_external_rotation = "Peak layback",
               max_shoulder_internal_rotational_velo = "Peak shoulder IR velocity",
               rotation_hip_shoulder_separation_fp = "Hip-shoulder separation at foot plant")
g_res = size_resid("lead_grf_mag_max")
chain = bind_rows(lapply(names(chain_vars), function(v) {
  ct = cor.test(g_res, size_resid(v))
  data.frame(check = "partial correlation with lead-leg peak GRF (size-controlled)", variable = chain_vars[[v]],
             estimate = unname(ct$estimate), p_value = ct$p.value)
}))
zs = function(v) as.numeric(scale(v))
dd = data.frame(y = zs(pitch$speed), grf = zs(pitch$lead_grf_mag_max), trunk = zs(pitch$max_torso_rotational_velo),
                arm = zs(pitch$thorax_distal_transfer_fp_br), mass = pitch$mass_kg, height = pitch$height_m)
eff = function(f, label) {
  co = summary(lm(f, dd))$coefficients["grf", ]
  data.frame(check = "lead-leg GRF effect on velocity (SD per SD)", variable = label,
             estimate = co[["Estimate"]], p_value = co[["Pr(>|t|)"]])
}
chain = bind_rows(chain,
  eff(y ~ grf + mass + height, "controlling size"),
  eff(y ~ grf + trunk + mass + height, "controlling size + trunk rotation velocity"),
  eff(y ~ grf + arm + mass + height, "controlling size + trunk-to-arm energy"),
  eff(y ~ grf + trunk + arm + mass + height, "controlling size + both"))
print(chain, digits = 3)
write.csv(chain, "outputs/tables/biomech_lead_leg_chain_check.csv", row.names = FALSE)

saveRDS(list(pitch = pitch, hit = hit), "outputs/models/biomech_athlete_tables.rds")
