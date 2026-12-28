# =============================================================================
# Checks behind the Application section of WRITEUP.md (section 8)
#
#   1. Repeat tests: when an athlete's body weight, jump, power or strength
#      changes, does throwing velocity / bat speed change with it?
#      One row per athlete: last minus first test, at least 60 days apart
#      (180 days as a sensitivity check). Tests matched to the same speed
#      session are counted once. Models adjust for starting speed, days between
#      sessions and high-school level; confidence intervals use HC3 robust
#      standard errors.
#   2. Sorting rule: how many athletes land in Plan A / B / C?
#      A = estimated power below the level median ("starting line")
#      B = at or above it, upside gap (expected - measured speed) >= 3 mph
#      C = at or above it, gap < 3 mph
#
# Run from the repo root, after R/05_export_coach_model.R:
#   Rscript R/06_application_checks.R
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(jsonlite) })
DATA_URL = "https://raw.githubusercontent.com/drivelineresearch/openbiomechanics/main/high_performance/data/hp_obp.csv"
raw = read.csv(Sys.getenv("HP_OBP_CSV", DATA_URL))
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

d = raw %>% transmute(
  id = athlete_uid, test_date = as.Date(test_date), level = playing_level,
  pitch_speed_mph = ifelse(pitch_speed_mph > 0, pitch_speed_mph, NA), bat_speed_mph,
  pitch_date = as.Date(pitching_session_date), bat_date = as.Date(hitting_session_date),
  body_weight_lbs = body_weight_.lbs., cmj_height_cm = jump_height_.imp.mom._.cm._mean_cmj,
  peak_power_w = peak_power_.w._mean_cmj, peak_power_wkg = peak_power_._bm_.w.kg._mean_cmj,
  imtp_net_force_n = net_peak_vertical_force_.n._max_imtp,
  est_power_w = 60.7 * cmj_height_cm + 45.3 * body_weight_lbs / 2.20462 - 2055)

outcomes = list(pitch = c("pitch_speed_mph", "pitch_date"), bat = c("bat_speed_mph", "bat_date"))

# --- 1. Do physical changes track speed changes? -----------------------------
hc3 = function(m) {
  X = model.matrix(m); XI = solve(crossprod(X))
  u = resid(m) / (1 - hatvalues(m))
  sqrt(diag(XI %*% crossprod(X * u) %*% XI))
}
fit_change = function(ch, terms) {
  m = lm(reformulate(c(terms, "base_speed", "days", "high_school"), "speed"), data = ch)
  se = hc3(m)[terms]; b = coef(m)[terms]
  data.frame(metric = terms, model = paste(terms, collapse = " + "), n = nobs(m),
             mph_per_unit = b, ci_low = b - 1.96 * se, ci_high = b + 1.96 * se,
             mph_per_sd = b * sapply(ch[terms], sd, na.rm = TRUE), row.names = NULL)
}
metrics = c("body_weight_lbs", "cmj_height_cm", "peak_power_w", "peak_power_wkg", "imtp_net_force_n")

change = bind_rows(lapply(names(outcomes), function(k) {
  o = outcomes[[k]]
  e = d %>% mutate(speed = .data[[o[1]]], session = .data[[o[2]]]) %>%
    filter(!is.na(speed), !is.na(session), !is.na(cmj_height_cm), !is.na(body_weight_lbs)) %>%
    arrange(id, test_date) %>% distinct(id, session, .keep_all = TRUE)
  first = e %>% group_by(id) %>% slice_head(n = 1) %>% ungroup()
  last  = e %>% group_by(id) %>% slice_tail(n = 1) %>% ungroup()
  stopifnot(identical(first$id, last$id))
  bind_rows(lapply(c(60, 180), function(gap) {
    keep = last$session - first$session >= gap & last$test_date - first$test_date >= gap
    ch = as.data.frame(lapply(c("speed", metrics), function(v) last[[v]][keep] - first[[v]][keep]),
                       col.names = c("speed", metrics))
    ch$base_speed  = first$speed[keep]
    ch$days        = as.numeric(last$session - first$session)[keep]
    ch$high_school = as.numeric(first$level[keep] == "High School")
    bind_rows(fit_change(ch, c("body_weight_lbs", "cmj_height_cm")), fit_change(ch, "peak_power_w"),
              fit_change(ch, "peak_power_wkg"), fit_change(ch, "imtp_net_force_n")) %>%
      mutate(outcome = o[1], min_days_apart = gap, .before = 1)
  }))
}))
write.csv(change %>% mutate(across(mph_per_unit:mph_per_sd, ~ round(.x, 4))),
          "outputs/tables/repeat_test_changes.csv", row.names = FALSE)
print(change %>% mutate(across(where(is.numeric), ~ round(.x, 3))))

# --- 2. Where does the sorting rule send athletes? ---------------------------
model = fromJSON("outputs/models/coach_model.json")
expected_speed = function(b, level, bw, jh) {
  g = function(term) if (is.null(b[[term]])) 0 else b[[term]]
  l = paste0("lvl", level)
  g("(Intercept)") + g(l) + (g("bw") + g(paste0(l, ":bw"))) * bw + (g("jh") + g(paste0(l, ":jh"))) * jh +
    g("I(bw^2)") * bw^2 + g("I(jh^2)") * jh^2 + g("bw:jh") * bw * jh
}
sorting = bind_rows(lapply(names(outcomes), function(k) {
  o = outcomes[[k]]
  e = d %>% mutate(speed = .data[[o[1]]]) %>%
    filter(!is.na(speed), !is.na(cmj_height_cm), !is.na(body_weight_lbs)) %>%
    arrange(id, test_date) %>% group_by(id) %>% slice_tail(n = 1) %>% ungroup()
  bind_rows(lapply(c("High School", "College"), function(lv) {
    z = e %>% filter(level == lv)
    gap = expected_speed(model[[k]]$coef, lv, z$body_weight_lbs, z$cmj_height_cm) - z$speed
    fast = z$speed >= quantile(z$speed, 0.75)
    split = function(cut) round(100 * c(mean(z$est_power_w < cut), mean(z$est_power_w >= cut & gap >= 3),
                                        mean(z$est_power_w >= cut & gap < 3)))
    line = median(z$est_power_w); target = median(z$est_power_w[fast])
    s = split(line)
    data.frame(outcome = o[1], playing_level = lv, n = nrow(z),
               starting_line_w = round(line), target_w = round(target),
               plan_a_pct = s[1], plan_b_pct = s[2], plan_c_pct = s[3],
               plan_a_pct_if_cut_at_target = split(target)[1])
  }))
}))
write.csv(sorting, "outputs/tables/application_sorting_check.csv", row.names = FALSE)
print(sorting)
