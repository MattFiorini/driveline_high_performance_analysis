# =============================================================================
# Does side-normalised shoulder rotation strength (and T-spine mobility) add
# anything to playing level + body weight + CMJ jump height?
#
# IMPORTANT CONTEXT (Driveline high_performance/README.md): ShoulderER*/IR* are
# supine shoulder internal / external rotation STRENGTH measured with a
# dynamometer, not range of motion. TSpineRom* is thoracic mobility (hands and
# knees). Units for the strength columns are not documented.
#
# The dataset has no throwing-hand or batting-side column. As a proxy, the
# "dominant" side is the shoulder with the higher ER reading. We then compare,
# by repeated 5-fold CV:
#   base      : level + body weight + jump height
#   raw_LR    : base + ER/IR strength and T-spine left and right as recorded
#   side_norm : base + dominant / non-dominant ER and IR strength, summed
#               strength and side differences, T-spine average and asymmetry
#   mob_only  : level + side-normalised shoulder strength + T-spine (no weight / jump)
#   lvl_only  : level alone
# Shoulder/T-spine values come from the athlete's closest test with all six
# readings (within 365 days of the velo / bat-speed test). Shoulder readings
# > 150 or < 5 are treated as entry errors.
#
# Run from the repo root:  Rscript R/03_shoulder_strength_side_check.R
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(ranger) })
set.seed(7)
DATA_URL = "https://raw.githubusercontent.com/drivelineresearch/openbiomechanics/main/high_performance/data/hp_obp.csv"
d = read.csv(Sys.getenv("HP_OBP_CSV", DATA_URL))

f = d %>% transmute(
  id = athlete_uid, date = as.Date(test_date),
  lvl = factor(playing_level, c("High School", "College", "Pro")),
  pitch = ifelse(pitch_speed_mph > 0, pitch_speed_mph, NA), bat = bat_speed_mph,
  bw = body_weight_.lbs., jh = jump_height_.imp.mom._.cm._mean_cmj,
  ERL = ShoulderERL, ERR = ShoulderERR, IRL = ShoulderIRL, IRR = ShoulderIRR,
  TL = TSpineRomL, TR = TSpineRomR) %>%
  mutate(across(c(ERL, ERR, IRL, IRR), ~ ifelse(.x > 150 | .x < 5, NA, .x)))

# --- Is there a consistent left/right pattern to infer side from? -----------
both = f %>% filter(!is.na(ERL), !is.na(ERR), !is.na(IRL), !is.na(IRR))
side_check = data.frame(
  tests_with_both_sides = nrow(both),
  share_right_ER_higher = mean(both$ERR > both$ERL),
  share_ER_IR_opposite  = mean(sign(both$ERR - both$ERL) == -sign(both$IRR - both$IRL)),  # higher ER, lower IR on same side
  cor_ER_diff_IR_diff   = cor(both$ERR - both$ERL, both$IRR - both$IRL),
  median_ER_strength    = median(c(both$ERL, both$ERR)),
  one_side_only_right   = sum(!is.na(f$ERR) & is.na(f$ERL)),
  one_side_only_left    = sum(is.na(f$ERR) & !is.na(f$ERL)))
print(side_check)

# --- Build per-outcome data ----------------------------------------------------
mob = f %>% filter(!is.na(ERL), !is.na(ERR), !is.na(IRL), !is.na(IRR), !is.na(TL), !is.na(TR)) %>%
  select(id, mdate = date, ERL, ERR, IRL, IRR, TL, TR)
build = function(o) {
  f %>% filter(!is.na(.data[[o]]), !is.na(bw), !is.na(jh)) %>%
    group_by(id) %>% slice_max(date, n = 1, with_ties = FALSE) %>% ungroup() %>%
    mutate(y = .data[[o]]) %>% select(-ERL, -ERR, -IRL, -IRR, -TL, -TR) %>%
    inner_join(mob, by = "id", relationship = "many-to-many") %>%
    mutate(gap = abs(as.numeric(date - mdate))) %>% filter(gap <= 365) %>%
    group_by(id) %>% slice_min(gap, n = 1, with_ties = FALSE) %>% ungroup() %>%
    mutate(domR = ERR >= ERL,
           ER_dom = ifelse(domR, ERR, ERL), ER_non = ifelse(domR, ERL, ERR),
           IR_dom = ifelse(domR, IRR, IRL), IR_non = ifelse(domR, IRL, IRR),
           ER_gain = ER_dom - ER_non, IR_def = IR_non - IR_dom,
           TA_dom = ER_dom + IR_dom, TA_diff = TA_dom - (ER_non + IR_non),
           T_avg = (TL + TR) / 2, T_absdiff = abs(TR - TL))
}
base = c("lvl", "bw", "jh")
SETS = list(
  base      = base,
  raw_LR    = c(base, "ERL", "ERR", "IRL", "IRR", "TL", "TR"),
  side_norm = c(base, "ER_dom", "ER_non", "IR_dom", "IR_non", "ER_gain", "IR_def", "TA_dom", "TA_diff", "T_avg", "T_absdiff"),
  mob_only  = c("lvl", "ER_dom", "ER_non", "IR_dom", "IR_non", "TA_dom", "TA_diff", "T_avg"),
  lvl_only  = "lvl")

cv_rmse = function(df, vars, method, R = 5) {
  e = c()
  for (r in 1:R) {
    fold = sample(rep(1:5, length.out = nrow(df)))
    for (k in 1:5) {
      tr = df[fold != k, ]; te = df[fold == k, ]
      if (method == "lm") {
        extra = if (all(c("bw", "jh") %in% vars)) c("I(bw^2)", "I(jh^2)", "bw:jh", "lvl:bw", "lvl:jh")
        p = predict(lm(reformulate(c(vars, extra), "y"), tr), te)
      } else {
        p = predict(ranger(reformulate(vars, "y"), tr, num.trees = 500, min.node.size = 10), te)$predictions
      }
      e = c(e, te$y - p)
    }
  }
  sqrt(mean(e^2))
}

res = bind_rows(lapply(c("pitch", "bat"), function(o) {
  df = build(o)
  bind_rows(lapply(names(SETS), function(s) bind_rows(lapply(c("lm", "ranger"), function(m) {
    r = cv_rmse(df, SETS[[s]], m)
    data.frame(outcome = o, n = nrow(df), features = s, model = m, cv_RMSE = r, cv_Rsq = 1 - r^2 / var(df$y))
  }))))
}))
print(res, digits = 3)
for (d in c("outputs/figures", "outputs/tables", "outputs/models")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
write.csv(res, "outputs/tables/shoulder_strength_side_check.csv", row.names = FALSE)
write.csv(side_check, "outputs/tables/throwing_side_inference.csv", row.names = FALSE)
