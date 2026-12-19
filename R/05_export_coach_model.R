# =============================================================================
# Portable coach model -> outputs/models/coach_model.json, embedded into
# coach_tool/index.html (built from coach_tool/template.html)
#
# A small polynomial regression on the three inputs every coach can collect:
# playing level, body weight (lb) and counter-movement jump height (cm).
# Repeated 5-fold CV: pitch RMSE ~5.35 mph, bat RMSE ~4.14 mph, i.e. the same
# accuracy as the random forest on all low-cost metrics (5.30 / 4.15), but it
# fits in a few coefficients so it runs in a browser with no R.
#
# Run from the repo root:  Rscript R/05_export_coach_model.R
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(jsonlite) })
set.seed(2026)
DATA_URL = "https://raw.githubusercontent.com/drivelineresearch/openbiomechanics/main/high_performance/data/hp_obp.csv"
raw = read.csv(Sys.getenv("HP_OBP_CSV", DATA_URL))
LEVELS = c("High School", "College", "Pro")

f = raw %>% transmute(
  id = athlete_uid, date = as.Date(test_date),
  lvl = factor(playing_level, LEVELS),
  pitch = ifelse(pitch_speed_mph > 0, pitch_speed_mph, NA), bat = bat_speed_mph,
  bw = body_weight_.lbs., jh = jump_height_.imp.mom._.cm._mean_cmj)

latest = function(o) f %>% filter(!is.na(.data[[o]]), !is.na(bw), !is.na(jh)) %>%
  group_by(id) %>% slice_max(date, n = 1, with_ties = FALSE) %>% ungroup() %>% mutate(y = .data[[o]])

FORM = y ~ lvl * (bw + jh) + I(bw^2) + I(jh^2) + bw:jh

build = function(o) {
  df = latest(o)
  # out-of-fold residuals (5 x 5 CV) for honest error ranges
  oof = matrix(NA, nrow(df), 5)
  for (r in 1:5) {
    fold = sample(rep(1:5, length.out = nrow(df)))
    for (k in 1:5) {
      m = lm(FORM, df[fold != k, ])
      oof[fold == k, r] = predict(m, df[fold == k, ])
    }
  }
  pred = rowMeans(oof); resid = df$y - pred
  m = lm(FORM, df)
  cat(sprintf("%s: n=%d  CV RMSE=%.2f  CV R2=%.3f\n", o, nrow(df), sqrt(mean(resid^2)), cor(pred, df$y)^2))
  per_level = lapply(LEVELS, function(l) {
    i = df$lvl == l
    list(n = sum(i),
         q10 = unname(quantile(resid[i], 0.10)), q90 = unname(quantile(resid[i], 0.90)),
         rmse = sqrt(mean(resid[i]^2)),
         elite_cut = unname(quantile(df$y[i], 0.75)),
         median = median(df$y[i]),
         pctiles = unname(round(quantile(df$y[i], seq(0, 1, 0.01)), 2)),  # actual-speed distribution
         bw_range = unname(quantile(df$bw[i], c(0.01, 0.99))),
         jh_range = unname(quantile(df$jh[i], c(0.01, 0.99))),
         elite_median_bw = median(df$bw[i & df$y >= quantile(df$y[i], 0.75)]),
         elite_median_jh = median(df$jh[i & df$y >= quantile(df$y[i], 0.75)]))
  })
  names(per_level) = LEVELS
  list(n = nrow(df), cv_rmse = sqrt(mean(resid^2)), cv_r2 = cor(pred, df$y)^2,
       coef = as.list(coef(m)), levels = per_level)
}

out = list(source = "Driveline OpenBiomechanics hp_obp.csv", formula = deparse(FORM),
           pitch = build("pitch"), bat = build("bat"))
for (d in c("outputs/figures", "outputs/tables", "outputs/models")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
write_json(out, "outputs/models/coach_model.json", auto_unbox = TRUE, digits = 8, pretty = TRUE)

# Build the coach page: embed the model JSON into coach_tool/template.html
tpl = paste(readLines("coach_tool/template.html", warn = FALSE), collapse = "\n")
model_js = gsub("</", "<\\/", as.character(toJSON(out, auto_unbox = TRUE, digits = 8)), fixed = TRUE)
writeLines(sub("__MODEL__", model_js, tpl, fixed = TRUE), "coach_tool/index.html")
cat("Wrote outputs/models/coach_model.json and coach_tool/index.html\n")
