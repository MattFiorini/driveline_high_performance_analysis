# Scouting from the weight room: what physical testing says about throwing velocity and bat speed

**Data:** Driveline OpenBiomechanics `high_performance` dataset (1,934 assessments, 1,162 athletes), CC BY-NC-SA 4.0.
**Code:** everything below is reproduced by `Rscript run_all.R` (see [Reproducing](#reproducing)).

## Summary

The question: if a coach can only see athletes in the weight room, which physical measurements point to athletes
who can throw or swing hard?

1. **A scale and a jump test get almost all the accuracy of a full lab.** Playing level, body weight and countermovement
   jump (CMJ) height predict throwing velocity with R² 0.81 (typical error ±5.3 mph) and bat speed with R² 0.76
   (±4.1 mph). Adding every force-plate and dynamometer metric changes neither.
2. **Estimated peak power is the single most useful number.** It can be calculated from body weight and jump height
   (Sayers equation), correlates 0.97 with force-plate peak power, and ranks first for both throwing and hitting.
3. **The screen works best in high school.** Within high school, the physical profile explains 79% of the spread in
   throwing velocity and 74% in bat speed. In college (37% / 51%) and pro (17% / 44%), athletes are physically mature
   and skill separates them more.
4. **Elite athletes (90+ mph throwers, 70+ mph swingers) are mainly bigger and more powerful.** They are about 1 SD
   heavier and 1.3 to 1.5 SD more powerful. Per pound, they still jump higher and produce more power (about +0.5 SD),
   and elite throwers are stronger for their weight in the mid-thigh pull. The edge is concentric force production,
   not a different jump strategy or better elastic rebound.
5. **Asymmetry, T-spine mobility and shoulder rotation strength don't separate elite athletes** once size and power are
   known. The v1 finding that asymmetry separates elite athletes came from a calculation error.

---

## 1. Question and use case

A coach with limited resources wants to identify athletes with the physical capacity to become elite throwers or
hitters, using only what can be measured in a weight room: body weight, jumps, strength and mobility.
The outcomes are pitch velocity (`pitch_speed_mph`) and bat speed (`bat_speed_mph`).

The dataset has no age or height column. **Playing level (high school, college, pro) is used as the stand-in for age
and physical maturity** throughout.

## 2. The data and what its documentation tells us

| Context (from the Driveline repo) | What it means here |
|---|---|
| Rows are assessments; some athletes were tested up to 10 times | One row per athlete per outcome: the most recent test that has that outcome |
| Only athletes with a pitch or bat speed and a session date were exported | Every athlete is a Driveline client with radar data: a selected, motivated, mostly college group |
| Pitch / hit sessions are within ±14 days of the force-plate test | Speed and physical data are concurrent; this is a cross-sectional study |
| `ShoulderER*` / `ShoulderIR*` are supine shoulder rotation **strength** from a dynamometer, not range of motion; hip ROM was removed before release | The only mobility measure is T-spine rotation |
| Asymmetry = (Left − Right) / max(L, R) × 100 | Signed and centred on 0; the sign depends on handedness, which isn't recorded |
| Per-column formulas are intentionally undocumented; `*_max_hss` is unexplained | `*_max_hss` dropped. `relative_strength` matches IMTP net peak force ÷ body weight (r = 0.99995) |
| Plyo push-up columns are 77% missing | Dropped |
| No throwing-hand or batting-side column; no link to the pitching / hitting biomechanics data | Side can't be normalised; mechanics can't be added |
| Licence: CC BY-NC-SA 4.0, plus no use by anyone employed by or contracted to a professional sports organisation | Outputs credit OpenBiomechanics, stay non-commercial and carry the same licence |

## 3. Preparing the data

- Removed 4 pitch speeds recorded as 0 mph and one shoulder strength reading of 342 (next highest about 100).
- De-duplicated per outcome: each athlete's most recent test **with** that outcome. Taking the most recent test overall
  throws away valid readings from earlier sessions. Result: 740 pitchers, 556 hitters.
- Converted asymmetry to absolute values (size of the imbalance, regardless of side).
- Derived **estimated peak power** = 60.7 × CMJ height (cm) + 45.3 × body mass (kg) − 2055 (Sayers et al., 1999).
- Grouped the metrics into tiers by what they cost to collect:

| Tier | Equipment | Metrics |
|---|---|---|
| Free | Scale | Playing level, body weight |
| Low cost | + jump mat or phone app | CMJ and squat-jump height, estimated peak power, hop-test height and RSI, T-spine rotation |
| Full lab | + force plates, dynamometer | 27 more: CMJ, SJ, IMTP and hop force-plate metrics (including absolute asymmetry) and shoulder IR/ER strength |

All imputation and scaling happen inside cross-validation folds, so no information from the held-out athletes leaks
into the model.

## 4. Part 1: What predicts speed

**Method.** Each tier was fit with elastic net (glmnet) and random forest (ranger), scored with repeated 5-fold
cross-validation (5 × 5). Code: `R/scouting_model.R`.

![Accuracy by tier](outputs/accuracy_by_tier.png)

| Tier | Pitch velo R² | Pitch RMSE | Bat speed R² | Bat RMSE |
|---|---|---|---|---|
| Free (level + weight) | 0.62 | 7.5 mph | 0.59 | 5.3 mph |
| Low cost (8 inputs) | **0.81** | **5.3 mph** | **0.76** | **4.1 mph** |
| Full lab (35 inputs) | 0.81 | 5.3 mph | 0.76 | 4.1 mph |

A three-input regression (level, weight, CMJ height only) reaches the same accuracy: 5.33 mph and 4.13 mph
(`R/export_coach_model.R`).

**What drives the prediction.** Permutation importance in the low-cost random forest, scaled to 100:

![Feature importance](outputs/feature_importance_low_cost.png)

Estimated peak power ranks first for both (100), then body weight (41 throwing / 44 hitting) and CMJ height (33 / 19).
Hop-test metrics score about 6 or less, and T-spine rotation 1 or less.

**Accuracy within each level.**

![Accuracy by level](outputs/accuracy_by_level.png)

Most of the overall R² comes from separating small, young athletes from big, mature ones. That is exactly the
comparison a high-school coach is making, so the screen is most useful there. Among college and pro pitchers, body
size and power explain much less, and mechanics and skill dominate.

**Ranking athletes.** Defining elite as the top 25% *within* level (79.6 / 88.5 / 90.2 mph for HS / college / pro
throwers; 63.4 / 71.3 / 72.1 mph for hitters), predicted speed ranks elite athletes above the rest with an AUC of
0.72 (throwing) and 0.76 (hitting). That is good enough to decide who gets a closer look, not to rule anyone out.

**Expected vs. actual.**

![Expected vs actual](outputs/pitch_expected_vs_actual.png)

Athletes below the line throw slower than their body predicts. That "upside gap" usually points to a mechanics or
skill opportunity: 32 Driveline pitchers have an elite physical profile for their level without elite velocity
(`outputs/pitching_development_candidates.csv`).

**Level benchmarks** (medians, `outputs/coach_benchmarks_by_level.csv`):

| Throwers | Weight | CMJ height | Est. peak power |
|---|---|---|---|
| HS top 25% | 181 lb | 40.0 cm | 4,087 W |
| HS rest | 145 lb | 28.6 cm | 2,777 W |
| College top 25% | 205 lb | 44.3 cm | 4,843 W |
| College rest | 196 lb | 41.3 cm | 4,458 W |

The high-school gap is large (36 lb and 11 cm). The college gap is small (9 lb and 3 cm), which matches the
accuracy-by-level chart.

## 5. Part 2: How elite movers separate (90+ mph throwers, 70+ mph swingers)

**Method.** Fixed thresholds: pitch velo ≥ 90 mph, bat speed ≥ 70 mph. Each of 31 metrics is compared three ways, in
standard-deviation units, with false-discovery-rate (FDR) correction:

1. **Raw** difference (Hedges' g)
2. **Adjusted for playing level + body weight**: do elite athletes differ *for their size and level*?
3. **Adjusted for level + weight + CMJ height**: does anything matter beyond the cheap tests?

Code: `R/elite_group_comparison.R`. Full results: `outputs/elite_vs_rest_comparison.csv`.

**Who is elite.** 56 of 740 throwers (4 high school, 36 college, 16 pro) and 133 of 556 hitters (6 high school,
94 college, 33 pro). A fixed threshold is mostly a college/pro group, which is why level is adjusted for.

![Elite vs rest](outputs/elite_vs_rest_effects.png)

### What separates them

- **Size and raw power, by a lot.** Elite throwers weigh a median 209 lb vs. 178 lb (+1.05 SD) and produce 5,741 W vs.
  4,367 W of CMJ peak power (+1.34 SD). Elite hitters look the same: 206 vs. 178 lb, +1.48 SD power.
- **Per pound, they still produce more.** After adjusting for level and weight: squat-jump height +0.50 SD (throwers) /
  +0.58 SD (hitters), SJ power per kg +0.53 / +0.55, CMJ height +0.31 / +0.53.
- **The edge is concentric force, not elasticity.** The squat jump (no countermovement) separates the groups more than
  the CMJ does, and eccentric utilisation (CMJ ÷ SJ height) shows no difference (−0.24 / +0.01, not significant).
  Elite athletes push harder; they don't bounce better.
- **Throwers: maximal strength per pound.** IMTP net peak force +0.46 SD and relative strength +0.48 SD after weight.
  For hitters these are small and not significant (+0.21 to +0.23). Raw CMJ peak forces vanish once weight is
  controlled (+0.07 / +0.04): they were measuring body mass.
- **Hitters: size first, then reactivity.** Body weight still differs by +0.65 SD within level, the largest adjusted
  effect anywhere. Hop-test RSI (+0.38), a slightly deeper countermovement (+0.26) and faster eccentric braking
  (RFD +0.28) also separate elite hitters, but not elite throwers.

### What does not

- **Jump strategy, for throwers.** In raw numbers, elite throwers sink deeper, brake faster and spend less time in the
  eccentric phase. All of that disappears after adjusting for size: they don't jump differently, they're bigger and stronger.
- **Asymmetry, any of the six metrics** (all adjusted q > 0.07). In raw terms, elite hitters are slightly *less*
  asymmetric.
- **T-spine rotation** (+0.04 / +0.08).
- **Shoulder rotation strength** is the one upper-body marker: IR strength +0.45 SD (throwers) and +0.39 SD (hitters)
  after weight, ER strength +0.23 for hitters only. Once CMJ height is also accounted for, it falls to +0.32 / +0.22
  and is no longer significant.

**After level, weight and CMJ height, nothing else significantly separates elite athletes** (every q > 0.08, apart from
peak power, which is itself calculated from weight and jump height). This agrees with Part 1.

### Elite floors

Ninety percent of elite athletes clear these marks (`outputs/elite_floors.csv`). They work as a
necessary-but-not-sufficient screen:

| Metric | 90+ mph throwers | Other throwers above it | 70+ mph hitters | Other hitters above it |
|---|---|---|---|---|
| Body weight | ≥ 188 lb | 38% | ≥ 187 lb | 33% |
| CMJ height | ≥ 38.5 cm | 45% | ≥ 37.5 cm | 56% |
| CMJ peak power | ≥ 5,244 W | 23% | ≥ 4,992 W | 28% |
| CMJ power per kg | ≥ 52.6 W/kg | 51% | ≥ 52.3 W/kg | 58% |

Peak power is the sharpest filter: only about a quarter of non-elite athletes reach the elite floor.

## 6. Part 3: What doesn't matter, checked directly

**Asymmetry.** Regressing speed on level, weight, estimated power and each absolute asymmetry metric, none of the 12
tests is meaningful (one p = 0.02, negative direction, which does not survive correction for 12 tests;
`outputs/asymmetry_check.csv`).

**Shoulder strength, T-spine and throwing side** (`R/shoulder_strength_side_check.R`). The left/right readings don't
reveal throwing side. Higher ER and lower IR on the same side appears in only 44% of tests, side differences in ER and IR
are uncorrelated (r = 0.10), and the right side reads higher ER in only 59% of tests, against a right-handed share
of roughly 75 to 85%. Treating the higher-ER shoulder as dominant and comparing by cross-validation (athletes with all six
readings within 365 days of their speed test):

| Features | Pitch RMSE (n = 325) | Bat RMSE (n = 463) |
|---|---|---|
| Level + weight + jump | 5.02 | 3.93 |
| + raw left/right shoulder strength and T-spine | 5.03 | 3.94 |
| + side-normalised shoulder strength and T-spine | 5.07 | 3.92 |
| Level + shoulder strength + T-spine only | 5.72 | 5.09 |
| Level only | 6.14 | 5.60 |

Shoulder strength carries signal on its own, but body size and lower-body power already capture it.

## 7. Using this as a coach

1. **Measure three things:** body weight, CMJ height (best of 3, hands on hips; a jump mat or phone app is fine) and
   playing level. Calculate estimated peak power.
2. **Compare against level benchmarks and the elite floors.** An athlete under the floors on power is unlikely to throw
   90 or swing 70 yet, whatever else they show.
3. **If a radar reading exists, look at the upside gap.** Physically elite but not yet throwing to it is the most
   coachable profile.
4. **Lean on it hardest with young athletes.** At college and pro level it explains much less.

The coach scoring page (`coach_tool/index.html`) does steps 1 to 3 for a roster.

## 8. Limitations

- **Cross-sectional.** One snapshot per athlete, with speed measured within two weeks of testing. This shows what speed
  a body typically produces now, not who will become elite or what training would change. 253 pitchers have repeat
  tests (83 spanning more than six months): enough for a first longitudinal check, not a full model.
- **Selected population.** All athletes are Driveline clients with radar data, mostly college. Benchmarks skew high
  compared with a typical high-school or college roster.
- **No age, height or handedness.** Within high school, maturation likely does much of the work that body weight is credited with.
- **Small elite pitcher group.** 56 athletes; adjusted effects around ±0.3 SD have wide intervals.
- **Equipment differences.** Jump height here is impulse-momentum CMJ height from force plates. A jump mat or app can
  read 1 to 3 cm differently, so benchmarks should be checked against the coach's own device.

## 9. What changed from v1 (`high_performance_analysis.R`)

| # | v1 issue | Impact | Fix |
|---|---|---|---|
| 1 | `playing_level` dropped | Biggest confounder (HS 71 vs. college/pro 83 mph) | Kept; elite defined within level or adjusted for it |
| 2 | Dedup kept the most recent test overall | Lost earlier tests that had a speed reading | Most recent test *with* that outcome |
| 3 | 0 mph pitch speeds kept | Invalid outcomes | Removed |
| 4 | Shoulder ER/IR read as mobility | They are dynamometer strength | Relabelled; moved to the full-lab tier |
| 5 | k-means on unscaled variables | Clusters driven by Newton/Watt-scale columns; one cluster had 1 athlete | Replaced by supervised models and benchmarks |
| 6 | % difference of means on signed asymmetry | Dividing by means near 0 made asymmetry look like the top differentiator | Absolute asymmetry; adjusted effect sizes |
| 7 | t-tests between groups defined by speed | Circular: significance guaranteed | Removed |
| 8 | Upper-30% vs. lower-70% correlations | Lower correlation in a truncated range is expected (range restriction) | Not used |
| 9 | mice and PCA fit before the train/test split | Leakage into the test set | Imputation and scaling inside CV folds |
| 10 | One 80/20 split to compare models | Split noise (±0.1 R²) larger than model differences | Repeated 5-fold CV |
| 11 | `TrControl` typo in the xgboost `train()` call | Setting ignored | n/a |
| 12 | Index-based column reordering, hard-coded `setwd()`, broken `rollapplyr` block | Fragile; script errors | Named columns, relative paths |

## Reproducing

```
Rscript run_all.R                      # about 2 minutes
HP_OBP_CSV=/path/to/hp_obp.csv Rscript run_all.R   # use a local copy instead of downloading
```

Packages: dplyr, tidyr, ggplot2, caret, glmnet, ranger, jsonlite.

| File | What it does |
|---|---|
| `R/scouting_model.R` | Cleaning, feature tiers, model comparison, importance, accuracy by level, benchmarks, upside gap |
| `R/elite_group_comparison.R` | 90+ / 70+ mph elite vs. rest: raw and adjusted effect sizes, floors |
| `R/shoulder_strength_side_check.R` | Throwing-side inference and the shoulder strength / T-spine test |
| `R/export_coach_model.R` | Three-input model exported to `outputs/coach_model.json` for the coach page |
| `coach_tool/index.html` | Coach scoring page (open in any browser) |
| `outputs/` | Every table and figure referenced above |
| `high_performance_analysis.R`, `Athletic Performance Analysis.Rmd` | Original v1 analysis, kept for reference |
