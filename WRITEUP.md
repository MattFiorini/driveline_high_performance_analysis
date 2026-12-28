# Scouting from the weight room: what physical testing says about throwing velocity and bat speed

**Data:** Driveline OpenBiomechanics `high_performance` dataset (1,934 assessments, 1,162 athletes), plus the
`baseball_pitching` and `baseball_hitting` motion-capture modules (100 pitchers, 98 hitters). All CC BY-NC-SA 4.0.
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
6. **Movement is what turns capacity into speed.** In Driveline's motion-capture data (separate, mostly college athletes),
   body size explains 4% of fastball velocity, and movement explains roughly half. Beyond size, faster throwers block
   harder with the front leg (more force per body weight), rotate the trunk faster, get more layback and deliver more
   energy to the arm. Faster swingers rotate the trunk and move the arms faster. Pelvis speed and timing matter little in both.
7. **Getting stronger doesn't guarantee getting faster, so test, sort, train and retest.** Among athletes tested twice, gains
   in jump height and strength had little or no clear link to speed gains. [Application](#8-application) turns the findings
   into a 12-week plan a coach can run and check.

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
cross-validation (5 × 5). Code: `R/01_scouting_model.R`.

![Accuracy by tier](outputs/figures/accuracy_by_tier.png)

| Tier | Pitch velo R² | Pitch RMSE | Bat speed R² | Bat RMSE |
|---|---|---|---|---|
| Free (level + weight) | 0.62 | 7.5 mph | 0.59 | 5.3 mph |
| Low cost (8 inputs) | **0.81** | **5.3 mph** | **0.76** | **4.1 mph** |
| Full lab (35 inputs) | 0.81 | 5.3 mph | 0.76 | 4.1 mph |

A three-input regression (level, weight, CMJ height only) reaches the same accuracy: 5.33 mph and 4.13 mph
(`R/05_export_coach_model.R`).

**What drives the prediction.** Permutation importance in the low-cost random forest, scaled to 100:

![Feature importance](outputs/figures/feature_importance_low_cost.png)

Estimated peak power ranks first for both (100), then body weight (41 throwing / 44 hitting) and CMJ height (33 / 19).
Hop-test metrics score about 6 or less, and T-spine rotation 1 or less.

**Accuracy within each level.**

![Accuracy by level](outputs/figures/accuracy_by_level.png)

Most of the overall R² comes from separating small, young athletes from big, mature ones. That is exactly the
comparison a high-school coach is making, so the screen is most useful there. Among college and pro pitchers, body
size and power explain much less, and mechanics and skill dominate.

**Ranking athletes.** Defining elite as the top 25% *within* level (79.6 / 88.5 / 90.2 mph for HS / college / pro
throwers; 63.4 / 71.3 / 72.1 mph for hitters), predicted speed ranks elite athletes above the rest with an AUC of
0.72 (throwing) and 0.76 (hitting). That is good enough to decide who gets a closer look, not to rule anyone out.

**Expected vs. actual.**

![Expected vs actual](outputs/figures/pitch_expected_vs_actual.png)

Athletes below the line throw slower than their body predicts. That "upside gap" usually points to a mechanics or
skill opportunity: 32 Driveline pitchers have an elite physical profile for their level without elite velocity
(`outputs/tables/pitching_development_candidates.csv`).

**Level benchmarks** (medians, `outputs/tables/coach_benchmarks_by_level.csv`):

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

Code: `R/02_elite_group_comparison.R`. Full results: `outputs/tables/elite_vs_rest_comparison.csv`.

**Who is elite.** 56 of 740 throwers (4 high school, 36 college, 16 pro) and 133 of 556 hitters (6 high school,
94 college, 33 pro). A fixed threshold is mostly a college/pro group, which is why level is adjusted for.

![Elite vs rest](outputs/figures/elite_vs_rest_effects.png)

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

Ninety percent of elite athletes clear these marks (`outputs/tables/elite_floors.csv`). They work as a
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
`outputs/tables/asymmetry_check.csv`).

**Shoulder strength, T-spine and throwing side** (`R/03_shoulder_strength_side_check.R`). The left/right readings don't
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

## 7. Part 4: How elite throwers and swingers move (biomechanics)

**Data.** The OpenBiomechanics pitching and hitting modules: marker-based motion capture with force plates in the
mound and batter's box, summarised as point-of-interest (POI) metrics. 100 pitchers (411 fastballs, 2 to 5 per
athlete) and 97 hitters with a Blast bat-speed reading (4 to 9 swings each), each from one session, mostly college
(75 of the pitchers and 74 of the hitters). Code: `R/04_biomechanics_elite_movement.R`.

**These are different athletes from the force-plate table, and the public files give no way to link them.** The
tie-back is therefore between findings, not individuals.

**Method.**
- One row per athlete (mean of their trials), so repeated throws don't inflate the sample.
- Kinetic measures were scaled to body size: ground reaction forces (GRF) in body weights, energy flow in J/kg, joint
  moments per kg·m.
- For every mechanic: its correlation with speed, and its standardised effect **after controlling body mass and
  height**, which is the movement analogue of the upside gap. FDR correction across all mechanics (76 for pitching,
  115 for hitting).
- Elite uses the same thresholds: mean fastball ≥ 90 mph (13 pitchers) and mean Blast bat speed ≥ 70 mph (32 hitters).
  Thirteen is too few for a reliable group comparison, so the continuous analysis leads and the elite comparison is
  reported only where it adds something.
- Cross-validated accuracy (10-fold, repeated 10 times) of body size alone vs. body size plus mechanics.

### Body size explains little here; movement explains a lot

| Model | Pitch velo R² | Pitch RMSE | Bat speed R² | Bat RMSE |
|---|---|---|---|---|
| Body mass + height | 0.04 | 4.7 mph | 0.17 | 4.8 mph |
| + all mechanics | 0.67 | 2.8 mph | 0.34 | 4.3 mph |
| + mechanics without near-output measures | 0.49 | 3.4 mph | 0.21 | 4.7 mph |

"Near-output" measures are the energy arriving at the throwing arm just before release, and hand speed just before
contact. They predict speed almost by construction, so the last row leaves them out.

In a group of mostly physically mature college athletes, body mass correlates only 0.27 with fastball velocity
(0.45 with bat speed). How they move accounts for roughly half of the spread in velocity. For hitters, bat speed is
harder to explain from body movement alone.

![Mechanics beyond size](outputs/figures/biomech_mechanics_beyond_size.png)

### Pitching: what faster throwers do, beyond their size

Standardised effect on velocity after controlling mass and height (all FDR < 5%):

- **Energy into the arm:** energy transferred from the trunk to the arm (+0.63) and into the elbow (+0.73) between foot
  plant and release. This is the summary measure: harder throwers deliver more energy per kg to the arm.
- **Faster trunk rotation:** peak torso rotation velocity +0.42.
- **More arm load and layback:** shoulder horizontal abduction at foot plant +0.41 and peak layback (shoulder external
  rotation) +0.41, then peak shoulder internal rotation velocity +0.38.
- **A firmer front-leg block:** lead-leg peak GRF +0.38 (elite median 2.49 vs. 2.29 body weights), lead-leg braking
  force +0.32. Rear-leg push-off force +0.30.
- **More hip-shoulder separation at foot plant:** +0.31.
- **Arm slot angle:** −0.30 (as defined by Driveline: the global forearm projection angle).
- **Higher arm stress comes with it:** the shoulder internal rotation moment (+0.47) and elbow varus moment (+0.41)
  per kg·m rise with velocity.

**What doesn't matter beyond size:** peak pelvis rotation velocity (+0.08), pelvis-to-torso timing (+0.08), lead-knee
extension velocity, rate of force development on the mound (+0.07), and (borderline, not significant) stride length
and centre-of-mass speed toward the plate (+0.21 each).

### Hitting: what faster swingers do, beyond their size

- **Peak hand speed** +0.46, a near-output measure. Elite hitters (70+ mph) also differ after size adjustment
  (+0.94 SD).
- **Peak upper-arm speed** +0.35 (elite vs. rest, size-adjusted: +0.67 SD).
- **Peak torso rotation velocity** +0.33. Its raw correlation is only 0.23 because body size masks it: among hitters of
  the same size, trunk rotation speed matters.
- Not significant after correction: attack angle (+0.25), pelvis rotation velocity (+0.24), lead-knee angle at foot plant
  (+0.22), X-factor (hip-shoulder separation) at foot plant (−0.12) and centre-of-mass speed (+0.10).

### How this ties back to the force-plate findings

| Force-plate finding | What the movement data shows |
|---|---|
| Size matters more for hitters than throwers (+0.65 vs. +0.40 SD within level) | Same pattern: body mass correlates 0.45 with bat speed and 0.27 with fastball velocity |
| Elite throwers produce more force per pound (squat jump, IMTP relative strength) | That force shows up on the mound: lead-leg GRF and braking per body weight, and rear-leg push-off, relate to velocity beyond size |
| Jump strategy (depth, timing, RFD) doesn't separate elite throwers | Mound RFD, pelvis rotation speed and pelvis-torso timing don't either. What matters is how hard the front leg braces and how fast the trunk and arm move |
| The weight-room screen explains little within college and pro (R² 0.37 / 0.17 for throwers) | Within this mostly-college group, size explains 4% of velocity and movement roughly half. The upside gap is largely movement |
| Shoulder rotation strength carried some signal | Shoulder IR velocity, layback and the shoulder IR moment all rise with velocity: a stronger shoulder may be what lets an athlete tolerate that load |
| Hitters: hop RSI and braking separated elite | Hitters: trunk rotation and arm speed separate faster swingers; lower-body measures (pelvis speed, lead knee) are weaker |

### Does the front-leg block drive energy up the chain?

A common coaching idea is that a firm front leg works by stopping the lower body so energy flows up into the trunk and
arm. If so, throwers with a harder block should also rotate the trunk faster and move more energy into the arm, and the
block's effect on velocity should shrink once those are held equal. Comparing throwers of the same size and height
(`outputs/tables/biomech_lead_leg_chain_check.csv`):

| Lead-leg peak GRF vs. … (size-controlled) | Correlation | p |
|---|---|---|
| Peak torso rotation velocity | 0.15 | 0.13 |
| Energy transfer trunk to arm | 0.08 | 0.44 |
| Energy transfer into elbow | 0.18 | 0.07 |
| Energy transfer pelvis to trunk | −0.02 | 0.86 |
| Energy transfer across lead hip | 0.11 | 0.30 |
| Peak layback | 0.07 | 0.49 |
| Peak shoulder IR velocity | 0.19 | 0.05 |
| Hip-shoulder separation at foot plant | 0.07 | 0.51 |

| Effect of lead-leg GRF on velocity (SD per SD), controlling … | Estimate |
|---|---|
| Size | 0.38 |
| Size + trunk rotation velocity | 0.33 |
| Size + trunk-to-arm energy | 0.34 |
| Size + both | 0.32 |

The block is only weakly related to trunk speed and arm energy, and its effect barely shrinks when they are held equal.
Energy flow across the lead hip (+0.16) and from the pelvis into the trunk (+0.13) doesn't relate to velocity beyond
size either (neither significant).
In this data, **the front-leg block and trunk-to-arm energy act as two separate levers that add together**; one doesn't
visibly feed the other.

Two caveats. These are peak values per throw, which can miss timing; a time-series energy-flow analysis of the
full-signal data would test the chain directly. And the force-plate and biomechanics athletes are different people, so
the link to weight-room force is a matching pattern, not shown within the same athlete.

### Putting it together

**Force production is the common thread.** Elite athletes produce more force per pound in the weight room, and faster
throwers apply more force per body weight through the lead leg on the mound. The front-leg block and trunk-to-arm energy
each contribute to velocity in their own right.

The weight room measures capacity (size and force per pound) and is the best screen at younger ages. The movement data
shows what turns capacity into velocity once athletes mature: a firm front leg, and separately, fast trunk rotation and
getting the arm loaded into layback, with that energy delivered to the arm. An athlete with a big positive upside gap
(strong body, modest velocity) is the one to film first, looking at exactly those checkpoints.

## 8. Application

Test each athlete, give them one main training priority, train it for 12 weeks, and let the retests decide what comes next. The plan is written for a high school coach with a scale, a jump mat or phone app, a radar gun, a phone camera and a basic weight room.

Three findings from this project shape it:

- **Size and power set the starting point.** Within high school, level, weight and jump height explain 79% of the spread in throwing velocity and 74% in bat speed.
- **Movement turns that into speed.** In the motion-capture data, body size explained 4% of fastball velocity. Adding mechanics raised that to about half.
- **Getting stronger does not guarantee getting faster.** Among athletes tested twice, at least 60 days apart (154 throwers, 141 hitters), gains in jump height, power per kg and mid-thigh pull strength had little or no clear link to speed gains.

The one physical change that held up was body weight, and only for throwers: about 0.8 mph per 10 lb gained (95% range 0.2 to 1.4), after accounting for starting speed, time and level. Some of that may be normal growth. We also don’t know how these athletes trained, so this is a reason to measure progress, not a reason to skip strength work.

Every recommendation below carries one of three labels:

- **[Baseball]** tested in baseball or softball players
- **[Related]** supported by research in other athletes or exercises
- **[Practice]** coaching practice or our judgment, not directly tested

### Step 1: Test

One session, in this order, after a full warm-up. Repeat it two to four days later in the first week. The difference between those two sessions is the athlete’s normal day-to-day noise, and later changes have to beat it. [Practice]

| Test | How to do it | Record |
| --- | --- | --- |
| Body weight | Same scale, same time of day | lb |
| Jump height | Countermovement jump, hands on hips, best of 3 | cm |
| Med ball throw | Rotational throw, same ball, distance and stance every time, best of 3 per side | mph |
| Pitch or bat speed | Radar gun or bat sensor, best of 5 at full effort | mph |
| Range and control | Hip rotation, trunk rotation and shoulder rotation. Can the athlete reach the position, then hold it without help? | Yes or no, each side |
| Video | Side and front view, slow motion | Checkpoints in Plan B |

In 35 college players, rotational throw speed was related to bat speed (r = 0.65) and pitch speed (r = 0.62), while broad and lateral jumps were not ([Taniyama et al., 2021](https://www.researchgate.net/publication/354886654_Rotational_Medicine_Ball_Throw_Velocity_Relates_to_NCAA_Division_III_College_Baseball_Player_Bat_Swing_Batted_Baseball_and_Pitching_Velocity)). Only 15 of them were pitchers. We found no reliable norms for med ball speed, so compare each athlete with their own baseline. [Baseball]

Then calculate two numbers:

- **Estimated peak power (W)** = 60.7 × jump height (cm) + 20.55 × body weight (lb) − 2055
- **Upside gap (mph)** = expected speed − measured speed. The coach scoring page (`coach_tool/index.html`) calculates expected speed from level, weight and jump height.

### Step 2: Sort

Give each athlete **one** main priority, using the first row that fits. The starting line is the median power for all athletes at that level in this dataset. The target is the median for the fastest 25%.

| Group | Starting line | Target |
| --- | --- | --- |
| High school throwers | 3,270 W | 4,090 W |
| College throwers | 4,600 W | 4,840 W |
| High school hitters | 3,600 W | 4,300 W |
| College hitters | 4,570 W | 4,960 W |

| Order | What you see | Main priority |
| --- | --- | --- |
| 1 | Pain, or an injury not yet cleared | Refer to a medical professional first |
| 2 | Power below the starting line | Plan A: size and strength |
| 3 | Power above the line, upside gap of 3 mph or more | Plan B: movement and intent |
| 4 | Power above the line, gap under 3 mph | Plan C: maintain strength, add speed |

Applied to the high school and college athletes in this dataset, these rules send about 50% to Plan A, 10% to Plan B and 40% to Plan C.

Add the **PAILs/RAILs add-on** to any plan when the athlete can’t reach or can’t hold a position in the range check.

Two cautions. The prediction is typically off by about 5 mph for throwing and 4 mph for bat speed, so a 3 mph gap is a reason to look at video, not a diagnosis. An athlete below the starting line who also has a large gap starts on Plan A, but film them too. [Practice]

**Example.** A high school pitcher weighs 150 lb, jumps 31 cm and throws 70 mph. Estimated power is 60.7 × 31 + 20.55 × 150 − 2055 = 2,909 W. That is below the 3,270 W starting line, so the priority is Plan A.

### Step 3: Train for 12 weeks

Each plan runs in the off-season as three 4-week blocks. The main priority gets the most time, and everything else is kept at a maintenance dose. Regular throwing and hitting practice continues in every plan.

#### Plan A: Size and strength

**Goal:** get estimated power above the starting line, then toward the target.

| Block | Main lifts, 3 days a week | Rotational med ball throws, 3 days a week |
| --- | --- | --- |
| Weeks 1–4 | 3 sets of 10 | 2 sets of 6, 5 kg |
| Weeks 5–8 | 3 sets of 8 | 2 sets of 8, 4 kg |
| Weeks 9–12 | 3 sets of 6 | 2 sets of 10, 3 kg |

- **Lifts:** the study below used squat and bench press plus assistance lifts, moving from about 65–75% to 75–85% of estimated max. [Baseball] A trap bar deadlift, row and single-leg lift are reasonable additions. [Practice]
- **Why this structure:** it follows a 12-week study of [49 high school players](https://www.academia.edu/22651397/Effect_of_MB_on_HS_Baseball_Players). Lifting plus 100 swings a day, three days a week, raised bat speed 3.6%. Adding med ball work raised it 6.4% ([summary](https://www.academia.edu/22651357/Resistance_training_to_develop_increased_bat_velocity)). [Baseball]
- **For throwers:** put lifting first and treat med ball work as an addition. In an older study, only the weight training group gained throwing velocity, not the group doing med ball chest and overhead throws ([Newton and McEvoy, 1994](https://journals.lww.com/nsca-jscr/abstract/1994/08000/baseball_throwing_velocity__a_comparison_of.13.aspx)). [Baseball]
- **Food:** steady weight gain through regular meals. Don’t set aggressive weight targets for growing athletes. [Practice]

#### Plan B: Movement and intent

**Goal:** close the upside gap by turning existing power into speed.

|  | Throwers | Hitters |
| --- | --- | --- |
| Film for | Firm front leg after landing, hip-shoulder separation at foot plant, layback, fast trunk rotation | Fast trunk rotation, fast arms |
| Main work | 2–3 sessions a week on one checkpoint, with some full-effort throws on the radar gun | 2–3 sessions a week on one checkpoint, with some full-effort swings measured |
| Support work | Rotational throws, lateral bounds with a stuck landing | Rotational throws |
| Strength | 2 short sessions a week | 2 short sessions a week |

- **Checkpoints** come from the motion-capture analysis. They describe faster athletes, and we haven’t shown that changing them adds speed. [Practice]
- **Work on one checkpoint per block,** and film again at each retest. [Practice]
- **Change the task before adding cues.** In a 6-week virtual batting study, hitters who had to clear an adjustable barrier gained more exit velocity than hitters given verbal cues ([Arizona State](https://asu.elsevierpure.com/en/publications/comparing-cueing-and-constraints-interventions-for-increasing-lau/)). [Baseball]
- **Don’t chase extra layback.** It rose with velocity in our data, but so did elbow and shoulder stress. [Practice]

#### Plan C: Maintain strength, add speed

**Goal:** raise top speed in an athlete whose power and speed already match.

- **Hitters: heavy and light bats.** The best-supported version ran 12 weeks at four sessions a week in college and professional players, rotating heavy, light and game bats. Summaries disagree on the swing count, so start low and build. Bats started at 31, 29 and 30 oz and ended at 34, 27 and 30 oz ([summary](https://www.academia.edu/22651357/Resistance_training_to_develop_increased_bat_velocity)). It clearly beat its control group. A 6-week version did not ([review](https://repository.essex.ac.uk/43284/1/brazier-et-al-2025-the-effect-of-physical-training-on-hitting-performance-in-sport-a-systematic-review.pdf)). [Baseball]
- **Throwers: upper-body plyometrics.** Six exercises, twice a week for 8 weeks, took college players from 83.2 to 85.2 mph, a significantly better result than the control group ([Carter et al., 2007](https://pubmed.ncbi.nlm.nih.gov/17313281/)). [Baseball]
- **Strength:** two sessions a week of 3 sets of 3–5 reps, moved fast. [Practice]

#### Add-on: PAILs/RAILs and ballistic pairing

**Goal:** make a restricted position reachable and strong, then use it at speed. PAILs and RAILs (progressive and regressive angular isometric loading) are isometric holds at the end of a joint’s range. Choose one or two joints and train them two or three times a week.

1. **Settle in.** Hold the end-range stretch until it feels comfortable.
2. **PAILs.** Contract the muscles being stretched by pressing the limb into the floor or another fixed surface. Hold 20–30 seconds, building slowly to about 70% effort.
3. **RAILs.** Contract the opposite muscles to pull yourself deeper into the stretch. Hold 20–30 seconds.
4. **Repeat** for 2–3 rounds, going slightly deeper each time.
5. **Pair it.** Push hard against something immovable in a swing or stride position, 3 sets of 5 seconds.
6. **Go fast.** Rest about 6 minutes, then do the day’s first med ball throws or swings at full effort.

- **Progression:** once the long holds are pain-free, move to 8–10 second harder efforts, then to fast pushes at end range ([Sportsmith](https://www.sportsmith.co/articles/mobility-progressions-for-rehab-what-we-learn-from-functional-range-conditioning/)). Keep shoulder work submaximal. [Practice]
- **What supports it:** we found no trial of PAILs/RAILs for throwing or bat speed. A [review of 23 studies](https://openrepository.aut.ac.nz/items/1a37e689-0027-4a12-9815-07ff2818b768/full) found isometrics at long muscle lengths transferred better to dynamic performance, and explosive intent improved rapid force more. [Related]
- **What supports the pairing:** in 28 softball players, three 5-second efforts in the early swing position were followed by bat speeds 2.8 mph higher at 6 minutes ([Gilmore](https://cedar.wwu.edu/wwuet/299)). There was no control group, and it measured a short-term boost, not a training effect. [Baseball]
- **Who doesn’t need it:** trunk rotation range did not separate elite athletes in this dataset, so athletes who pass the range check can skip it.

#### Using bar speed

Bar speed is optional. It helps athletes push harder and shows when to end a set.

| Goal | Bar speed |
| --- | --- |
| Strength | 0.5–0.7 m/s |
| Power | 0.7–0.9 m/s |
| Speed | Above 0.9 m/s |

- These ranges come from [professional baseball strength coaching](https://www.nsca.com/contentassets/70b7584dfb404f85ba0ee1f9a2446609/mcmahon-eric--vbt-baseball.pdf) for the squat, deadlift and bench press. Don’t apply them to other lifts. [Practice]
- Show the athlete the number after every rep. Feedback raised bar speed about 8% within a session ([meta-analysis](https://pmc.ncbi.nlm.nih.gov/articles/PMC10432365/)). [Related]
- End the set when speed drops 10–20%. Smaller drops gave similar strength gains and better jump results ([meta-analysis](https://pmc.ncbi.nlm.nih.gov/articles/PMC9807551)). [Related]
- **No device?** Stop each set with two or three good reps left. [Practice]

#### In-season and arm care

- **In-season:** cut to one or two short lifts a week, about half the sets, with fast reps. Keep a few med ball throws and drop new mechanical changes. [Practice]
- **Pitch limits:** follow [MLB Pitch Smart](https://www.mlb.com/pitch-smart/pitching-guidelines/ages-15-18). The daily maximum is 95 pitches at ages 15–16 and 105 at 17–18. Pitchers also need four months a year off from competitive pitching, including two to three straight months without overhead throwing.
- **Schedule around the time off.** Full-effort throwing in Plans B and C must sit outside those no-throwing months.
- **Stop and refer** for any elbow or shoulder pain.

### Step 4: Retest and decide

Retest every 4 weeks with the same equipment, after at least one easy day. Count a change as real only if it is larger than the difference between the two week-one sessions. [Practice]

| What the retest shows | What to do |
| --- | --- |
| Target quality up, speed up | Continue the plan |
| Target quality up, speed flat | Continue one more block. If speed is still flat, move to Plan B, or change the checkpoint if already on it |
| Target quality flat, speed up | Continue. Technique or growth may be driving it |
| Both flat | Check attendance, effort, food and sleep before changing the plan |
| Speed down, or any pain | Reduce throwing and training load. Refer if there is pain |

The target quality is estimated power for Plan A, the filmed checkpoint for Plan B, med ball speed for Plan C, and the range check for the add-on. At week 12, repeat all of Step 1 and sort the athlete again.

### What this section can’t promise

- **The full program is untested.** Its parts come from separate studies, and the way they are combined is our judgment.
- **The project data is observational.** It describes what faster athletes look like, not what training made them faster.
- **The supporting studies are small and short.** Most lasted 6 to 12 weeks, and several were in college, softball or non-baseball athletes.

**A simple test a coach could run:** give the whole team the same plan, randomly assign half to add PAILs/RAILs, and compare range, med ball speed and pitch or bat speed after 12 weeks. One team would give only an early signal, but we found no published study that has tried it.

**Code for the numbers from this project:** `R/06_application_checks.R`. Full results:
`outputs/tables/repeat_test_changes.csv` and `outputs/tables/application_sorting_check.csv`.

## 9. Limitations

- **Cross-sectional.** One snapshot per athlete, with speed measured within two weeks of testing. This shows what speed
  a body typically produces now, not who will become elite or what training would change. 253 pitchers have repeat
  tests (83 spanning more than six months): enough for the first longitudinal check in section 8, not a full model. That
  check is observational too, and the athletes' training between tests is unknown.
- **Selected population.** All athletes are Driveline clients with radar data, mostly college. Benchmarks skew high
  compared with a typical high-school or college roster.
- **No age, height or handedness.** Within high school, maturation likely does much of the work that body weight is credited with.
- **Small elite pitcher group.** 56 athletes; adjusted effects around ±0.3 SD have wide intervals.
- **Biomechanics athletes are separate.** The pitching and hitting samples (100 and 97 athletes, 13 and 32 elite) can't be
  linked to the force-plate athletes. They are mostly college, lab-tested and fastball-only for pitching. The links in
  section 7 are consistent patterns, not proof that the same athletes show both.
- **Equipment differences.** Jump height here is impulse-momentum CMJ height from force plates. A jump mat or app can
  read 1 to 3 cm differently, so benchmarks should be checked against the coach's own device.

## 10. What changed from v1 (`archive/v1/high_performance_analysis.R`)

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
HP_OBP_CSV=/path/to/hp_obp.csv OBP_DIR=/path/to/openbiomechanics Rscript run_all.R   # local copies instead of downloading
```

Packages: dplyr, tidyr, ggplot2, caret, glmnet, ranger, jsonlite.

| File | What it does |
|---|---|
| `R/01_scouting_model.R` | Cleaning, feature tiers, model comparison, importance, accuracy by level, benchmarks, upside gap |
| `R/02_elite_group_comparison.R` | 90+ / 70+ mph elite vs. rest: raw and adjusted effect sizes, floors |
| `R/03_shoulder_strength_side_check.R` | Throwing-side inference and the shoulder strength / T-spine test |
| `R/04_biomechanics_elite_movement.R` | Pitching and hitting motion-capture analysis: mechanics vs. speed beyond size, elite comparison, size vs. mechanics CV |
| `R/05_export_coach_model.R` | Three-input model exported to `outputs/models/coach_model.json` and built into the coach page |
| `R/06_application_checks.R` | Repeat-test changes and the Plan A / B / C sorting rule used in section 8 |
| `coach_tool/template.html`, `coach_tool/index.html` | Coach scoring page: the template, and the built page (open in any browser) |
| `outputs/figures/`, `outputs/tables/` | Every figure and table referenced above |
| `outputs/models/` | `coach_model.json`; the larger `.rds` model objects are regenerated by `run_all.R` and not committed |
| `archive/v1/` | Original v1 analysis, kept unchanged for reference |
