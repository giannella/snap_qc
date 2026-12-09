# SNAP QC rule mining: findings: complete detailed record

> This is the **full evidence log**: every number, table, caveat, and artifact
> pointer, in the order the work happened. It is the source of truth and is kept
> deliberately dense. If you are here to learn the key points, read the shorter
> **[modeling_findings.md](modeling_findings.md)** instead. It carries the same
> plain-language takeaway for each section and links back here for the detail.

Working notes for the presentation. Each section lists the supporting artifact
files. Methods details live in `research/methods/design_drop_pre_architecture.md`. Sections
1-13 are hold-out numbers (train 2022+2024, test 2023) unless noted; the
deployment sections (14-16) train on 2022+2023 and test on 2024, a year that
never influenced any design decision. Current deployment guidance lives in
sections 14-16 (and the README): the blended frozen list is the default
deliverable; earlier per-state guidance in sections 9 and 12 is partially
superseded and carries notes where so.

---

## How to read this document

This is the running lab notebook for the rule-mining project: every experiment we
ran, what moved held-out performance, and what didn't. It was written as results
came off the console, so the sections are dense. To make it usable without having
watched the work happen, each numbered section now opens with a plain-language
**Takeaway**, and the recurring shorthand is defined once here.

**Two kinds of findings.** Each section is tagged as one of:

- **About the data**: something that appears to be true of SNAP QC data itself and
  would probably show up no matter how you built the model. Treat these as portable
  lessons.
- **About our pipeline**: a choice that made *our* system better on *our* tests.
  These earned their place with numbers, but they are engineering decisions, not
  laws of nature; don't assume they carry over to a different setup.

Some sections carry a little of both; the tag marks the main point and the takeaway
notes the rest.

**Glossary of recurring terms** (skip if you know them):

- **Error / "over threshold."** A QC case counts as an error when its payment was off
  by more than the tolerance threshold. Base rates are low: about 11% of cases
  nationally have any error; typed categories run 0.4-6%.
- **Precision.** Of the cases a rule flags, the share that are truly errors: "is
  flagging this worth a reviewer's time?"
- **Recall.** Of all the errors out there, the share our flags catch. **Dollar
  recall** weights each error by its dollar size.
- **Base rate / lift.** The error rate you'd get reviewing at random; lift is how many
  times better than that a rule does.
- **Rule / union.** A rule is one if-then condition (e.g. "deductions high AND benefit
  near maximum"). We flag a case if *any* selected rule fires; the combined flag set
  is the **union**, and an error caught by several rules counts once.
- **Frame.** A modeling dataset built around one target. We mine four **typed frames**
  (earned overissuance, unearned overissuance, underissuance, other) plus one
  **any-error frame** that pools all error types.
- **Frame-relative vs any-error (deployed) precision.** A rule mined for one error type
  often flags cases that have a *different* error too, which still counts as a good
  catch in real review. Frame-relative precision credits only the target type;
  any-error precision credits any error and runs ~2x higher. Quote states the
  any-error number (section 6).
- **Filter floor vs review budget.** A *filter floor* is a minimum precision we require
  of rules we keep. A *review budget* is the more realistic framing: a state can review
  only, say, 5% or 10% of its caseload, so fill that capacity with the best-ranked
  rules and see what you catch.
- **Stratum.** We split the caseload by household size (1 / 2-3 / 4+) and mine each
  group separately.
- **Holdout / year-swap / era.** We always test on data the model never saw. Sections
  1-13 train on 2022+2024 and test on 2023; sections 14 onward train on
  2022+2023 and test on 2024, a year that never influenced any design choice. A few
  claims were re-checked on a separate 2017-19 "era" as an independent second test.
- **Wilson lower confidence bound (LCB), and z.** Rather than trust a rule's raw
  training precision (which is optimistic, see section 1), we rank and filter on a
  statistical *lower* bound: "with high confidence, this rule's true precision is at
  least X." `z` sets how cautious the bound is; z = 2.326 is the 99% bound, our
  production setting. **Support (n)** is how many cases a rule flags in training; small
  n means an unreliable estimate, so we also require n >= 30.
- **Winner's curse.** If you pick the rules that scored best on the same data you
  scored them on, you are partly picking luck, and they look worse in deployment.
  Avoiding it is a running theme (sections 1, 9, 17, 19, 22).
- **Engines (xgboost, ranger).** We don't use these as predictors. We grow tree
  ensembles and harvest each branch as a candidate rule. They are just rule
  *generators*.

---

## 0. How the work unfolded (chronology + breadcrumbs)

One line per step, in the order it actually happened, so the story of what
we learned is recoverable. Each points to its numbered section.

- **07-04/05**: Diagnosed the winner's curse in raw-precision shortlists and
  adopted the Wilson LCB as the selection statistic (#1). Dropped {pre} for
  the v2 xgboost+ranger pipeline (#2). Typed-vs-pooled mining (#3), engine
  tuning grid (#4), and "mine big, filter stringently" (#5) followed on the
  same holdout (train 2022+2024, test 2023).
- **07-06**: Engine-pair studies settled xgboost+ranger (#2). Seven-state
  threshold grid search produced the original two-regime rule and the
  state-scale support-floor lesson (#9). Louisiana neighbor-transfer and
  single-state mining studies (#9). HH-strata v2 confirmation (#11).
- **07-07**: Rebuilt the modelling frame: multi-element error cases restored
  (~31% of errors), deduction NAs zero-filled; rule content survived
  (93%), inventory ~3x (effects_of_munging_options.md). Per-state data
  VISIBILITY accounting (#10). Floor-definition calibration figure (#1).
- **07-08**: State packages re-run on the rebuilt frame; exclusion pipeline
  moved to a relative safety standard; partition-aware threshold variants
  cut grid-search waste; lessons deck started.
- **07-09**: State-similarity program (fire-rate / IDF / policy / blended /
  NB definitions, per era) and the same-era transfer benchmark with the
  leave-one-out baseline (#12). Review-budget evaluation replaced floor-only
  reporting (#12). Senior-statistician critique (pipeline_critique_
  2026-07-09.md) prompted the pre-registered year-swap replication: 3 of 4
  selection claims replicated, subsample claim retired (#13).
- **07-10**: Deployment-grade benchmark (train 2022-23, test 2024):
  national_all is the default; same-era transfer advantage did not
  survive; own-state mining is high-variance (#14). Four state-adaptation
  schemes tested. None beat the national ordering on the median (#9 note,
  #14). Contributing-rules analysis: unions are built by dozens of rules,
  not thousands (#15). Frozen per-state lists + ranked buffer, walked to
  capacity (#15). Blend of state+national pools on the LCB scale becomes
  the default deliverable, own-pool list the fallback (#16). Delivery lists
  built for CT + 8 more states (custom_one_off/, gitignored).
- **07-12**: Guidance refreshed (README, CLAUDE.md, this header); chart
  conventions settled (states alphabetical; every results CSV gets a figure
  via research/methods/make_all_charts_v2.R); year-swap re-runs of the HH-strata
  study and the floor-definitions figure (this doc, #11 note when done).
  Deck-comment review round: floor-definitions replicated on 2024 (raw
  floors overpromise, LCB floors deliver 0.30 -> 0.336, 0.40 -> 0.475;
  research/methods/floor_definitions_2024_figure.R); era change in donor lists
  quantified (top-5 lists keep ~2 of 5 members across eras); LCB entry
  bars tabulated (0.30 floor needs 7/10 at n=10, 41/100 at n=100);
  hardcoded-year axis labels fixed in the anyerror-vs-typed and strata
  figure scripts; mtry frontier chart added
  (research/methods/visualize_mtry_frontier_v2.R).

- **07-29**: Tested the munging script's row exclusions by relaxing them and
  rebuilding the frame (#24): rejected. The one consequential filter is
  additive-only on the six years we use and the rows it excludes have both a
  circular error label and a failed pre-QC restoration; FY2020/FY2021 excluded by
  decision; the max-allotment filter removes only FY2021. No pipeline change.
- **08-03**: Tightened the admission false-discovery rate from 10% to 5%, floor held
  at n >= 30 (#25): no effect. 16 of 18 states identical at both review budgets,
  median within-state difference 0.000, because the highest-ranked rule the stricter rate
  removes sits at position 14,449 of 50,697 and a budget deploys the top 16 to 27.
  No pipeline change.
- **08-03**: Swept the support floor over seven shapes, flat and scaled to pool size
  (#26): the shipped n >= 30 wins. Raising the national floor to 66, 195 and 778 cost
  precision monotonically at the 5% budget (0.3345 to 0.3000, 0.2950, 0.2826) and
  dropping states to a flat 1% cost more (0.2558). Refutes the prediction that a
  larger search needs a larger floor. No pipeline change.
- **08-04**: Measured how far down the ranked pool the fill actually reaches (#27):
  median rank 1,544 at the 5% budget and 4,194 at the 10%, deepest 9,072, against
  137 and 283 rules delivered. Depth tracks rule width (-0.58), not weak fill
  (-0.31, -0.07). Lets evaluation run on a ranked window with a capacity
  certificate instead of the whole pool. No change to any delivered list.
  Verified the same day: on all 49 delivered lists a 20,000-rule window left zero
  slack and rebuilt every list identically to the shipped CSV (98 of 98), and on a
  200,000-rule research pool the pruned evaluation reproduced the unpruned results
  on all 70 comparisons while truncating every pool. 77 minutes to 1 per state.
- **08-04**: Measured the delivered exposure to a benefit-reconstruction artifact
  near the maximum benefit (#28, issue #1): 96.06% of truly-at-max households land
  on a ratio of exactly 1 but 2.39% land in [0.987, 1), and 1,134 of 19,316
  delivered rule instances (5.9%) draw at least half their flags from those
  mis-recreated rows, a median 6.3% of delivered cases at the 5% budget. Reading
  exposure off the rule text overstates it fivefold. Diagnostic only; no rule,
  feature or list changed.
- **08-04**: Characterized what each delivered rule finds so a state can pick
  its own rules (#29, issue #2): descriptive fields with Wilson intervals, no
  categories. What the error is ABOUT travels across states at the sampling
  floor (earned-income share reliability 0.94, split-half ratio 1.06); cause,
  timing and discovery carry real state variation (1.23 to 1.35). Two nature
  groups drift across eras only because codes 56/57/33/58 are new in FY2024.
  Also corrected: AGENCY 26 is a no-fault code, not undocumented, and coverage
  on error-case variances is near total.

- **08-05**: Pre-registered and ran the national-only cross-fit ordering test
  (#30): ranking the national pool by an out-of-fold bound does not beat the
  self-scored bound in the deliverable (-0.0044 within-state at the 5% budget
  against a pre-set +0.010 bar; +0.0000 at 10%). K-fold dropped, the blend
  stays shelved. The same run measured partition dependence: top-100 rules
  share 3.2% of signatures across partitions while the 5% lists catch 38.2%
  of the same errors; the pre-set case-overlap bar landed between its
  thresholds.
- **08-05**: Seed-stability study (#31), pre-registered with bars and run the
  same evening under the new routing rule (PDS-implemented, fresh
  senior-statistician review caught a checkpoint-provenance defect before
  launch): coverage is seed-stable at depth (pairwise error-case Jaccard
  0.959-0.965 at K=20,000; every seed's pool covers all 4,803 FY2024 errors;
  one mine saturates reach) while budget-depth lists are not (errors-caught
  overlap 0.531 at 5%, 0.666 at 10%). The instability is ordering, not
  vocabulary; the preference-ordering line of work opens.

- **08-06**: Measured the fill walk's residual adverse selection (#32, from the redundant-finds
  question): capacity-weighted marginal precision runs 3-4 points below the
  rules' own precision on holdout (0.314 vs 0.345 at the 5% budget); the
  zero-error marginal slices match their binomial expectation (median slice
  1-2 cases); an oracle re-walk gains +0.175 but the deployable version gains
  +0.000/+0.011, so marginal-quality-aware ordering is retired at public
  scale for lack of an estimable statistic. Priced into all quoted numbers.

- **08-06**: The fresh-share chain (#32-33, from the redundant-finds
  question): measured the walk's adverse selection (3-4pp, unrecoverable by
  outcome-based reordering), raced six outcome-free dissimilarity instruments
  under a pre-registered plan (fresh share the sole SIGNAL; five failed the
  f < 0.99 bar), then a pre-registered two-pass fresh-share floor cleared the
  §30 bar (+0.0118 vs +0.010 at 5%, dollar recall held, workload identical by
  construction) - the first of five interventions to beat the plain LCB walk.
  Candidate pending the mandatory second-era replication. Side product: four
  off-by-one flag counts corrected in the §29 artifact; reg_model_data.rds
  established as the source of truth over the lossy CSV; the
  engineering-artifacts-are-not-failure-modes rule adopted and encoded.

- **08-06 (late)**: The fresh-share floor replicated on the second era (#34):
  era-2 confirmatory +0.0070 vs the +0.005 bar (47 states, FY2017-18 to
  FY2019), guard held, two-era pooled +0.0100; the bridge showed the effect
  indifferent to pool composition (+0.0118 national-only, matching blended to
  the fourth decimal; the dilution hypothesis formally refuted by
  0.000019); the 0.60 challenger met all four pre-stated conditions and is
  the proposed shipping threshold. First walk change to achieve two-era
  validation; promotion is a project-lead MINOR-bump call.

- **08-08**: Vocabulary attribution (#35; reclassified 2026-08-11 as a
  technical exploration, not a research finding): the 26-feature package
  (per-size income + frozen train-year percentiles) performed the same as
  the shipped 16 on the rebuilt frame (flat median, mean -0.0231 at 5%,
  MA/MI sign-consistent redistribution) despite 85.8% deployed usage;
  feature membership at equivalent performance is a judgment call on
  deployment cost, not a bar-verdict. Incidental artifact observation
  recorded with limits (strict band down to 2-3% of flags in both arms;
  correlate reliance not established; pre/post-fix level comparisons
  unpaired). Side product: the shipped vocabulary is 16 features, not 19
  (three finder-vector names never existed in the frame).

- **08-09**: The vocabulary factorial (#36, six arms, chained into the
  state re-mine; reframed 2026-08-11, EXPLORATORY - no ledger rows, informs
  only the open v2.5.0 vocabulary decision): replacing per-size with
  percentiles
  costs a moderate, sign-consistent amount (cross-state mean negative in
  every seed at both budgets, -0.026 to -0.045 at 5%; the 5% loss is a
  four-state harmed tail) - but on TEN evaluation states, a compute
  trade-off; the cached pools support a 49-state evaluation-only rerun.
  Per-size is table-free and the v2.5.0 candidate. The one-variable
  shelter_expenses_p 2x2 added nothing despite rank-1 admission and ~26%
  deployed share; half a night's mining on one variable is retrospectively
  judged not worth a study.

- **08-09 to 08-10**: A state-scale re-mine ran (runoff + 49 pools) but was
  DELETED 2026-08-11: its percentile arm used the frozen train-only
  construction, not the pooled-years design, so the comparison did not
  test his idea. Artifacts removed; surviving pieces: the joint-BH admission catch (its review record,
  research/methods/state_remine_review_2026-08-09.md) and the per-size typed-mine
  caches. The replacement §37 - the as-built within-state pooled-years percentiles
  vs the per-size variables, exploratory, state scale - is queued.

- **08-11 (evening)**: The replacement #37 ran (EXPLORATORY, no ledger
  rows): the as-built within-state percentiles, additive on the 19-var
  per-size vocabulary, vs that vocabulary alone; 48 paired states,
  any-error state mining, shipped fresh-share walk, single seed. Precision
  a wash at 5% (median +0.0000, harmed 9 / helped 10 - redistribution),
  slightly negative at 10% (-0.0041) with dollars slightly positive
  (+0.0062). The direct answer to the outlier framing: of 495 deployed
  `_p` conditions, 2 are high-tail (>= p90); the miner uses the features
  heavily (75% of deployed rules) as mid-scale income/rent encodings and
  zero/absence flags, not as outlier detectors. Review chain: B1
  stratum-evaluation bug caught and fixed pre-launch; the walk's
  exact-refill assertion shown empirical-only at state scale (tolerated,
  reported gaps; max 2 cases).
- **08-12/13**: The benefit reconstruction repaired at the source
  (mismatch rows 4,011 to 571 on FY2022-24; Illinois offset family 477
  to 11); artifact tag/drop/head-gate/re-walk system built into the
  delivery builds and passed everywhere (#38). Full re-mine cycle:
  benchmark (mined FY2022-23, walked FY2024) beats the shipped v2.4.0
  lists paired per state (+0.0232 median at 5%, +0.0300 at 10%); the
  correctness package (BBCE regime flag for the recoded `cat_elig`,
  indicator canonicalization, Illinois fix) priced at zero run-to-run
  (#39). Production lists built on all of FY2022-24 with
  characterization + audit columns; promoted to `archive/state_delivery_lists/`
  as v2.5.0 on 2026-08-14.
- **08-21**: Vocabulary-hygiene census (utilities / SMD / narrow
  intervals), then the interval-width decay diagnostic on two eras:
  narrow dollar intervals carry excess held-out decay and a reach
  collapse the LCB cannot see, while LCB medians stay non-negative
  everywhere (#40). Same day: the 49-state re-walk cleared its
  pre-registered bar (removal-invariant, zero harmed) and the 5% width
  floor shipped as workbook delivery hygiene (#40 addendum). Anchor
  studies (census + translation test) retargeted the planned utilities
  encoding to the state-year MODE; the mode-anchored variant mine
  launched overnight (design note in
  research/methods/v250_benchmark_2024_utilrel/).
- **09-24 to 10-06**: The v2.7 CPI frame measured (#41): the CPI step
  alone (final frame against the same code with CPI switched off) and the
  three frame refinements, at three seeds, one year and three years ahead.
  No change one year ahead; +7% precision and +14-16% error dollars three
  years ahead; the refinements are not separable from seed noise.
- **10-22 to 10-25**: BBCE-limit features screened three years ahead with
  ranger alone (#42): four limit-feature combinations, mtry 2-4, and six
  light state options over two nights, then three seeds of the lead. No
  gain found (lead +3.7 / +25.7 errors at 5% / 10%, inside seed noise);
  deprioritized, not retired; xgboost + ranger and the one-year-ahead
  window untested.
- **10-27 to 10-28**: Case scoring by rule votes (issues #16, #21),
  exploration window (#43): FY2017-18 mined at three seeds, score fitted out
  of fold on FY2019. Representative vote over 300 rules chosen; +43-54% error
  dollars per reviewed case over benefit times base rate at each state's top
  5%; flat past 300 rules. Confirmation windows not yet opened.
- **10-28 to 10-29**: Case scoring by rule votes, confirmation (#44): +28%
  three years ahead (95% 6-49%, short of the pre-set bar), +42% one year
  ahead; no state harm. Shipped by Eric's decision after the readout, on the
  interval above zero.
- **10-29 to 10-30**: Re-mined on Ben's reconstruction fixes, frame
  eb989fda, staging only (#45): 196 lists, 300 vote rules and the vote
  table. Lists flag 80-81% of the same cases; vote-score FY2023 gain at the
  top 5% 31% (32% on 1dbe8733); vote coverage 10.1% of cases (interim rules
  14.1%).
- **11-10 to 11-11**: The per-case model B (#46, #48) refit on frame
  f1109 and packaged for states (#51): at each state's top 10% one year
  ahead, precision 0.272 against base 0.111 and 30.7% of error dollars;
  the package reproduces the repo's scoring; columns a state lacks are
  filled with 0; on the same FY2024 flags the workbook vote score catches
  26.9% of error dollars at 10%.
- **11-11 to 11-12**: Rule lists against the vote score on f1109, and the
  included-rules vote adopted for v2.8.1 (#52): at 10% on FY2024 kept
  cases, 2.33 / 2.81 times random (errors / dollars) against the lists'
  2.32 / 2.57 and the v2.8.0 vote score's 2.22 / 2.69; which method wins in
  a state does not carry from FY2023 to FY2024. Figures corrected on 11-12
  for a double count of list rules that are also vote rules (2.34 / 2.81
  as first published); the workbooks count such a rule once.
- **11-12**: The vote table refit with the included rules voting,
  pre-registered (#53): error dollars -0.021 to +0.030 times random across
  two windows and two workloads; no workload clears the +0.05 bar; not
  shipped. Same day, `additional_data/eval_benchmark_f1109.rds` puts the
  kept-case rule and the error labels in one file, with a scorer that
  reproduces the §51 and §52 tables exactly (`research/methods/eval_benchmark/`).
- **11-12 to 11-14**: Other learners and changes to model B's structure on
  B's three tests (#54): LightGBM, CatBoost, BART, EBM, TabNet and a
  re-tuned xgboost are within two standard errors of B on the national
  share of error dollars (B 29.5% at 10%); an EBM with main effects only is
  behind (27.6%). Ratio inputs, an era indicator and a size exponent,
  promoted on held-back years, improve fit and not the share. A blend of
  xgboost and CatBoost (+0.7 points at 10%, standard error 0.5) reads
  "promising" on three further years and is kept as a documented candidate
  (`research/methods/challenger_blend_candidate/`); B and the state package are
  unchanged.

Charting/documentation conventions (2026-07-12): state-by-state charts list
states alphabetically; every benchmark CSV has a visualize_*_v2.R script
registered in research/methods/make_all_charts_v2.R so figures regenerate in one
command; findings sections carry explicit supersession notes rather than
silent rewrites.

## 1. The winner's curse, diagnosed and addressed

> **Takeaway: about the data (a statistical fact you'll hit too).** If you
> shortlist rules by their raw accuracy on the same data you measured them on, you
> reward luck: rules that looked ~20% accurate came in around ~10% on fresh data.
> The cure is to rank and filter on a cautious *lower* bound of each rule's precision
> (the Wilson bound) instead of the raw number. That one change made our training
> estimates that track held-out performance, and it will do the same for
> anyone mining rules this way.

Thresholding thousands of mined rules on raw train precision selects for lucky
rules: a "train precision >= 0.20" shortlist held only ~0.10 median on the
hold-out. Diagnosis showed this is almost pure selection noise, not model
overfit or year drift:

- among high-support rules with NO selection applied, train precision is
  essentially unbiased for hold-out precision (median gap -0.003, r = 0.83);
- the decay is symmetric (rules selected on HOLD-OUT >= 0.20 have median TRAIN
  precision 0.116): textbook regression to the mean;
- era check: the same rules give ~3.9x lift on 2018-19 vs ~3.5x on 2023.
  Drift is secondary.

**Fix: threshold on the one-sided Wilson LOWER CONFIDENCE BOUND (LCB) of train precision**
instead of the point estimate. At matched deployed precision (~0.20), LCB
selection catches 12.8% of all errors vs 8.2% for absolute thresholds: strictly
better ranking, and trained precision became roughly calibrated to test precision.

*Artifacts: research/methods/compare_models_by_HHsize_vs_pooled/ (rawstat_ vs unprefixed runs).*

**Calibration of floor definitions (2026-07-07, rebuilt frame, unearned rules):**
sweeping floors on raw trained precision overpromises even AFTER the LCB gate
removes the junk: among rules passing the 99% bound at 0.20, a raw floor of
0.40 delivers 0.33 union precision and a raw floor of 0.50 delivers 0.34 (the
highest raw values among survivors still belong disproportionately to
luck-inflated estimates). Floors on the LCB itself underpromise: an LCB floor
of 0.30 delivers 0.381, 0.40 delivers 0.509. The LCB is therefore the only
menu axis whose number reads "at least this". Side-by-side figure:
`research/presentations/presentation_figures/floor_definitions_educational.png`
(`research/methods/educational_floor_definitions_figure.R`).

## 2. Results of dropping {pre} r package in favor of rolling our own

> **Takeaway: about our pipeline.** Replacing the off-the-shelf `pre` R package with
> our own rule generator gave the same rule quality at a fraction of the cost: it
> mines all four typed frames in about the time `pre` took to mine one, and its peak
> memory drops from over 40 GB to a few GB. It also made analyses possible that `pre`
> simply could not fit: the pooled any-error model, 853k-rule comparisons, a
> regression test. Worth knowing: swapping the underlying tree engines barely moved
> precision (about 1 point). The real gains come from strict filtering and from
> scoring on any-error, not from the choice of algorithm.

Same rule quality, ~5x cheaper, ~3x smaller memory, and it unlocked analyses
pre() could not run:

- **Memory**: pre() peaked >40 GB on ONE frame (its internal lasso matrix,
  paid even when the lasso output is unused). v2 runs in a few GB; works on a
  16 GB laptop.
- **Compute**: one pre() frame ~40 min vs four v2 frames (incl. any-error
  scoring) in ~45 min.
- **Quality**: matched earned-frame comparison under identical LCB selection:
  pre: 68 rules, median hold-out 0.134; v2: 29 rules, 0.157. Parity at 1/5
  the trees.
- **Unlocked**: the any-error single model (pre's lasso matrix would be
  ~100+ GB), the other_error frame, 853k-rule head-to-heads, coverage-based +
  dominance dedup, checkpointed vocabularies, a 15-check regression test.
- What it did NOT buy: more signal. Best out-of-sample per-rule hold-out precision by
  frame: earned 0.31, underissuance 0.29, other_error 0.40, unearned 0.48.
- **Engine head-to-head (2026-07-05/06, identical pipeline, 1000 trees/rounds
  each, any-error frame)**: xgboost + ranger is the best pair: mean precision
  0.2216 at matched dollar recall and 54.8% dollar recall at the 0.20 floor,
  vs rpart + ranger 0.2157 / 53.1% and bagged rpart alone (pre's generator)
  0.2096 / 47.3% (reach capped at 94%). Both pairs beat all singles:
  vocabulary complementarity again. So pre's CART engine was competitive but
  not its pipeline's problem; the engines add ~+1pp precision / +7pp dollar
  recall, while stringent filtering and any-error scoring supply the larger gains.
  *Artifacts: research/methods/compare_engines_v2/ (engine_ and combo_ sweeps + summaries).*

*Artifacts: rule_mining_helpers.R, research/methods/test_rule_mining_helpers.R,
research/methods/design_drop_pre_architecture.md.*

## 3. Typed frames vs one any-error model (head-to-head)

> **Takeaway: about our pipeline.** Mining the four error-type datasets separately
> beats a single all-errors model, but only by about a percentage point, and one
> all-errors model gets ~95% of the way at a quarter of the cost. Because the two
> approaches find largely different rules, the best move is to mine both and pool
> them; at a fixed precision floor that can only add catches, and the precision cost
> is small. This held up on an independent test year.

Three arms are compared, all scored on ALL 2023 errors with identical machinery
and selection:
- **Typed**: rules mined from the four separate error-type frames, pooled.
- **Any-error**: rules from a single model whose target is *any* error.
- **Combined**: Typed and Any-error pooled together and de-duplicated.

- **Typed wins on precision, but barely**: mean precision at matched recall 0.177
  (Typed) vs 0.167 (Any-error), a ~1pp edge. The single Any-error model reaches ~95%
  of typed's performance at 1/4 the mining cost, and neither parent dominates on
  recall (Typed reaches more at loose floors, Any-error slightly more at strict
  floors).
- **The vocabularies complement**: Combined beats BOTH parents on recall at
  every FIXED filter floor (only ~7% cross-pool overlap). Best practice: mine
  both, pool, dedup: cheap on the v2 stack. Hold-out recall of all 2023 errors,
  all three arms:

  Large ensembles (1000/2500):

  | floor | typed | any-error | combined |
  |---|---|---|---|
  | 0.20 | 68.8% | 66.9% | 72.9% |
  | 0.30 | 29.7% | 29.1% | 36.0% |
  | 0.35 | 16.5% | 17.9% | 21.5% |

  (dollar recall at the 0.20 floor: typed 71.2% / any-error 69.7% / combined 75.3%.)

  Small ensembles (300/500):

  | floor | typed | any-error | combined |
  |---|---|---|---|
  | 0.20 | 62.7% | 59.0% | 66.0% |
  | 0.30 | 22.0% | 21.4% | 27.6% |
  | 0.35 | 10.9% | 12.9% | 15.4% |

  Precision cost at the same floors: ~0.7-2pp. CAVEAT: at MATCHED
  RECALL combined runs ~0.5-1pp below typed-only in both runs (at/near the
  noise band). So "combine" wins for a state operating at a fixed filter
  floor (the standard workflow) and roughly ties for a state targeting a
  precision level. The floor-level recall gain is near-guaranteed mechanically
  (adding a vocabulary can only grow the union); the measured question was the
  precision price, which is small. Evidence grade: SOLID as of 2026-07-06.
  The year-swap replication (train 2022+2023, test 2024) reproduced both the
  ordering and the magnitudes on a disjoint test year: at the 0.30 floor,
  typed 26.9% -> combined 35.6% recall (+8.7pp vs +6.3pp in the original); at
  0.20, +4.7pp (vs +4.1pp); matched-recall deltas again within the noise band.
  Artifacts: research/methods/compare_anyerror_vs_typed_v2/yearswap_train2223_test24/.
- Robust to ensemble size (300/500 vs 1000/2500 trees: same ordering).

*Artifacts: research/methods/compare_anyerror_vs_typed_v2/ (dollar- and counts-basis plots,
sweep + summary CSVs; small-ensemble run preserved as xgb300rf500_).*

## 4. Engine tuning: what matters and what doesn't

> **Takeaway: about our pipeline.** Most tuning knobs barely matter. The few that do:
> give the random forest a little signal to split on (mtry = 2, not 1), use slow,
> low-sample boosting, and grow trees to depth 4-5. More trees don't buy precision at
> a fixed filter setting; they buy a bigger *menu* of rules, which pays off only when
> you also filter more strictly (section 5).

19-config one-at-a-time grid (any-error frame, frontier = mean hold-out
precision at matched dollar recall):

- **ranger: mtry = 2 beats mtry = 1** (0.223 vs 0.214). The "pure randomness
  for diversity" premise was wrong. (Tested once, at 500 trees / 90% LCB;
  adopted and unchallenged since.) Tree count is a plateau, not a peak: 250
  trees 0.206, 500 trees 0.214, 1000 trees 0.213 (a 0.001 gap, within noise),
  2500 trees 0.210: more trees add inventory and reach, not matched-recall
  precision, AT A FIXED 90% z. Per §5 we nonetheless adopted 1000 trees: with
  stringent filtering (z = 2.326) the bigger pool keeps its reach without the
  precision dilution.
- **xgboost: slow eta, low subsample.** eta 0.02 (0.217) beats eta 0.1 (0.212);
  low subsample (0.15-0.30, e.g. 0.20 -> 0.218) beats high (0.60-0.80, e.g.
  0.75 -> 0.208), echoing the old rpart sampfrac finding; values within
  0.15-0.30 are statistically indistinguishable. Both results are independent
  of the filter setting; they are the production defaults (eta .02,
  subsample .20). (The low-vs-high subsample edge did NOT replicate on 2024;
  see §13. 0.20 stays as "as good as any," not proven best.)
- **Round count only looks like it matters at a loose filter.** At a fixed
  90% LCB, 100 rounds beat 1000 on the frontier (0.217 vs 0.198). But most of
  that gap is the selection-multiplicity dilution that §5 shows is
  correctable: at each pool's appropriate stringency (small @ 90%, big @ 99%)
  the two trace essentially the SAME hold-out frontier. What mining big buys
  is the MENU behind each operating point, ~2.6x the rules pass any floor in
  this experiment (~5x at production scale with both engines), each with a
  stiffer per-rule guarantee, not extra portfolio precision. Production:
  1000 rounds, "mine big, filter stringently."
- Depth 5 beats depth 3 clearly for ranger (0.203 -> 0.213) but only
  marginally for xgboost (0.210 -> 0.211); production uses depth 4. Inventory
  (shortlist size) and frontier quality often DISAGREE: e.g. subsample 0.75
  gives more rules but a worse frontier.

*Artifacts: research/methods/parameter_tuning_v2/v2_tuning_{ranger,xgboost}.png, summary CSVs,
v2_subsample_fine.*

## 5. "Mine big, filter stringently": the flexible LCB

> **Takeaway: about our pipeline.** Mining a big pool of rules and then filtering it
> hard lands on the same accuracy as mining a small pool and filtering it gently. The
> big pool's advantage isn't better numbers; it's a longer list of usable rules, so
> states have substitutes when they veto one on expert judgment. The strict filter
> (the 99% bound) is what keeps the big pool from drowning in lucky rules.

More mining extends recall reach but dilutes matched-recall precision via
selection multiplicity (more lucky rules clear any floor). The z-sweep showed
the dilution is mostly CORRECTABLE in order to keep the potential for greater recall:

- On the 1000-round pool, raising z (80%->99%) recovers precision cleanly and
  monotonically; on the 100-round pool z barely matters: the multiplicity
  signature.
- **1000 rounds @ z=2.33 lands on the same 0.20-floor operating point as 100
  rounds @ z=1.28 (55% recall @ 17% precision), with 2,026 vs 789 filtered
  rules behind it.** Framing: the two recipes trace the same union
  frontier. The big pool's gain is rule inventory (substitutes for
  expert-driven removal) and per-rule guarantee stringency, not portfolio
  precision or reach. (Figure: presentation_figures/
  mine_big_filter_stringently.png.)
- Residual gap (~1/3 of the dilution) is intrinsic marginal-rule quality; no
  z fixes it.

Production recipe adopted: xgb 1000 rounds / eta .02 / subsample .20, ranger
1000 trees / mtry 2, z = 2.326. Result: **11,036 filtered-in rules** (vs 834
under small ensembles at 90%), with better median hold-out quality per frame
(e.g. other_error 0.25 vs 0.197; unearned 896 rules at 0.314).

*Artifacts: research/methods/parameter_tuning_v2/v2_lcbz_sweep.png + v2_lcbz_summary.csv;
inclusion_rules_by_hh_size_v2/ (run1_small_ensembles_z90/ preserved).*

## 6. Frame-relative vs deployed (any-error) performance

> **Takeaway: about the data.** A rule you mined to catch one kind of error routinely
> flags cases that have some *other* error too, and in real review that still counts
> as a hit. So a rule's real-world precision runs about 2x its narrow, single-type
> precision. Always quote states the any-error number; the narrow one understates
> what they would actually see.

A rule mined for one error type flags cases whose OTHER errors count as wins
in deployment. Any-error precision runs ~2-2.7x the frame-relative number
(e.g. earned union at the 0.20 floor: 0.080 frame vs 0.178 any-error). All v2
outputs carry both views; quote the any-error numbers to states.

## 7. other_error: the largest, previously unmodeled category

> **Takeaway: about the data.** The biggest single category of SNAP errors is the
> "other" bucket (deductions, shelter, household composition), larger than any of the
> classic income-error types, and nobody had tried to model it. It turns out to have
> plenty of learnable structure. One caveat from the program side: many states treat
> these as small-dollar, low-priority errors, so "we can find them" is a completeness
> win, not a headline.

other_error (deductions, shelter, household composition; 2,007 of 4,460 total
2023 errors, more than any typed category) had never been mined. It produced
the single largest filtered-in block (1,700 rules, median hold-out 0.25).
Heterogeneous or not, it has learnable structure.

## 8. ESAP / elderly-disabled: feature suffices, and why

> **Takeaway: about the data.** Elderly and disabled households (ESAP = the Elderly
> Simplified Application Project population) are about half the caseload but are *not*
> more error-prone. What differs is the *mix* of their errors, mostly the
> easy-to-detect types, which is why our models catch far more of their errors (~19%
> vs ~8% at a 5% review budget). The hard, still-open problem is working households
> with volatile earned income. Practical upshot: this group did not need its own
> model; letting the ensemble see it as a feature was enough.

Decision: NO fourth stratum or separate model. The models carved the caseload
themselves:

- elderly/disabled HHs are 50.7% of caseload, 47.1% of error cases, 39.2% of
  error dollars: NOT more error-prone.
- Their error MIX is what differs: 63% other_error + 20% unearned (the two
  most detectable types) vs other households' 44% earned (the least
  detectable). Detection asymmetry is compositional.
- The unearned frame became a de facto elderly model on its own: 91.8% of its
  flags are elderly HHs; all 96 of its indicator-using rules REQUIRE
  elderly/disabled. The earned frame is the mirror image (82% non-elderly
  flags; its indicator rules require NOT-elderly).
- Union recall at a 5% review budget: 19.0% of elderly-HH errors vs 8.2% of
  other-HH errors (dollar recall 21.1% vs 9.0%); precision slightly HIGHER inside
  elderly flags (0.320 vs 0.252). At a 10% budget: 27.9% vs 19.2%, precision
  0.274 vs 0.240. (The old figures were at an unspecified, looser operating point;
  at the full LCB>=0.20 union the groups converge, so the edge is a
  tight-operating-point effect.)
- The real gap is non-elderly working households (earned-income volatility).
  This could lack of signal issue, but also is an area I'm continuing to explore. 

*Artifacts: research/methods/check_esap_coverage_v2.R (rerun anytime).*

## 9. States: a clean two-regime deployment rule

> **Takeaway: about our pipeline (with one portable caution).** When a state has
> enough of its own data (roughly 30+ rules clearing the bar), tuning rules on that
> state's data can pay off well; when it doesn't, tuning collapses to noise and you
> should just deploy the national rules unchanged. The portable part is the caution:
> at small sample sizes, tuning is pure winner's curse, so we enforce a hard support
> floor (n >= 30). *(Partly superseded: the current deployment recipe is the blended
> list in section 16.)*

Seven states, independent grid search (thresholds +/-10-25%) on state
2022+2024, tested on state 2023. Qualification: >=20 train flags at >=0.20 raw
precision; tuned variant maximizes train dollar recall. Not recommendations, 
just a reflection of how this is working right now. 

| state | qualified | tuned: prec @ recall ($) | national as-is: prec @ recall ($) |
|---|---|---|---|
| Connecticut | 35 | 0.209 @ 43.0% (49.1%) | 0.228 @ 24.4% (31.8%) |
| Arizona | 32 | 0.211 @ 20.2% (24.5%) | 0.467 @ 11.8% (9.7%) |
| North Carolina | 11 | 0.133 @ 26.2% | 0.250 @ 7.7% |
| Michigan | 6 | 0.140 @ 9.5% | 0.280 @ 9.5% |
| Virginia | 3 | 0.105 @ 3.3% | 0.158 @ 5.0% |
| Washington | 3 | 0.048 @ 2.3% | 0.364 @ 9.1% (11.8%) |
| Louisiana | 3 | 0.000 @ 0% | 0.182 @ 5.3% |

**Criterion comparison (2026-07-06, three qualification/selection schemes,
all with >= 5 train flags):** (a) 90% LCB qualify + LCB-max select, (b) simple
support floor (>= 20 flags @ >= 0.20 raw) + dollar-max select, (c) hybrid: 90%
LCB qualify + dollar-max select. 2023 test unions in the three states where
rules qualify:

| state | (a) LCB+LCBmax | (b) floor+$max | (c) hybrid |
|---|---|---|---|
| Connecticut | 0.217 @ 32.6% | **0.209 @ 43.0%** | 0.215 @ 33.7% |
| Arizona | 0.290 @ 15.1% | 0.211 @ 20.2% | **0.247 @ 20.2%** |
| North Carolina | 0.159 @ 15.4% | 0.133 @ 26.2% | 0.170 @ 23.1% |

Column definitions: each scheme is a QUALIFICATION bar (which threshold
variants of a rule are eligible at all, judged on state training data) plus a
SELECTION objective (which single qualifying variant the state deploys). Cells
show the deployed union's precision @ recall on the state's 2023 test year.

- **(a) LCB+LCBmax**: qualify: 90% Wilson lower confidence bound of the
  variant's train precision >= 0.20 (>= 5 cases flagged); select: the variant
  with the HIGHEST LCB (the most statistically defensible version, tends to
  pick tight, small-footprint variants).
- **(b) floor+$max**: qualify: variant flags >= 20 train cases at >= 0.20 raw
  precision (the simple, transparent criterion); select: the variant capturing
  the most error DOLLARS on train among qualifiers (the widest-reaching
  version that still clears the bar).
- **(c) hybrid**: qualify as in (a) (LCB-based, careful gate); select as in
  (b) (dollar-maximizing, aggressive pick).

No scheme dominates: (b) wins the largest state on recall; (c) dominates (b)
in Arizona (equal recall, +3.6pp precision) and is the precision-recall middle
ground in NC. The qualification bar drives the trade (LCB admits fewer
marginal-support rules -> higher precision, less reach); the selection
objective drives reach. Differences are a few points on small test samples,
within noise for a per-state ranking. DEFAULT (decided 2026-07-06): the hybrid
(c), QUALIFY_MODE = "lcb", dominating in AZ, middle ground in NC, and close
behind in CT; it also keeps the qualification logic consistent with the
national pipeline's LCB filtering. QUALIFY_MODE = "support_floor" remains
available for states wanting the simpler-to-explain criterion or maximum
reach. In the four small states every scheme loses to national-as-is
(criterion-invariant).

**Rule of thumb: tune locally if ~30+ rules qualify on state train; otherwise
deploy the national selection at national thresholds unchanged.** Small-sample
tuning is winner's-curse territory (Louisiana's tuned rules went 0-for-6 on
test; Washington's collapsed to 5% precision while national-as-is delivered
36% at 9% recall). Where tuning works it works well: Connecticut catches 43%
of errors / 49% of error dollars at 21% review precision.

*(2026-07-10 update, partially superseded: re-run in the deployment setting
(train 2022-23, test 2024, review budgets; sections 14-16), per-state
re-filtering and re-tuning of the national pool did NOT beat deploying the
national ranking as-is for the median of 18 states; adaptation paid only
where the national list underperformed. The current deployment default is
the blended frozen list of section 16, with the state's own-pool list as
the fallback, judged by the state's internal validation. The support-floor
lesson here (n >= 30 at state scale) still stands and is baked into the
delivery builder.)*

National selection sent to states: up to 60 rules per frame by national train
LCB (earned admitted at a relaxed 0.15 floor; 186 rules total).

**THREE-WAY comparison (2026-07-06; train 2022+2024, test 2023):** adding
"mine on the state's own data" (raw >= 0.30 @ n >= 30) as option (c) beside
national-as-is and national-tuned. Where data is deep, own-mining dominates
recall by a wide margin at moderate precision (AZ: 86% of error dollars at
0.221; VA 81% at 0.138; NC 71% at 0.114; CT 70% at 0.181); in the thin states
it collapses to a handful of rules (LA and WA: 8 rules each). IMPORTANT
CAVEAT: the 2023 test year sits BETWEEN the training years. Temporal
interpolation flatters all options and own-mining most; the year-split
extrapolation checks (below) are the forward-deployment expectation.
Artifacts: research/methods/compare_state_options_v2/.

**Same-era NEIGHBOR TRANSFER, the thin-state recipe (2026-07-06, Louisiana):**
train on the state's fire-rate-similar neighbors (cosine on sqrt rule fire
rates; for LA: IN, OK, AL, NM, KY) using the SAME years, exclude the state
entirely, test on all of the state's rows. Result for LA: 913 rules; of the
386 firing in LA, median precision 0.33 (neighbor-train) -> 0.18 (LA), 48%
holding >= 0.20, union 0.141 @ 49% of LA errors (2.3x lift), versus LA-alone
mining's collapse and national-as-is at 5% recall. An earlier pooled attempt
that mixed eras failed (median -> 0.00): the era match, not just the neighbor
choice, is load-bearing. FY25 adds temporal drift on top, so quote below-0.18
expectations. Deliverable rule: hand the state the full neighbor-trained list
ranked by NEIGHBOR-train precision (selecting "rules that held in the state's
test" would be a fresh winner's curse).
Artifacts: research/methods/state_similarity_v2/ (repo) + custom_one_off/louisiana/.

**Single-state MINING (2026-07-06, one state, year-split validated):** when
national rules cover too little of a state's error mix, mining directly on
state data works ONLY with a hard support floor. At LCB >= 0.30 with n >= 5,
the mined list collapsed out-of-year (median holdout precision 0.000; 59% of
rules caught nothing). At raw precision >= 0.30 with n >= 30, it held: median
train 0.33 -> holdout 0.21 (~1/3 deflation), only ~1% of rules at zero, 57%
holding >= 0.20, union ~60% recall. Deflation expectations, not the training
numbers, are what to hand the state. Also: two-sided ladder rules
(a < x <= b) mean the dominance dedup's nesting assumption bites less at
state scale. The ladder-collapse post-filter matters more there.
(State-specific artifacts live outside the repo in custom_one_off/.)

*Artifacts: archive/state_rules_v2/ (per-state rule CSVs with national + tuned
thresholds side by side; state_union_summary.csv; LCB-criterion run preserved
in run1_lcb_criterion/).*

## 10. Data visibility: how much of a state's error population the public data can even show (2026-07-07)

> **Takeaway: about the data (and it matters a lot).** The public QC file does not
> show a state its whole error population: it excludes ineligible cases entirely, so
> a state sees only part of its own errors, from 43% (New Jersey) to 91% (Georgia). Any
> rule mined on public data is therefore blind to a large slice of reality. States
> below roughly 60% visibility should treat public/national rules as a *supplement*
> and run the pipeline on their own internal data.

Two frame changes preceded the measurement:

- **Multi-element cases restored**: every result before 2026-07-07 was
  mined on a single-element frame, ~69% of true errors (multi-element cases,
  31% of errors, excluded). The rebuild keeps them (second_element_i tracks
  them; NOT a mining feature: states report second elements too
  inconsistently). The frame now saves from the script directly, so the .rds
  always matches the munging code.
- **Deduction-NA drops**: states like WA/MS/MN leave optional deduction fields
  unrecorded in blocks; those rows are now zero-filled (ded_fields_imputed
  flag) instead of dropped. Recovered ~16% of WA's caseload.
- **BENMAX filter: exonerated** (drops zero rows in the real pipeline; an
  earlier circumstantial attribution to it was wrong).

Post-fix VISIBILITY (frame errors / [raw over-threshold errors + ineligible
exclusions], FY22-24): national 71%; WA/VA/LA now 78-81% (Georgia highest, at 91%). The floor is
INELIGIBLE CASES, which the public file excludes entirely and which are
100%-of-benefit errors: NJ sees only 43% of its error population, TN 51%,
AR/MO/UT ~53%. **Guidance: states below ~60% visibility should treat
national/public rules as a supplement and run the mining pipeline on internal
data, which contains their ineligible determinations.** Artifacts:
research/methods/state_error_accounting/ (per-state-year raw error counts, FYWGT-weighted
error dollars, exclusions; visibility_by_state_2022_2024.csv).

Rule-content changes from data revisions are tracked with
research/methods/compare_rule_sets_v2.R (exact / threshold-shifted / coverage-overlap /
dropped / new classification, plus a check of where new rules' catches
concentrate). The measured effects of the 2026-07-07 rebuild on the mined
rules (~3x inventory, old set 93% preserved, higher LCB-floor reach, and the
finding that the new rules are NOT multi-element specialists) are documented
in `research/methods/effects_of_munging_options.md`.

## 11. Household-size stratification: split, but split coarsely

> **Takeaway: about our pipeline.** Splitting the caseload by household size
> (1 / 2-3 / 4+) and mining each group separately reliably helps, or at worst never
> hurts, so it is our default. Splitting *finer* (a 5-way split) does not help and
> costs more compute; past a point, smaller groups just starve each rule of the cases
> it needs to clear the bar.

Established under the pre-era methodology (June 2026, earned income, greedy
nets) and the reason the pipeline uses 1 / 2-3 / 4+:

- **1/2-3/4+ stratification: mean precision 0.148 vs pooled (no split) 0.101**
  at matched recall: a ~47% relative precision gain from splitting at all;
- the coarse 3-way grouping also beat the standard 5-way 1/2/3/4/5+ (0.127)
  and 1/2/3-4/5+ (0.139): finer strata thin the training data faster than
  they add homogeneity;
- intuition: even dollar-scaled features (income/benefit relative to HH size) mean
  different things at different HH sizes; stratifying lets thresholds differ,
  while over-splitting starves rule support.

**v2-stack confirmation (2026-07-06).** With
production engines (mtry=2 ensembles, HH size available as a feature) and strict
LCB: pooled 0.2256 mean precision vs 1/2-3/4+ 0.2216 vs 5-way 0.2142. The
pre-era +47% gap does NOT replicate. Like the ESAP finding, ensembles using restricted mtry (set to 2)
capture most of what stratification provided when the stratifier is a feature.
The 3-way split still wins where it matters operationally: **reach** (54.8% vs
48.4% dollar recall at the 0.20 floor) and **filtered rule inventory** (4,279 vs
809 rules: per-stratum filtering gives rules the within-size support to
clear the stiff bound). The 5-way split loses either way. 

*Artifacts: research/methods/compare_models_by_HHsize_vs_pooled/strata_earn_inc_scheme_summary.csv
(pre-era); research/methods/compare_hh_strata_v2/ (v2 confirmation).*

**Year-swap re-test (2026-07-13, train 2022+2023, test 2024, PARTIAL
replication):** the 2023 verdict "pooling matches the split's precision"
did not hold on 2024. There the 1/2-3/4+ split wins mean precision at
matched recall (0.302 vs 0.262 pooled) while pooling wins reach at the
0.20 floor (0.844 vs 0.794 dollar recall). Consistent across both years:
the coarse split never loses, so it stays the default. NOT replicated:
"5-way is worse". On 2024 the 5-way ties the 3-way (0.304 vs 0.302) at
~1.6x the compute; the claim softens to "no better, costlier."
*Artifacts: research/methods/compare_hh_strata_v2/yearswap_train2223_test24/
(strata_summary.csv, strata_sweeps.png; research/methods/run_strata_yearswap.R).*

## 12. Cross-state transfer vs like-for-like national baselines (2026-07-09)

> **Takeaway: about our pipeline (now superseded).** In a same-year test, pools of a
> few "similar" states looked competitive with the full national pool at moderate
> review budgets. That advantage did *not* survive a proper future-year test (section
> 14), so it is recorded here for the trail but is no longer the guidance. The durable
> point: judge deployment at realistic review budgets (5-10% of caseload), not at
> abstract filter floors.

Leave-one-state-out benchmark: for 12 target states, any-error rules were
mined on donor pools that NEVER saw the target (2022-24 both sides), then
scored on the target under review-capacity budgets (rules added in
descending train-LCB order until the budget fills). Donor pools: top-5
neighbors under four similarity definitions: fire-rate cosine (sqrt),
inverse-frequency-weighted cosine (IDF), naive-Bayes/KL over rule-firing
profiles (NB), QC-derived policy vectors, plus a leave-one-state-out
NATIONAL pool (all 48 other states, same any-error recipe: the like-for-like
version of the national baseline).

Median delivered precision / share of error dollars across the 12 states:

| budget | natl as-is* | natl LOO | fire | IDF | NB | policy |
|---|---|---|---|---|---|---|
| 5% of caseload | 0.336 / 16% | 0.309 / 12% | 0.264 / 12% | 0.273 / 11% | 0.270 / 12% | 0.246 / 10% |
| 10% of caseload | 0.307 / 30% | 0.245 / 22% | 0.270 / 24% | 0.240 / 22% | 0.278 / 24% | 0.236 / 21% |

*natl as-is = the production 5-frame shortlist, trained on 2022+2024
INCLUDING each target's own cases. Its edge over natl LOO conflates two
things: the in-sample advantage AND the richer 5-frame recipe (LOO pools
are any-error-only). So the as-is-vs-LOO gap (0.03 at 5%, 0.06 at 10%) is
an UPPER bound on in-sample flattering at these budgets.

Findings (same-recipe comparisons, i.e. LOO vs similarity pools):

- **At a 5% budget, more data wins**: the 48-state LOO pool beats 5-neighbor
  pools in 9 of 12 states (median 0.309 vs 0.273 best-transfer).
- **At a 10% budget, similarity wins as often as size**: 5-neighbor pools
  match or beat the 48-state pool in 6 of 12 states (NB median 0.278 vs LOO
  0.245), with the transfer wins larger than the losses (Mississippi +0.066,
  Connecticut +0.054, Texas +0.038, Colorado +0.035). Five well-chosen
  states can out-teach forty-eight at moderate budgets.
- **NB ~ fire, both > policy-only**: NB's donor pools often coincide with
  fire's (its LA pool is identical); where they differ NB is equal or better
  (California 5%: 0.302 vs 0.233). IDF is the most conservative and wins
  where precision is the binding concern (CT 10%: 0.337). Policy-only pools
  are erratic; policy information helps only blended with fire rates.
- **Budget-filling fixes the workload problem**: at fixed LCB floors the
  same rule sets flagged 12-73% of caseloads; under budgets every approach
  delivers 0.16-0.45 precision. Mississippi, a total failure at fixed
  floors (rules stopped firing), is transfer's best budget result
  (0.346/16% at 5%). The fixed-floor failure was a floor artifact.
- **Era-matched similarity is load-bearing and definitions converge**:
  LA's 2022-24 neighbor lists under fire/NB/policy agree closely with each
  other and with the donor pool that worked in the July transfer, and all
  differ sharply from the 2017-19 lists.

Deployment guidance *(SUPERSEDED by section 14 on 2026-07-10: re-tested with
a true temporal split, the 10%-budget similarity-pool advantage did not
survive. The national pool leads at both budgets on 2024, and with an
unseen test year the in-sample-flattering concern also dissolves. Kept as
originally written for the record)*: the production national shortlist
remains the best single list at small budgets, but numbers quoted to a
state from in-sample national training overstate held-out performance by up
to the as-is-vs-LOO gap; at moderate budgets (~10%), similarity-picked
donor pools (fire or NB) are competitive with any national option and are
the right choice where a state's own data must stay out of training.

*Artifacts: research/methods/state_similarity_v2/transfer_benchmark/ (benchmark +
budgeted_menu_results.csv); research/methods/state_similarity_v2/similarity_*_2022_2024.csv
and _2017_2019.csv; research/methods/state_nb_similarity_v2.R; research/methods/neighbor_transfer_benchmark_v2.R;
research/methods/budgeted_transfer_menu_v2.R; overnight_nb_loo_run.log.*

## 13. Pre-registered year-swap replication of the model-selection studies (2026-07-09)

> **Takeaway: about our pipeline (and the check we ran on it).** Every modeling
> choice above had been judged on one test year (2023). We wrote our predictions down
> in advance and re-ran the four big ones on a fresh year (2024): three held up, and
> one ("low subsampling helps") did not and was retired. The value here is the
> discipline: pre-committing to predictions is what lets you tell a real effect from
> a lucky one.

Every model-selection decision (engines, subsample, filter stringency,
ensemble size) had been judged on the same held-out year, 2023, a year that
sits BETWEEN the training years, so the selection procedure itself risked
being tuned to one interpolated year (research/methods/pipeline_critique_2026-07-09.md, V2).
Guard: the four decisive selection claims were re-run with the year roles
swapped (train 2022+2023, test 2024, a year that never influenced any
design decision) with expectations and falsification criteria WRITTEN DOWN
BEFORE the run (`research/methods/yearswap_preregistration_2026-07-09.md`). Levels were
expected to shift (rebuilt frame, different year); orderings and margins
were what the original decisions rested on, so orderings and margins were
what was pre-registered.

**Claim 1: engine pairing.** The claim: mining rules with xgboost and a
constrained random forest (ranger, mtry 2) TOGETHER yields more recall at
the 0.20 filter floor than either engine alone or a bagged-CART + ranger
pair, at a small precision cost, because the two engines contribute
complementary rule vocabularies. REPLICATED in ordering: the pair again
leads recall at the floor (0.794 vs 0.773 for xgboost alone, 0.757 ranger,
0.724 bagged CART) at a small precision cost (0.185 vs 0.189-0.202). The
pre-registered margin (>= 3pp over the best single engine) came in at
2.1pp. The pairing advantage is real but thinner than the 2023-judged
number, a direct measurement of how much adaptive selection flattered the
original margin.

**Claim 2: low subsampling beats high.** The claim: showing each boosted
tree only 15-30% of the training data produces better rules than showing it
60-80%, so subsample belongs at 0.20. PREDICTION FAILED; finding RETIRED.
On 2024 the band structure vanishes: precision at the 0.20 floor spans
0.181-0.186 across ALL nine settings from 0.15 to 0.80: one flat plateau,
with the predicted ordering (worst low-band member >= best high-band
member) failing, 0.182 < 0.186. Per the pre-registered decision rule, "low
subsample beats high" is no longer quotable; the surviving claim is only
that subsample barely matters in this range. Production stays at 0.20 (it
leads mean precision, 0.303, and nothing beats it meaningfully).

**Claim 3: stringent filtering delivers more precision.** The claim: among
rules mined by big ensembles, raising the one-sided Wilson lower-bound
stringency from 80% to 99% (z = 0.84 -> 2.33) monotonically raises the
delivered (held-out) precision of the surviving union while costing recall
: the mechanism that makes "mine big" safe. REPLICATED: precision at the
0.20 floor again rises monotonically in z (0.169 / 0.175 / 0.179 / 0.188)
while recall falls (0.873 -> 0.776); the 99%-vs-80% advantage is 0.019
against a pre-registered >= 0.020 prediction and a 0.010 falsification
line.

**Claim 4: big ensembles widen the menu, not the frontier.** The claim:
1000-round/1000-tree mining does not trace a better precision-recall
frontier than 100-round mining, but produces several times more distinct
filtered rules (the menu states need for vetoes and substitutes).
REPLICATED: inventory ratio 7.3-7.9x (26.6-29.1k vs 3.6-3.7k rules), with
the big pool's precision deficit at matched stringency only 0.020-0.022 and
+7pp recall at the floor.

Net: three of the four selection findings replicate on a year that never
judged any design decision, and the procedure produced one
retraction (Claim 2): evidence the selection methodology was not
2023-luck, and that the pre-registration has teeth. No production setting
changes.

*Artifacts: research/methods/yearswap_preregistration_2026-07-09.md (predictions + results);
research/methods/compare_engines_v2/yearswap_train2223_test24/;
research/methods/parameter_tuning_v2/yearswap_train2223_test24/;
research/methods/run_selection_yearswap.R.*

## 14. Time-shifted deployment benchmark: own-state vs NB transfer vs national on 2024 (2026-07-10)

> **Takeaway: about our pipeline (with one portable caution).** Tested the way a
> state would actually face it (rules built on past years, scored on a future year),
> the plain national rule list is the best default: the highest precision at both
> budgets among the lists a state can actually deploy, and never a disaster. Mining on
> a state's *own* data has the biggest upside but is high-variance and can fail below
> the random-review base rate (Washington did). Portable caution: don't assume a
> state's own rules beat the national ones; make the state confirm it on their own
> held-out year. ("NB transfer" = a pool of a few statistically similar states, picked
> by a naive-Bayes similarity measure.)

Section 12's transfer benchmark scored every pool on the same era it was
mined from, so its verdicts could lean on same-era correlation
(research/methods/pipeline_critique_2026-07-09.md, V6). Guard: the three deployable
options were re-run as a state would actually face them: rules mined on
2022+2023 only, scored on the target state's 2024 cases only, budgets
filled in descending train-LCB order. Approaches: the target's OWN 2022-23
data (own_state), a 5-neighbor donor pool picked by 2022-23 NB/KL
similarity (transfer_nb), the 48-other-state national pool
(national_loo), and the ALL-state national pool including the target
(national_all, usable here because the test year is unseen, and the
list a state deploying "national rules" actually receives). Any-error
recipe throughout; 12 target states.

Median delivered precision / share of the state's 2024 error dollars:

| budget | own_state | transfer_nb | national_loo | national_all |
|---|---|---|---|---|
| 5% of caseload | 0.253 / 14% | 0.256 / 11% | 0.296 / 13% | 0.300 / 16% |
| 10% of caseload | 0.240 / 25% | 0.245 / 20% | 0.276 / 25% | 0.273 / 25% |

- **The national pool is the best time-shifted default.** It leads median
  precision at both budgets and ties own_state on dollars, and it is never
  the disaster case. Under national_all at 10% every state clears its base
  rate (precision 0.18-0.37 vs 8-17% bases, 1.5-3.4x lift over random
  review).
- **Including the target's own 2022-23 rows in the national pool changes
  little vs holding it out**: national_all minus national_loo precision at
  10% spans -0.081 (Michigan) to +0.062 (Washington) with no systematic
  direction (medians 0.273 vs 0.276). With a truly unseen test year there
  is no in-sample flattering to correct. The same-era as-is-vs-LOO gap
  (section 12) came from scoring inside the training era, not from the
  state's rows being in the pool per se.
- **Section 12's 10%-budget transfer advantage did NOT survive the time
  shift.** Same-era, NB led LOO 0.278 vs 0.245 at 10%; on 2024 the order
  flips, LOO 0.276 vs NB 0.245, and NB trails on dollars at both budgets
  (20% vs 25% at 10%). Caveat: only NB was re-run (fire/IDF/blended were
  not), and the neighbor lists came from 2022-23 similarity, so this
  retires "similarity pools beat the national pool at moderate budgets" as
  a deployment claim while leaving open whether another definition
  transfers better across years.
- **Own-state mining is high-variance, exactly as the two-regime rule
  (section 9) predicts.** Its wins are the largest anywhere (Connecticut
  0.416, Virginia 0.371, Mississippi 0.355 at 10%) but its failures are
  total: Washington's own-state rules deliver 0.049-0.075 precision on
  2024 (BELOW the state's 8.5% base rate, i.e. worse than random review),
  and Louisiana's 0.161 trails both pooled options. The 10% LOO-minus-own
  precision gap spans -0.103 (Mississippi) to +0.173 (Washington).
  (Bullet judged against national_loo; the own-vs-national deployment
  charts use national_all, same story.)
- **NB transfer is insurance where own-state fails, not a first choice.**
  Where own_state collapses it holds up (Washington 0.247, Louisiana
  0.207 at 10%) and it wins outright only in Connecticut (0.500 at 5%);
  everywhere else it is second or third.

Deployment guidance: quote states the national_all numbers (national list,
time-shifted test) as the default; offer own-state mining only where
the state's own held-out year confirms it (it cannot be assumed: a
mid-size state like Washington can fail below base rate); keep NB transfer
as the fallback for states whose own mining fails and who want a smaller,
more tailored pool than the national list. The own_state rows double as
the per-state own-data appendix table.

*Artifacts:
research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/deployment_menu_train2223_test24.csv;
research/methods/deployment_benchmark_train2223_test24.R;
research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/deployment_benchmark_run.log;
research/methods/state_similarity_v2/similarity_nb_2022_2023.csv;
charts: research/methods/visualize_deployment_own_vs_national_v2.R ->
deploy_national_dotplot_budget05/10.png,
deploy_own_vs_national_budget05/10.png.*

## 15. Frozen per-state lists: the handable deliverable, priced (2026-07-10)

> **Takeaway: about our pipeline.** A state can't wait for the test year; it needs a
> fixed list in hand. Freezing the national list and sizing it against the state's own
> caseload (with a buffer so reviewers never run dry) costs almost nothing versus an
> idealized after-the-fact list: under a point of precision. Each list personalizes
> itself through the state's own case mix, and about a third of every state's list is
> unique to it.

The deployment benchmark's budget fill (section 14) chooses rules against
the test year's realized caseload. A state, however, needs a list it can
hold in advance. Deliverable design (settled after one iteration): ONE
ranked list per state, the national pool (mined on all states'
2022+2023) budget-filled against the state's own 2022-23 CASELOAD
COVARIATES only, to the target sizing (the core) and then onward to 3x the
target (the buffer). The state walks the list in rank order, activating
each rule while its flagged total fits capacity, outcome-free, and it
lands on budget whichever way firing rates drift. The buffer is part of
the deliverable, not an option: a state never idles reviewers because a
list ran dry, so core-only numbers understate deployment (and a core that
over-fires must be trimmable the same way). Raw core drift on 2024 ran
2.3%-12.0% of caseload against 5/10% sizings; the walked list lands at
4.9-5.0% and 9.3-10.0% in all 18 states.

Median across 18 states, at identical review volume (frozen walked list
vs the full national pool batch-filled against the realized 2024
caseload): precision 0.294 vs 0.301 at 5% sizing, 0.270 vs 0.275 at 10%;
share of error dollars 12.3% vs 15.6% at 5%, 24.6% vs 25.2% at 10%.
Median deployed list: 23 rules (5%), 42 rules (10%). All 18 states clear
their base rate at both sizings.

- **Advance commitment costs almost nothing at matched workload**: the
  precision gap is under a point at both sizings; the dollar gap is ~3pp
  at 5% and under 1pp at 10%.
- **Cross-state content**: the 18 deployed lists resolve 898 rule-slots to
  297 distinct rules; ~1/3 of each state's list is unique to it, median
  pairwise Jaccard 0.13, and only 8 rules serve 10+ states (the
  high-deductions + benefits-near-maximum family). The national ranking
  personalizes itself through each state's case mix.

Deployment recipe this supports: hand each state its frozen list (mined
and sized on public data through the latest year), with the instruction to
validate internally on their own newer data before relying on it. The
public files see only 43-91% of error cases (section 10), and this
experiment validates one year ahead only.

*Artifacts:
research/methods/frozen_list_experiment_v2.R ->
research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/frozen_list_results.csv
+ frozen_lists/frozen_list_<state>.csv (the handable lists);
research/methods/contributing_rule_overlap_v2.R -> contributing_rules_by_state.csv,
contributing_overlap_jaccard_budget10.csv, contributing_overlap_summary.csv;
research/methods/count_contributing_rules_v2.R -> contributing_rules_summary.csv.*

## 16. Blending state and national rules on one confidence scale (2026-07-10)

> **Takeaway: about our pipeline (the current default deliverable).** Put each
> state's own mined rules and the national rules on one comparable confidence scale (the
> 99% bound) and let them interleave. This "blend" is the recipe we now ship: better
> at a 5% budget, about even at 10% (0.262 vs 0.270 precision), and no case-by-case
> decision to defend. Its one blind spot (a national rule's bound says nothing about
> whether it *transfers* to a given state) is why we keep the state's own-rules list
> as a fallback where their internal validation shows the blend underperforming.

Never previously run: merge each state's OWN mined pool into the national
pool and rank every rule by its own-training 99% Wilson LCB (national
rules bounded on national 2022-23 train; state rules on the state's own
2022-23). Both bounds read "at least this precision with 99% confidence",
so the merged ranking is coherent and the bound applies the certainty
discount to small-support state rules automatically. Same freeze/buffer/
walk protocol as section 15; a 98% variant was also run (immaterial,
within a point everywhere).

Median across 18 states, single recipe, no regime decision (precision /
error dollars): blended 0.324 / 15% at a 5% budget vs national-only
0.294 / 12%; at 10%, blended 0.262 / 24% vs national-only 0.270 / 25%
(tie). The two-regime best-of-two pick reads higher (0.337 / 0.285) but
selects its winner ON the test year; the blend needs no pick.

- **Where state rules clear the unified bar, interleaving beats either
  pool alone**: Arizona deploys 20 state rules and delivers 0.326 (vs
  0.291 for its best single regime), DC 0.495 (vs 0.464), Mississippi
  0.374 (vs 0.355), Missouri deploys 17 state rules. Half the states
  deploy at least one state rule at 10%.
- **The blind spot is transfer asymmetry**: a national rule's LCB is a
  tight bound on its precision in the NATIONAL mix and says nothing
  about transfer to this state; the state rule's LCB prices its
  noise. The scale therefore over-trusts national rules exactly where
  the national mix fits worst: New Jersey's own rules never enter (their
  small-sample bounds cannot beat 45k tight national bounds) and the
  blend under-delivers there (0.161 at 10% vs 0.230 for NJ's own list).
  Relaxing to 98% does not rescue this.

Deployment guidance: the BLEND is the default shipped recipe (better at
5%, no worse at 10%, no regime decision to defend); the own-pool list is
kept as a FALLBACK, activated only where the state's own internal
validation shows the blend under-performing. In low-visibility states
this is the only arbiter that settles it. New Jersey's public files show 43% of
its error cases (section 10), so the public data cannot establish which
option truly performs better there; the state's internal check decides.

*Artifacts: research/methods/blended_frozen_lists_v2.R ->
research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/blended_frozen_results.csv;
blended_frozen_run.log (same folder); comparison inputs:
frozen_list_results.csv, frozen_own_list_results.csv.*

## 17. Typed-frame delivery vocabulary: retired after three rescue attempts (2026-07-15/16)

> **Takeaway: about our pipeline.** Adding the four typed datasets to the delivery
> pool tripled the candidate rules but *lowered* delivered precision, and three
> attempts to rescue it failed. The reason is general enough to remember: when you must
> pick only 20-50 rules to fit a review budget, a bigger pool mostly adds small-sample,
> lucky-looking rules that crowd out the genuinely precise ones. The filter-floor advantage of
> pooling (section 3) is real but does not survive a tight budget.

Mining the delivery pools on the five frames (four typed + any_error) tripled
the candidate vocabulary (48,429 -> 159,245 national rules on 2022-24) and
LOST budget-filled precision on the train-2022-23/test-2024 benchmark:
median any-error precision 0.306 vs 0.324 at the 5% budget (0.277 vs 0.262
at 10%; dollars 13.9% vs 14.6% and 23.7% vs 24.2%). Three rescue attempts
failed to put it at-or-above the any-error baseline at the 5% budget:

- Stringency: no fixed z in {2.326, 2.576, 2.74, 3.09} x floors {30, 50,
  100} closed the gap (best five-frame 0.318 vs 0.335 for the best
  any-error configuration in the same sweep).
- Near-duplicate collapse (Jaccard 0.95, keep max support): lifted the
  five-frame 5% median 0.306 -> 0.319, still short of 0.324. The deployed-
  rule autopsy CONFIRMED the mechanism: uncollapsed, the five-frame walk
  deploys median-support-59 rules with 0.39 median train->2024 precision
  deflation vs support-77 / 0.23 for the any-error pool; collapse
  normalizes both (support 81, deflation 0.23).
- Shrinkage ranking (section 18) did not help either arm.

The typed+pooled union's filter-floor advantage (section 3) is real but does
not survive capacity-constrained selection: forced to CHOOSE ~20-50 rules on
a noisy statistic, the enlarged pool's extra small-support, high-raw-
precision candidates displace genuinely precise rules at the top. Ten five-frame lists
were briefly published (2.1.x) and replaced in v2.2.0.

*Artifacts: research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/
blended_frozen_results_5frames.csv, stringency_vocabulary_sweep.csv,
neardup_collapse_sweep.csv (incl. the autopsy columns);
research/methods/design_selection_layers_v3.md.*

## 18. Shrinkage (empirical-Bayes) ranking: refuted on two eras (2026-07-16/17)

> **Takeaway: about our pipeline (with a portable statistical reason).** Ranking rules
> by a smoothed "posterior mean" precision did worse than our lower-bound ranking on
> two separate eras. The reason travels: filling a small review budget is a decision
> about the *top* of the list, and posterior-mean ranking floods the top with big,
> only-slightly-above-average rules, while a lower-bound statistic penalizes exactly
> the small-sample noise that piles up there.

Ranking rules by a beta-binomial posterior mean (prior fit per stratum)
instead of the Wilson lower bound degraded the production pool's 5%-budget
median from 0.324 to 0.259 on the 2024 benchmark (posterior 5% quantile:
0.298, tracks the bound, slightly worse). A repaired variant for the era
validation (prior fit on near-duplicate family representatives only,
Jaccard 0.95, max-support representative) was the worst ordering arm on
2019 as well: 0.201 at the 5% budget vs 0.219 for the z = 2.326 bound
(0.173 vs 0.221 at 10%). Interpretation that survives both eras: budget
fill is a tail decision; posterior-mean ordering floods the top with large-
support, mildly-above-average rules, while quantile-type statistics
penalize exactly the noise that concentrates there.

*Artifacts: research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/
estimation_admission_sweep.csv;
research/methods/state_similarity_v2/era_validation_train1718_test19/
era_validation_results.csv (ordering comparison, famEB arm).*

## 19. Which rules to keep: a false-discovery-rate test plus a minimum-support floor (2026-07-16/17)

> **Takeaway: about our pipeline (with a portable statistical lesson).** Before we
> rank rules, we decide which ones to keep. A false-discovery-rate test
> (Benjamini-Hochberg at 10%) plus the n >= 30 support floor matched our old
> hand-tuned filter at the 5% budget on two eras, was never worse, and kept a smaller
> pool, so it is now the default. The two checks do different jobs and you need both:
> the test limits how many kept rules are flukes (whose true precision is no better
> than the base error rate), and the floor keeps out rules whose precision is measured
> from too few cases to trust. Drop the floor and those small-sample rules get
> deployed and underperform on the test year.

On raw unfiltered vocabularies (144,533 national candidates on 2022-23;
145,313 on 2017-18), keeping rules by Benjamini-Hochberg against the stratum base
rate PLUS the n >= 30 floor ("fdr10f") matched the hand-tuned production
filter (n >= 30, raw >= 0.05, raw > base) exactly at the 5% budget on both
eras and was never worse:

- 2024 test: fdr10f 0.335 / prod 0.335 at 5%; 0.275 / 0.262 at 10%, with a ~40%
  smaller kept pool (median 54,261 vs 93,869 rules).
- 2019 test: identical medians at both budgets (0.219 at 5%, 0.221 at 10%).

FLOORLESS BH was refuted on 2024: 0.284 (alpha .10) / 0.293 (alpha .05) at
the 5% budget, the same small-support collapse as the state-scale lesson
(section 13) and the displacement autopsy (section 17). The two checks answer
different questions. The false-discovery-rate test controls how many kept rules
are flukes, meaning rules whose true precision is no better than the base rate.
The support floor is a separate guard on estimation quality: a rule can be
genuinely above the base rate yet have a precision estimate too noisy to rank on
when it comes from very few cases. Dropping the floor let those small-sample rules
through, and they underperformed a year later, so this is a reliability failure,
not a failure of the fluke test (which was still running). The self-scaling worked
as intended: at alpha .10 the gate kept 54k of 145k nationally but only 1,336 of
67k for Michigan and 96 of 62k for Texas at alpha .05, with no hand-set constant
involved. Caveat: the first FDR audition (estimation_admission_sweep.csv) was
invalid because it applied BH on already-filtered pools, a no-op; only the
raw-vocabulary runs test this filtering.

*Artifacts: research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/
fdr_admission_audition.csv;
research/methods/state_similarity_v2/era_validation_train1718_test19/
era_validation_results.csv (admission comparison);
research/methods/fdr_raw_vocabulary_mine_v2.R (raw caches regenerable, gitignored).*

## 20. Ordering stringency: z = 2.326 vindicated across eras; the 2024 bump did not replicate (2026-07-17)

> **Takeaway: about our pipeline.** A 2024 sweep hinted that filtering even more
> strictly than our 99% bound would help; pre-registered on a separate era, that hint
> did not replicate, so we kept z = 2.326. A useful reminder that a single year can
> whisper a false signal; the second era is what settled it.

The 2024 stringency sweep suggested raising z helps (orig pool: 0.335 at
z = 2.576 vs 0.324 at z = 2.326 at the 5% budget). Pre-registered on the
2017-19 era (expectation E2), the direction did NOT replicate: z = 2.576
0.216 vs z = 2.326 0.219 at 5% (z = 3.09: 0.223 at 5% but 0.200 at 10%).
No fixed z dominated 2.326 at both budgets on 2019. The competition-scaled
formula z(N) = qnorm(1 - 0.01 * 48429 / N) landed within 1pp of the best
fixed z at both budgets (E3), i.e. safe parity, no gain. Conclusion:
z = 2.326 stays; the "under-stringent" hint was era noise.

*Artifacts: research/methods/state_similarity_v2/era_validation_train1718_test19/
era_validation_results.csv (ordering comparison);
research/methods/preregistration_era_validation_2026-07.md (E2, E3);
research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/
stringency_vocabulary_sweep.csv (the 2024 side).*

## 21. Dollar-yield ranking: direction consistent, magnitude era-unstable; not adopted (2026-07-16/17)

> **Takeaway: about the data (but not adopted).** A rule's average error *dollars per
> flagged case* carries over from one year to the next more reliably than its precision
> does; error size seems anchored to observable case traits. Ranking by dollars beat
> ranking by precision on dollar recall in 2024, but the gain shrank on the 2017-19
> replication and missed our pre-set bar, so we did not adopt it. Recorded as a real
> but era-unstable direction worth revisiting.

Groundwork: per-rule error dollars per flagged case persist train->test
MORE strongly than precision in every support band (train 2022-23 pools
scored on 2024; Spearman 0.560 / 0.699 / 0.789 / 0.677 for support bands
30-60 / 61-120 / 121-300 / 300+, vs 0.498 / 0.634 / 0.708 / 0.672 for
precision; 169,402 rule-state pairs). Error magnitude is anchored to
observable case characteristics. Ranking by dollars per flagged case (dpf)
then beat the precision bound on dollars at the 10% budget by +3.5pp on
2024 (27.8% vs 24.2%, precision 0.255 vs 0.262) but by only +1.0pp on the
2019 pre-registered replication (22.7% vs 21.6%, precision 0.191 vs
0.221), under the pre-set >= 2pp bar (E4). The log-scale lower-bound
variant (dpflb) beat the baseline on BOTH metrics at 10% on 2024 (0.278 /
25.0%) but not on 2019. Not adopted; recorded as a real but era-unstable
direction. A structure-anchored dollar statistic (size credited only as
far as flagged cases' benefit levels justify) is the untested follow-up.

*Artifacts: research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/
dollaryield_audition.csv, dollar_persistence.csv (regenerable, gitignored;
research/methods/dollar_persistence_check_v2.R);
research/methods/state_similarity_v2/era_validation_train1718_test19/
era_validation_results.csv (dollar comparison).*

## 22. The winner's curse at the top, demonstrated directly (2026-07-17)

> **Takeaway: about the data (a clean demonstration).** Using the same data to both
> choose and rank rules inflates how good the top of the list looks. We isolated this
> by ranking one half of the data on rules mined from the *other* half: the clean
> ranking beat the self-scored one by ~1.6 points of precision at a 5% budget, and the
> gap was concentrated in the very top rules, exactly where a tight review budget
> lives. It is the winner's curse of section 1, shown directly at the point of the
> list that matters most.

Equal-footing cross-fit on 2017-18 (identical half-mined vocabulary,
identical admitted set of 66,540 rules): ordering by the UNTOUCHED half's
Wilson bound beats ordering by the MINING half's bound by +1.6pp median
precision at the 5% budget on 2019 (0.216 vs 0.200): the selection bias
of ranking on in-sample estimates, isolated from every other factor. At
the 10% budget the arms are within noise (0.192 vs 0.200 precision, 21.3%
vs 20.0% dollars), consistent with the curse concentrating in the extreme
tail. Caveat: the pre-registered cross-fit arm (E6) initially FAILED
because it confounded selection-free ordering with a half-sized mining
vocabulary; this equal-footing rerun is the diagnosis required by the
pre-registration's own decision rule.

*Artifacts: research/methods/state_similarity_v2/era_validation_train1718_test19/
era_xfit_diagnosis.csv, era_validation_results.csv (xfit comparison);
research/methods/era_xfit_mine_v2.R, research/methods/era_xfit_diagnosis_v2.R.*

## 23. Exclusion rules: cutting a review pile safely

> **Takeaway: about our pipeline.** The exclusion pipeline is the inclusion pipeline
> run in reverse: the same tree ensembles, but it keeps rules that identify
> very-likely-error-free cases (scored on the clean rate with a 95% lower bound) so a
> state can drop low-risk cases from an existing review pile. On a held-out year it
> traces a workload-cut vs error-dollar-retention curve, e.g. dropping the safest ~17%
> of the pile keeps ~96% of its error dollars. It is validated less deeply than the
> inclusion list: a single hold-out year (2023), with no multi-era or multi-state
> deployment test yet.

Two things differ from the inclusion pipeline:

- Rules are kept by a 95% Wilson lower bound on the *clean* rate (the share of flagged
  cases with no error), with a stiffer support floor (at least 25 training cases;
  exclusions warrant more support than inclusions).
- A *relative* safety standard: an excluded pocket must carry at most 1/5 of its
  stratum's base error rate, i.e. excluded cases are at least 5x safer than the pile
  average. Base error rates run about 8/15/20% by household size, so a relative bar is
  what makes exclusion meaningful in every stratum.

Held-out (2023) operating points from the clean-rate sweep (share of the pile dropped
/ share of error dollars kept): 10% / 98%, 17% / 96%, 37% / 85%, 58% / 69%.

Per-state adaptation exists (`EXCL_optimize_single_`, `EXCL_optimize_set_`), parallel
to the inclusion gridsearch, but has not been through the future-year, 18-state
validation the inclusion blended list has (sections 14-16, 20).

*Artifacts: exclusion_rules_by_hh_size_v2/ (exclusion_rules_all.csv,
exclusion_rules_highclean.csv, exclusion_lcb_sweep.csv/png); driver
EXCL_find_exclusion_rules_by_hh_size_v2.R.*

## 24. Munging row exclusions: tested by relaxing them, and kept (2026-07-29)

> **Takeaway: about the data.** We tested whether the munging script is throwing
> away usable rows, by re-running it with its row exclusions relaxed. It is not.
> Relaxing the one consequential filter adds 19,095 rows carrying 12,782 apparent
> errors, and both are artefacts of the same inconsistency that got those rows
> excluded: their error label is derived from a benefit discrepancy that the case's
> own reported error amount contradicts, and the pre-QC variable restoration fails
> on them (the recomputed benefit misses its target by a median $51 against $0 on
> the rows that pass). FY2020 and FY2021 are excluded by decision, not by
> measurement: the data is poor and misleading and state practices were
> qualitatively different. The useful by-product is a guarantee: on the six years
> we use, the filter is additive-only, reproducing the production frame's rows and
> errors exactly, year by year.

The modelling frame `reg_model_data.rds` is built by
`shared/1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R`, which
drops rows in four places. The question asked here was whether any of that is
costing us usable data. Method: re-run the munging script with the exclusions
relaxed, write the result to a separate file, and compare. The script itself was
not edited or forked; the runner reads its text, applies named substitutions,
prints each one, and evaluates the result, so what changed is explicit. Both
`saveRDS` targets were redirected and the production frame's checksum was verified
unchanged afterwards.

This is a frame-composition check, not a model comparison. There is no train/test
split and no rule mining in it; the rule-level consequence is in the last
subsection.

**The four exclusions, and what was done with each.**

| # | exclusion | in the script | action here |
|---|---|---|---|
| 1 | `exclude_2020_2021 <- TRUE`: skip the FY2020 and FY2021 data files | line 14 | relaxed in the first run, then reinstated by decision (see below) |
| 2 | drop Alaska, Hawaii, Guam, Virgin Islands | line 145 | kept |
| 3 | keep only rows where `abs(absbendiff - AMTERR) <= 5` | line 157 | relaxed: recorded as an `amterr_reconciles` flag instead of dropping |
| 4 | keep only rows where `BENMAX == rawbenmax` | line 367 | kept (measured separately) |

Terms used below. `FSBEN` and `RAWBEN` are the two benefit figures the public file
carries per case; `absbendiff` is `abs(RAWBEN - FSBEN)`, and the pipeline calls a
case an error when that difference exceeds the fiscal year's threshold
(`over_threshold != 0`). `AMTERR` is the file's separately reported amount of
benefit in error, so the file states the same quantity twice by two routes.
`rawben_recreated` is the benefit the script recomputes from the restored pre-QC
fields, and `BENMAX` is the file's own maximum-allotment field against which the
script checks its `additional_data/max_allotments.csv` lookup (`rawbenmax`).

**Exclusion 2 was kept on validity grounds, not measured.** The max-allotment and
standard-deduction lookups in `additional_data/` are keyed by year and household
size only, i.e. they hold the 48-state values. Alaska and Hawaii have different
allotments, so keeping those rows would give them a wrong maximum benefit and
therefore a wrong `rawben_rel_max`. Adding rows that carry broken features is not
the same as keeping data.

**Frame totals.** Relaxing exclusions 1 and 3 (and zero-filling NA `RENT`/`UTIL`
rather than dropping them, which turned out to affect 0 rows) produced:

| frame | rows | errors | error dollars | states |
|---|---|---|---|---|
| production (`reg_model_data.rds`) | 237,391 | 24,334 | $3,684,635 | 49 |
| minimal-exclusion rebuild | 305,954 | 42,102 | $4,667,571 | 49 |

The difference decomposes exactly, with no residual:

| | rows | errors |
|---|---|---|
| production frame | 237,391 | 24,334 |
| + FY2020 rows that pass the AMTERR filter | +49,468 | +4,986 |
| + rows the AMTERR filter had dropped (all years) | +19,095 | +12,782 |
| = minimal-exclusion rebuild | 305,954 | 42,102 |

**The AMTERR filter is additive-only.** On the six years both frames contain
(FY2017-19, FY2022-24), the subset of the rebuild that passes the filter
reproduces the production frame exactly: 0 row mismatches and 0 error mismatches
across all six years, year by year. So the filter does not alter any row it keeps.
That is worth having on record independently of the verdict: it means we know
precisely what the filter removes and that it perturbs nothing else. It also means
every one of the 12,782 extra errors sits on a row the filter excluded.

**The excluded rows are not usable, for two independent reasons.** Restricting to
FY2022-24 (126,176 rows in the rebuild), where the delivery lists are built:

| FY2022-24 | rows | errors | error rate | error dollars |
|---|---|---|---|---|
| passes the AMTERR filter | 118,263 | 13,288 | 11.2% | $2,334,189 |
| excluded by it | 7,913 | 5,270 | 66.6% | $174,290 |

*First, the error label on the excluded rows is circular.* These are by
construction the rows where `absbendiff` and `AMTERR` disagree by more than $5. On
4,639 of the 7,913 (59%) `AMTERR` is exactly 0, i.e. the file reports no error,
while `absbendiff` on the same rows has a median of $93 (mean $137). Since the
pipeline's error test is `absbendiff` against the threshold, the disagreement that
excluded these rows is the same thing that makes them test positive. The 66.6%
error rate against 11.2% in the rest of the frame is therefore a restatement of
the inconsistency, not a property of the households, and the file's own error
amount says most of them are not errors at all. Nothing in the data resolves which
of the two statements is right.

*Second, the pre-QC restoration does not converge on them.* Measured within the
single rebuild run, comparing `abs(RAWBEN - rawben_recreated)` between the two
groups:

| FY2022-24 | rows | median residual | within $5 | off by more than $50 |
|---|---|---|---|---|
| passes the AMTERR filter | 118,263 | $0 | 95.5% | 2.1% |
| excluded by it | 7,913 | $51 | 29.3% | 50.0% |

So on the excluded rows the restored fields do not reproduce the benefit they were
restored against. Since the whole point of these features is that they are the
restored pre-QC values (it is why the Python state workbook was moved off its own
feature reconstruction and onto this frame, 2026-07-29), rows where the restoration
failed carry feature values we cannot describe.

**What did not discriminate.** The `correctednotes == "no_change"` share is
essentially identical in both groups, 64.5% on the excluded rows against 63.5% on
the rows that pass, so it carries no signal here. Most cases have no error element
to correct in the first place, so "no change" is the normal outcome. An earlier
reading of this number as evidence of failure was wrong; the residual is what
separates the groups.

**Exclusion 4 removes FY2021 and nothing else.** Measured by running the pipeline
only as far as that filter (`research/methods/measure_benmax_filter.R`), with exclusions 1
and 3 relaxed so all seven years reach it: 315,410 rows arrive, the filter drops
9,456 of them (3.0%), carrying 1,683 errors (3.8% of the 43,785 errors present).
Every one of those 9,456 rows is FY2021, which is 100% of that year, and the filter
drops 0 rows in every other year (FY2017, 2018, 2019, 2020, 2022, 2023, 2024: 0.0%
each). The reason is visible in the ratio `BENMAX / rawbenmax` on the dropped rows,
which takes only three values: 1.147 (5,576 rows), 1.15 (2,509) and 1.151 (1,371),
the spread being integer rounding of the pandemic 15% allotment increase that the
lookup table does not carry. So despite looking like a general data-quality guard,
in this data the filter functions as a switch that deletes FY2021. It would be
recoverable by using the file's own `BENMAX` as the denominator rather than the
lookup, which is a change to the script's logic rather than a flag.

**FY2020 and FY2021 are excluded by decision, not by this measurement**
(2026-07-29). Both years are not to be used: the data is poor and misleading, and
the practices states used were qualitatively different, so pooling them with
FY2017-19 and FY2022-24 mixes eras rather than adding data. This is why exclusion 1
was reinstated and why exclusion 4 has nothing left to remove. For scale, FY2021 in
the public files is only 9,832 rows covering July to September 2021, quality
control having been suspended for the rest of that year; FY2020 is 49,468 rows
passing the AMTERR filter, carrying 4,986 errors.

**Rule-level consequence, Washington FY2022-24.** The state whose workbook this was
checked against went from 2,356 rows / 223 errors to 2,464 rows / 289 errors. The
108 added rows are the inconsistent kind and 66 of them (61.1%) are labelled
errors. On the 2,356 shared rows the two frames agree: 0 error-flag disagreements,
and feature disagreements on at most 3 rows (`rawben_rel_max`,
`unc_rawben_rel_max` and `total_deductions_by_hh_size` on 3 of 2,356 each,
`medical_deductions` on 1; every other rule feature 0). So the rebuild is additive
rather than disruptive, which is the reassuring part: the check did not cast doubt
on the frame we use. Separately, 2,464 is exactly the Washington row count the
Python dashboard builder read before applying its own consistency filter and
landing on 2,356, confirming that filter was reproducing exclusion 3.

**Conclusion.** No pipeline change. `reg_model_data.rds` stands, and each exclusion
is a validity guard rather than conservatism. The falsifiable version of this
finding, for anyone tempted to revisit it: relaxing exclusion 3 would be justified
if the excluded rows' restoration residuals matched the retained rows', or if their
`AMTERR` and `absbendiff` agreed after some repair. Neither holds.

**Caveats.** The convergence comparison is within a single rebuild run, which is
the right comparison (same correction loops, two groups of rows) but does not tell
us how those rows would behave if the correction were redesigned around them. The
FY2020/FY2021 decision is a judgement about data quality and state practice, not a
measurement, and this entry does not test it. Exclusion 2 was reasoned about rather
than measured.

*Artifacts: `research/methods/munging_exclusion_check/` (`rebuild_run.log`,
`frame_comparison.log`, `benmax_filter.log`, `verification.log`). Regenerating
scripts: `research/methods/test_munging_exclusions_minimal.R` (the ~10-minute rebuild;
writes `reg_model_data_minexcl.rds`, ~60 MB, not committed),
`research/methods/measure_benmax_filter.R`, `research/methods/verify_munging_exclusions.R`
(re-derives every number above from the two frames in seconds).*

## 25. Admission stringency: tightening the false-discovery rate from 10% to 5% changes nothing (2026-08-03)

> **Takeaway: about our pipeline.** We hold rules to a false-discovery-rate test before
> they can enter a list. Making that test twice as strict (10% to 5%, with the n >= 30
> support floor left in place) changed nothing: 17 of 18 states delivered a
> bit-identical list at the 5% review budget and 16 of 18 at the 10% budget, and the
> median within-state difference in precision was 0.000 at both. The reason is positional.
> Tightening the rate removes rules from the middle and bottom of the ranking, and the
> highest-ranked rule it removed sat at position 14,449 of 50,697, while a review
> budget deploys the top 16 to 27 rules. The support floor is the guard that reaches
> the top of the list; the rate is not.

### What was compared

Two admission arms, identical in every other respect. Both were applied to the raw,
unfiltered 2022-2023 rule vocabularies (144,533 national candidates), which are the
same candidate sets the production pipeline mines.

- **fdr10f** (the shipped admission): a rule is admitted when a Benjamini-Hochberg
  test at a false-discovery rate of 10%, one-sided against its own household-size
  stratum base error rate, rejects "this rule is no better than the base rate", AND
  the rule flags at least 30 training cases. Admitted 50,697 of 144,533 national
  candidates.
- **fdr05f**: the same test at a false-discovery rate of 5%, with the same n >= 30
  floor. Admitted 46,963 of 144,533, which is 92.6% of what fdr10f admitted.

Everything downstream is the settled recipe and is identical across arms: rules are
ordered by the one-sided 99% Wilson lower confidence bound of their training
precision; each state's own mined pool is blended with the national pool on that one
scale; the list is filled to the review budget as "core" and out to 3x depth as
"buffer"; the frozen list is then scored on that state's FY2024 cases. FY2024 is a
true future year relative to the FY2022-2023 training window, not an interpolated
one; nothing from it touched mining, admission, ranking, or fill.

Two arms from the earlier admission audition (section 19) are the relevant prior
context, because they isolate what the floor does. Both were run without the support
floor: **fdr10** (rate 10%, no floor) reached 0.2840 median precision at the 5%
budget, and **fdr05** (rate 5%, no floor) reached 0.2931, against **fdr10f** at
0.3345. Tightening the rate while the floor was absent recovered less than a fifth of
the gap the floor itself was worth. Section 19 recorded that the floor is not
optional. This entry records that once the floor is present, the rate is inert.

### Result: 18 states, both review budgets

Median across the 18 states, with the base error rate given so lift is legible.

| | 5% budget, fdr10f | 5% budget, fdr05f | 10% budget, fdr10f | 10% budget, fdr05f |
|---|---|---|---|---|
| admitted rules (blended pool) | 54,261 | 49,360 | 54,261 | 49,360 |
| rules deployed | 16 | 18 | 27 | 27 |
| workload (share of caseload) | 0.0493 | 0.0493 | 0.0994 | 0.0994 |
| holdout precision | 0.3345 | 0.3471 | 0.2753 | 0.2770 |
| holdout dollar recall | 0.1461 | 0.1565 | 0.2484 | 0.2375 |
| base error rate | 0.1253 | 0.1253 | 0.1253 | 0.1253 |
| lift over base rate (median of the per-state ratio) | 2.48x | 2.56x | 2.15x | 2.09x |

The median precision row moves from 0.3345 to 0.3471 at the 5% budget, and that
apparent gain is an artifact of the median landing on a different state. The lift row
shows the same trap from the other side: at the 10% budget the 5% rate has the higher
median precision (0.2770 against 0.2753) but the lower median lift (2.09x against
2.15x). The within-state difference is the statistic that settles it, and **its median is
exactly 0.0000 at both budgets**, for precision and for dollar recall alike. At the 5% budget fdr05f
was better in 1 state and worse in 0; at the 10% budget better in 1 and worse in 1.

Per state, precision and dollar recall, fdr10f then fdr05f. The blended pool fell to
90-92% of its size for every state, so the pool did shrink; the delivered list did
not change.

| state | base rate | prec 5% | $rec 5% | prec 10% | $rec 10% |
|---|---|---|---|---|---|
| Arizona | 0.112 | 0.279 / 0.279 | 0.224 / 0.224 | 0.326 / 0.326 | 0.376 / 0.376 |
| California | 0.130 | 0.275 / 0.275 | 0.194 / 0.194 | 0.247 / 0.247 | 0.294 / 0.294 |
| Colorado | 0.121 | 0.525 / 0.525 | 0.201 / 0.201 | 0.362 / 0.362 | 0.259 / 0.259 |
| Connecticut | 0.145 | 0.386 / 0.386 | 0.160 / 0.160 | 0.371 / 0.371 | 0.274 / 0.274 |
| District of Columbia | 0.219 | 0.638 / 0.638 | 0.135 / 0.135 | 0.474 / 0.474 | 0.217 / 0.217 |
| Louisiana | 0.110 | 0.209 / 0.209 | 0.100 / 0.100 | 0.207 / 0.207 | 0.235 / 0.235 |
| Maine | 0.124 | 0.326 / 0.326 | 0.241 / 0.241 | 0.250 / 0.250 | 0.315 / 0.315 |
| Maryland | 0.144 | 0.353 / 0.353 | 0.086 / 0.086 | 0.357 / 0.357 | 0.230 / 0.230 |
| Massachusetts | 0.137 | 0.488 / 0.488 | 0.158 / 0.158 | 0.333 / 0.333 | 0.218 / 0.218 |
| Michigan | 0.131 | **0.279 / 0.372** | **0.138 / 0.159** | **0.279 / 0.233** | **0.257 / 0.194** |
| Mississippi | 0.123 | 0.415 / 0.415 | 0.155 / 0.155 | 0.374 / 0.374 | 0.257 / 0.257 |
| Missouri | 0.090 | 0.351 / 0.351 | 0.194 / 0.194 | 0.253 / 0.253 | 0.288 / 0.288 |
| New Jersey | 0.094 | 0.129 / 0.129 | 0.095 / 0.095 | 0.161 / 0.161 | 0.164 / 0.164 |
| North Carolina | 0.127 | 0.289 / 0.289 | 0.107 / 0.107 | 0.233 / 0.233 | 0.147 / 0.147 |
| Tennessee | 0.099 | 0.244 / 0.244 | 0.125 / 0.125 | 0.194 / 0.194 | 0.240 / 0.240 |
| Texas | 0.149 | 0.309 / 0.309 | 0.115 / 0.115 | **0.247 / 0.282** | **0.178 / 0.205** |
| Virginia | 0.168 | 0.343 / 0.343 | 0.106 / 0.106 | 0.329 / 0.329 | 0.201 / 0.201 |
| Washington | 0.085 | 0.375 / 0.375 | 0.230 / 0.230 | 0.272 / 0.272 | 0.351 / 0.351 |

**What did not move** is the finding. Sixteen states are identical on both metrics at
both budgets. Michigan moved in opposite directions at the two budgets (+0.093 at 5%,
-0.047 at 10%), which is what per-state sampling noise looks like rather than an
effect, and Texas moved at the 10% budget only (+0.035). No state changed by a
consistent sign across both budgets.

### Why the rate cannot reach the delivered list

Measured on the national 2022-2023 pool. The 5% rate removes 3,734 of the 50,697
rules fdr10f admits, which is 7.4% of the pool. Ordering that pool by the 99% Wilson
lower bound, the statistic the delivered list is filled from:

| position in the ranking | rules the 5% rate removes |
|---|---|
| top 50 | 0 |
| top 100 | 0 |
| top 500 | 0 |
| top 1,000 | 0 |
| top 5,000 | 0 |

The highest-ranked removed rule sits at **position 14,449 of 50,697**. A 5% review
budget deploys a median of 16 rules and a 10% budget 27, all drawn from the very top
of that ranking, so the removed rules were never candidates for delivery.

The removed rules are not low-precision; they are low-evidence. Median raw training
precision is 0.202 among the rules the 5% rate keeps and 0.202 among those it
removes, identical. What differs is support: median 1,163 cases flagged among the
kept against 360 among the removed, which is why their binomial p-values against the
base rate are weaker. Median 99% lower bound is 0.167 for kept and 0.142 for removed.

The support floor acts at the opposite end of the same ranking. In the same 2022-2023
national admitted pool:

| cases flagged | rules | median 99% LCB | median raw precision |
|---|---|---|---|
| 30-50 | 2,102 | 0.198 | 0.344 |
| 50-100 | 4,116 | 0.190 | 0.298 |
| 100-200 | 5,172 | 0.185 | 0.259 |
| 200-500 | 7,381 | 0.176 | 0.226 |
| 500+ | 31,926 | 0.157 | 0.174 |

Thinly-supported rules carry the *highest* bounds, so they sort to the top, and the
top of the ranking is almost entirely made of them: among the top 25 rules by lower
bound the median rule flags 50 cases and 96% flag fewer than 100; among the top 100
the median flags 68 and 81% flag fewer than 100; every one of the top 500 flags fewer
than 200. Median raw precision in the top 25 is 0.608. Section 1's selection
arithmetic puts the precision reachable by noise alone at n = 30, in a search of this
size, at about 0.34. So the rules a tight review budget deploys are the ones whose
apparent precision is least distinguishable from luck. That is a description of where
a floor would act, not a test of one; a floor sweep is a separate arm and is not
reported here.

### Caveats

- **Single era, not replicated.** One training window (FY2022-2023) and one test year
  (FY2024). Section 20 is the precedent for why that matters: a stringency effect
  visible on 2024 failed to replicate on 2019. A null result is less fragile than a
  positive one, but this has not been confirmed on the FY2017-2018 to FY2019 era.
- **Exploratory, not pre-registered.** No bar was set in advance.
- **18 states, not 49.** The audition harness runs the 18 benchmark states, because
  those are the states whose raw vocabularies were cached.
- **The harness re-fills against the test year.** This audition walks core AND buffer
  rules against each state's FY2024 caseload and stops at the FY2024 cap, so its
  workload equals the review budget by construction (median 0.0493 at the 5% budget,
  0.0994 at the 10%). That is what makes the arms comparable to each other, and it is
  also why these precision numbers are NOT comparable to the frozen-list scorecard in
  `research/methods/anyerror_blended_holdout_2024/`, where a list filled on FY2022-2023 is
  scored on FY2024 without refilling and carries a median 0.855 of its budgeted
  workload at the 5% budget. Fill ratios from the two designs measure different
  quantities and must not be quoted against each other.
- **Only the 0.05 to 0.10 band was tested by the scored arms.** The test is also not
  correctly specified: the right multiplicity denominator is the searched space, not
  the reported one. The addendum below substitutes denominators up to 100 million and
  finds the delivered list unchanged, so this caveat is now measured rather than open,
  but it is measured on admission only.

### Addendum (2026-08-03): the multiplicity denominator does not reach the delivered list either

The caveat above notes that the Benjamini-Hochberg step divides by the number of rules
the ensembles reported, not the number the trees searched, which makes the bar too
easy. Substituting larger denominators answers the question directly. The support
floor is held at 30 and the rate at 10%; only the denominator moves.

| denominator | national rules admitted | of top 25 by LCB kept | of top 100 | of top 1,000 |
|---|---|---|---|---|
| 144,533 (reported, today) | 50,697 | 25 | 100 | 1,000 |
| 1,000,000 | 41,650 | 25 | 100 | 1,000 |
| 5,700,000 | 36,204 | 25 | 100 | 1,000 |
| 34,000,000 | 31,882 | 25 | 100 | 993 |
| 100,000,000 | 29,807 | 25 | 100 | 973 |

At a denominator of 100 million, three orders of magnitude beyond what we correct
against now, the pool falls by 41% but every one of the top 100 rules survives and 973
of the top 1,000 do. A review budget deploys 16 to 27 rules. So no denominator anyone
would defend changes a delivered list: the top rules have p-values small enough that
the multiplicity correction never binds on them. This is the same positional result as
the rest of the section, in a stronger form, and it means the "wrong denominator"
weakness cannot be repaired, or even usefully probed, through admission.

Where the search size could still matter is the ORDERING, since the delivered list is
the top of a ranking rather than a set. A simultaneous bound over m candidates would
replace z = 2.326 with sqrt(2 log m), which is 4.87 at the reported denominator and
6.07 at 100 million: three orders of magnitude in the search move z by 1.2, so a
sweep over z in {2.326, 3, 4, 5, 6} covers every plausible search size and the exact
denominator never has to be pinned down. That sweep has NOT been run. Section 26 is
the reason to expect it to lose, since a larger z is a continuous version of the
higher support floors that cost precision there, but the two differ: a floor removes
rules from the pool and forces the fill deeper, whereas z only reorders and can still
deploy a thin rule when nothing better competes.

*Regenerating script: `research/methods/multiplicity_denominator_probe_v2.R` (reads the cached
raw vocabulary, no mining, runs in seconds).*

*Artifacts:
`research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/fdr05f_audition.csv`
(72 rows: 18 states x 2 budgets x 2 arms). The console log is written beside it as
`fdr05f_audition_run.log` but is not tracked, since the repo ignores `*.log`.
Regenerating script: `research/methods/fdr_admission_alpha05_v2.R` (runner:
`shared/runners/run_fdr_admission_alpha05.R`), which is `research/methods/fdr_admission_audition_v2.R`
with `adm_fdr05f <- adm_fdr05 & r$n >= 30` added and `ARMS <- c("fdr10f", "fdr05f")`;
it mines nothing and reads the cached raw vocabularies in
`.../fdr_raw_vocab/`. Prior arms (prod, fdr10, fdr05, fdr10f):
`.../fdr_admission_audition.csv`. The positional and support-band numbers in this
entry are re-derived from `.../fdr_raw_vocab/raw_national.rds`. The re-run of fdr10f
reproduced the recorded audition exactly across all 36 rows (maximum absolute
difference 0 in both precision and dollar recall), which is the check that the two
arms differ only in alpha.*

## 26. The support floor: raising it costs precision, and n >= 30 is near optimal from both directions (2026-08-03)

> **Takeaway: about our pipeline (a refuted prediction).** The n >= 30 support floor
> admits rules whose apparent precision noise alone could reach, so we expected raising
> it to help. It does not. Raising the national floor to 66, 195 or 778 cases lowered
> median holdout precision at the 5% review budget from 0.3345 to 0.3000, 0.2950 and
> 0.2826, monotonically, and lowering the state floor to about 15 (a flat 1% of a state
> caseload) lowered it further to 0.2558. Section 19 already showed that removing the
> floor entirely costs precision (0.2840 against 0.3345), so 30 is close to best from
> both directions. The floor is an estimation-quality guard, not a precision dial, and
> the prediction that a bigger search needs a bigger floor was wrong on this era.

### What was compared

Seven admission arms on the raw 2022-2023 vocabularies (144,533 national candidates,
national training caseload 77,806 cases; the 18 state caseloads run about 1,200 to
1,800 cases). The Benjamini-Hochberg false-discovery rate is held at 10% in every arm,
so the support floor is the only thing that moves. Each arm's floor is applied to the
pool that mined the rule, so national and state pools can get different floors. Rules
are then ordered by the 99% Wilson lower bound, blended, filled to the budget as core
plus buffer, and scored on FY2024, a true future year.

| arm | rule | national floor | state floor (typical) | national rules admitted |
|---|---|---|---|---|
| f30 | n >= 30 (shipped) | 30 | 30 | 50,697 |
| logeq | n >= 30 log(N)/log(2500) | 43 | 27-29 | 49,278 |
| p085 | n >= max(30, 0.085% N) | 66 | 30 | 47,142 |
| p25 | n >= max(30, 0.25% N) | 195 | 30 | 39,586 |
| log25 | n >= 25 log(N) | 282 | 178-187 | 36,653 |
| p100 | n >= max(30, 1% N) | 778 | 30 | 27,948 |
| pure100 | n >= 1% N, no backstop | 778 | 12-18 | 27,948 |

N is the pool's own training caseload. Because a state's public caseload is only about
1,500 cases, the max(30, ...) form leaves p085, p25 and p100 at 30 for every state, so
those three arms change the NATIONAL floor only. pure100 differs from p100 solely in
dropping the state backstop, which isolates the state floor. logeq is the shape that
equalising selection inflation implies (inflation goes as sqrt(2 log m), so equal
inflation means n proportional to log m, and log m barely differs between a 78k-case
pool and a 1.5k-case one); anchored at 30 for a median state it predicts a national
floor of 43, that is, nearly the flat floor we already use.

### Result: 18 states, both review budgets

Medians across the 18 states. "median within-state difference" is computed by taking
each state's own difference against f30 and then the median of those 18 numbers
(i.e., each state's performance is compared to itself); the median precision
column can move on which state lands in the middle.

Budget 5%:

| arm | admitted (blended) | rules deployed | precision | dollar recall | median within-state difference | beats f30 | loses | ties |
|---|---|---|---|---|---|---|---|---|
| f30 | 54,260 | 16.5 | 0.3345 | 0.1461 | 0.0000 | - | - | - |
| logeq | 52,914 | 13.0 | 0.3119 | 0.1484 | 0.0000 | 4 | 7 | 7 |
| p085 | 50,706 | 14.5 | 0.3000 | 0.1444 | 0.0000 | 5 | 8 | 5 |
| p25 | 43,150 | 8.0 | 0.2950 | 0.1314 | -0.0149 | 4 | 10 | 4 |
| p100 | 31,513 | 6.0 | 0.2826 | 0.1343 | -0.0223 | 3 | 12 | 3 |
| log25 | 37,554 | 14.0 | 0.2809 | 0.1211 | -0.0470 | 5 | 11 | 2 |
| pure100 | 32,058 | 8.0 | 0.2558 | 0.1425 | -0.0242 | 4 | 14 | 0 |

Budget 10%:

| arm | admitted (blended) | rules deployed | precision | dollar recall | median within-state difference | beats f30 | loses | ties |
|---|---|---|---|---|---|---|---|---|
| logeq | 52,914 | 26.5 | 0.2770 | 0.2510 | 0.0000 | 6 | 6 | 6 |
| f30 | 54,260 | 27.0 | 0.2754 | 0.2484 | 0.0000 | - | - | - |
| p085 | 50,706 | 24.0 | 0.2692 | 0.2527 | 0.0000 | 6 | 6 | 6 |
| log25 | 37,554 | 25.0 | 0.2679 | 0.2477 | 0.0000 | 6 | 8 | 4 |
| p25 | 43,150 | 19.0 | 0.2655 | 0.2489 | 0.0000 | 7 | 7 | 4 |
| pure100 | 32,058 | 14.0 | 0.2577 | 0.2347 | -0.0113 | 6 | 10 | 2 |
| p100 | 31,513 | 13.0 | 0.2474 | 0.2424 | -0.0155 | 6 | 12 | 0 |

The median base error rate across these states is 0.1253, so f30's 0.3345 at the 5%
budget is 2.48x lift and pure100's 0.2558 is 1.93x.

Two isolations are worth naming:

- **National floor only.** f30 (30) to p085 (66) to p25 (195) to p100 (778), with every
  state held at 30: 0.3345, 0.3000, 0.2950, 0.2826 at the 5% budget. Monotone decline.
- **State floor only.** p100 and pure100 share the 778-case national floor and differ
  only in whether states keep the 30-case backstop: 0.2826 with it, 0.2558 without.
  Lowering the state floor to roughly 15 costs 0.027.

At the 10% budget the picture is flatter. logeq, p085, log25 and p25 all have a median
within-state difference of exactly 0.0000 against f30, so floors up to about 200 nationally are a
wash there; only the 778-case floors lose (-0.0155 and -0.0113). The 5% budget is where
the floor matters, which is consistent with section 22: the top of the list is where
these effects live.

### Why raising it hurts

Higher floors admit only broader rules, and broader rules are less precise. In the
2022-2023 national admitted pool, median raw training precision falls from 0.344 for
rules flagging 30 to 50 cases to 0.174 for rules flagging 500 or more (the full band
table is in section 25). Filling a fixed review budget out of broader rules therefore
lands on lower-precision cases, and it takes fewer rules to do it: median rules
deployed falls from 16.5 at f30 to 6.0 at p100 at the 5% budget. The thin rules at the
top of the ranking, the ones whose apparent precision is closest to what noise can
reach, still carried their precision into FY2024 well enough to beat the broader rules
that replace them.

### The prediction this refutes

Section 1's selection arithmetic says that at n = 30, in a search of this size, noise
alone can reach a precision near 0.34, and section 25 showed the top 25 rules by lower
bound have a median raw precision of 0.608 with 96% of them flagging fewer than 100
cases. The natural inference, that these rules are largely luck and a higher floor
would improve the delivered list, is refuted here on this era: every arm that raised
the floor did worse at the 5% budget. The arithmetic bounds what noise COULD produce;
it does not establish that the rules we deploy ARE noise.

This also answers, in the direction of "no", the specific proposal that a pool mined
from a much larger caseload should carry a much larger floor. The national pool at
77,806 cases is roughly the scale of a state's internal QA data (40k to 100k cases),
and it is exactly the pool where raising the floor hurt most.

### Caveats

- **Single era, not replicated.** FY2022-2023 training, FY2024 test. Not confirmed on
  the FY2017-2018 to FY2019 era. Section 20 is the precedent for a stringency result
  that did not survive that check.
- **Exploratory, not pre-registered**, and 18 states rather than 49.
- **The harness re-fills against the test year**, so workload equals the budget by
  construction (see section 25's caveat). Arms are comparable to each other and to
  section 25's arms, not to the frozen-list scorecard.
- **Internal-scale deployment is not directly tested.** The national pool is a proxy
  for a large caseload, but a state running this on 40k to 100k of its own cases would
  also have a much larger OWN pool, which no arm here simulates.
- **The floors tested are coarse**, four national values between 30 and 778. Nothing
  here rules out a small improvement from a value between 30 and 66.

*Artifacts:
`research/methods/state_similarity_v2/transfer_benchmark_train2223_test24/support_floor_shape_audition.csv`
(252 rows: 18 states x 2 budgets x 7 arms). Regenerating script:
`research/methods/support_floor_shape_v2.R` (runner: `shared/runners/run_support_floor_shape.R`), which
is `research/methods/fdr_admission_audition_v2.R` with the seven floor arms substituted for the
admission arms; it mines nothing and reads the cached raw vocabularies in
`.../fdr_raw_vocab/`. The f30 arm is the shipped admission and reproduces the fdr10f
figures recorded in section 25.*

## 27. How deep the fill reaches, and why that makes evaluation cheap (2026-08-04)

> **Takeaway: about our pipeline.** A delivered list holds about 137 rules at the 5%
> review budget, but building it examines far more of the ranked pool than that:
> a median of 1,544 rules at the 5% budget and 4,194 at the 10%, with the deepest state
> reaching rank 9,072. Depth tracks how WIDE a state's top rules are (correlation -0.58
> with cases flagged per rule), not whether the state struggles to fill its budget
> (-0.31 and -0.07). This matters for cost rather than for quality: evaluating rules is
> the expensive step, so a list can be built from a ranked window instead of the whole
> admitted pool, and because the walk consumes a fixed capacity in rank order there is a
> check that proves the window was big enough. A window of 20,000 covers the worst state
> observed by better than twice over. A fixed cap chosen without that check would be a
> mistake: at the 10% budget the median list needs rank 969 just for its core, so a cap
> at 1,000 would start cutting into delivered rules, not spare ones.

### Two different counts

A delivered list is built by walking the ranked pool from the top and taking a rule
whenever it flags cases that no higher-ranked rule already flagged. Rules that add
nothing new are skipped and cost nothing. Filling continues until the review budget is
full (those rules are the "core") and then out to three times that depth ("buffer"
rules, substitutes a state can swap in when it rejects one on expert judgment).

So there are two counts, and only the second one drives cost:

- **rules delivered**, what the state receives, and
- **rules examined**, how far down the ranking the walk had to look to find them.

Measured over the 49 shipped any-error lists (2022-24 pools, median pool size 39,807
rules after blending each state's own pool into the national one):

| | 5% budget | 10% budget |
|---|---|---|
| rules delivered (core + buffer) | 137 | 283 |
| of which core | 50 | 97 |
| rank reached, core only | median 359, max 1,622 | median 969, max 2,613 |
| rank reached, core + buffer | median 1,544, max 3,820 | median 4,194, max 9,072 |
| deepest state as a share of its pool | 9.7% | 23.1% |
| states past rank 1,000 | 35 of 49 | 46 of 49 |
| states past rank 5,000 | 0 | 17 |
| states past rank 20,000 | 0 | 0 |

The deepest five at the 10% budget are Arkansas (9,072), West Virginia (7,858), Alabama
(6,833), Tennessee (6,629) and Washington (6,292).

### What makes a state go deep

Rule width, and it is the stronger of the two candidate explanations by a wide margin.
Across the 49 states, scan depth correlates -0.58 with the median number of cases a
delivered rule flags, and -0.62 (5% budget) to -0.66 (10%) with the median number of
NEW cases a rule contributes at its rank. A state whose top-ranked rules each flag
twenty cases fills its budget in a few hundred rules; a state whose top rules flag two
needs thousands of them, and has to look past many more that add nothing.

The other candidate does not hold up. It would be natural to assume a deep scan is a
symptom of a list that struggles to reach its budget, but the correlation between scan
depth and the frozen-core fill ratio is only -0.31 at the 5% budget and -0.07 at the
10%. Tennessee and Washington appear among the deepest states and are also among the
weakest fillers, but that pairing does not generalise across the other 47.

### Why this is worth knowing: evaluation is the expensive step

Mining rules is not what costs the most in a study of this kind; scoring them is. In
the first cross-fitted ranking run (section 28 when it lands), the per-state budget
broke down as roughly 10 minutes of mining against 75 minutes of evaluation, because
every candidate rule has to be matched against every case to learn which cases it
flags. The national pool for that study reached 667,714 rules across five splits.

Since the walk only ever looks at rules in rank order and stops when capacity is full,
it never needs the bottom of the pool. Restricting evaluation to the top K rules by the
SAME statistic the walk sorts by turns an O(pool) cost into an O(K) one. On the numbers
above, K = 20,000 against a 39,807-rule pool is a 2x saving for the shipped lists and
roughly a 10x saving for a 200,000-rule research pool, with no change to any output.

### The check that makes it safe rather than merely convenient

Pruning is only sound if the window is provably big enough, and there is a natural
certificate. The walk consumes a fixed capacity, three times the review budget in
cases. Once that capacity is exactly full, no rule below can enter, because any rule
that adds cases would exceed it. So:

1. evaluate the top K rules by the arm's own ranking statistic,
2. run the walk and record the leftover capacity ("slack"),
3. if slack is zero, the result is identical to walking the entire pool. The first K
   steps are the same in both, and after them nothing else fits.

If slack is above zero the window was too small to be sure, and that arm is re-run
unpruned. The window must be ordered by the same statistic the walk uses, or it is not
a prefix of the walk order and the argument fails.

### What NOT to do

Capping the pool at a fixed rank as a matter of policy, rather than as a certified
optimisation, would change delivered lists. At the 10% budget the median state needs
rank 969 for its core alone, so a cap at 1,000 would truncate the core of roughly half
the states and the buffer of nearly all of them. Depth is a property of a state's
caseload, through the width of its rules, so a single global constant cannot be right
for every state.

### Caveats

- Measured on the shipped any-error lists built from the 2022-24 pools. Scan depth
  depends on pool size, the review budget and the buffer multiple, so the specific
  ranks do not transfer to a different configuration; the method of measuring does.
- The 20,000 window is validated against these 49 states at these two budgets only.
  Nothing guarantees a future pool behaves the same, which is exactly why the slack
  certificate is checked at run time rather than assumed.
- This is a statement about cost and about what a cap would do. It says nothing about
  whether the ranking itself is any good, which is section 28's question.

### Addendum (2026-08-04): the certificate tested, on the delivered lists and on a research pool

The section above argues that evaluation can run on a ranked window because the walk
exhausts a fixed capacity in rank order. Two runs test that argument rather than
resting on the rank counting.

**On the 49 delivered lists.** The real fill was re-run for every state at both review
budgets, restricted to the top 20,000 rules by the ranking statistic, and the result
compared rule for rule and role for role against the committed CSV in
`archive/state_delivery_lists/`.

| | result |
|---|---|
| state and budget combinations | 98 (49 states x 2 budgets) |
| leftover capacity ("slack") zero | 98 of 98, maximum slack 0 |
| rebuilt list identical to the shipped list | 98 of 98 |
| pool size | median 39,807, maximum 45,374 |
| rules delivered | median 137 at the 5% budget (max 202), 283 at the 10% (max 405) |

So on the deliverable the window is not merely adequate, it is never even close to
binding, and pruning changes nothing a state receives. That is the claim that matters
for production: this is an evaluation optimisation, not a modelling change.

**On a research pool five times larger.** The cross-fitted ranking study (section 28
when it lands) blends five splits into pools of roughly 200,000 admitted rules per arm,
which is where the saving is worth having. The pruned, single-pass evaluation was run
against the unpruned version that had already been computed overnight for five states:

| | result |
|---|---|
| rows compared | 70 (5 states x 7 arms x 2 budgets) |
| identical admitted counts, deployed counts, workload, precision, dollar recall | 70 of 70 on every measure |
| slack zero | 70 of 70 |
| window actually used | 20,000 in every arm, i.e. the window truncated every admitted pool |

The last row is what makes this a real test rather than a vacuous one. Every arm's
admitted set exceeded 20,000 rules, so the window discarded rules in all 70 cases, and
the results were still identical, because the fill finished inside it. Had the pools
been smaller than the window, the check would have proved nothing.

The cost difference on that pool: Massachusetts took 77 minutes to evaluate unpruned
and about 1 minute pruned. Per state, flags are now built once over roughly 37,000
pooled rules plus 20,000 baseline rules, instead of fourteen passes (seven arms, train
and test) over 180,000 to 220,000.

**What is still not established.** Both runs sample the same era and the same
configuration. A window that suffices here need not suffice for a different budget, a
larger buffer multiple, or a pool whose top-ranked rules are much narrower, which is why
the slack certificate is evaluated at run time and a positive value triggers an
unpruned re-run rather than a warning that can be ignored.

*Artifacts: `research/methods/anyerror_blended_holdout_2024/certified_fill_check.csv` (98 rows:
pool size, window, core and buffer counts, slack, and whether the rebuild matched the
shipped list). Regenerating script: `research/methods/certified_fill_check_v2.R` (runner:
`shared/runners/run_certified_fill_check.R`), about 15 minutes, no mining. The research-pool
comparison is `research/methods/crossfit_ranking_v2.R` run before and after the change; the
unpruned figures come from the 2026-08-03 overnight log.*

### Addendum (2026-08-05): the certificate over the completed cross-fit study

The full cross-fitted ranking run finished 2026-08-05 at 00:31 and gives the strongest
version of this check so far, because the window bound in every single case rather than
in some of them.

All **252 rows** (18 states, 7 arms, 2 budgets) came back with **slack zero**, and all
252 had their pool truncated by the window: the median admitted pool was **182,964
rules** against a 20,000-rule window, and the largest was 228,403. So there is no row
where the window happened to be larger than the pool and the certificate was trivially
satisfied. Pruning was real in 252 of 252 and provably exact in 252 of 252.

That answers the question left open when the window was chosen: no state needed more
than 20,000 rules, and we know it rather than assume it. The baseline arm, which reads
the shipped full-data vocabulary, ran on pools with a median of 54,260 rules and a
maximum of 59,477, also fully truncated and also slack zero.

*Artifacts: `research/methods/state_similarity_v2/crossfit_ranking_train2223_test24/crossfit_ranking.csv`
(252 rows, `slack` column). Regenerating script: `research/methods/crossfit_ranking_v2.R` via
`shared/runners/run_crossfit_ranking.R`, about 2.5 hours when the national mines are cached.*

*Artifacts: `research/methods/anyerror_blended_holdout_2024/fill_scan_depth.csv` (one row per
state and budget: pool size, rules delivered, rank reached for core and for core plus
buffer, rule width). Regenerating script: `research/methods/fill_scan_depth_v2.R`, which reads
the delivered lists and the pool caches, evaluates no rules and runs in about a minute.
The timing figures come from `crossfit_ranking.log`.*

## 28. Rules that key on a benefit-reconstruction artifact near the maximum benefit (2026-08-04)

> **Takeaway: about the data.** Our reconstruction puts 96.06% of truly-at-max
> households on `rawben_rel_max` exactly 1, but 2.39% land just below it in [0.987, 1).
> A rule whose clauses confine the ratio to just below 1 therefore selects a
> reconstruction artifact, and in a state file where those households sit at exactly 1
> it would flag far fewer cases. The exposure is real and narrow: 1,134 of 19,316
> delivered rule instances (5.9%) draw at least half their flags from those
> mis-recreated households, and they account for a median 6.3% of the cases a state's
> 5% list actually delivers (16.3% at the worst state). Reading exposure off the rule
> text badly overstates it: 7,748 instances bound the ratio below 1, but 1,940 of the
> 2,028 distinct exposed rules take only 1.35% of their flags from artifact rows.

Raised as issue #1 on the Alabama 5% list. This entry is the diagnostic
half only. It changes no feature definition and no rule.

### What the ratio does in our frame

`rawben_rel_max` is the reconstructed benefit over the maximum benefit for the
household size. Measured on the FY2022-24 modelling frame, 118,263 rows, the same
frame the mining runs report:

| quantity | value |
|---|---|
| rows with `rawben_rel_max` exactly 1 | 37.02% |
| rows truly at max (`rawben == benmax`) | 37.37% |
| rows truly at max but with ratio below 1 ("artifact rows") | 1,724 (1.46% of rows) |
| of truly-at-max households, share landing on exactly 1 | 96.06% |
| of truly-at-max households, share landing in [0.987, 1) | 2.39% |
| of truly-at-max households, share with `unc_rawben_rel_max > 1` | 95.72% |

The last row is a second, separate mechanism. Because 95.72% of truly-at-max
households have an uncapped ratio above 1, a clause such as
`unc_rawben_rel_max <= 0.997` also excludes at-max households rather than selecting
them.

### How the rules were classified

Rules are conjunctions of numeric comparisons, so the clauses on one feature imply an
interval. Terms, defined once:

- **excludes exact-1**: the implied interval for `rawben_rel_max` is bounded strictly
  below 1, so the rule can never flag a household whose ratio is exactly 1.
- **band-confined**: excludes exact-1 and the implied lower bound is at least 0.987, so
  among at-max households the rule can only ever match artifact rows.
- **unc-capped**: `unc_rawben_rel_max` bounded above by something below 1.
- **artifact-dependent**: measured rather than read off the rule text. At least half of
  what the rule flags in the frame is an artifact row.

### Exposure across the 98 delivered lists

19,316 rule instances, 2,028 distinct stratum-and-rule pairs once repeats across states
and budgets are removed.

| class | rule instances | share |
|---|---|---|
| mention `rel_max` at all | 15,398 | 79.7% |
| exclude exact-1 | 7,748 | 40.1% |
| unc-capped | 3,155 | 16.3% |
| band-confined | 625 | 3.2% |
| artifact-dependent (measured) | 1,134 | 5.9% |

The text-based and measured classes disagree, which is the reason to measure. Of the
2,028 distinct exposed rules, 1,940 draw only 1.35% of their flags from artifact rows;
they bound the ratio below 1 somewhere far from the band and are not touching this.
The concentration is in **88 distinct rules** that draw **76.7% of their flags (17,765
of 23,160) from artifact rows**. All 625 band-confined instances fall in that group.

Those 88 are not weak rules. On the frame they run at precision 0.3612 (8,366 errors on
23,160 flags), against 0.2339 for the other 1,940 exposed rules. They earned their rank
on flags that a state's own file may not contain.

### What reaches a delivered list

`n_new_at_rank` is the marginal new cases a rule contributed at its rank in the walk, so
summing it over a list partitions the list's cases (unlike per-rule flag counts, which
double-count cases that trip several rules).

| budget | median share of delivered cases from artifact-dependent rules | 90th pct | max |
|---|---|---|---|
| 5% | 6.3% | 11.0% | 16.3% (Massachusetts) |
| 10% | 4.1% | 8.2% | 9.0% (Massachusetts) |

Most exposed at 5%: Massachusetts 16.3%, Vermont 14.7%, Pennsylvania 14.3%, Rhode
Island 13.0%, Michigan 11.4%. Of the 1,134 artifact-dependent instances, 724 sit in the
core and 410 in the buffer.

This is an upper bound on the damage, not an estimate of it. It is the share of
delivered cases contributed by rules that mostly flag artifact rows. Whether those
cases disappear in a state's own file depends on that state's reconstruction, which
this repo cannot observe.

### The three rules from the issue

Frame counts are FY2022-24 within the rule's own household-size stratum.

| rule (abbreviated) | stratum | list rows | frame flags | errors | artifact rows | share artifact |
|---|---|---|---|---|---|---|
| `elderly_disabled_i > 0.5 & rawben_rel_max > 0.993 & total_deductions_by_hh_size > 348 & unc_rawben_rel_max <= 0.997` | 2-3 | 28 | 54 | 35 | 45 | 83% |
| `rawben_rel_max >= 0.987 & < 0.997 & shelter_expenses_by_hh_size >= 850 & utilities < 576` | 1 | 67 | 353 | 165 | 277 | 78% |
| `rawben_rel_max >= 0.987 & < 0.991 & total_deductions_by_hh_size >= 276 & utilities < 578` | 1 | 63 | 382 | 177 | 341 | 89% |

The first is the `unc_` mechanism: it puts no upper bound on `rawben_rel_max` at all, so
a text scan for a bound below 1 misses it. The other two are band-confined.

### What is not settled

Whether an `at_max_benefit` feature repairs this is untested. Adding a feature changes
the mining vocabulary and requires a full re-mine. Whether smoothing
`unc_rawben_rel_max` to exactly 1 is the right fix is also open, and it would be a
change to the reconstruction rather than to the pipeline.

*Artifacts: `research/methods/at_max_benefit_diagnostic/` (README.md with the full tables,
`rule_classification.csv` for all 19,316 instances, `affected_rule_eval.csv` for the
2,028 distinct exposed rules, `delivered_footprint.csv` per state and budget,
`ben_examples.csv`, `summary.json`). Regenerated by
`python shared/runners/run_at_max_benefit_diagnostic.py`.*

## 29. Characterizing what each delivered rule finds, so a state can choose its own rules (2026-08-04)

> **Takeaway: about the data.** Each delivered rule can be described by what its errors
> are about and how they happened, well enough for a state to judge which rules suit what
> it can catch and fix. The description carries real spread: across 543 rules sorted into
> 7 element groups, a rule's earned-income share runs from 0.03 at the 10th percentile to
> 0.43 at the 90th, against a national mix of 0.33. Fields saying WHAT the error is about
> differ across halves of the country by no more than sampling alone would produce
> (earned income: gap 0.034 against a 0.032 floor). Fields saying WHO was coded as the
> cause, WHEN it arose and HOW it surfaced differ by 1.23 to 1.35 times what sampling
> explains, so a national figure on those three is indicative rather than exact for any
> one state.

**How to read the numbers below.** Three terms, used throughout.

- **Reliability** is the share of the spread across rules that is real difference between
  rules rather than sampling error. 0 means the apparent differences between rules are
  entirely noise; 1 means they are entirely real. It answers "does this number describe
  THIS rule?"
- **Split-half over states** takes the 49 states, splits them at random into two halves,
  computes the same rule's share on each half, and records the absolute gap. Repeated
  over 40 random splits. It answers "would a different set of states have told the same
  story?"
- The **sampling floor** is the gap you would expect from that same split if the rule's
  true share were *identical* in both halves and only sampling differed. It is not zero:
  at these counts, two draws from the same distribution differ by a few points. Formally
  the expected absolute difference of two binomial estimates.

The **ratio** of the observed gap to the floor is what carries meaning. A ratio near 1
means the field differs across halves of the country by exactly what noise predicts, so
there is nothing to explain. Above 1 means there is genuine variation between states on
top of noise. Below 1 is also noise, arriving slightly under expectation.

The point is not to label a rule for its own sake. A state deciding whether a rule is
worth using as a flagging criterion needs to know what it tends to surface, so it can
weigh that against what it can actually catch and fix. So this produces descriptive
fields and stops. It assigns no rule to a category, and it reports no conjunctions such
as "agency-caused AND resolvable at the desk"; combining fields is the state's
judgement. Every share ships with a Wilson interval, because a share on 20 variances and
a share on 400 are different objects.

**What we tried first, and why it was dropped.** Issue #2 asked for the modal
`ELEMENT1` next to each rule plus the share of that rule's errors carrying it, so we
built exactly that before building the sheet described here. Three things came out of it,
and only the third is a reason to drop the mode.

It was **not unstable across years**, which is worth stating plainly because it is the
opposite of what a summary of this history might suggest: a rule's modal element agreed
between FY2022-23 and FY2024 for 463 of 529 rules, 87.5% against 41.6% chance agreement.

It was **uninformative**. The modal element accounted for a median 34.9% of what a rule
caught on FY2024 and 32.7% on FY2022-23, only 9.6% of rules had a modal element above
half their errors, and 320 of the 529 rules carried the same one, wages and salaries. A
state told "this rule finds wages and salaries errors" would have been right about a
third of the time, and would have read the same sentence against three rules in five.

And a mode is a **fragile way to summarise a flat distribution**. Measured on the coarser
7-group scale used here, which is the most favourable case for it, the top group flips
between two random halves of the 49 states in **11.2% of 19,061 comparisons**, because
the top group leads the runner-up by a median of only 0.179 and by under 0.10 for 22.7%
of rules. The underlying shares are stable at the sampling floor over the same splits;
it is the act of collapsing them to a winner that is not.

So the mode is not reported. The full set of group shares with intervals carries the same
information without the knife edge, and a state that wants a headline can read the top
line of `element_groups_to_75`. The earlier framing also judged that label against
pass-or-fail criteria rather than characterizing the rule, and scored concentration
against 49 raw element codes rather than the groups a state reasons about.

**What the fields say.** Across 543 rules, median 203 variances and 126 error cases
each pooled over FY2022-24:

| field | median share | reliability | split-half over states | sampling floor | ratio |
|---|---|---|---|---|---|
| earned income | 0.330 | 0.94 | 0.034 | 0.032 | 1.06 |
| unearned income | 0.188 | 0.94 | 0.030 | 0.031 | 0.96 |
| shelter deduction | 0.182 | 0.92 | 0.030 | 0.038 | 0.79 |
| wrong amount, known item | 0.298 | 0.75 | 0.041 | 0.039 | 1.04 |
| wrong include/exclude decision | 0.287 | 0.93 | 0.039 | 0.046 | 0.86 |
| arose at certification | 0.604 | 0.85 | 0.057 | 0.046 | 1.23 |
| coded agency-caused | 0.566 | 0.72 | 0.062 | 0.047 | 1.32 |
| surfaced from the case record | 0.409 | 0.75 | 0.061 | 0.045 | 1.35 |

Reliability is the share of the spread across rules that is real between-rule difference
rather than sampling error. The split-half test computes each rule on two random halves
of the 49 states and compares the observed difference to what sampling alone would give.

**Why states, not years, are the primary test.** The temporal axis gives one comparison;
splitting states gives as many draws as you care to take. It also turned out to be the
only clean one. Two nature groups drift far above their sampling floor between eras
(wrong-amount 3.60x, wrong-include/exclude 1.68x) because **nature codes 56, 57, 33 and
58 are 0.00% of variances in FY2022 and FY2023 and appear only in FY2024**. Deduction
errors formerly coded 52 or 53 are now split into 56 and 57, moving wrong-amount from
14.3% to 23.3% and pulling wrong-include/exclude from 21.6% to 17.3%. The same two
fields score 1.04 and 0.86 on the state split-half, so they are stable; the era test was
measuring a codebook revision.

**Two things we learned about using these data.** The FY2024 technical documentation, in
`additional_data/`, defines every code the FY2023 one leaves undefined. `AGENCY` 26 is
not a fault code but "change was not required to be reported by the client or acted upon
by the State", and on error-case variances it is 1.4%, not the 27.3% an earlier note
reported from a population that included sub-threshold variances on non-error cases.
Coverage on error-case variances is near total: NATURE 1.000, AGENCY 1.000, DISCOV
0.992, TIMEPER 0.990, no state below 0.938. The cause split is agency 54.7% to client
41.9%.


### Design

543 distinct stratum-and-rule pairs, from 2,390 deployed instances across the 98
delivered lists. The flagged set is the refill walk against the FY2024 caseload, and all
98 state-and-budget combinations reproduce holdout_metrics.json on rules deployed, rules
available, cases flagged, errors and precision; the script asserts this and stops on
drift. Characterization is computed on the NATIONAL pool. Per-state characterization
does not work: at the 10% budget the median deployed (rule, state) pair flags 3 cases
and the 25th percentile is 1, and the median rule is deployed by exactly one state.

Code definitions come from `additional_data/FY-2024-Tech-Doc.pdf` and the element and
nature nesting in `additional_data/FNS380-1WithInstructions.pdf`. Element groups follow
the munging script's own reconstruction groups (lines 603-627), so the characterization
and the modelling frame agree on what an earned-income error is; 321 sits with earned
income. Nature groups are element-independent: FNS-380-1 nests natures under elements
only to say which are permitted where, and a nature code carries the same meaning
wherever it appears, verified across every element page. Every variance maps to a nature
group; there is no residual.

### The bound that shaped the design

For a rule truly at 50% with 200 train and 100 test error cases, the standard error on
the difference is 0.061, so a 95% band of plus or minus 0.120 and a median absolute
difference of 0.041 arise with nothing having changed. 179 of 543 rules reach that
support; the median rule has 84 and 45, giving a plus or minus 0.181 band. Detecting a
true 10-point drift at 80% power needs about 588 train and 294 test cases, which only 38
of 543 rules reach. Per-rule stability verdicts are therefore unavailable for most rules,
which is why the fields ship with intervals and the evidence is reported at field level.

### Full field table

| field | median share | 10th-90th | reliability | split-half obs | floor | ratio |
|---|---|---|---|---|---|---|
| earned income | 0.330 | 0.034-0.425 | 0.94 | 0.034 | 0.032 | 1.06 |
| unearned income | 0.188 | 0.088-0.379 | 0.94 | 0.030 | 0.031 | 0.96 |
| shelter deduction | 0.182 | 0.128-0.332 | 0.92 | 0.030 | 0.038 | 0.79 |
| utility allowance | 0.050 | 0.017-0.131 | 0.90 | 0.018 | 0.019 | 0.92 |
| medical deduction | 0.013 | 0.000-0.304 | 0.98 | 0.008 | 0.012 | 0.73 |
| dep care or child support deduction | 0.043 | 0.000-0.140 | 0.92 | 0.013 | 0.014 | 0.97 |
| wrong amount, known item | 0.298 | 0.164-0.352 | 0.75 | 0.041 | 0.039 | 1.04 |
| wrong include/exclude decision | 0.287 | 0.207-0.584 | 0.93 | 0.039 | 0.046 | 0.86 |
| unreported source of income | 0.104 | 0.039-0.153 | 0.70 | 0.026 | 0.025 | 1.05 |
| household composition | 0.059 | 0.000-0.102 | 0.79 | 0.012 | 0.016 | 0.79 |
| change in circumstances | 0.078 | 0.026-0.120 | 0.63 | 0.025 | 0.023 | 1.11 |
| arose at certification | 0.604 | 0.418-0.680 | 0.85 | 0.057 | 0.046 | 1.23 |
| arose after certification | 0.298 | 0.208-0.480 | 0.88 | 0.058 | 0.044 | 1.33 |
| coded agency-caused | 0.566 | 0.471-0.676 | 0.72 | 0.062 | 0.047 | 1.32 |
| coded client-caused | 0.395 | 0.277-0.493 | 0.75 | 0.061 | 0.047 | 1.30 |
| surfaced from the case record | 0.409 | 0.292-0.510 | 0.75 | 0.061 | 0.045 | 1.35 |
| overissuance, of directional error cases | 0.746 | 0.606-0.999 | 0.95 | | |
| error_status is other_error | 0.269 | 0.077-0.454 | 0.90 | | | |

Split-half uses 40 random halves of the 49 states, requiring 20 variances on each side.

### Era drift against the same floor

| field | median abs difference | sampling floor | ratio |
|---|---|---|---|
| wrong amount, known item | 0.138 | 0.038 | 3.60 |
| wrong include/exclude decision | 0.070 | 0.042 | 1.68 |
| arose after certification | 0.053 | 0.041 | 1.28 |
| unearned income | 0.036 | 0.031 | 1.16 |
| arose at certification | 0.051 | 0.044 | 1.15 |
| surfaced from the case record | 0.047 | 0.043 | 1.10 |
| coded client-caused | 0.045 | 0.045 | 1.00 |
| unreported source of income | 0.023 | 0.024 | 0.98 |
| earned income | 0.029 | 0.033 | 0.90 |
| coded agency-caused | 0.041 | 0.045 | 0.91 |
| overissuance, of directional error cases | 0.032 | 0.033 | 0.96 |
| error_status is other_error | 0.016 | 0.036 | 0.44 |
| change in circumstances | 0.021 | 0.023 | 0.89 |
| dep care or child support deduction | 0.012 | 0.014 | 0.89 |
| utility allowance | 0.015 | 0.019 | 0.80 |
| medical deduction | 0.009 | 0.011 | 0.79 |
| shelter deduction | 0.028 | 0.037 | 0.77 |
| household composition | 0.011 | 0.015 | 0.75 |

Nature shares by fiscal year, showing the codebook revision: nature 56 runs 0.00%,
0.00%, 6.78% across FY2022, FY2023 and FY2024, and nature 57 runs 0.00%, 0.00%, 3.45%.
Codes 33 and 58 behave the same way.

### Mutual information against a permutation null

Normalized mutual information (NMI) runs 0 when knowing the rule tells you nothing about
the error's group to 1 when it tells you everything. The permutation null is what NMI
would be if rule and group were unrelated: the group labels are shuffled across variances
and the statistic recomputed, 60 times.

| pairing | groups | NMI observed | NMI under the null | distance above null |
|---|---|---|---|---|
| rule and element group | 7 | 0.0435 | 0.0020 | 985 sd |
| rule and nature group | 10 | 0.0159 | 0.0096 | 233 sd |

Those two columns answer different questions and only one of them is about size. The
distance above the null says the association is not chance, and it is enormous only
because the null is tight: there are 259,958 (rule, variance) pairs behind it, so
detecting a small association is easy. **The sd distance is not an effect size.** The
effect size is NMI, which at 0.0435 on a 0-to-1 scale says a rule shifts the mix of
error types well short of determining it.

The usable magnitude is the spread across rules, not either statistic: a rule's
earned-income share runs 0.03 to 0.43 between the 10th and 90th percentiles, and 0.00 to
0.70 end to end, against a national mix of 0.33. That range is what a state acts on.

A case trips several rules, so the units are (rule, variance) pairs rather than a
partition; the null has the same structure, so the comparison holds.

### A rule's profile is only as distinctive as the rule is narrow

The characterization is least useful exactly where a state's list leans hardest.
Measuring each rule's element mix against the national mix as a total variation
distance, where 0 means identical:

| rule support | rules | median distance from the national mix |
|---|---|---|
| under 50 error cases | 125 | 0.264 |
| 50 to 200 | 189 | 0.235 |
| 200 to 1,000 | 194 | 0.115 |
| over 1,000 | 35 | 0.057 |

Support and distance correlate -0.446. This is structural rather than a defect: a rule
flagging 2,000 error cases covers a large slice of the caseload, so its error mix has to
approach the caseload's. The three highest-support rules in the sheet read almost
identically, at earned income 0.33, 0.35 and 0.34 with shelter deduction 0.23, 0.21 and
0.23.

So the rules whose profile actually distinguishes them are the narrow ones, which are
also the ones with the widest intervals. That is the concrete form of the mutual
information result above: the columns should be read next to `n_error_cases`. A state
should not expect the high-volume core of its list to differentiate on these fields, and
should treat a distinctive-looking narrow rule with the caution its interval implies.

### Caveats

Per-rule counts double-count cases that trip several rules and are not a partition of
the flagged total.

Direction (over versus under) is case-level and comes from the frame's `status` field
(2 overissuance, 3 underissuance), which is populated for every one of the 13,288 FY2022-24
error cases. It does NOT come from `E_FINDG`, which is populated for 57% of variances and
which three states do not report at all, and it does not come from `error_status`. An
earlier version of this section used `error_status` and put its `other_error` category in
the denominator, which was wrong twice over: `other_error` is a residual error TYPE that
carries both directions (3,830 overissuance and 2,209 underissuance cases), so the
resulting field correlated -0.90 with how little other_error a rule caught and only 0.21
with the actual direction split. It read 0.437 at the median where the directional split
reads 0.746. The other_error share is now reported as its own field. VERIF is excluded from every construct: it
records the evidence a QC reviewer needed to substantiate a finding after the fact,
which is QC's evidentiary burden rather than what a caseworker could resolve from the
file.

*Artifacts: [`research/methods/rule_error_profiles/`](https://github.com/giannella/snap_qc/tree/main/research/methods/rule_error_profiles) (README.md with the full tables,
`rule_characterization.csv` as the shippable sheet, `rule_profiles.csv` per era,
`deployed_rules.csv`, `stage1_checks.csv`, `characterization.md`). Regenerated by
`python shared/runners/run_rule_error_profiles.py`.*

## 30. Out-of-fold ordering does not reproduce at deliverable scale, and how much the mining draw decides (2026-08-05)

> **Takeaway: about our pipeline.** Ranking the national pool by a bound computed on
> data the rules were not mined from does not beat ranking by the self-scored bound
> once the result is measured as delivered precision on an unseen year. The
> pre-registered bar was a +0.010 within-state median at the 5% review budget; the
> result was **-0.0044** across 49 states, and +0.0000 at the 10% budget, under both
> admission variants. Section 22's +1.6pp does not carry into the deliverable. What
> the same run does show is how much rides on the mining draw: two partitions'
> top-100 rules share **3.2%** of their signatures, yet the **5% budget lists** they
> produce catch **38.2%** of the same errors, twelve times the rule-level agreement
> and six times chance. Most of the rule churn is cosmetic. The remainder is not:
> only **one error in ten** is caught by all five partitions. Section 31, run later
> the same day, bounds the decomposition: under seed variation alone the same
> 5%-budget overlap is 0.531, though on mines of double the data (full FY2022-23
> against the halves here), which itself stabilizes lists. So the seed lottery in a
> single mine accounts for much of the churn seen here, with the data half and the
> data volume sharing the remainder in a split this pair of studies cannot separate.

Pre-registered in `research/methods/preregistration_national_only_xfit_2026-08-05.md` before
any result existed, including both bars and the decision rules.

### Why national-only

The 2026-08-04 study cross-fitted the national pool and every state's own pool at
once, which halved state pools to 48-140 errors and destroyed them; it is recorded
as an invalid design rather than a refuted idea. The obvious repair, cross-fitting
only the national pool, turns out not to be available either. Measured on the cached
mines at the top 1% of the national ranking (mean of self-scored minus out-of-fold
bound over the top 1% ranked by the self-scored bound), the self-scored Wilson bound
overstates the out-of-fold bound by **+0.106 for national rules**; the same
overstatement was recorded as larger still for state pools (+0.123) at the time,
but that computation was not preserved as an artifact and a post-hoc re-derivation
did not reproduce it exactly, so read the state-side figure as direction only.
Either way, blending a cross-fitted national pool with self-scored state pools on
one sorted scale would systematically promote state rules. The state pool is
therefore dropped, which section 14 already supports: the plain national list is
the best default a state can deploy.

### The ordering result

Five cached partitions of FY2022-23, each mining on 38,901 rows carrying ~4,242
errors and scoring on the complementary 38,905. Both arms read the same vocabulary;
only the ranking statistic differs. Evaluated by filling each of 49 states' training
caseloads to the review budget, freezing, and walking against that state's FY2024
cases.

| out-of-fold minus self-scored | 5% budget | 10% budget |
|---|---|---|
| per state the mean over 5 partitions, median across 49 states, common admission | -0.0044 | +0.0000 |
| states better / worse (ties from the 4-decimal precision column) | 18 / 28 (3 tied) | 23 / 24 (2 tied) |
| across all 245 state-partition pairs | 95 better / 118 worse (32 tied) | 111 / 106 (28 tied) |
| own-admission variant | -0.0053 | -0.0021 |

The aggregation is stated exactly because the two natural readings differ: taking
the MEDIAN over partitions within each state instead of the mean gives -0.0213 at
the 5% budget. Both readings fail the pre-registered +0.010 bar.

Self-scored admission passes about 11% more rules than out-of-fold admission
(mean over the five partitions 41,443 against 37,335, own-admission variant),
which is the same inflation appearing one stage earlier.

### How much the mining draw decides

The rules barely agree across partitions. Ranked by the out-of-fold bound, two
partitions' top 100 share a pairwise Jaccard of **0.032** by signature, with **zero**
signatures common to all five. By exact rule text the Jaccard is 0.000 to 0.006.
That is not a property of out-of-fold scoring; ranking by the self-scored bound
gives 0.066. It also sits against 72.9% of signatures being common to all five
partitions across the pool as a whole, so the pool is stable in composition while
its top is not.

The delivered lists agree far more than their rules do:

| | 5% budget | 10% budget |
|---|---|---|
| Jaccard, cases flagged | 0.325 | 0.435 |
| Jaccard, errors caught | 0.382 | 0.497 |
| chance baseline for errors | 0.063 | 0.126 |
| errors caught by all five partitions | 10.6% | 22.3% |

Ten states, both budgets, out-of-fold arm. The walk fills to the same capacity each
time, so the sets are near-equal in size and the comparison is of composition. One
machinery note for anyone comparing across studies: admission in these arms is BH
within stratum, where the shipped delivery builder pools BH across strata with
per-rule stratum base rates. Section 31 matches the builder, so its contrast with
this table carries that small admission difference on top of the intended one.

Two readings, both supported. Agreement at the case level is twelve times agreement
at the rule level, so most of the rule churn is different descriptions of the same
work. And two partitions still share under 40% of the errors they catch, with one
error in ten common to all five, so the lists are not interchangeable either.

The pre-registered bar did not resolve this: above 0.5 was to mean stable, below 0.3
was to mean the draw changes which errors a state finds, and the result landed
between them at both budgets. Section 31 then supplied most of the missing
decomposition. Under seed variation alone, with the shipped recipe on the full
77,806 rows (double the 38,901 each partition mined on, a difference that itself
stabilizes lists), the same ten-state readout gives 0.531 and 0.666, and coverage
converges to near-identity by depth 20,000 of the ranking (pairwise 0.959 to 0.965,
every seed's pool covering all 4,803 test errors). The summary of both studies
together: the reachable error set is stable, budget-depth lists are not, and the
instability is a property of ordering under any single draw, seed or data half
alike, not of what the mining can reach. How the residual gap (0.531 against 0.382)
splits between the data half and the doubled mining data is not separable from this
pair of studies.

### Scope, and what this does not say

Every figure here comes from mining on half the data. The shipped pipeline mines on
all of it, so this particular source of variation does not exist in the delivered
lists. What those lists do have is ensemble seed variation, which was untested when
this section was drafted; the pre-registration claimed a low overlap here would be a
finding about the currently shipped pipeline, and that claim reached too far and was
withdrawn. Section 31 then measured the shipped pipeline directly, seed varying and
nothing else, and found budget-list overlap of 0.531 at the 5% budget: the
withdrawn claim's conclusion was approximately right, but it needed its own
experiment rather than an extrapolation from half-data mining.

Delivered precision moved with the partition by a median standard deviation of
0.0443 at the 5% budget. Read that with the measurement in mind: a median state has
872 FY2024 cases, so a 5% budget flags about 44, and precision on 44 cases carries a
binomial standard error of 0.068 by itself. The partitions vary less than
independent draws would, which is the case-overlap result seen from another angle.

### Decision

The pre-registered rule fires: section 22 does not generalise to the deliverable, so
the line is dropped, K-fold cross-fitting is not warranted, and the blended version
stays shelved. No pipeline change.


### Verification notes and artifacts

Every number above was re-derived from the artifacts on 2026-08-05 before this
section was recorded. Notes a reader needs to reproduce them:

- The ordering table reads `research/methods/national_only_xfit/national_only_xfit.csv`
  (49 states x 5 partitions x 2 budgets x 2 admission variants; written by
  `research/methods/national_only_xfit_v2.R`, runner `shared/runners/run_national_only_xfit.R`).
  Its `precision` column is rounded to 4 decimals, so within-state mean
  differences carry float residue; the better/worse counts treat |diff| under
  1e-12 as ties. Under common admission both arms share `n_admitted` by
  construction; the 41,443 vs 37,335 admission contrast comes from the
  own-admission rows.
- The case-overlap table reads
  `research/methods/national_only_xfit/partition_case_overlap.csv` (10 states; written
  by `research/methods/partition_case_overlap_v2.R`). The chance baseline is f/(2-f)
  with f the median errors-caught share per state; it reproduces as
  0.0630 / 0.1261.
- The signature numbers are logged in
  `research/methods/national_only_xfit/partition_signature_overlap.txt` (regenerated
  2026-08-05 by `research/methods/partition_signature_overlap_v2.R` against the cached
  mines). "Zero signatures common to all five" holds for the out-of-fold
  ranking's top 100; the self-scored top 100 has one. The whole-pool 72.9%
  figure is 486,799 of 667,714 signatures present in all five partitions,
  from the cached mines.
- The +0.106 top-1% overstatement is the mean of (self-scored minus
  out-of-fold bound) over the top 1% of out-of-fold-admitted national rules
  ranked by the self-scored bound, re-derived from the cached mines. The
  +0.123 state-pool companion was recorded during the study but its
  computation was not preserved and did not re-derive; it is reported as
  direction only. 8 of the 90 cached state mines have zero rules passing
  self-scored admission at all, consistent with the halved-pool collapse.
- All rows carry `slack` = 0 with `n_scanned` = 20,000, the section 27
  capacity certificate.
- Cached mines: `research/methods/state_similarity_v2/crossfit_ranking_train2223_test24/mines`
  (gitignored; regenerated by `research/methods/crossfit_ranking_v2.R`).

## 31. Seed stability: the deep pool covers the same errors; the top of the ranking does not (2026-08-05)

> **Takeaway: about our pipeline (pre-registered, bar cleared decisively).**
> Re-mining the national pool with different random seeds changes the rule
> text a lot and the errors reached almost not at all, once you go deep
> enough. By depth 20,000 of the ranking, two seeds' rules cover 96% the
> same FY2024 error cases (pairwise Jaccard 0.959 to 0.965 against a 0.705
> chance baseline at that reach), and every seed's full admitted pool covers
> ALL 4,803 test errors, so nothing in coverage is left on the table by
> mining once.
> At the depths a review budget actually deploys, the seed matters more:
> two seeds' 5% budget lists catch only about half the same errors (median
> 0.531). The pre-registered conclusion follows: the instability in our
> lists is an ORDERING phenomenon, not a vocabulary one, which opens the
> preference-ordering line of work (letting a state promote rules by what
> it can catch and fix, using the section 29 characterization fields)
> without fear of losing reach.

**Design** (pre-registered before any number existed, approved same day).
Three seeds, one component varying: seed A is the cached full-data mine
(seed 117), B (20260805) and C (31415) fresh mines, all on the full FY2022-23
frame (77,806 rows, 8,485 errors; no split), any-error frame, shipped
admission (pooled BH at FDR 10% + n >= 30) and ordering (99% Wilson LCB),
national pool only. Evaluated as FY2024 error-case coverage (4,803 errors,
40,457 rows, 49 states) at depths K = 100 / 200 / 1,000 / 20,000 / full.
The seed-A determinism anchor passed both parts (recomputed n/k identical to
the era cache for all 144,533 rules; 50,697 admitted, matching the era
artifact), so the machinery reproduces the shipped scoring exactly.

**Scale stability.** Raw pools: 144,533 / 144,933 / 144,488 rules. Admitted:
50,697 / 51,503 / 51,372 (within 1.6%).

**The primary result.** Median pairwise Jaccard of covered FY2024 error-case
sets, with the chance baseline at matched reach in parentheses:

| K | case Jaccard (chance) | signature Jaccard | all-3-seed intersection / union |
|---|---|---|---|
| 100 | 0.656 (0.029) | 0.150 | 0.549 |
| 200 | 0.698 (0.040) | 0.186 | 0.580 |
| 1,000 | 0.658 (0.127) | 0.240 | 0.541 |
| 20,000 | 0.961 (0.705) | 0.354 | 0.943 |
| full | 1.000 (1.000) | 0.399 | 1.000 |

The pre-registered bar (>= 0.80 at K = 20,000 for the ordering fork) was
cleared by every pair individually (0.9593, 0.9608, 0.9649), not just the
median. Dollar-weighted coverage tracks the case numbers everywhere (0.9665
to 0.9698 at K = 20,000). The pre-registered expectation (ordering fork) was
written down in advance and confirmed.

**Full pools saturate; one mine suffices for reach.** Every seed's full
admitted pool covers all 4,803 of 4,803 FY2024 errors, and the
union-accumulation curve is degenerate: seed A alone reaches 4,803, so seeds
B and C add zero new errors.

**Where the seed does matter: the top of the list.** From K = 100 to 1,000
the pairwise overlap plateaus at 0.65 to 0.70 (first crossing of 0.70 at
rank 63, but the curve is not monotone; it dips back to 0.658 at K = 1,000).
On the ten section 30 states, the budget readout gives median pairwise
errors-caught Jaccard of **0.531 at the 5% budget and 0.666 at 10%** (chance
0.057 / 0.126), with wide state spread (Texas 0.889, New Jersey 0.200 at 5%;
per-state counts are small, 3 to 32 errors caught, so individual state
numbers are noisy). Plainly: the shipped pipeline mines once with one
arbitrary seed, and a different draw would deliver a 5% list catching only
about half the same errors, while drawing from the same deep reservoir.
States should hear the constructive version: many near-equivalent orderings
exist, which is exactly what makes preference-based reordering viable.

**Text churn is not work churn, now shown at seed level.** Rule-signature
overlap stays low everywhere (0.15 at K = 100, 0.354 at K = 20,000) while
case-level agreement reaches 0.96: different seeds describe largely the same
underlying errors with largely different rules. Section 30 found this for
half-data partitions; it holds under seed variation alone.

**Contrast with section 30's partitions (data + seed vs seed alone).**
Errors-caught Jaccard on the same ten states: 0.531 vs 0.382 at 5%, 0.666
vs 0.497 at 10%. Seed variation alone accounts for much of the partition
study's churn. Three differences ride on the contrast, so read it as an
approximate decomposition, not an exact one: this study's mines use the full
77,806 rows against the partitions' 38,901 each, and the doubled data itself
stabilizes lists, so part of the gap is volume rather than the data half's
variation being removed; the section 30 scripts ran BH within stratum while
this study matches the shipped pooled-BH recipe (a discrepancy in section
30's machinery, surfaced by this study's pre-launch review); and section
30's numbers embed out-of-fold scoring.

**Incidental observation for section 28.** Two of the three seeds put a
`rel_max`-band rule at the very top of the national ranking (seed A rank 1:
`unc_rawben_rel_max` in (0.891, 0.991]; seed B rank 1: `rawben_rel_max` in
[0.984, 0.992)), independent draws landing in the reconstruction-artifact
band section 28 flagged. Strengthens the case for resolving the
at-max-benefit feature question before the next delivery-list build.

**Caveats.**
- The chance baseline at K = 20,000 is high (0.705) because each seed's
  top-20,000 already reaches about 83% of all errors; the claim is the
  excess over chance (0.961 vs 0.705) plus the all-pairs unanimity, not the
  raw Jaccard alone.
- One era (train FY2022-23, test FY2024), national pools only. State-pool
  seed stability is unmeasured (states' own rules enter blended lists; see
  the prereg's national-only caveat).
- No dedup in this machinery (matches the section 30 comparison and the
  50,697 anchor; differs from the shipped builder), so the depth-K numbers
  describe a redundant ranking and K* is conservative relative to the
  deduped shipped list.
- Whether preference-based reordering PRESERVES PRECISION is untested; this
  study only establishes that deep coverage is seed-stable, which is the
  necessary condition.

**Artifacts.** `research/methods/seed_stability_v2/seed_stability_*.csv` (473d304),
driver `research/methods/seed_stability_v2.R`, runner `shared/runners/run_seed_stability.R`
(f30ac9c), log `seed_stability_run.log` (untracked), caches in
`research/methods/seed_stability_v2/cache/` (gitignored). Review record in commit
f30ac9c's message.

### Run record

Pre-registered in `research/methods/preregistration_seed_stability_2026-08-05.md`
(approved before implementation; both bars, the five-seed extension rule, and
the expected outcome written down in advance). Implemented under the
principal-data-scientist skill and reviewed pre-launch by a fresh
senior-statistician subagent under the routing rule: first verdict REVISE
(checkpoint files were keyed by seed name only, so a config edit could
silently resume another seed's artifacts and misstate provenance); fixed by
keying every checkpoint on the seed value; re-verified in the file; verdict
APPROVE. Run 2026-08-05 20:19 to 22:24 (2h05m against a 3.5h estimate),
detached at high priority, log `seed_stability_run.log` (untracked). The
seed-A determinism anchor passed both parts before any mining time was spent,
and the budget readout produced zero slack warnings (the section 27
certificate held). Every number in this section re-derives from
`research/methods/seed_stability_v2/seed_stability_*.csv`; the run configuration is in
`seed_stability_run_info.csv`. Implementation commit f30ac9c (which carries
the review record), results commit 473d304.

## 32. Marginal precision of delivered rules: the walk's adverse selection is real, about 3 to 4 points, and not recoverable at public scale (2026-08-06)

> **Takeaway: about our pipeline (a measured answer to a fair objection).** The
> delivery walk admits any rule whose flags include at least one not-yet-covered
> case, so a rule can enter on a marginal slice that is mostly false positives.
> Measured on the shipped machinery, the effect is real but modest and already
> inside every number we quote: weighting rules by the cases they actually
> contribute, marginal precision runs 3 to 4 points below the same rules' own
> precision on the held-out year (0.314 against 0.345 at the 5% budget, 0.273
> against 0.310 at 10%). And reordering cannot recover the gap: an oracle that
> peeks at realized outcomes gains +0.175, while the deployable version, ordered
> on training-year marginal precision and scored a year ahead, gains +0.000 at
> the 5% budget and +0.011 at 10%. The median marginal slice is 1 to 2 cases,
> so no marginal statistic has support to stand on at public-data scale; the
> lower-bound walk stays.

The question, raised 2026-08-06: the fill walk is overlap-aware in
selection (a rule enters only if it adds new cases, section 27) but the test is
existence, not quality, so a rule adding one error and many clean cases is
admitted. Does that lower delivered precision, and would a marginal-quality-aware
selection do better at the same budget?

**What was measured.** For every rule on every list, two precisions on the same
caseload: its own (errors among ALL cases it flags there) and its marginal
(errors among only the cases it newly contributed when walked in rank order).
Two bases: the 98 shipped lists on their 2022-24 build caseload (the train
basis), and the 98 bench lists built on FY2022-23 with marginal slices scored on
FY2024 (the holdout basis, the honest one). The machinery reproduced the shipped
artifacts exactly before any new number was read: recomputed new-case counts
matched `n_new_at_rank` at every rank of all 196 lists, and the FY2024 walk
reproduced the committed scorecard for every state and budget.

**The scenario, counted, and the binomial check that right-sizes it.** On the
holdout basis, 54.8% of deployed rules at the 5% budget (57.8% at 10%)
contribute a marginal slice below the state's base error rate, and those slices
carry 38.6% / 39.6% of budget capacity; 54.6% / 57.1% of deployed rules add zero
errors. But the median marginal slice is 1 to 2 cases, and a 2-case slice from a
rule whose true precision is 0.30 comes up empty 49% of the time by chance
alone. Summing that over the actual slice sizes and own-precisions, the expected
zero-error share is 54.1% / 55.2%, almost exactly what is observed. The mass of
empty slices is chance on tiny samples, not evidence of selectively bad
residuals. The genuine adverse selection is the capacity-weighted gap above:
about 3 points at the 5% budget and 4 at 10%.

**Do not read the train basis.** On the build caseload the own-vs-marginal gap
looks like 13 to 15 points in the deep ranks. Train-side own precision is
selection-inflated (rules were admitted and ranked for looking good on exactly
that data, section 1) while marginal slices were never selected on, so the
train-basis gap mostly measures the winner's curse in the own column, not the
residuals. On the train basis the observed zero-error share (0.63 to 0.69) also
exceeds its binomial expectation (0.50 to 0.53); on holdout it does not.

**Reordering does not recover the gap.**

| re-walk, same rules, same capacity | 5% budget | 10% budget |
|---|---|---|
| oracle: ordered by realized marginal precision (peeks at outcomes; upper bound, unachievable) | +0.175 | +0.176 |
| deployable: ordered by FY2022-23 marginal precision, scored on FY2024 | +0.000 | +0.011 |

The oracle's gain is what sorting on the answer key buys when slices are 1 to 2
cases: it is the same arithmetic that turns raw train precision 0.20 into
deployed 0.10 (section 1). The deployable version transfers essentially nothing,
because a 1-or-2-case estimate carries almost no information about next year's
residual quality. And the repo's own support discipline cannot help: the n >= 30
floor (sections 19, 26) cannot be applied to marginal slices without emptying
the list, since the walk's deduplication is precisely what makes slices small.
Marginal-quality-aware ordering at public-data scale fails for lack of anything
estimable to order on, not for lack of trying. A state's internal data
(40k-100k rows) scales slices up roughly 30 to 50x; the question stays open
there only.

**Follow-up idea recorded, not yet tested.** A rule's section 29
characterization profile is computed on its full error set (median 126 error
cases), so profile dissimilarity between rules IS estimable where marginal
precision is not, and could serve as a proxy for complementarity if profile
distance predicts case-level complementarity out of year. Two measured cautions:
profiles converge to the national mix as support grows (sections 29, 6), so the
signal lives in narrow rules; and every ordering intervention tested against the
plain lower bound has lost or failed to transfer (sections 18, 20, 30, and this
section). A pairwise diagnostic on existing artifacts precedes any arm.


### Run record and verification

Script `research/methods/marginal_precision_diagnostic_v2.R` (post-processing only, no
mining; full run 0.9 minutes). Per the routing rule it was written under the
principal-data-scientist framing and reviewed by a fresh senior-statistician
before running; the review's one required fix (the train-basis oracle must vary
only the walk order: same rule set, same capacity as the shipped comparator) was
applied, and the review added the totals assertion and the binomial
expected-zeros benchmark.

Hard assertions, all passed: 98/98 shipped lists reproduced `n_flagged_state`
and `n_new_at_rank` exactly at every rank on the 2022-24 caseload; 98/98 bench
lists reproduced `n_new_at_rank` on the FY2022-23 build caseload AND the
committed FY2024 scorecard (`research/methods/anyerror_blended_holdout_2024/holdout_metrics.json`)
for every state and budget, including the Michigan reference (19 rules, 86
cases, 24 errors, precision 0.2791). The capacity-weighted numbers in the
takeaway are sum(k_new)/sum(n_new) against sum(own_precision x n_new)/sum(n_new)
over holdout-deployed rules (879 rules at the 5% budget, 1,511 at 10%),
re-derived independently from `per_rule_marginal.csv` before recording.

Artifacts, all in `research/methods/marginal_precision_diagnostic/`: `per_rule_marginal.csv`
(21,706 rows: state, budget, basis, rank, role, n_new, k_new, marginal and own
precision, LCB), `adverse_selection_by_decile.csv` and
`adverse_selection_by_state_decile.csv` (medians are zero-inflated because the
median slice is 1-2 cases; read the paired within-rule gap and the
capacity-weighted numbers), `scenario_shares.csv` (the below-base and zero-error
shares with their binomial expectations), `headroom_oracle.csv` (per state:
shipped, oracle, and deployable re-walk), `state_base_rates.csv`. Inputs:
`archive/state_delivery_lists/` (read-only), `research/methods/anyerror_blended_holdout_2024/`
bench lists, `reg_model_data.rds`.

## 33. A fresh-share floor in the delivery walk clears the pre-registered bar; a candidate pending second-era replication (2026-08-06)

> **Takeaway: about our pipeline (pre-registered, one shot, cleared; NOT yet
> shipped).** Requiring each rule on a delivered list to bring at least half
> new cases (fresh share f = new cases / flagged cases >= 0.50 at its turn in
> the walk, on both core and buffer), with skipped slots refilled from deeper
> ranks, raised delivered precision by a median **+0.0118** at the 5% review
> budget across 49 states on the held-out year, against a pre-registered
> +0.010 bar, at reviewer workload identical by construction and a median
> dollar-recall change of exactly 0.0000. It is the first of five
> ordering-or-selection interventions to beat the plain LCB walk (shrinkage
> §18, stricter z §20, out-of-fold §30, and outcome-based marginal reordering
> §32 all lost or failed to transfer). The margin over the bar is thin
> (+0.0018 against a ~0.008 standard error on the median), so the pre-stated
> second-era replication (train FY2017-18, test FY2019, 18 states) is
> mandatory before any shipping decision, which is a project-lead call as a MINOR
> version bump.

**The chain that produced it, in one paragraph.** Section 32 priced the
problem: the walk admits any rule adding at least one new case regardless of
the quality of its marginal slice, costing 3 to 4 points of capacity-weighted
precision, concentrated on the ~43% of capacity where fresh share falls below
0.99, and unrecoverable by outcome-based reordering (marginal slices, median
1-2 cases, support no statistic). A pre-registered six-instrument diagnostic
(`research/methods/profile_distance_diagnostic_plan_2026-08-06.md`) then raced
outcome-free dissimilarity measures with a split-half stability certificate as
an eligibility gate and permutation nulls per instrument: flag-overlap fresh
share was the ONE SIGNAL (tercile gap in realized FY2024 marginal precision
+0.0876 at the 5% budget against a permutation 95th percentile of 0.0656;
bottom tercile 0.245, top 0.332; certificate 0.951). Spectral co-firing,
naive-Bayes feature divergence, profile TV distance, signature distance, and a
consensus all posted large all-capacity gaps that FAILED the pre-stated
restriction to f < 0.99 capacity: their apparent signal was the fresh-share
structure itself, not incremental information. The pre-committed consequence
was this stage-2 re-walk (`research/methods/stage2_freshshare_rewalk_plan_2026-08-06.md`),
one shot on the section 30 bar.

**The mechanism** is a two-pass walk: a priority pass keeps a rule only if its
sequential fresh share at its turn is at least 0.50 (the threshold is the
observed lower-tercile boundary among deployed 5%-budget core instances, so it
removes approximately the tercile the diagnostic measured at 0.245); a
completion pass then walks skipped rules under the shipped test until capacity
fills, so consumed capacity equals the baseline exactly by construction
(asserted, never judged: 588 of 588 walks exact). f uses flags only, computed
where `n_new_at_rank` is computed today, so the deliverable remains the same
outcome-free frozen list and states receive no new machinery.

**The result, against the pre-stated rules:**

| pre-stated test | result |
|---|---|
| primary: median paired within-state precision difference, 5% budget, 49 states | +0.0118 vs bar +0.010: CLEARED |
| secondary: 10% budget, directional | +0.0061, positive |
| guard: median dollar-recall change at 5% (bar -0.005) | 0.0000, held |
| states better / worse / tied at 5% | 29 / 16 / 4 |

**The sensitivity grid** (descriptive only, pre-stated to carry no verdict):
f_min of 0.25 does nothing (+0.0000), 0.40 gives +0.0130, 0.50 +0.0118, 0.60
+0.0261, 0.75 +0.0145 at the 5% budget, so the effect occupies the 0.40-0.75
band rather than a knife edge. The 0.60 peak is a note for the second-era
pre-registration, not a result of this run; its own caution travels with it:
at the 10% budget, 0.60 read +0.0000 precision with a -0.0158 dollar-recall
change, a signature to check before preferring it.

**Caveats.** One era for the confirmatory readout (FY2022-23 build, FY2024
score); the margin is one-quarter of a standard error above the bar, which is
exactly why the second-era gate exists; the second-era harness has 18 states,
not 49, so its bar must be set with its own power arithmetic; the fresh-share
floor interacts with list length (median walk depth grew from 1,213 to 1,710
at the 5% budget), which is compute at build time, not state-side complexity;
and nothing here touches the LCB ordering statistic, which remains settled
(§1, §20). The one-shot rule stands: had this failed, the line was
pre-committed to close at public scale, and no alternative mechanism or
threshold was to be tried on this outcome.


### Run record and verification

Every number above re-derived from `research/methods/freshshare_rewalk/per_state_paired.csv`
and `sensitivity_grid.csv` before recording; the verdict was read only from the
run's `summary.txt` per the plan's launch conditions. Anchors, all passed
before any counterfactual number existed: 98/98 bench lists rebuilt
rule-for-rule at F_MIN = 0; 98/98 FY2024 refills matching
`research/methods/marginal_precision_diagnostic/per_rule_marginal.csv` at every rank;
98/98 frozen-core unions matching the committed scorecard. 588/588 capacity
assertions exact; 54 windowed walks redone unpruned under the corrected
certificate; the completion pass was never needed on the walks actually used.

Process record: both the diagnostic and the re-walk ran under pre-registrations
written before any result existed, implemented blind (no primary outcome
serialized on any smoke path, by construction), each REVISE'd by a fresh
senior-statistician review before launch and fixed before any number was read.
The consequential catches, recorded because each would have produced plausible
wrong numbers silently: an anti-conservative permutation null in the diagnostic
(value-shuffle where the plan required identity-shuffle-and-recompute); signal
readings computed for certificate-ineligible instruments; a float-transport
divergence between evaluators (two frame rows 1-2 ULP above rule literals,
which also surfaced and corrected four off-by-one flag counts in the committed
section 29 artifact and established reg_model_data.rds as the source of truth);
and a windowed-certificate gap under which four smoke walks would have been
certified with completion-composed lists that the full pool fills from the
priority pass alone. the engineering-artifacts rule (a design-preventable
outcome is a requirement, never a judged failure mode) was adopted mid-course
and rebuilt the capacity guard into a construction assertion; it is encoded in
the fresh-review rubric and `research/methods/known_constraints.md#new-study`.

Scripts: `research/methods/profile_distance_diagnostic_v2.R` +
`research/methods/profile_distance_variance_join.py` (the instrument race),
`research/methods/freshshare_rewalk_v2.R` (stage 2). Plans:
`research/methods/profile_distance_diagnostic_plan_2026-08-06.md`,
`research/methods/stage2_freshshare_rewalk_plan_2026-08-06.md`. Full run 26 minutes;
log `freshshare_rewalk_run.log` (untracked).

## 34. The fresh-share floor replicates on the second era; two-era validated, promotion pending (2026-08-06)

> **Takeaway: about our pipeline (pre-registered replication; cleared; promotion
> is a decision, not a result).** The fresh-share floor of section 33 replicated
> a decade away: on lists built from FY2017-18 and scored on FY2019, f >= 0.50
> delivered a median paired precision gain of **+0.0070** at the 5% budget
> across 47 states against a pre-registered +0.005 bar, with the dollar guard
> held at exactly 0.0000 and the 10%-budget secondary at **+0.0110**. The
> two-era pooled median is **+0.0100**. A bridge arm first showed the effect is
> indifferent to pool composition: national-only on era 1 it reads +0.0118 at
> the 5% budget, matching the blended result to the fourth decimal, so the
> benefit is a property of the walk, not of any pool. The 0.60 challenger met
> all four of its pre-stated conditions on era 2 (median +0.0175, strictly
> above 0.50's +0.0070; guard held at -0.0033; its era-1 warning signature did
> not reproduce), so 0.60 is the proposed shipping threshold, with 0.50 the
> conservative alternative. The floor is now validated on two eras; shipping
> it is a MINOR version bump and a project-lead call.

Pre-registered in `research/methods/era2_freshshare_replication_plan_2026-08-06.md`
(approved with a +0.005 era-2 bar whose power arithmetic is in the plan: SE
~0.0108 on the 47-state median, 74% power against the era-1 effect, joint
two-stage false-positive rate ~5.5%; the shipping claim is therefore a
"+0.010-scale effect supported by two eras jointly", and the pooled +0.0100
lands on it).

**The bridge, and the dilution hypothesis.** The pre-stated hypothesis was
that the state-rule slots DILUTED the floor's benefit, predicting a
national-only bridge effect of at least the blended +0.0118. The bridge read
+0.011781: formally REFUTED by the pre-stated rule (short of the bar by
0.000019), substantively answered as "no dilution and no amplification". Two
caveats attach: the bridge pool is the undeduped admitted cache (50,697
rules) while the stage-2 bench walk consumed its deduped derivative (32,633),
so the bridge-vs-blended comparison carries dedup status as a second
difference (dedup is not walk-neutral under an f-floor); and FY2024 was read
a third time by the bridge, which is why it carries no shipping verdict. The
bridge-vs-era-2 link the shipping gate rides on is undeduped on both sides.

**Era-2 integrity.** Support reconciliation matched the plan's pre-computed
table (national build 79,907 rows / 7,115 errors; test 39,221 / 3,931;
Wyoming and South Dakota excluded by the pre-stated floor; 47 eligible). The
cache determinism anchor recomputed n/k from the frame for all 145,313 cached
FY2017-18 rules and matched exactly. Admission was recomputed with the
shipped pooled-BH recipe, not the within-stratum variant the era scripts
carried. 192 baseline-identity anchors and 960 capacity assertions passed
exactly; 193 windowed walks were redone unpruned under the corrected
certificate; the completion pass was never needed on a walk actually used,
in this run or any before it.

**The challenger, condition by condition (pre-stated, evaluated only because
the confirmatory arm cleared):** era-2 5% median +0.0175 >= +0.005; strictly
beats 0.50's +0.0070; dollar guard -0.0033 >= -0.005; and the era-1 warning
signature (10% precision <= 0 AND dollar <= -0.010) did not reproduce (era-2
10%: precision +0.0071, dollar -0.0018). All four TRUE, so the compound rule
proposes 0.60. The era-2 grid is consistent with a broad optimum around
0.60-0.75 at the 5% budget (+0.0175 / +0.0146) with positive 10% readings
throughout; the era-1 grids favored 0.60 at 5% but showed its 10% weakness,
which era 2 did not.

**What did not move.** The dollar guard read 0.0000 at the shipped threshold
on every harness (blended era 1, bridge, era 2): the floor buys precision
without giving back error dollars at the 5% budget. At 0.60 the 10%-budget
dollar costs seen on era 1 (-0.0158 unweighted on the blended grid, -0.0184
on the bridge) shrank to -0.0018 on era 2.


### Run record

Implemented on the reviewed stage-2 machinery (walk2 and the certificate
verbatim); fresh senior-statistician review APPROVE with one required change
(the dedup caveat now printed in the bridge summary block) and a ruling that
declined the runtime shortcut in favor of the smoke-covered code (it also
caught that the WINDOW_TOPK-raise variant would have made the run slower).
All seven disclosed implementation choices accepted, including the
load-bearing one: the bridge walks the undeduped admitted cache so the
bridge-to-era-2 link varies era alone. Blinding by construction: the SMOKE
path serializes nothing and never computes the branch median; the
proceed/re-scope branch was machine-read per the plan. Full run 2026-08-06
19:47 to 21:59 (2h12m), exit 0, zero failures. Verdicts read only from the
run's summary.txt per the launch conditions; medians re-derived from
per_state_paired.csv before recording (+0.011781 bridge; +0.006979 era-2 at
0.50; +0.017512 at 0.60). Scripts: research/methods/freshshare_rewalk_era2_v2.R.
Plan: research/methods/era2_freshshare_replication_plan_2026-08-06.md. Log:
freshshare_era2_run.log (untracked).

### Addendum (2026-08-07): the fine grid and the threshold selection

The pre-stated fine-grid step (research/methods/remine_proposal_2026-08.md) added
f in {0.55, 0.65, 0.70} on all three harnesses; every previously recorded
grid cell reproduced exactly on the rerun (30/30 across the three grids).
Selection rule, fixed before the grid was read: maximize the minimum of the
two eras' 5%-budget medians subject to the dollar guard (>= -0.005) at the
5% budget on both eras, ties to the lower f. Result: **f = 0.60** (min
+0.0175; 0.65 posted min +0.0200 but failed the era-1 5% dollar guard at
-0.0053; 0.55 and 0.70 read +0.0107 and +0.0125). The mechanical rule and
section 34's pre-registered compound rule converge on 0.60. Shipped
estimate per the rule: two-era pooled median at 0.60 = +0.0185 at the 5%
budget (96 state-pairs) and +0.0037 at 10%; the era-2-only +0.0175 is the
conservative read (the one cell never involved in any selection). Builder
knobs (names decided 2026-08-07): SORT_WALK_USE_FRESH_SHARE (TRUE default;
FALSE restores the legacy walk and ignores the threshold) and
SORT_WALK_MIN_FRESH_SHARE (default 0.60). Full 10%-budget companions for
state internal testing are in the committed sensitivity grids.

**Absolute benchmark medians at the selected threshold (recorded 2026-08-07
for the v2.4.0 release docs; era-1 bench harness, build FY2022-23, score
FY2024, 49 states, f = 0.60, from
`research/methods/freshshare_rewalk/per_state_paired.csv`):** at the 5% budget,
median delivered precision 0.3256 with the floor against 0.3137 without,
median unweighted dollar recall 0.1179 against 0.1198; at the 10% budget,
0.2632 against 0.2745 precision and 0.2183 against 0.2448 dollar recall.
The 5%-budget improvement and the 10%-budget give-back are the two sides of
the 0.60 selection, whose rule optimized the 5% budget by explicit
scoping (states are most likely capacity-bound at 5%); the 10% companions
are published for states that test deeper internally. Medians of levels and
medians of paired differences do not commute, so these level figures sit
beside, not in place of, the paired readouts above.

**Threshold adjudication (2026-08-07): v2.4.0 ships f = 0.50, not the
0.60 the median-lens rule selected.** The mandatory-companion review (means
and harmed-tail counts beside the decision median) found 0.60's case
confined to the single 5%-budget median column: on within-state MEANS, 0.60
never materially beats 0.50 on any harness at any budget (best margin
+0.0005) while 0.50 wins all three 10% readouts (+0.0092/+0.0062/+0.0128 vs
+0.0047/-0.0227-tranche/+0.0069 class) and era-2 5% by double (+0.0152 vs
+0.0072); on 10% MEDIANS 0.50 leads on all three harnesses; and the harmed
tail (states worse than -0.05 paired) roughly doubles under 0.60 on all six
harness-budget readouts (5%: 3 vs 6, 4 vs 8, 2 vs 7; 10%: 0 vs 3, 2 vs 7,
1 vs 4; worst state -0.215 at era-2 5% under 0.60). A state deploys one
list and cannot average across states. 0.50 is additionally the point that
cleared both pre-registered confirmatory bars. Standing rule adopted from
this adjudication: in every future shipping decision, the median
stays the pre-registered decision statistic, and the within-state MEAN and
the HARMED-TAIL count (paired change worse than -0.05) are mandatory
companions; a median win contradicted by both companions does not ship.

**Depth-indexed threshold: coherent, frozen.** The tranche decomposition
(5%-budget fill vs the 5-to-10% increment, paired medians) shows the floor's
returns decline with depth on era 1 (f=0.60 increment -0.0098 blended,
-0.0227 national-only) but NOT on era 2 (+0.0110), so any capacity-indexed
schedule calibrated today would hard-code era 1's profile - the section 20
"failed second-era hint" shape. The zero-new-parameter schedule (0.60 to the
5%-budget depth, 0.50 beyond) is recorded as a frozen pre-registered
candidate awaiting a genuinely unread test bed (the FY2025 public file when
it lands, or a state's internal data); with all three current harnesses
consumed by its construction, testing it now would be confirmatory theater.

## 35. Vocabulary attribution: the 26-feature package has the same performance as 16-feature (2026-08-08)

> **Takeaway: about our pipeline (a technical exploration, not a research
> finding - reclassified on the 2026-08-11 review).** Replacing the
> 16-feature national any-error mining vocabulary with 26 features (the
> three per-size income features plus seven FROZEN train-year percentiles)
> left FY2024 budget-list performance unchanged beyond seed noise: median
> paired precision delta **+0.0000** at the 5% budget (mean -0.0231, 2 of
> 10 states worse than -0.05), both arms on the rebuilt frame. "Frozen"
> means the percentile cutoffs were fit once on the training years
> FY2022-23 (per state x household-size cell, on CPI-deflated dollars) and
> applied unchanged to FY2024 - a construction this study introduced as a
> leakage guard. It is NOT the as-built `_p` columns, which rank a case
> within all six frame years pooled (2017-19 and 2022-24), and it is
> unrelated to the frozen delivery LIST of §15. The miner
> used the new features heavily (median 85.8% of deployed candidate rules)
> with no gain: different vocabularies re-describe the same errors. With
> performance equivalent, feature membership is a judgment call on validity
> and deployment cost (the percentile features require per-state frozen
> cutoff tables; the per-size features are table-free arithmetic), not a
> performance question. The pre-registered bar-and-verdict framing this
> study originally carried overstated what was at stake; the reclassified
> record keeps the measurement and drops the verdict. An incidental
> observation about the §28 artifact, never part of the design, is
> recorded below with its limits.

The question, pre-registered in
`research/methods/design_note_vocab_attribution_2026-08-08.md`: does the 26-feature
vocabulary change delivered budget-list performance on a true future year
beyond seed noise? Two arms, everything else fixed:

- **baseline**: the 16 features every v2 mine has actually used. The finder
  vectors list 19, but the three `raw*_by_hh_size` names never existed in the
  frame and `prep_features()` dropped them silently - established 2026-08-08
  (the Gate-1 session), an operational hazard now recorded in
  `research/methods/known_constraints.md`.
- **candidate**: those 16 plus `gross_by_hh_size`, `earned_by_hh_size`,
  `unearned_by_hh_size` (per-size income) and `rawgrinc_p`, `rawearn_p`,
  `rawunearn_p`, `rawrent_p`, `rawmedded_p`, `rawcsded_p`, `rawdepded_p`
  (percentiles). Percentiles are fit on FY2022-23 only and FROZEN (per-cell
  state x reported-HH-size empirical CDFs of CPI-deflated values, zeros
  pinned to 0), then applied unchanged to FY2024 - the frame's as-built `_p`
  columns rank across all years and would leak.

Design: rebuilt 2026-08-08 frame (231,619 rows; train FY2022-23 76,031 rows
/ 8,397 any-error events; test FY2024 39,528 / 4,764 - a true future year);
shipped engines, strata, BH FDR 10% + n >= 30 admission, 99%-LCB ordering;
the legacy §31 walk (identical across arms, chosen so §31's seed-noise
yardstick applies like-for-like); budgets 5% / 10%; the §30/§31 ten-state
panel (California, Texas, Michigan, Massachusetts, Arizona, Washington,
Louisiana, Maine, New Jersey, Mississippi); seeds 117 / 20260805 / 31415
paired across arms. All 120 walk cells valid (slack 0).

Pre-registered readout (within-state median paired delta, candidate minus
baseline, seed-mean, with the mandatory companions):

| budget | median | mean | harmed tail (< -0.05) | median d dollar-recall | seed-noise ref (base / cand) |
|---|---|---|---|---|---|
| 5% | +0.0000 | -0.0231 | 2 of 10 | -0.0082 | 0.0553 / 0.0741 |
| 10% | -0.0046 | -0.0050 | 1 of 10 | -0.0068 | 0.0415 / 0.0353 |

Every delta sits inside the within-arm across-seed spread: **the measured
answer is no performance difference.** (Process history, kept for the
record: the study ran under a pre-registered do-no-harm bar and the flat
median with negative companions read as "do not adopt"; we adopted the
package the next day on artifact-independence grounds as the factorial's
`cand` arm; §36's representation contest then mooted that. On 2026-08-11
The question was then reclassified: feature-set membership at equivalent
performance is a technical exploration ending in a judgment call, and
binding it to adoption bars created commitments that then had to be
reasoned around. The measurement stands; the verdict language does not.)

**What the candidate vocabulary did do.** Median 85.8% of deployed
candidate-arm rules reference at least one new feature; all 60 state x seed
x budget cells deploy some; `rawrent_p` and `rawmedded_p` reached admitted
rank 1 in individual seeds. Heavy usage with zero performance change is the
§30-31 pattern again: text churn, not work churn.

**The results review corrected the null reading (PDS analysis + fresh
senior-statistician, 2026-08-09):**

- The flat median hides a sign-consistent REDISTRIBUTION: Massachusetts
  negative in 6 of 6 cells on both precision and dollars (10% precision
  deltas -0.145 / -0.092 / -0.145 across seeds), Michigan 6 of 6 negative,
  Mississippi 5 of 6 positive (+0.10 precision at 10% in all three seeds).
  Within-state moves of 0.10-0.20 in both directions netting to zero is a
  worse property than a true null for a state-facing deliverable.
- **Rarity-based variable exclusion is rejected on the run's own data**:
  window share predicts nothing (the rarest window features are the
  validated incumbents homeless 1.5%, children_i 1.6%, married 2.5% - a
  rarity rule would trim them before touching rawcsded_p at 3.9%), and a
  feature's share is not stable to which other features are present.
  Vocabulary membership belongs to validity/deployability grounds plus
  measured family-level delivered effect.
- **Massachusetts is attributable displacement**: base arm stable
  (0.553-0.579 at 5%, spread 0.026), candidate collapses in two of three
  seeds (0.263 / 0.289; 10-11 of 38 flags caught vs 21-22), negative in all
  six cells including dollars, ~3.5 SE. Trust the sign, not the -0.20
  magnitude (an extreme order statistic across ten states).
- **The MA-baseline ruling (2026-08-09)**: the 0.55-0.58 level was
  artifact-inflated (§28); with the artifact diminished, lower MA results
  are expected deflation toward truth, not harm, unless the level falls
  below 0.30 (two candidate seeds sit marginally below at 5%). The
  do-not-adopt verdict rests on the primary readout, not the harmed tail.
- **New standing companions for attribution readouts**, adopted into the
  factorial design: per-state same-sign paired-cell counts (would have
  caught the MA/MI structure the median/mean/harmed-tail trio missed) and
  per-arm seed spread (the candidate's 5% spread 0.0741 vs 0.0553 is
  suggestively wider; a vocabulary that widens §31 instability is a cost
  even at equal precision).

**An incidental observation about the artifact - not part of the design,
recorded in layers (narrowed on the 2026-08-11 review; the initial win
framing of 2026-08-09 is in the study README and its scope is corrected
here).** The study has no pre/post-fix arm and was never designed to
measure the fix's effect; everything in this block is opportunistic
reading of levels. §28 measured 88 delivered rules
taking 76.7% of their flags from the reconstruction band just below max
benefit, and two of three §31 seeds put a band rule at national rank 1.
Layer by layer, from measured to not-established:

- MEASURED: the 2026-08-08 rebuild's $0-tolerance recreation removed most
  of the band (in-band errors 537 to 227), and the strict-band share of
  flagged cases in this run is 0.023-0.032 median in both arms, vs the §28
  median of 0.063. At most a small share of either arm's current
  performance runs through the band itself.
- INDICATIVE, NOT PAIRED: baseline medians on the rebuilt frame (0.325 at
  5% / 0.286 at 10%, ten-state panel) sit at the shipped benchmark levels
  (49-state medians 0.314 / 0.275, old frame). This is a cross-panel,
  cross-frame comparison; it cannot establish that the fix cost nothing,
  because pre-fix levels were measured with the artifact's help on a
  different frame and state set. Directionally (2026-08-11): the
  artifact was selection on the dependent variable, so removing it SHOULD
  deflate measured precision - pre-fix levels were inflated by
  construction. A post-fix level that holds is therefore consistent with
  either legitimate replacement rules or residual correlate inflation
  propping the level up; this design cannot distinguish the two.
- NOT ESTABLISHED: that either arm's performance is free of artifact
  CORRELATES. Near-boundary rel_max shapes still top the baseline ranking
  in all three seeds, and the candidate's rank-1 rule in seed 117 is
  itself a rel_max shape carrying a new feature
  (`rawben_rel_max > 0.998 & rawrent_p > 0.973 & ...`) - so "85.8% of
  deployed rules reference a new feature" does not mean the deployed list
  is artifact-independent; a rule can reference both. the MA ruling
  (below) already located the residual inflation in correlates rather
  than the strict band; that caveat applies to the win framing too.

Caveats: ten states x three seeds supports a recommendation, not a
promotion; the candidate bundles two feature families, so this run
attributes the package, not the families (the factorial's ps_pure and
pct_pure arms are the family-level follow-up, §36); the frozen train-only
percentile construction worked as designed and is the template for any
future percentile feature.

Run 2026-08-08 21:21 to 01:20, no errors. Review: APPROVE WITH FLAGS
(`research/methods/vocab_attribution_review_2026-08-08.md`; launch authority
delegated for the night). Artifacts: `research/methods/vocab_attribution_v2/` (README.md
carries the full record; budget readout, paired deltas, feature usage,
window usage, seed noise, run info CSVs). Script:
`research/methods/vocab_attribution_v2.R` + `shared/runners/run_vocab_attribution.R`.

## 36. The vocabulary factorial: the percentile representation costs a moderate, sign-consistent amount vs per-size; a one-variable shelter test added nothing (2026-08-09)

> **Takeaway: about our pipeline (EXPLORATORY - not an established finding
> and deliberately carrying no ledger row; it informs the open v2.5.0
> vocabulary decision and nothing else. Reframed on the 2026-08-11
> review).** The exploratory reading: replacing the per-size
> (`_by_hh_size`) representation of the dollar fields with FROZEN
> train-year percentiles (`_p`; the frozen construction defined in §35 -
> cutoffs fit on FY2022-23 only, NOT the pooled-years design) costs a
> moderate, sign-consistent
> amount in aggregate - measured on the TEN-STATE evaluation panel only (a
> compute-driven §35 design choice; the mining is national, the walk
> readout is not). The cross-state mean paired delta
> is negative in every seed separately (**-0.026 to -0.045** at the 5%
> budget, **-0.027 to -0.037** at 10%), the 10% per-seed medians are
> negative in all three seeds, and the effect survives dropping
> Massachusetts, the worst state (10% median -0.027, mean -0.019 without
> it). At 5% the loss is a harmed tail, not a level shift: four states
> lose 0.07-0.18 (seed-means MA -0.18, NJ -0.14, MI -0.10, TX -0.07)
> against modest gains elsewhere, and the 5% median is seed-fragile
> (-0.047 / 0.000 / +0.035 by seed). Only SINGLE-state readings sit inside
> the per-state seed spread (0.055-0.093); the aggregate does not - a
> genuinely null contrast (adding per-size income to the base) posts
> per-seed aggregate means of just -0.014 to +0.014. Per-size also needs
> no per-state frozen cutoff tables. The run's other half - a 2x2 on the
> single variable `shelter_expenses_p` - added nothing (median -0.0119 on
> the base at 5%; +0.0078 on the package with mean -0.0046) despite rank-1
> admission and a quarter of deployed slots. Retrospectively, half a
> night's mining on one variable was not worth a study (the
> formality-proportionality process rule, 2026-08-11).

Design (`research/methods/design_note_vocab_factorial_2026-08-09.md`; review
approved, launched 18:00, chained into §37's state re-mine): six arms on
the §35 machinery - same frame, engines, admission, ordering, legacy §31
walk, ten-state panel, seeds 117 / 20260805 / 31415, budgets 5% / 10%. 360
walk cells, all valid (slack 0). The base and cand pools are §35's cached
mines reused unchanged; tonight mined the other four arms (raw vocabularies
142k-152k rules; admitted pools 50k-60k).

| arm | features | vocabulary |
|---|---|---|
| base | 16 | the shipped-in-practice set |
| cand | 26 | 16 + the §35 package |
| ps_pure | 19 | 16 + per-size income: all five `_by_hh_size` fields, zero percentiles |
| pct_pure | 23 | 16 minus its two `_by_hh_size` features, plus percentile counterparts of all five dollar fields and the four remaining component percentiles; zero `_by_hh_size` |
| base_slt | 17 | 16 + `shelter_expenses_p` |
| cand_slt | 27 | 16 + package + `shelter_expenses_p` |

The pct_pure arm removes two incumbents and adds nine columns; that is one
component by design: the NORMALIZATION REPRESENTATION of the same dollar
fields (divide-by-household-size vs rank-within-state-x-size-cell); an
earlier additive design was corrected on exactly this point. Pre-stated
attribution guard: pct_pure also carries four component percentiles with no
per-size counterpart, so a pct win could be representation or granularity
and would be logged as "percentile package wins", never "representation
wins" - moot, because pct lost.

**Contrast 1-2, the shelter feature (positive bar: median paired 5% delta
> 0, not contradicted by mean and harmed tail, with real deployed usage -
positive rather than do-no-harm because the feature alone extends the
per-state frozen cutoff tables).** Its pre-screen had passed cleanly
(standalone `shelter_expenses_p > 0.99` on train: precision 0.214 vs base
0.110; FY2024 holdout 0.230 vs 0.121). Delivered, it failed:

| contrast | budget | median | mean | harmed tail | median d dollars |
|---|---|---|---|---|---|
| base_slt - base | 5% | -0.0119 | -0.0122 | 1 of 10 | -0.0020 |
| base_slt - base | 10% | -0.0091 | -0.0048 | 0 of 10 | -0.0080 |
| cand_slt - cand | 5% | +0.0078 | -0.0046 | 1 of 10 | +0.0069 |
| cand_slt - cand | 10% | -0.0097 | -0.0017 | 1 of 10 | +0.0095 |

Usage was real - the null is not non-deployment: shelter rules reached
admitted rank 1 in two of three base_slt seeds, every one of the 120 slt-arm
cells deployed at least one, and the median deployed share in base_slt was
25.3% at the 5% budget / 26.7% at 10% (cand_slt 9.8% / 11.6%). A
quarter of the list turned over to shelter rules and delivered precision
went nowhere or down. The feature is dropped. (Reclassified 2026-08-11: a
pre-registered bar on a single variable was disproportionate formality -
six of the night's twelve fresh mines went to these two arms. The record
keeps the measurement, adding the feature changed nothing, and drops the
verdict framing.)

**Contrasts 4-6, the representation contest (per-state seed-mean, then
across-state summary; sign counts over the 6 cells per state):**

| contrast | budget | median | mean | harmed tail | median d dollars |
|---|---|---|---|---|---|
| ps_pure - base | 5% | -0.0080 | -0.0061 | 1 of 10 | -0.0010 |
| ps_pure - base | 10% | +0.0019 | +0.0091 | 0 of 10 | -0.0105 |
| pct_pure - base | 5% | -0.0152 | -0.0426 | 4 of 10 | -0.0162 |
| pct_pure - base | 10% | -0.0270 | -0.0237 | 4 of 10 | -0.0148 |
| pct_pure - ps_pure | 5% | -0.0113 | -0.0366 | 4 of 10 | -0.0090 |
| pct_pure - ps_pure | 10% | -0.0375 | -0.0328 | 4 of 10 | -0.0237 |

Adding the per-size income features to base (ps_pure) is within noise and
harms nothing. The percentile replacement is not noise at the aggregate
level. Computing the ten-state aggregate separately within each seed (no
seed averaging) shows the sign is stable and the magnitude moderate:

| seed | 5% median | 5% mean | 10% median | 10% mean |
|---|---|---|---|---|
| 117 | -0.047 | -0.045 | -0.006 | -0.034 |
| 20260805 | 0.000 | -0.039 | -0.035 | -0.027 |
| 31415 | +0.035 | -0.026 | -0.038 | -0.037 |

The mean is negative in all six seed-budget cells; the 10% median in all
three seeds. Excluding Massachusetts (the worst state) still leaves the
10% aggregate at median -0.027 / mean -0.019, and the 5% mean at -0.021 -
though the 5% MEDIAN flips to +0.015 without MA, which is why the 5%-budget
loss is properly described as a harmed tail (four states lose 0.07-0.18 on
seed-means: MA -0.176, NJ -0.140, MI -0.095, TX -0.073; the largest gain is
Arizona +0.070), not a level shift. Calibration for what a null contrast
looks like on this panel: persize_on_base's per-seed aggregate means span
only -0.014 to +0.014. The per-state seed spread (0.055-0.093) is the
yardstick for a SINGLE state's reading, not for these aggregates.
(Per-seed aggregates derived 2026-08-11 from `factorial_paired_deltas.csv`
after review challenged the earlier "near seed-noise" framing, which had
applied the single-cell yardstick to the aggregate.) Sign consistency (the
§35 standing
companion): Massachusetts 5 of 6 cells negative (mean -0.1667), New Jersey
5 of 6 (all non-positive, -0.1048), Texas 5 of 6 (-0.0607), Michigan 5 of
6 (-0.0774); positive states are smaller (Arizona +0.0426, Washington
+0.0301). Absolute FY2024 medians across cells: base 0.325 / 0.285,
ps_pure 0.301 / 0.305, pct_pure 0.292 / 0.279, cand 0.302 / 0.286.
pct_pure also posts the widest 5% seed spread (0.093 vs base 0.0553).

Contrast 3 (cand - base) reproduced §35's numbers exactly - shared cached
pools re-walked, a machinery check, not an independent replication.

**Where this leaves the v2.5.0 national vocabulary**: the percentile
replacement tested HERE (frozen train-year fit) costs a moderate,
sign-consistent amount on the panel, so the per-size vocabulary (ps: 16 +
the three per-size income features, no percentiles) is the v2.5.0
candidate for now. Note the scope of what was tested: this arm used the
FROZEN train-only percentile construction, not the pooled-years
within-state construction - the new §37 exploratory study tests his
actual design. The national production mine is a regen-time call (since made, §39).

Scope, stated squarely: one era (train FY2022-23, test FY2024), TEN
evaluation states, three seeds. Ten states is thin for an effect whose 5%
form is a four-state harmed tail - the panel was a §35 compute trade-off
(a 49-state walk across all the pools would not fit the overnight window),
not a power calculation. All 18 factorial pools are cached, so a 49-state
walk readout of this contrast is an evaluation-only rerun, no mining
needed; deferred 2026-08-11 as not important enough right now. No
second era has been run.

Artifacts: `research/methods/vocab_factorial_v2/` (budget readout with 360 cells,
paired deltas, sign consistency, feature usage, seed noise, run info;
`run1_4arm/` archives the interim 4-arm pass, identical shared cells).
Script: `research/methods/vocab_factorial_v2.R` + `shared/runners/run_vocab_factorial.R`.
Review: `research/methods/vocab_factorial_review_2026-08-09.md`.


## 37. Exploratory: as-built within-state percentiles at state scale - precision a wash, and the miner does not use them as outlier detectors (2026-08-11)

> **Takeaway: about our pipeline (EXPLORATORY - no ledger rows; single
> seed, one era; informs the v2.5.0 vocabulary decision and nothing
> else).** Adding the seven as-built within-state percentile features
> (pooled six-year fit, no override) to the 19-feature per-size vocabulary
> left within-state FY2024 budget precision a wash across 48 paired
> states: median paired delta **+0.0000** at the 5% budget (mean +0.0007,
> 9 states harmed worse than -0.05 vs 10 helped better than +0.05 - a
> redistribution, not equivalence), **-0.0041** at 10% (mean -0.0052),
> with dollar recall slightly favoring the percentile arm at 10% (median
> +0.0062). The direct answer to the outlier framing: of **495** `_p`
> conditions in deployed rules, exactly **2 (0.4%)** are high-tail
> conditions (> with threshold >= 0.90). The miner uses the features
> heavily - a median 75% of deployed rules reference one, and
> `_p`-rule-flagged cases run HIGHER precision than the non-`_p` rules
> beside them (0.281 vs 0.168 at 5%) - but as mid-scale income and rent
> encodings (median `>` threshold 0.254; half the conditions are
> low-side) and as zero/absence flags on the deduction variables, not as
> outlier detectors.

Design: `research/methods/design_note_state_pctl_runoff_2026-08-11.md` (with the
post-review addendum). Every design decision was made
interactively 2026-08-11; this replaced the deleted 2026-08-10 state
re-mine, whose percentile arm used the frozen train-only construction
(defined in section 35) rather than the pooled-years design. Arms, additive
by decision: **persize** = the 16 shipped-in-practice features + the 3
per-size income features (19); **benp** = persize + the 7 as-built
`_p` columns (26; features.R construction, CPI-deflated dollars ranked
within state x household-size cells across all six frame years pooled,
zeros pinned to 0, used AS BUILT). Any-error frame x coarse HH strata
mined PER STATE on FY2022-23; joint BH FDR 10% with per-stratum base
rates AND n >= 30; 99%-LCB ordering; the shipped v2.4.0 fresh-share walk
(f = 0.50) filled FY2022-23 to 5%/10% core + 3x buffer, froze, walked
FY2024 in delivered order to that year's cap, outcome-free; seed 117,
single seed. Support: printed per state x stratum (roughly 300-1,200
rows, 5-110 events per stratum). Run 16:09-18:51 (2h42m), 49 states,
no errors.

**Paired readout (benp - persize; 48 paired states; Wyoming admits
nothing under either arm):**

| budget | median | mean | harmed (< -0.05) | helped (> +0.05) | d dollars median / mean |
|---|---|---|---|---|---|
| 5% | +0.0000 | +0.0007 | 9 | 10 | +0.0014 / +0.0030 |
| 10% | -0.0041 | -0.0052 | 5 | 2 | +0.0062 / +0.0084 |

Absolute within-state medians: persize 0.2945 at 5% / 0.2677 at 10%;
benp 0.2840 / 0.2624 (dollar recall 0.1118/0.2335 vs 0.1036/0.2408).
Per the pre-named rule this is REDISTRIBUTION: 19 states move more than
0.05 in magnitude at 5% (Delaware -0.2418 through Connecticut +0.1591),
netting to a flat median. The incremental-catch file shows the same
symmetry: at 5% benp uniquely catches 235 errors nationally, persize
uniquely catches 234, 288 shared; at 10%: 329 / 343 / 690.

**What the percentile rules actually catch (the flag-profile layer,
designed by the fresh senior-statistician review per the review brief):**

- Condition inventory (495 `_p` conditions across 361 deployed
  rule-instances): ops split 224 `>` / 32 `>=` / 212 `<=` / 27 `<`;
  median threshold for `>` conditions 0.254 (q25 0.108, q75 0.485);
  exactly 2 conditions are `>`-side with threshold >= 0.90. Variables:
  rawgrinc_p 142, rawrent_p 109, rawunearn_p 104, rawearn_p 95; the
  three deduction percentiles total 45, and cases flagged by rules using
  them sit at percentile 0 (the pinned-zero mass; median flagged-zero
  share 0.98-1.00) - absence-of-deduction encoding, not extremity.
- Flagged cases are not tail-concentrated: the median share of flagged
  cases above p90 is 0.00 for every variable except rawrent_p (0.16,
  against a caseload share of 0.087; error cases 0.157). benp's UNIQUE
  catches sit in the tails even less than its shared catches (rent 0.096
  vs 0.174).
- The `_p`-using rules do earn their slots on precision: median
  precision of `_p`-rule-flagged cases 0.281 vs 0.168 for non-`_p`
  deployed rules at 5% (0.270 vs 0.236 at 10%), carrying a median 94% of
  caught dollars at 5% - though `_p` rules are also the majority of the
  deployed list (median 3 of 4 rules at 5%).
- Interpretation hazard (carried verbatim from the readout notes): `_p`
  conditions are conjoined with non-percentile conditions, so "flagged
  by a rule using `_p`" is rule-level, not causal, attribution.

**Machinery record.** The fresh senior-statistician review (routing rule)
returned REVISE and both blocking items mattered: (B1) the evaluation
walk initially passed an "all" stratum list while rules are admitted per
stratum, so `flags_for_rules()` silently applied stratum rules
unrestricted - fixed before launch, evaluation strata now mirror mining
strata; (B2/B3) the smoke run showed the shipped walk's exact-refill
capacity assertion is an EMPIRICAL property of large blended pools, not
a guarantee - at state-pool scale the completion pass stranded a 1-case
remainder on the first smoke state. Treatment (reviewed): tolerate and
report per phase, never modify the walk, never crash. In the full run
the gaps were negligible: 3 of 96 cells at 5% and 1 of 96 at 10%
nonzero, max 2 cases (1.65% of its fill target), so the deviation
carried no comparability cost.

Caveats: single seed (state-level moves are inside mining seed noise; no
individual state's delta is readable), one era, and the information
asymmetry pre-stated in the design note ran in benp's favor (its pooled
percentile fit includes FY2024), which if anything leans the flat result
against the percentile arm. Small-cell degeneracy of the construction at
public state scale is quantified in the companion map
(`percentile_value_map_fy2024.csv`, n_distinct column).

Artifacts: `research/methods/state_percentile_runoff_v2/` (readout, paired table
for both budgets, condition inventory, p-rule catch, per-variable
profile, incremental catch, README_readout_notes.md, the FY2024
percentile-to-value map with distinct-value counts). Script:
`research/methods/state_percentile_runoff_v2.R` + `shared/runners/run_state_percentile_runoff.R`.
Log: pctl_runoff.log (untracked). Review record: in the design note's
addendum.

## 38. The benefit-reconstruction defect repaired at the source; the residual gated out of the builds (2026-08-13)

> **Takeaway: about the data.** The reconstruction defect behind section
> 28's near-maximum artifact was repaired in the munging code, not
> papered over in the features: "mismatch rows" (cases whose recorded
> benefit sits at or above the household's maximum allotment while the
> reconstructed uncapped benefit lands below it - the failure signature
> rules were learning) fell from **4,011 to 571** on FY2022-24, and
> clean-case within-$1 agreement between the recorded and reconstructed
> raw benefit rose from **95.6% to 97.9%**. The residual 571 rows still
> run an error rate of **0.750** against the frame's 0.114, so delivery
> builds now tag and drop rules that lean on them and verify by re-walk
> that dropping the rest changes nothing: median re-walk precision change
> **0.000** at both budgets, zero states worse than -0.05.

The defect (section 28 recap, terms defined there): `rawben` - the
pre-correction benefit reconstructed from reported income and deduction
components - failed on a subset of cases in a way correlated with error
status, so `rawben_rel_max` just under 1 was partly a reconstruction
signature, not a case property, and mined rules keyed on it.

**The repair.** Diagnosed 2026-08-12 by decomposing the mismatch rows
into failure families with quantized benefit gaps (the debugging trail,
per-family signatures, and the post-fix residual audit are in
`research/methods/recon_debug/`); repaired in the munging/reconstruction code
2026-08-12/13 (merge c48448d): the earned-income deduction now floors
the way the recorded field does, two shelter-deduction floors that did
not match the files were removed, the child-support deduction and
exclusion fields are standardized before use, and Illinois's
standard-deduction offset ($7 below the federal table through FY2024) is
subtracted for Illinois cases via an `IL_OFFSET` column in
`additional_data/standard_deductions.csv`.

**Measured effect (current frame vs the archived pre-fix frame,
FY2022-24; verification script in the session scratchpad, numbers
re-derived from `reg_model_data.rds` vs
`archive_data/reg_model_data_pre_benfix_2026-08-12.rds`):**

| quantity | pre-fix | post-fix |
|---|---|---|
| mismatch rows | 4,011 | 571 |
| clean-case within-$1 agreement (recorded vs reconstructed raw benefit) | 0.9563 | 0.9790 |
| error-case within-$1 agreement | 0.6838 | 0.8102 |
| Illinois clean-case disagreement rate | 0.270 | 0.052 |
| Illinois clean-case gaps of exactly +$2/+$3 (the offset family) | 477 | 11 |
| error rate on mismatch rows | 0.511 | 0.750 |

Row count (115,559) and error flags (13,161) are identical across the
two frames: the repair touches reconstructed features only. Error
dollars use the file's recorded raw-vs-corrected benefit difference
(decided 2026-08-12), so they are also untouched by reconstruction.

**The residual, and the gate system.** 571 rows at error rate 0.750 is
still a magnet a tree can find. The promotion criterion we set
(2026-08-12): artifact-driven rules are acceptable if they can be
removed post hoc without moving results; they are not acceptable if they
dominate list heads or displace clean rules at mining, admission, or
ranking. Implemented in the v2.5.0 builder and benchmark as:

- **Tagging**: a rule is tagged when at least 25% of its training flags
  (`mm_share_flags`) OR of its caught errors (`mm_share_errors`) fall on
  mismatch rows; every list carries these plus `mm_inflation` (mismatch
  errors / flags, the additive precision inflation) as audit columns.
- **Drop before the fill**: tagged rules are removed from each pool
  before blend dedup. A halt threshold (flag-share-tagged rules above 2%
  of a pool) would stop the build; a soft 10% threshold on TOTAL tagged
  share (flag- or error-share) logs a warning only.
- **Head gates** on the national pool and each blended head: no tagged
  rule in any top 10, at most one in a top 40.
- **Removal invariance**: every benchmark list re-walked with the
  remaining tagged rules removed; the delivered numbers must not move.

**Gate outcomes (v250_cycle2.log; build_summary.csv;
invariance_check.csv):** production national pool: 21 of 60,920 admitted
rules flag-share-tagged (0.03%), 1,864 more error-share-only (best rank
133, max LCB 0.378, median inflation 0.074); benchmark national pool: 11
(0.02%) and 1,210 (best rank 416). Blended-pool drops: median 1,893 per
state (range 1,885-3,268) of a median 74,147-rule blend, about 2.7%,
nearly all on the error-share trigger. State pools: median 8 tagged,
maximum 1,383 (District of Columbia). Heads: zero tagged rules in any
top 10; one tagged rule at blend rank 38 (District of Columbia, within
the at-most-one-in-40 tolerance; logged with its statistics). Soft-
threshold warnings, report-only: Iowa 14.3% and New York 11.2% total
tagged share. Removal-invariance re-walk across all 49 states: median
precision change 0.000 at both budgets, mean +0.0007 at 10%, minimum
0.000, zero states worse than -0.05 - the criterion's direct test.

Caveats: the gates stay on in every future build until the residual is
gone; the 571 remaining rows are unexplained (the two diagnosed families
are mostly, not fully, closed), and per-state residual disagreement is
uneven (the recon_debug audit lists the current worst states). The
pre-vs-post agreement comparison is within one frame lineage and does
not claim the reconstruction is now correct - only that it now matches
the recorded values far more often and that what remains cannot steer
the deliverable (the re-walk number).

Artifacts: `archive_data/reg_model_data_pre_benfix_2026-08-12.rds` (and
`_pre_bbce_2026-08-13.rds`, `_pre_ilfix_2026-08-13.rds` for the
intermediate steps), `research/methods/recon_debug/` (diagnosis scripts + README
with post-fix numbers), `research/methods/v250_candidate_lists/build_summary.csv`,
`research/methods/v250_benchmark_2024/invariance_check.csv`, `v250_cycle2.log`
(untracked). Scripts: the munging script,
`research/methods/v250_build_staged_lists_v2.R`,
`research/methods/v250_benchmark_2024_v2.R`.

## 39. v2.5.0: the corrected-frame re-mine beats the shipped v2.4.0 lists a year ahead (2026-08-13)

> **Takeaway: about our pipeline.** The v2.5.0 recipe - fresh mines on
> the reconstruction-fixed frame, the per-size 19-feature vocabulary
> with the state-level BBCE regime flag in place of the recoded
> case-level `cat_elig`, state + national pools blended, the fresh-share
> walk, and the section 38 artifact gates - was mined on FY2022-23 and
> walked on each state's FY2024. Against the shipped v2.4.0 lists on the
> same paired one-year-ahead test it delivers median precision
> **0.3182 vs 0.2861** at the 5% budget (paired median **+0.0232**, mean
> +0.0124; 8 of 49 states worse than -0.05, 14 better than +0.05) and
> **0.2976 vs 0.2671** at 10% (paired **+0.0300**, mean +0.0227; 3
> worse, 15 better), with paired dollar recall up at both budgets
> (median +0.0092 / +0.0169). This is a package-level comparison
> (vocabulary + pools + build walk + frame together); the walk alone is
> worth ~+0.0118 of it at 5% (section 34). Promoted to
> `archive/state_delivery_lists/` as v2.5.0 on 2026-08-14.

**Design.** Recipe benchmark, seed 117, single seed: national pool and
each state's own pool mined fresh on FY2022-23 (any-error frame, coarse
HH strata, xgboost + ranger, joint BH admission at FDR 10% with
per-stratum base rates AND n >= 30, 99%-LCB ordering); section 38
tagging and head gates applied; lists built with the shipped fresh-share
walk (f = 0.50) to 5%/10% core + 3x buffer on FY2022-23, frozen, then
walked in delivered order on FY2024 to that year's cap, outcome-free.
The v2.4.0 arm is the shipped recipe's own mined-2022-23 / walked-2024
scorecard (bench lists built 2026-08-02 with the legacy floor-0 refill
walk). Pre-stated reading limits (in the script header): the paired
delta spans vocabulary, pool source, the build walk (~+0.0118 median at
5% for fresh-share on this era, section 34), pool dedup, and the frame
rebuild - right for pricing the release package, wrong for attributing
any single component; per-state deltas carry a binomial SE of ~0.068 at
a median state's 5% budget (section 30), so read the 49-state
aggregates; error dollars are redefined onto the recorded
raw-vs-corrected difference (2026-08-12), so dollar LEVELS are not
comparable to pre-rebuild readouts.

**Scorecard (49 states, FY2024, any-error precision on the union of
flagged cases):**

| budget | median precision | mean | median lift | median dollar recall | min precision | states below base rate |
|---|---|---|---|---|---|---|
| 5% | 0.3182 | 0.3215 | 2.75x | 0.1405 | 0.083 | 0 |
| 10% | 0.2976 | 0.2914 | 2.49x | 0.2654 | 0.093 | 0 |

**Paired vs the shipped v2.4.0 lists (same states, same year):**

| budget | median v2.5.0 | median v2.4.0 | paired d precision median / mean | harmed (< -0.05) | helped (> +0.05) | paired d dollars median / mean |
|---|---|---|---|---|---|---|
| 5% | 0.3182 | 0.2861 | +0.0232 / +0.0124 | 8 | 14 | +0.0092 / +0.0069 |
| 10% | 0.2976 | 0.2671 | +0.0300 / +0.0227 | 3 | 15 | +0.0169 / +0.0174 |

(v2.4.0 median dollar recall 0.1430 at 5% / 0.2519 at 10%; the paired
dollar median is positive at 5% even though the two arms' unpaired
medians are close, because the median of within-state differences is
not the difference of medians.)

**The correctness package priced at zero.** Two full cycles of this
benchmark ran a day apart: run 1 on the 2026-08-12 frame with the
case-level `cat_elig` feature and pre-canonicalization rule text
(archived in `research/methods/v250_benchmark_2024/run1_catelig_2026-08-13/`),
run 2 with the `bbce_state_i` swap, binary-condition canonicalization,
and the Illinois offset fix. Paired per state, run 2 - run 1: median
precision change **+0.0000** at both budgets (mean -0.0015 at 5%,
+0.0003 at 10%; 10 harmed / 7 helped at 5%, 4 / 3 at 10%), dollar
median -0.0042 / -0.0003. The package's value is correctness and
interpretability; it costs nothing on held-out performance.

**Why `cat_elig` left the vocabulary.** The case-level categorical-
eligibility code was recoded in the FY2024 public file: on the current
frame, code 1 falls from 32,502 (FY2023) to 11,033 (FY2024) while code
2 jumps from 1,972 to 23,194, and code 3 exists only in FY2024 (557
cases). A case-level feature with that break reads the data era, not
the case. The replacement `bbce_state_i` (does the state run broad-based
categorical eligibility: the state-year share of cases with
`cat_elig >= 1` reaching 0.5) is bimodal and stable - 41 BBCE / 8
non-BBCE states (Arkansas, Kansas, Mississippi, Missouri, South Dakota,
Tennessee, Utah, Wyoming), zero states flip across FY2022-24, and it
agrees with the USDA state-options file in 98 of 98 checkable
state-years (`research/methods/state_options_regime/bbce_crosscheck.csv`). 127
of the 2,824 delivered rules use it.

**Illinois**, whose state pool was held in run 1 pending the offset fix
(section 38), is blended like every other state in run 2: 10,440-rule
state pool, 2 state rules in the 5% core and 4 at 10%; FY2024 precision
0.375 at 5% (run 1 national-only: 0.325) and 0.321 at 10% (run 1:
0.383). Both moves are inside the ~0.068 per-state SE; no artifact
signature (zero tagged rules in its head, own-pool top-40 clean).

**The shipped build** (mined on all of FY2022-24, the promotion copy):
60,920 national rules admitted; 23 of 49 states contribute their own
rules to at least one core list (median 2 core state rules when any);
zero fill gaps across all 98 lists; every list carries the section 29
characterization columns (national scope, support column
`n_error_cases_national`) and the section 38 audit columns. Column
dictionary: `archive/state_delivery_lists/README.md`.

Caveats: single seed (section 31: budget-depth list membership is
seed-unstable even when the reachable error set is not); one era; the
package-attribution limit above. The benchmark JSON's `recipe` string
predates the Illinois hold lift - the per-record `state_pool_held`
column (FALSE everywhere) is authoritative.

Artifacts: `research/methods/v250_benchmark_2024/` (scorecard CSV + JSON,
`v250_vs_v240_paired.csv`, `invariance_check.csv`, run 1 archive; the
`cache/` pool checkpoints are local-only), `research/methods/v250_candidate_lists/`
(build staging: `build_summary.csv` tracked; the per-list CSVs and
characterization sheet are local-only duplicates of the shipped folder),
`archive/state_delivery_lists/` (the promoted copy, including
`rule_characterization.csv`). Scripts:
`research/methods/v250_benchmark_2024_v2.R`, `research/methods/v250_build_staged_lists_v2.R`,
`shared/runners/run_v250_cycle.R`. Log: `v250_cycle2.log` (untracked).

## 40. Narrow dollar-interval rules: excess held-out decay and reach collapse on two eras; the 99% LCB medians stay non-negative (2026-08-21)

**Question.** Two-sided dollar intervals in mined rules can be very narrow
(e.g., earned income per person between 589 and 592). The 99% Wilson LCB
corrects sampling noise for a rule as given, and the BH admission corrects
selection across the candidate set, but neither sees the threshold-grid
multiplicity behind a cherry-picked window. Do narrow intervals carry excess
held-out decay the LCB does not price in?

**Design (pre-run design note and fresh senior-statistician review,
2026-08-21: research/methods/interval_width_decay/design_note.md).** One fixed,
already-mined any-error national pool is evaluated once, as-is, on a
subsequent held-out year; nothing is re-mined or tuned. Each rule is
bucketed post hoc by the RELATIVE width of its narrowest two-sided interval
on a dollar variable (width = (upper - lower) / upper, over the seven
dollar-denominated features: medical_deductions, utilities, the four
per-person income/deduction aggregates, shelter per person). Rules with no
two-sided dollar interval (one-sided or non-dollar conditions only) are the
reference class. Readouts per rule, on rules with held-out flagged n >= 10:
d_raw = held-out precision minus train precision, and d_lcb = held-out
precision minus the 99% train LCB. The review-mandated PRIMARY read
restricts every bucket to the shared train-support band n in [30, 300],
because narrow rules concentrate at small n (era 1, all rules: median train
n 134 in the <=2% bucket vs 1,342 in the reference class, with higher raw
train precision 0.242 vs 0.202), so an unbanded decay-vs-LCB contrast would
differ across buckets mechanically under the null. The share of rules with
held-out flagged n < 10 ("reach collapse") is reported per bucket: a rule
that stops firing is invisible to any precision column. Budget-level (5% /
10% of caseload) readouts are deliberately absent here: this is a rule-level
diagnostic, and the review gate requires a 49-state with/without-floor
re-walk with the mandatory companions before any floor ships. The pools are
mined on the any-error frame, so frame-relative and any-error precision
coincide by construction.

**Era 1.** Pool: the 2022-2023-trained any-error national pool behind the
v2.5.0 benchmark (research/methods/v250_benchmark_2024/cache/bench_national_117.rds,
54,641 rules with cached train n / k / 99% LCB). Held-out FY2024: 39,528
rows, 4,764 errors (12.1% base rate). Bucket counts, all rules: <=2% 193,
2-5% 443, 5-15% 1,005, 15-50% 2,091, >50% 2,525, reference 48,384.

Train-n band [30, 300], per bucket (rules / median train n / share with
held-out n < 10 / median d_raw / median d_lcb):

| bucket | rules | med n | reach collapse | med d_raw | med d_lcb |
|---|---|---|---|---|---|
| <=2% | 153 | 106 | 31.4% | -0.069 | +0.006 |
| 2-5% | 328 | 110 | 10.1% | -0.070 | +0.009 |
| 5-15% | 578 | 128 | 2.6% | -0.048 | +0.028 |
| 15-50% | 728 | 143 | 0.8% | -0.031 | +0.043 |
| >50% | 479 | 140 | 2.1% | -0.031 | +0.046 |
| reference | 11,726 | 121 | 1.7% | -0.017 | +0.061 |

Mean train precision is flat across the band buckets (0.261-0.273), so the
gradient is not a train-precision artifact.

**Era 2 (replication, mandated by the pre-run review).** Pool: the cached
FY2017-18 any-error national mine
(research/methods/state_similarity_v2/era_validation_train1718_test19/raw_vocab/
raw_national.rds, 145,313 rules with cached train n / k; training window
established by the era-2 fresh-share replication plan of 2026-08-06 and the
cache-determinism check of 2026-08-07). The cache predates the 2026-08-08
benefit-reconstruction repair, so both its train stats and the held-out
evaluation use the archived pre-benmerge frame it was mined on
(archive_data/reg_model_data_pre_benmerge_2026-08-08.rds; build support
79,907 rows / 7,115 errors and test support match the cached artifact
exactly, asserted at runtime). Admission uses the shipped recipe on the
cached counts (pooled BH FDR 10% vs the cached stratum base rates AND
n >= 30; LCB = 99% Wilson), the identical construction behind the era-1
artifact: 50,869 of 145,313 rules admitted. Held-out FY2019: 39,221 rows,
3,931 errors (10.0% base rate).

Train-n band [30, 300], same columns:

| bucket | rules | med n | reach collapse | med d_raw | med d_lcb |
|---|---|---|---|---|---|
| <=2% | 213 | 107 | 36.2% | -0.043 | +0.023 |
| 2-5% | 305 | 135 | 8.5% | -0.052 | +0.015 |
| 5-15% | 538 | 128 | 1.7% | -0.037 | +0.030 |
| 15-50% | 690 | 127 | 1.2% | -0.025 | +0.045 |
| >50% | 457 | 131 | 0.2% | -0.024 | +0.045 |
| reference | 11,668 | 122 | 0.9% | -0.026 | +0.046 |

**What replicated, what did not.** Reach collapse replicates cleanly and is
the sharpest signature on both eras: 31.4% / 10.1% (era 1) and 36.2% / 8.5%
(era 2) of the two narrow buckets flag fewer than 10 held-out cases, vs
0.2-2.6% for every other bucket. The width gradient in d_raw replicates in
direction with attenuation: the narrow buckets are worst on both eras, but
their excess decay over the reference class is about -0.05 in era 1
(-0.069/-0.070 vs -0.017) and about -0.02 to -0.03 in era 2 (-0.043/-0.052
vs -0.026); era 1's wide-bucket-below-reference gap (-0.031 vs -0.017) does
not replicate (era 2 wide buckets sit at the reference level). The LCB
result is consistent on both eras and is a null worth recording: median
d_lcb stays NON-NEGATIVE in every bucket on both eras, i.e. the 99% LCB is
never underwater at the median even for the narrowest intervals. Narrow
rules keep only a fraction of the reference class's LCB headroom (+0.006 /
+0.009 vs +0.061 era 1; +0.023 / +0.015 vs +0.046 era 2), so they are the
zero-margin rules, but the case for a floor rests on the reach collapse and
the thinner margin, not on miscalibration.

**Caveats.** Bucketing is post hoc within a pre-registered evaluation (the
bucket edges were fixed in the design note before the run). The d_raw
gradient's size is era-dependent (attenuated on the older era). Band
medians summarize rules, not caseload: no budget-level readout exists yet,
and per the review NO width floor ships from these runs; calibrating one
requires the 49-state with/without-floor budget re-walk carrying the
within-state median + mean + harmed-tail companions. Delivered-list
exposure (census, research/methods/vocab_hygiene_census/): 466 two-sided dollar
intervals among 3,214 delivered core rules, 156 of them <= $10 wide.

**Artifacts.** research/methods/interval_width_decay/: design_note.md,
intervalwidth_decay_2024.R and _era2.R (regenerating scripts),
per_rule_decay_2024.csv / _era2.csv (per-rule),
decay_by_bucket_2024.csv / _era2.csv (all rules),
decay_by_bucket_trainband_2024.csv / _era2.csv (the primary tables above).
Census: research/methods/vocab_hygiene_census/census_vocab_hygiene.R and its CSVs.

**Section 40 addendum (2026-08-21, same day): the width floor cleared its
gate and shipped as delivery hygiene.** The 49-state with/without-floor
re-walk (research/methods/width_floor_rewalk/: design_note.md with the
pre-registered one-sided non-inferiority bar, width_floor_rewalk_v2.R,
runner; pre-run senior-statistician review APPROVE WITH CHANGES, applied)
walked three arms over the cached FY2022-23 benchmark pools and scored
them held-out on FY2024 at both budgets: unfiltered (asserted to reproduce
the committed benchmark, 98 of 98 cells at 1e-6), and the same blend with
rules dropped whose narrowest two-sided dollar interval has relative width
under 2% / under 5% (the section-40 definition verbatim), dropped BEFORE
the fill so the buffer refill replaces them. Result, per the mandatory
companions (paired within state, floor arm minus unfiltered):

| arm | budget | median d_prec | mean d_prec | harmed | median d_$ | mean d_$ | harmed | rules dropped (med) |
|---|---|---|---|---|---|---|---|---|
| floor02 | 5% | +0.0000 | +0.0004 | 0 | +0.0000 | +0.0005 | 0 | 193 |
| floor02 | 10% | +0.0000 | +0.0003 | 0 | +0.0000 | +0.0002 | 0 | 193 |
| floor05 | 5% | +0.0000 | +0.0024 | 0 | +0.0000 | +0.0012 | 0 | 634 |
| floor05 | 10% | +0.0000 | +0.0019 | 0 | +0.0000 | +0.0020 | 0 | 634 |

(every cell re-derived from research/methods/width_floor_rewalk/
per_state_paired.csv, the artifact of record.) Zero fill gaps in every one
of the 49 x 2 x 3 cells. The
pre-registered bar (median >= -0.005, mean >= -0.01, zero harmed, both
budgets, both metrics; preference 0.05 over 0.02) is cleared by BOTH
arms; per the stated preference the 5% FLOOR SHIPPED, implemented in the
workbook delivery transform
(1_excel_workbook/excel_rules_for_states/rule_selection.py, narrow_interval(), the
section-40 rel-width definition verbatim, dollar variables only,
ratio-boundary intervals exempt), with buffer refill at unchanged capacity
targets. Positive means are one-era observations per the pre-registration,
not improvement claims. Artifacts: research/methods/width_floor_rewalk/
{width_floor_results_2024.csv, per_state_paired.csv, summary.txt
(recovered from width_floor_rewalk.log; the in-script sink wrote an empty
file), design_note.md}; log width_floor_rewalk.log (untracked).

## 41. The v2.7 CPI step helps three years ahead, the gap that matches deployment, and is neutral one year ahead; the three frame refinements are kept for realism and are not separable from seed noise (2026-10-06)

> **Takeaway (about our pipeline).** Expressing every dollar amount in 2026
> prices (the CPI step shipped in v2.7) improves the state lists when the
> rules are applied three years after the data they were mined on, which is
> the gap that matches how the lists are used: the newest public data are
> FY2024, and states apply the rules to FY2027 cases. Against the same
> munging code with the CPI step switched off, three years ahead, list
> precision rises 7.0% (10% budget) and 7.3% (5% budget) and error dollars
> caught rise 13.8% and 16.2%, at all three seeds; one year ahead the step
> makes no difference (-0.1% and +1.1%). The three refinements made between
> the 09-25 and final frames (fiscal-year keying with an SUA-tier fix,
> October CPI values, the $10 SUA tolerance) are kept because they make the
> frame's dollar values more realistic; measured, each moved errors caught
> by less than a change of random seed moves them, in both windows. The
> final frame's small one-year-ahead shortfall against the 09-25 frame (21
> of 3,930 errors, at all three seeds) is not attributable to any one
> refinement and reverses three years ahead (+26 of 3,660).

**Question.** The final v2.7 frame's FY2024 benchmark came in slightly below
the 2026-09-25 frame's. Is that a mistake in the munging changes, and what
does each change do to held-out list performance?

**Frames compared** (same 231,619 cases in the same order; hashes are the
first 16 hex digits of sha256):

| Frame | Hash | What it is |
|---|---|---|
| CPI-off | 2093ce1e7a817208 | the final frame's munging code with its `cpi_inflate_vars` switch off (built 2026-10-03); frame check: every column outside the CPI block identical to the final frame, raw dollar inputs equal to the final frame's review-year copies (`archive_data/frame_check_cpioff_2026-10-03.log`) |
| 09-25 | c4f715f59aef8291 | annual-average CPI keyed on the review month's calendar year |
| 09-28 | fdbc4508a2136370 | step 1: CPI keyed on fiscal year, and the SUA tier computed on review-year amounts (439 FY2022-24 rows move from tier 2 to tier 1) |
| 09-29 | a0fd4f4dd643a0b2 | step 2: October CPI values instead of annual averages |
| final | 1dbe8733ad0f30bc | step 3: the $10 SUA-tier tolerance (593 FY2022-24 rows move from tier 1 to tier 2) |

"The CPI step alone" is final minus CPI-off. The three steps are measured in
order, each with the earlier changes in place, so they add up to final minus
09-25. Step 1 bundles two changes.

**Recipe and design.** Each frame is mined at seeds 117, 118 and 119 with the
shipped recipe read by name from the benchmark scripts (xgboost 1000 rounds
plus ranger 1000 trees, depth 4; 19-feature vocabulary; one BH pass at FDR
10% with n >= 30; 99% Wilson LCB ordering; mismatch-artifact tag; fresh-share
fill walk at 0.50 with buffer to 3x). National pool only: each of 49 states'
lists is the national pool walked against that state's training-year rows
and scored on its test-year rows, at the 5% and 10% budgets. State pools are
left out (in the FY2024 v2.7 benchmark arms they supplied 22 of 1,459 and 17
of 1,531 core rules at 5%), so the numbers do not carry to the blended
benchmark. The frame is any-error, so frame-relative and any-error precision
coincide. Two windows, both true future years:

| Window | Training | Test | Lists flag (5% / 10%) |
|---|---|---|---|
| one year ahead | FY2022-23: 76,031 rows, 8,397 errors | FY2024: 39,528 rows, 4,764 errors | 1,949 / 3,930 cases |
| three years ahead | FY2017-19: 116,060 rows, 10,920 errors | FY2022: 36,851 rows, 3,985 errors | 1,822 / 3,660 cases |

Checks: re-mining seed 117 reproduced the v2.7 benchmark's cached national
pools exactly for the 09-25, final and 09-21 (no CPI step, older code)
frames; the national-only walk reproduced the benchmark in 8 of 8 cells for
the four states whose own pool is empty. In the three-year window the
seed-117 pools for the final and 09-28 frames are the cached benchmark pools
(same recipe and frames, verified by hash). Two fresh statistician reviews
revised the design before launch (window certificate, cut-off, step-1
labelling).

**The CPI step alone** (final minus CPI-off; precision by seed 117 / 118 / 119):

| Window | Budget | CPI-off | Final | Errors caught, change | Relative precision | Relative error dollars |
|---|---|---|---|---|---|---|
| one year ahead | 10% | 0.2929 / 0.3013 / 0.2936 | 0.2913 / 0.2967 / 0.2985 | -6 / -18 / +19 | -0.1% | +0.0% |
| one year ahead | 5% | 0.3345 / 0.3335 / 0.3402 | 0.3391 / 0.3412 / 0.3391 | +9 / +15 / -2 | +1.1% | +0.7% |
| three years ahead | 10% | 0.2377 / 0.2377 / 0.2361 | 0.2585 / 0.2467 / 0.2557 | +76 / +33 / +72 | +7.0% | +13.8% |
| three years ahead | 5% | 0.2503 / 0.2563 / 0.2640 | 0.2794 / 0.2680 / 0.2794 | +53 / +21 / +28 | +7.3% | +16.2% |

- Three years ahead, all three final values exceed all three CPI-off values
  at both budgets. At 10%, 23-34 states gain and 13-17 lose (harmed / helped
  beyond 0.05: 2/14, 5/8, 2/11); at 5%, 23-28 gain and 10-16 lose (5/16,
  9/11, 5/16). The 10% lists catch $157,727-$168,419 of the FY2022 sample's
  $639,790 in error dollars against $141,702-$147,235 without the CPI step
  (25.7% of error dollars against 22.5%).
- One year ahead, the paired state changes are centered on zero (states up /
  down at 10%: 21/19, 18/20, 21/21; harmed / helped 4/4, 4/4, 3/6).
- Rule level: the share of the top 1,000 rules whose test-year precision
  falls below their own 99% bound is 0.54-0.56 with the CPI step against
  0.62-0.66 without it three years ahead, and 0.30-0.31 against 0.31-0.33 one
  year ahead.

**The three refinements** (change in errors caught at the 10% budget, by
seed; steps 1 and 2 ran at two seeds in the three-year window):

| Step | One year ahead | Three years ahead |
|---|---|---|
| 1: fiscal-year keying + SUA-tier fix | -36 / +13 / +16 (mean -2.3) | +4 / +15 (mean +9.5) |
| 2: October CPI values | +23 / -17 / -26 (mean -6.7) | -7 / -4 (mean -5.5) |
| 3: $10 SUA tolerance | -22 / -15 / +1 (mean -12.0) | +35 / +8 / -16 (mean +9.0) |
| 1-3 together (final minus 09-25) | -35 / -19 / -9 (mean -21.0) | +32 / +19 (mean +25.5) |

- Yardstick: within one frame, the three seeds' errors caught at 10% span 5
  to 54 (one year ahead) and 6 to 57 (three years ahead), depending on the
  frame. No single step's change exceeds that, and steps 1 and 3 change sign
  between the windows.
- At the 5% budget the steps are equally mixed (mean change in errors, one
  year ahead: +1.7, -6.0, -0.3; three years ahead: +5.0, +15.5, -4.0).
- The one separation among the steps is at the rule level, one year ahead:
  step 1 raised the share of the top 1,000 rules falling below their bound
  from 0.25-0.26 to 0.30-0.34 at all three seeds, and step 2 recovered part
  of it. It did not reach the lists.

**Replication and pre-registration status.** The one statistic named before
the first run (pooled precision of the 10% lists, final below 09-25 at all
three seeds, one year ahead) met its rule: 0.2913 / 0.2967 / 0.2985 against
0.3003 / 0.3015 / 0.3008. Because seed 117 was the draw that raised the
question, the chance of that ordering under no difference was about 1 in 10.
The decomposition did not attribute it to any one step, and the three-year
window reversed it. Everything else is descriptive, read against seed
spread.

**Decision (2026-10-06).** The three-years-ahead window is the one that
matches deployment: the lists are mined on FY2022-24, the newest public
data, and states apply them to FY2027 cases, a gap of three years or more.
The CPI step and the three refinements all stay in the frame. The
refinements are kept because they make the frame's dollar values more
realistic, a judgment about data correctness; this finding shows they cost
nothing measurable in either window.

**Caveats.** National-pool lists only, one test year per window; three
seeds per frame, two for steps 1 and 2 in the three-year window; step 1
bundles the fiscal-year keying with the SUA-tier fix; the steps were
measured in one order. An earlier exploratory test (national-only, CPI frame
against the pre-CPI frame, two seeds, 2026-09-21;
`research/methods/cpi_inflate_test/findings_draft_2026-09-24.md`) found its clearest
list-level effect in the same three-year window. The 09-21 frame (no CPI
step, older code) ran at seed 117 only: 0.2931 at 10% and 0.3279 at 5% one
year ahead.

**Artifacts.** `research/methods/v270_seed_replicates/` (`design_note.md`; scripts
`common.R`, `mine_national_seed.R`, `score_pool.R`, `readout.R`,
`readout_window.R`, `cpi_summary.R`, `frame_check_cpioff.R`; chains
`run_seed_replicates.sh`, `run_decomposition.sh`, `run_fy2022.sh`; outputs
`states_*.csv`, `rules_*.rds`, `readout.md`, `fy2022/readout.md`,
`cpi_summary_by_seed.csv`, `cpi_summary_contrasts.csv`). Frames in
`archive_data/` (gitignored; hashes above).

## 42. BBCE-limit features on the national lists, three years ahead: no gain found in a ranger-only screen; deprioritized, not retired (2026-10-25)

> **Takeaway (about our pipeline).** Adding the state's BBCE gross income
> limit, a household's distance to it, or income as a percent of poverty to
> the 19 shipped features did not improve the national state lists three
> years ahead, in a screen run with ranger alone. The best arm (income as a
> percent of poverty plus the limit, with ranger trying 3 features per split
> instead of 2) caught 499 errors at the 5% budget and 941 at 10%, averaged
> over three seeds, against 495 and 915 for the shipped features at the same
> setting and 501 and 907 for the shipped setting. Those gains are inside
> seed noise, and at 5% the gain turns negative on the two seeds that did
> not select the arm. The question is deprioritized, not retired: the
> xgboost + ranger engines that ship and the one-year-ahead window were not
> run.

**Question.** Mined on FY2017-19 and scored on FY2022, do the national-only
state lists catch more FY2022 errors when the forest can also split on the
state's BBCE gross income limit, on a household's distance to that limit, or
on income as a percent of poverty together with the limit, than with the
shipped 19 features alone? Follow-ups asked whether a larger ranger mtry
(the number of features tried at each split; the pipeline ships with 2)
lets the forest pair the limit with the income measure, and whether six
"light" state options help.

**Arms.** A = the shipped 19 features (they already include the BBCE yes/no
flag `bbce_state_i`). B = A + `dist_to_limit_pts`. C = A +
`bbce_limit_pct`. D = A + both. E = A + `gross_pov_pct` + `bbce_limit_pct`,
so the forest can form the distance itself. T1 = A + six light state
options as eight columns (`smd_gap_dollars`, `smd_i`, `esap_i`,
`cap_standard_i`, `cap_modified_i`, `county_admin_i`, `se_other_method_i`,
`tba_i`). Definitions: `gross_pov_pct` is reconstructed review-year gross
income (`rawearn_nominal + rawunearn_nominal`, not CPI-adjusted) as a
percent of the HHS poverty guideline for the unit size, fiscal year t paired
with guideline year t-1 (that pairing reproduces the QC file's TPOV within
1 point on 99.96% or more of cases each year); `bbce_limit_pct` is the
state's general BBCE gross limit that fiscal year (130 where the state has
no BBCE); `dist_to_limit_pts` is their difference. The general limit is
used for every household (5-8 BBCE states a year give elderly/disabled
households 200%).

**Design.** Ranger alone (1,000 trees, depth 4, min node 20), so no arm is
compared with the xgboost + ranger pools on record; strata 1 / 2-3 / 4+;
admission one BH pass at FDR 10% against the stratum base rate with
n >= 30, ordered on the 99% Wilson lower bound; the shipped national-only
builder's two gates (mismatch-share tag and income-pile tag, each at 0.25;
tagged rules dropped before the fill); national pool only, the shipped fill
walk, 49 states, budgets of 5% and 10% of each state's FY2022 caseload.
Frame f1016 (staging-v2.7, hash ba1f9626). Training FY2017-19: 116,060
rows, 10,920 errors (size 1: 63,064 / 4,069; 2-3: 34,376 / 3,888; 4+:
18,620 / 2,963). Test FY2022, a true future year three years ahead (the
deployment gap, §41): 36,851 rows, 3,985 errors, base rate 0.108. Every
list is also scored on the cases outside the reconstruction income piles
(427 FY2022 pile rows with 135 errors removed), which stands in for a
state's own file. A shared seed does not pair two arms: a different
feature list or mtry changes all of ranger's draws.

Three nights. Night 1 (2026-10-22): A-E at mtry 2, seed 117, plus A at
seed 118. Night 2 (2026-10-23): A, D, E at mtry 3 and 4, A at mtry 4 seed
118, T1 at mtry 2. The screen for spending more seeds on an arm: beat A at
mtry 2 by more than 25 errors at 5% and 57 at 10% (the largest three-seed
range on xgboost + ranger pools in this window), non-pile change of the
same sign, median and mean state change positive, harmed <= helped. Night 3
(2026-10-24): A and E at mtry 2 and 3, seeds 117-119, in two windows.
Pre-set reading rule: a contrast holds in a window when, at both budgets,
the seed-mean gain in errors caught is positive and more than twice its
standard error (the larger of the cells' own and the within-mtry pooled
one), the non-pile gain is positive, the median and mean state precision
changes are positive, and no more states lose by more than 0.05 than gain
by that much. E at mtry 3 goes on to an xgboost + ranger test only if it
holds in both windows AND its FY2022 gain on seeds 118-119 alone is
positive at both budgets (seed 117 is the draw that selected it on night 2).

**Results, nights 1-2** (one draw each; errors caught summed over the 49
lists, about 1,822 flags at 5% and 3,660 at 10%):

| Arm | mtry | Seed | 5% errors | 10% errors | 5% precision | 10% precision |
|---|---|---|---|---|---|---|
| A (shipped) | 2 | 117 | 504 | 902 | 0.2766 | 0.2464 |
| A (shipped) | 2 | 118 | 498 | 911 | 0.2735 | 0.2489 |
| B | 2 | 117 | 480 | 923 | 0.2636 | 0.2522 |
| C | 2 | 117 | 475 | 917 | 0.2607 | 0.2505 |
| D | 2 | 117 | 491 | 881 | 0.2696 | 0.2407 |
| E | 2 | 117 | 502 | 897 | 0.2757 | 0.2451 |
| T1 | 2 | 117 | 483 | 888 | 0.2651 | 0.2426 |
| A | 3 | 117 | 497 | 930 | 0.2728 | 0.2541 |
| D | 3 | 117 | 502 | 954 | 0.2755 | 0.2607 |
| E | 3 | 117 | 514 | 972 | 0.2821 | 0.2656 |
| A | 4 | 117 | 492 | 903 | 0.2700 | 0.2467 |
| A | 4 | 118 | 512 | 947 | 0.2810 | 0.2587 |
| D | 4 | 117 | 508 | 908 | 0.2788 | 0.2481 |
| E | 4 | 117 | 520 | 913 | 0.2854 | 0.2495 |

No arm cleared the screen. The closest, E at mtry 3, was +10 / +70 over A
at mtry 2 seed 117 (non-pile +8 / +54; 31 states up, 13 down at 10%): it
passed at 10% only. Seed noise is larger at higher mtry: A moved 6 / 9
between seeds at mtry 2 and 20 / 44 at mtry 4, and A at mtry 4 seed 117
drew low, which accounts for most of D's and E's apparent gains over A at
mtry 4.

**Results, night 3** (FY2022 window; errors caught by seed, and seed means):

| Cell | Seeds | 5% errors | 5% mean | 10% errors | 10% mean | Precision, 5% / 10% (mean) | Dollar recall, 5% / 10% (mean) |
|---|---|---|---|---|---|---|---|
| A, mtry 2 (ships) | 117, 118 | 504, 498 | 501.0 | 902, 911 | 906.5 | 0.2751 / 0.2477 | 0.1246 / 0.2380 |
| A, mtry 3 | 117-119 | 497, 494, 495 | 495.3 | 930, 911, 904 | 915.0 | 0.2719 / 0.2500 | 0.1241 / 0.2378 |
| E, mtry 3 | 117-119 | 514, 485, 498 | 499.0 | 972, 909, 941 | 940.7 | 0.2739 / 0.2570 | 0.1250 / 0.2427 |
| E, mtry 2 | 117 | 502 | 502.0 | 897 | 897.0 | 0.2757 / 0.2451 | 0.1227 / 0.2314 |

At 5%, the shipped setting's 501 errors are 12.6% of FY2022's 3,985 errors,
at a precision of 0.275, 2.5 times the 0.108 base rate. E minus A, both at
mtry 3:

| Reading | Budget | Gain | SE | Non-pile gain | Median / mean state precision change | States up / down | Worse / better by > 0.05 | Holds |
|---|---|---|---|---|---|---|---|---|
| Seeds 117-119 | 5% | +3.7 | 8.4 | +6.7 | 0.000 / -0.0030 | 21 / 22 | 5 / 5 | no |
| Seeds 117-119 | 10% | +25.7 | 19.8 | +24.7 | +0.006 / +0.0066 | 27 / 20 | 0 / 3 | no |
| Seeds 118-119 | 5% | -3.0 | 6.5 | -4 | 0.000 / -0.0029 | 21 / 21 | 8 / 4 | no |
| Seeds 118-119 | 10% | +17.5 | 16.4 | +19 | 0.000 / +0.0052 | 24 / 22 | 1 / 3 | no |

Neither reading holds, and the go-on condition fails at 5% on seeds 118-119.
Against the shipped setting (A at mtry 2, two seeds), E at mtry 3 is -2.0 /
+34.2 and A at mtry 3 alone is -5.7 / +8.5, both inside the night-1 screen.
The A-at-mtry-2 and E-at-mtry-2 cells have two seeds and one (seed 119 of
each, and seed 118 of E, were never run), so the readout computes no formal
contrast against them.

Subgroups (E at mtry 3 minus A at mtry 2, seed means, 5% / 10%): the 15
states in a minority regime in FY2022 (no BBCE, or BBCE at 130%) +4.0 /
+15.7; the 10 states whose limit or BBCE status in FY2022 differs from a
training year -5.8 / +4.5.

**The rules.** Among each arm's 1,000 best-ranked visible rules, FY2022
precision (errors among the cases the rules flag, flag-weighted) was 0.2709
for A at mtry 2 (two seeds), 0.2855 for A at mtry 3 and 0.2788 for E at
mtry 3 (three seeds each). In E at mtry 3, the 323 top rules using an added
feature ran at 0.2749 against 0.2806 for the rest; the same ordering held
on nights 1-2 (E at mtry 2: 0.2616 vs 0.2695; E at mtry 4: 0.286 vs 0.287).
Higher mtry raises top-rule precision (A: 0.271 at mtry 2, 0.286 at 3,
0.292 at 4) without raising the lists, and roughly doubles the rules the
pile gate removes (822, 1,304, 1,637 at seed 117).

**Light state options (T1, one draw).** -21 / -14 against A at mtry 2
(non-pile -28 / -16; 15 states up and 25 down at 5%). In the 20 states
whose light options in FY2022 differ from some training year: -10 / -3. In
the 8 states whose standard medical deduction is below the Medicare Part B
premium minus $35: -7 / -3. The forests used the options often (the SMD gap
appears in 3,541 visible rules), and 22 of T1's top 1,000 rules are limited
to a group of states without beating that group's own training error rate
in their household-size stratum; no other arm had any.

**What did not move.** Every limit-feature arm at mtry 2 (B -24 / +21, C
-29 / +15, D -13 / -21, E -2 / -5 against A, one draw each); mtry alone on
the shipped features (mtry 3 three-seed mean -5.7 / +8.5; mtry 4 one draw
-12 / +1); dollar recall (E minus A at mtry 3, +0.001 / +0.005).

**Status and decision (2026-10-25).** We closed the study with mtry at 2
and the limit features out of the vocabulary. The record does not refute
the features: at 10%, E at mtry 3 led A at mtry 3 on the three-seed mean
and on the non-pile reading, though inside a seed spread (909-972) wider
than the gain. Not tested: the xgboost + ranger pair that ships; the
one-year-ahead window (mine FY2022-23, score FY2024), whose twelve runs
were lost to a Windows Update restart at 23:29 on 2026-10-24 and were not
re-run because, under the pre-set rule, they could not have sent E forward;
a state's own case file; household-specific limits (the elderly/disabled
200% limit).

**Caveats.** Ranger alone, so the arms' absolute numbers are not comparable
with the shipped xgboost + ranger lists; one test year; one to three seeds
per cell, so each standard error rests on one or two degrees of freedom and
the rule is a yardstick for the next run, not a significance test; E at
mtry 3 was selected as the best of eleven night-1-2 arms, and its seed-117
draw is in the three-seed reading. Not pre-registered as a confirmatory
test; each night's design note was reviewed (senior-statistician skill)
before launch. E at mtry 3 seeds 118-119 were scored from their saved pools
on 2026-10-25 after the restart (`logs_night3/*_resume.log`).

**Artifacts.** `research/methods/bbce_limit_features/` on staging-v2.7 (worktree
`snap_qc_v27`, uncommitted as of 2026-10-25): `design_note.md` (all three
nights and the close), `common.R`, `run_arm.R`, `light_support.R`,
`light_subgroups.csv`, chains `run_chain.sh`, `run_chain_night2.sh`,
`run_chain_night3.sh`; readouts `readout.R` -> `readout.md`,
`readout_night2.R` -> `readout_night2.md`, `readout_night3.R` ->
`readout_night3.md`; outputs `states_*.csv`, `rules_*.rds`, `pools/`;
logs `logs/`, `logs_night2/`, `logs_night3/`. Lookups:
`additional_data/poverty_guidelines.csv` (new), `bbce_income.csv`,
`snap_state_options_all_years.csv`, `standard_medical_deductions.csv`.

## 43. Exploratory: case scoring by rule votes, FY2019 exploration window: a 300-rule vote score finds about half again as many error dollars per reviewed case as issued benefit times the base rate; the gain flattens past 300 rules (2026-10-28)

> **Takeaway (about our pipeline).** Cases were ranked by expected error
> dollars, built from how many of 300 national rules flag each case. In each
> state's top 5% of FY2019 cases, that ranking found $43-45 in error dollars
> per reviewed case. Ranking by issued benefit times the household-size
> group's error rate found $29-30, and random order $12.39. The vote score's
> gain is 43-54% in dollars and 81-87% in precision: 29-30% of its reviewed
> cases are errors, against 16.0%, with a base rate of 10.1%. The rules were
> mined one year earlier, on FY2017-18. The gain rises from 28% at 100 rules
> to 45% at 300, then stays at 46-50% through 900, within seed noise. This
> is the exploration window of a pre-registered study. The deciding test is
> not yet run: rules mined on FY2017-19, scored on FY2022 with the curve
> carried unchanged.

**Question.** Issues #16 and #21 propose that the workbook rank cases by
expected error dollars rather than by a rule list. The number of rule groups
that flag a case gives its probability of error, and a separate model gives
the error's size. Does that ranking find at least 20% more error dollars per
reviewed case than the simple ordering?

This section reports the exploration window. It fixes the score's
specification and measures how large a gain the confirmation can detect.
Design note: `research/methods/vote_scoring/design_note.md` (reviewed 2026-10-27;
plan doc "Case scoring by rule votes: proposed plan", revised 2026-10-22).

**Terms.**
- **Simple ordering:** issued benefit times the household-size group's
  over-threshold error rate in the mining years (FY2017-18). Every arm is
  compared with it.
- **Rule groups:** built within each household-size group (1 / 2-3 / 4+).
  - The candidates are the national pool's top 1,000 admitted rules in 99%
    Wilson LCB order. Rules tagged as mismatch artifacts are dropped first
    (98 of 53,402 in seed 117).
  - A rule joins the first existing group whose leading rule shares more
    than half of their combined flagged mining-year cases (Jaccard > 0.5).
    Otherwise it starts a new group.
  - The top 1,000 rules form 1,046-1,080 groups per seed.
- **R:** the workbook's rule count, allotted in equal shares (R/3) to each
  household-size group.
- **Vote:** two definitions were candidates.
  - *Representative:* the number of the top R/3 groups whose leading rule
    flags the case.
  - *Any member:* a group counts when any of its member rules flags the
    case. Whole groups are taken in rank order while their members total at
    most R/3.
- **Score:** P(error) times expected error size.
  - P(error) comes from an isotonic curve of error rate by vote, fitted by
    household-size group. Vote bins with fewer than 50 errors are pooled
    into the next lower bin.
  - Error size comes from a gamma regression (log link) on error cases.
- **Readout:** each state takes its top 5% of FY2019 cases, and the flagged
  cases (1,911) are pooled nationally.
  - Dollars per reviewed case is error dollars over cases reviewed.
  - Precision is errors over cases reviewed.
  - Dollar recall is error dollars found over all FY2019 error dollars.
  - Gain is the ratio to the simple ordering, minus 1.

**Design.**
- **Frame:** v2.7 final (`1dbe8733ad0f30bc`), with the official
  (over-threshold) error label.
- **Mining:** FY2017-18 (77,905 cases, 7,048 errors), at seeds 117, 118 and
  119, about 50 minutes per seed. The recipe is the shipped one: xgboost
  1,000 rounds plus ranger 1,000 trees, the 19-feature vocabulary, and BH at
  FDR 10% with n >= 30.
- **Fitting and judging:** FY2019 (38,155 cases, 3,872 errors, 49 states).
  This is a true future year, one year past the rules.
- **Out of fold:** five folds of states, so each state is scored by fits
  made on the other states.
- **Prior use of FY2019:** only to tune issue #21's one-state score.

**Choices, made on seed 117 in a pre-declared order.**

| Step | Candidates | Result | Chosen |
|---|---|---|---|
| 1. Vote definition at R = 300 (log-loss) | any member / representative | 0.3133 / 0.3091 | representative |
| 2. P(error) form (log-loss) | vote curve / best flagging rule's LCB (isotonic) / base rate alone | 0.3091 / 0.3103 / 0.3217 | vote curve |
| 3. Error-size model (gamma deviance, 3,872 errors) | size-group means / log benefit + exact household size / the same + vote | 1,379 / 1,309 / 1,302 | benefit + size + vote |
| 4. Rule count (top-5% $ per reviewed case) | R = 100 / 200 / 300 | $37.15 / $41.26 / $44.96 | 300 (the smallest within 5% of R = 300) |

Under "any member", whole groups count toward the cap, so the cap is never
filled:
- at R = 300 it used 237-257 rules in 47-64 groups;
- at R = 100 it used 67-86 rules, with only 2-5 groups in the 2-3 size
  group.

**The fitted curve (seed 117).** FY2019 error rate by representative vote at
R = 300:

| Size group | Vote 0 | Rising bins (vote) | Top bin |
|---|---|---|---|
| 1 | 0.056 (19,671 cases) | 0.134 (1), 0.150 (2-4), 0.225 (5-6), 0.302 (7-9), 0.403 (10-12), 0.487 (13-20) | 0.853 at 21+ (61 cases, 52 errors) |
| 2-3 | 0.112 (9,865) | 0.178 (1), 0.198 (2-5) | 0.370 at 6+ (181 cases, 67 errors) |
| 4+ | 0.151 (4,618) | 0.228 (1-2) | 0.319 at 3+ (408 cases, 130 errors; raw 0.354 at 3-4 and 0.276 at 5+, pooled by the isotonic fit) |

The top bins hold 0, 1 and 3 reconstruction-artifact rows: cases issued at
or above the maximum benefit whose rebuilt benefit falls below it.

**Results by rule count.**
- **Vote:** representative.
- **Figures:** seed means, with the three-seed range of the gain.
- **Reviewed:** 1,911 cases, each state's top 5% of FY2019.
- **Post hoc:** sizes above 300 were scored after the choices were made.

| Rules | Cases flagged by any rule | Precision | Dollar recall | $ per reviewed case | Gain in $ (range) | Gain in precision |
|---|---|---|---|---|---|---|
| 100 | 5.0% | 0.267 | 0.154 | $38.18 | 28% (25-33%) | 67% |
| 200 | 8.2% | 0.287 | 0.168 | $41.47 | 39% (37-42%) | 80% |
| 300 | 11.1% | 0.293 | 0.175 | $43.35 | 45% (43-50%) | 84% |
| 400 | 14.9% | 0.296 | 0.176 | $43.48 | 46% (43-48%) | 86% |
| 500 | 18.0% | 0.296 | 0.177 | $43.75 | 47% (46-47%) | 85% |
| 600 | 21.9% | 0.298 | 0.177 | $43.84 | 47% (46-47%) | 87% |
| 750 | 26.8% | 0.299 | 0.181 | $44.69 | 50% (48-52%) | 87% |
| 900 | 31.4% | 0.300 | 0.179 | $44.22 | 48% (46-49%) | 88% |
| Simple ordering | | 0.160 (305 errors) | 0.121 | $29.85 | | |
| Random order | | 0.101 (base rate) | | $12.39 | | |

- **What did not move.** Past 300 rules, the gain changes by less than the
  3-7 point spread between seeds.
  - More rules keep improving the curve's log-loss: 0.3085 at 300, 0.3012
    at 900 (seed means).
  - They also reach more cases, but those cases sit mostly below each
    state's top 5%.
  - The 10% budget was not measured.
- **Close calls.**
  - The best-flagging-LCB form came within 0.0012 of the vote curve in
    log-loss.
  - Adding the vote to the error-size model lowered gamma deviance by 8
    (1,309 to 1,302). Adding benefit and household size to the size-group
    means lowered it by 70.
- **Tie-breaking noise.** The simple ordering has many tied scores. Two runs
  with different random tie-breaks gave it $29.13 and $29.85 per reviewed
  case. The same change moved seed 117's gain at R = 300 from 54% to 50%.

**Gain at the chosen specification and the minimum detectable gain.** These
figures come from the exploration run (`explore_gain_by_seed.csv`,
`explore_mdg.csv`).
- **Gains by seed:** 54%, 47% and 46% at seeds 117-119 ($44.84, $42.74 and
  $42.57, against $29.13).
- **Without artifact rows:** 51%, 49% and 47%, with those rows dropped from
  both ranking and totals. Artifact rows supply 1.2-2.6% of the score's
  top-5% dollars, against 5.6% of the simple ordering's.
- **Paired bootstrap SE of the gain:** 9.7 points (seed 117, 2,000
  within-state resamples, scores held fixed). The 95% range runs from 30% to
  68%. The between-seed SD is 4.3 points.
- **Minimum detectable gain** against the study's bar (a gain of at least
  20%, with the 95% low end above 20%):
  - 39% at 50% power;
  - 47% at 80% power;
  - 51% at 80% power, counting between-seed variance.

**Status.**
- **Design:** pre-registered and statistically reviewed (2026-10-27).
- **This window:** exploration only. No bar applies here, and no adoption
  follows from it.
- **Confirmation:** both windows are unopened.
  - Rules mined on FY2017-19, scored on FY2022: this one decides.
  - Rules mined on FY2022-23, scored on FY2024: this one must agree.
- **Pool check:** all six confirmation pools were checked. For 300 sampled
  rules in each, n and k re-derive exactly on the pool's mining years.

**Caveats.**
- **Same-year fit.** The curve and the error-size model are fitted on
  FY2019 itself. That is out of fold by state, but within the same year, so
  the FY2019 gain is optimistic.
- **Rule age.** The rules are one year old here. The deciding window is
  three years past its rules, with the curve carried from FY2019 unchanged.
  Both should shrink the gain.
- **Power.** A true gain smaller than about 47% will likely miss the strict
  bar at confirmation, even if it is real.
- **Post-hoc sizes.** Rule counts above 300 were not declared candidates.
  The specification stays at 300.

**Artifacts.** All under `research/methods/vote_scoring/`:
- **Design note:** `design_note.md`.
- **Scripts:** `explore_fy2019.R`, `vote_groups.R`, `posthoc_rules_curve.R`,
  `explore_checks.R`, `noise_check.R`.
- **Outputs in `fy2019/`:** `explore_sizes.csv`, `explore_logloss.csv`,
  `explore_size_deviance.csv`, `explore_rules.csv`,
  `explore_gain_by_seed.csv`, `explore_mdg.csv`, `explore_curves.csv`,
  `posthoc_rules_curve.csv`, and the frozen fits
  `frozen_seed{117,118,119}.rds`.
- **Logs:** `fy2019/logs/`.
- **Pools:** `fy2019/pools/`, mined by
  `research/methods/v270_seed_replicates/mine_national_seed.R` with
  `SR_WINDOW=fy2019`, runner `run_fy2019_mines.cmd`.

## 44. Case scoring by rule votes, confirmation: three years ahead the vote score finds 28% more error dollars per reviewed case at each state's top 5% (95% 6-49%), short of the pre-set bar; one year ahead 42%; shipped by the project lead's decision on the interval above zero (2026-10-29)

> **Takeaway (about our pipeline).** Rules mined on FY2017-19 were scored
> on FY2022, with the vote curve and error-size model carried unchanged from
> FY2019. In each state's top 5%, the vote score found $56.73 of error per
> reviewed case; issued benefit times the base rate found $44.43. The gain is
> 28% (seeds 30, 21 and 32%; 95% interval 6% to 49%). The pre-registered bar
> needed the interval's low end above 20%, and it was not. One year ahead
> (FY2022-23 rules on FY2024) the gain was 42% (24% to 60%). Neither window
> shows harm to individual states. On 2026-10-29, after the readout, Eric
> decided to ship the score because the interval lies above zero. That
> departs from the pre-set rule, and both readings are recorded here.

**Question and design.** As in section 43 and
`research/methods/vote_scoring/design_note.md`: the representative vote over 300
national rules (100 per household-size group), an isotonic vote curve and a
gamma error-size model fitted on FY2019 and frozen, at seeds 117-119. The
deciding window mines FY2017-19 (116,060 cases) and scores FY2022 (36,851
cases, 3,985 errors, 49 states). The agreeing window mines FY2022-23 (76,031
cases) and scores FY2024 (39,528 cases, 4,764 errors). The 300 rules flag
12-14% of test-year cases. The bootstrap uses 2,000 draws per seed, refitting
the curve and size model on resampled FY2019; the harm null uses 200
permutations of the vote within size group x benefit decile.

**Bars.**

| Bar | Result | |
|---|---|---|
| 1. Three years ahead, gain >= 20% with 95% low end > 20% | 27.6% (30.2 / 21.3 / 31.5%); 95% 5.9% to 49.4% | fail |
| 2. Same, reconstruction-artifact rows dropped | 35.7%; 95% 6.0% to 65.3% | fail |
| 3. One year ahead, gain > 0 | 41.9% (39.6 / 46.6 / 39.5%); 95% 23.8% to 60.1% | pass |
| 4. Harm count at or below the null's 95th percentile, 5% and 10% | FY2022: 4.7 vs 24.7, 6.3 vs 27.3; FY2024: 5.3 vs 20.0, 2.0 vs 24.7 | pass |
| 5. Companions do not contradict | within-state mean change in dollar recall at 5%: +0.035 to +0.058 (FY2022), +0.056 to +0.068 (FY2024); states up 31-34 and 38-40 of 49 | pass |

**Gain over the simple ordering by budget** (seed means, error $ per reviewed
case):

| Budget | FY2022 score | FY2022 simple | Gain | FY2024 score | FY2024 simple | Gain |
|---|---|---|---|---|---|---|
| 1% | $80.36 | $56.66 | 42% | $117.50 | $65.79 | 79% |
| 2% | $71.65 | $50.26 | 43% | $104.69 | $63.55 | 65% |
| 5% | $56.73 | $44.43 | 28% | $82.24 | $57.95 | 42% |
| 10% | $46.62 | $41.18 | 13% | $68.05 | $52.58 | 29% |

**Against the other arms at 5%** (error $ per reviewed case; precision):

| Arm | FY2022 | FY2024 |
|---|---|---|
| Reference: two-part xgboost on all 19 inputs, by size group | $65.26; 0.327 | $91.66; 0.371 |
| Reference: ridge on the same 300 rules + size group | $58.56; 0.303 | $82.86; 0.369 |
| Vote score (curve x size) | $56.73; 0.284 | $82.24; 0.348 |
| Raw vote, benefit tie-break | $49.39; 0.277 | $80.74; 0.370 |
| Highest LCB among flagging rules | $41.63; 0.249 | $69.63; 0.333 |
| Simple ordering | $44.43; 0.180 | $57.95; 0.202 |
| Random | $17.43; 0.112 | $20.54; 0.121 |

- Learned weights on the 300 rules (ridge) add 1-3% over equal votes.
- A full model on all inputs adds 11-15% over the vote score. It is a
  reference, not a workbook candidate.
- Ranking by the best flagging rule's LCB trails the vote score by 15-27%
  and, at 5% three years ahead, trails the simple ordering.

**Secondaries** (Holm, family alpha 0.05). The error rate rises with the
vote in every window x size group (trend z 6.1 to 38.0; Holm p 1.4e-9). The
vote adds to error size (z 4.7 and 7.4; Holm p 1.6e-6).

**Carry-over of the curve** (seed means; relative risk = bin rate over the
vote-0 rate in the same size group):

| Size group | Vote-0 rate FY2019 / FY2022 / FY2024 | Vote-1 RR FY2019 / FY2022 / FY2024 | Top-bin RR FY2019 / FY2022 / FY2024 |
|---|---|---|---|
| 1 | 0.055 / 0.061 / 0.066 | 2.46 / 2.20 / 1.99 | 15.0 / 8.9 / 11.6 (votes 19-21+) |
| 2-3 | 0.110 / 0.122 / 0.131 | 1.64 / 1.74 / 1.91 | 3.1 / 3.8 / 3.7 (6+) |
| 4+ | 0.152 / 0.171 / 0.181 | 1.43 / 1.42 / 1.42 | 2.0 / 1.7 / 1.9 (4-5+) |

- Levels drift up 10-20% between the curve year and the test year. Relative
  risks hold, except in the top one-person bin, which holds only 29-64 test
  cases three years ahead.
- Observed error dollars per case were 1.37 times the carried score's
  expectation in FY2022 and 1.70 times in FY2024 (calibration by score
  decile).
- Between-state variance of the vote-0 rate is 2-6 times binomial noise. In
  flagged bins with at least 20 states it is a median 1.3 (FY2022) and 1.5
  (FY2024) times.

**What each state's top 5% looks like** (descriptive, computed after the
readout with `top5_profile.R`; seed means unless noted):

| | FY2022 | FY2024 |
|---|---|---|
| Cases listed, median state | 40 (range 6-50) | 42 (range 13-52) |
| Votes on the first case, median (middle 80% of states) | 18 (6-34) | 15 (8-24) |
| Votes on the last case, median (middle 80% of states) | 1 (0-7) | 2 (1-8) |
| Median votes across the list | 3 | 4 |
| Listed cases with no votes | 6% | 2% |
| Precision | 0.29 | 0.34 |

Down the list, by position. Each state's list is cut into fifths, so each
fifth is one percentage point of the state's caseload. Figures describe only
that slice.

| Position | FY2022 mean votes | FY2022 precision | FY2022 $ per case | FY2024 mean votes | FY2024 precision | FY2024 $ per case |
|---|---|---|---|---|---|---|
| Top 1% | 10.6 | 0.40 | $81 | 10.0 | 0.46 | $116 |
| 1-2% | 5.3 | 0.28 | $60 | 5.9 | 0.36 | $92 |
| 2-3% | 3.9 | 0.26 | $50 | 4.3 | 0.31 | $69 |
| 3-4% | 3.4 | 0.26 | $49 | 3.4 | 0.29 | $58 |
| 4-5% | 3.0 (median 1) | 0.22 | $40 | 3.2 (median 2) | 0.32 | $74 |

- In FY2022, cases with no votes sit only in the bottom two slices; they
  are 22% of the 4-5% slice.
- The top-1% row matches the readout's 1% arm (precision 0.399 in FY2022).
- Slices are approximate in small states. A state listing 21 cases has 4-5
  per slice, and rounding leaves the last slice slightly smaller.
- **Households of 4 or more fill most of the list:** 60% of listed cases in
  FY2022 and 71% in FY2024, with a median of 2-3 votes and precision of
  0.23-0.30. One-person households are 15-24% of the list, with a median of
  10-11 votes and precision of 0.35-0.51.
- The error-size term causes this. The 4+ curve rises slowly (its top bin is
  about twice the vote-0 rate), but large benefits carry large expected
  errors. A 4+ household with a $1,000 benefit and 2 votes can outrank a
  one-person household with 8 votes. The order maximizes dollars, but it is
  not "most votes first", so the workbook should show votes and expected
  dollars side by side.
- **Two median-sized states.** Illinois, FY2022 (801 cases, 40 listed): the
  first case has 33-34 votes, the median 7-8, the last 1-7; precision
  0.45-0.50. Michigan, FY2024 (847 cases, 42 listed): the first case has
  14-15 votes, the median 5-6, the last 2-8; precision 0.33-0.36.

**Decision.** By the pre-registered rule the score does not ship: bar 1
failed, and the gain is recorded as real under the bar. On 2026-10-29, after
seeing the readout, Eric decided to ship it as a workbook feature on the
ground that the deciding gain's 95% interval lies above zero. The deployment
plan (agreed 2026-10-28):
- the workbook carries the 300 national representative vote rules, with a
  group ID, beside the state's list rules;
- the vote curve ships as fixed relative risks by size group x vote,
  estimated at deployment age (FY2017-19 rules fitted on FY2022, checked on
  FY2023);
- the level is set from the state's latest FNS-published payment error rate
  (FY2025), scaled so expected error dollars total that rate times issued
  benefits; it does not change the within-state order;
- the shipped rules are mined on FY2022-24, for use on FY2027 cases; the
  table is checked on FY2025 microdata when they are released.

**Caveats.**
- **Post-hoc decision.** The ship decision changes the bar after the result.
  The interval's low end, 6%, is the cautious reading of the gain three years
  ahead.
- **Seed spread.** The between-seed SD is 11 points three years ahead, so a
  single shipped mine may land anywhere from about 20% to 32%.
- **Budget.** The gain falls as the budget grows: 13% at 10% three years
  ahead.
- **Level.** Carried expected dollars run 37-70% low; the FNS rate
  calibration is required, not cosmetic.

**Artifacts.** All under `research/methods/vote_scoring/`:
- **Scripts:** `confirm_window.R`, `confirm_readout.R`, `vote_fit.R`,
  `vote_groups.R`, runner `run_confirmation.cmd`; `top5_profile.R`
  (descriptive, after the readout).
- **Outputs:** `confirm/readout.txt`; per window in `confirm/fy2022/` and
  `confirm/fy2024/`: `arms_seed*.csv`, `arms_seedmean.csv`, `boot_seed*.csv`,
  `harm_seed*.csv`, `harm_null_seed*.csv`, `states_seed*.csv`,
  `secondary_seed*.csv`, `curve_seed*.csv`, `calibration_seed*.csv`,
  `statevar_seed*.csv`, `top5_cases_seed*.csv`, `top5_states.csv`.
- **Logs:** `confirm/logs/`.

## 45. Re-mined on Ben's reconstruction fixes (frame eb989fda): the state lists flag about four in five of the same cases, and the vote score's three-years-ahead gain is unchanged at 31% (staging only) (2026-10-30)

> **Takeaway (about our pipeline).** The delivery lists, the 300 national
> vote rules and the vote table were re-mined on the staging frame eb989fda
> (Ben's reconstruction fixes). The lists flag 80-81% of the same cases as
> the shipped 10% lists; the vote score's FY2023 gain at each state's top 5%
> is 31.1%, against 32.1% on the v2.7 frame; the new vote rules give fewer
> cases any vote (10.1%, against 14.1% for the interim rules).

**Question.** Eric (2026-10-29): incorporate all of Ben's changes, re-mine,
and rebuild the workbooks on the best data, on staging first. Does the
re-mine change what the workbooks deliver?

**Frame.** eb989fda, built 2026-10-27 on staging-v2.7 from Ben's
reconstruction fixes (ec4d190), tracked at c058459 as
additional_data/reg_model_data.rds; FRAMES id `f1027` in
research/methods/v270_seed_replicates/common.R. Same 231,619 cases and labels as
1dbe8733; household size +1 on 337 rows; FY2022-24 mismatch rows 572 -> 359
(0.49% -> 0.31% of rows, 3.26% -> 1.66% of errors); income-pile rows 1,399
(pile-count guard 1399).

**Runs** (one chain, 2026-10-29 21:13 to 2026-10-30 05:42,
research/methods/vote_scoring/run_f1027_night.cmd; logs in research/methods/vote_scoring/deploy/logs/):
1. Lists: shared/runners/run_f1027_build.R, the v2.7 pile-gate recipe with a fresh
   FY2022-24 mine at seed 117 (no cached pools), into research/methods/f1027_lists/,
   shipped into staging's state_delivery_lists/. National pool 58,720 rules
   (61 artifact-tagged, 2,712 pile-tagged); 196 lists, 33,376 list rows, no
   fill gaps, no tagged rule on any list; rule sheet 3,445 rules.
2. Vote rules: research/methods/v270_seed_replicates/mine_national_seed.R with
   SR_WINDOW=deploy, seed 117 (58,720 admitted), then
   research/methods/vote_scoring/export_vote_rules.R -> deploy/vote_rules_fy2022_2024.csv.
3. Vote table: FY2017-19 mines at seeds 117-119 (57,204 / 57,426 / 58,046
   admitted), then research/methods/vote_scoring/deploy_table.R with SR_FRAME=f1027 ->
   deploy/vote_table.csv, size_coefs.csv, check_fy2023_*.csv. The 1dbe8733
   versions are kept in deploy/v270_1dbe8733/.
4. WA, DC and MI vote workbooks (make_vote_state.py) into staging's
   custom_one_off/; all probes pass in .xlsx and .xlsb.

Every step was smoke-tested on eb989fda (40-tree models) before the run.

**Gain over simple ordering.** Defined in summary section 45: vote-score
error dollars per reviewed case over simple-ordering (issued benefit times
the size group's error rate) error dollars per reviewed case, minus one, at
each state's top 5% or 10%.

**FY2023 check, by seed** (top 5%: error $ per reviewed case, vote score /
simple ordering, gain; top 10%: gain):

| Seed | 1dbe8733, 5% | eb989fda, 5% | 1dbe8733, 10% gain | eb989fda, 10% gain |
|---|---|---|---|---|
| 117 | $70.48 / $53.59, 31.5% | $71.64 / $53.49, 33.9% | 21.2% | 21.4% |
| 118 | $71.28 / $54.15, 31.6% | $71.58 / $54.29, 31.8% | 23.9% | 23.9% |
| 119 | $70.86 / $53.23, 33.1% | $68.24 / $53.48, 27.6% | 21.3% | 21.3% |
| Mean | $70.87 / $53.66, 32.1% | $70.49 / $53.75, 31.1% | 22.1% | 22.2% |

Top-5% precision, vote score: 0.306 / 0.307 / 0.307 (old) and 0.316 / 0.319
/ 0.317 (new); simple ordering 0.189-0.192 in both. The 300 table rules flag
11.9-12.0% of FY2022 cases and 12.3-12.5% of FY2023.

**Lists.** Exact rule strings shared with the shipped lists: about 1% at 5%
and none at 10%. The rules use the same features with moved cut-points (for
WA's top rules: benefit ratios, deductions, elderly/disabled). Case-level
comparison at 10% (both versions evaluated on eb989fda, each state's
FY2022-24 cases, in-sample):

| List | Cases flagged, old -> new | Old flags still flagged | Errors, old -> new | Error $, old -> new | Precision, old -> new | States more / fewer errors |
|---|---|---|---|---|---|---|
| Blended | 34,149 -> 34,647 | 80% (73-87%) | 8,837 -> 9,021 | $1,583,120 -> $1,637,487 | 0.259 -> 0.260 | 34 / 14 |
| National-only | 34,041 -> 34,647 | 81% (75-89%) | 8,006 -> 8,231 | $1,449,962 -> $1,509,131 | 0.235 -> 0.238 | 34 / 10 |

The three workbook states, blended 10% (cases flagged old -> new; shared;
errors old -> new): WA 578 -> 587, 452, 117 -> 134; DC 655 -> 660, 542,
341 -> 354; MI 755 -> 762, 623, 240 -> 243.

**Vote coverage** (share of FY2022-24 cases with at least one vote / mean
votes per case, eb989fda frame; interim rules vs new rules): all states
14.1% / 0.49 vs 10.1% / 0.36; WA 13.5% / 0.51 vs 7.9% / 0.32; DC 9.3% / 0.44
vs 7.9% / 0.37; MI 16.8% / 0.62 vs 11.6% / 0.41. The interim rules are the
FY2022-23 seed-117 pool (the fy2024 benchmark cache) used in the 2026-10-29
workbooks. The planned FY2022-24 mine on 1dbe8733 never ran, so the change
is not split between the added year and the frame.

**WA workbook, testing-data comparison** (the 5.2.b tab's comparison block
on WA's 1,957 Step 2 cases, FY2022-24, the years both rule sets were mined
on, so in-sample; cases / errors / precision / error $ per case):

| Row | 2026-10-29 build (main: 1dbe8733, lists without the pile gate, interim vote rules) | This build (staging: eb989fda, gated lists, new vote rules) |
|---|---|---|
| Vote score, top 10% of each size group | 196 / 56 / 0.286 / $64.71 | 196 / 49 / 0.250 / $61.86 |
| Rules with Include? = TRUE | 194 / 67 / 0.345 / $78.78 | 189 / 46 / 0.243 / $65.51 |
| Top cases by expected error $, as many as Include? flags | 194 / 59 / 0.304 / $82.21 | 189 / 57 / 0.302 / $81.76 |

Most of the Include? drop is the pile gate, not the re-mine. Main's lists
are v2.7.0 without the gate; the gate's own test on 1dbe8733
(research/methods/reconstruction_income_piles/workbook_headline_comparison.csv) took
WA from 194 / 67 / 0.345 to 185 / 49 / 0.265. Of the 67, 11 errors came from
14 flagged pile cases; outside the piles WA went from 56 errors in 180 flags
(0.311) to 48 in 184 (0.261). The re-mine on eb989fda moved it to 189 / 46 /
0.243, three errors fewer. The gate is on staging-v2.7 only. Its merge rule
(project lead, 2026-10-07, design_note_pile_gate.md: at least 45 of the 47
released workbooks lose no more than 3 points of headline precision) came out
44 of 47, with WA the largest drop (-8.05 points); NC (-3.48) and MA (-3.29)
also missed. The re-mined lists carry the gate because staging does. Eric
decided on 2026-10-30 to keep the gate despite the missed merge rule,
because the rules it drops rest on a misleading reconstruction artifact.

**Limits.** The list comparison is in-sample and cannot show which lists do
better on a future year. One seed for the lists and the vote rules. Not
committed; staging only.

**Files.** The list and coverage comparisons were run ad hoc (each 10% list
and each vote-rule set evaluated with its rule strings on the eb989fda
frame); their outputs are not saved in the repo.

## 46. Pre-registered: per-case models against the blended lists, one year ahead, with a state term, per-state trees and FNS-set over/under priors (2026-11-01; run 2026-11-01/02 under Amendment 1, results at the end of this section)

> **Status.** Written before any arm is fitted or scored. The arms were
> agreed with Eric on 2026-11-01. Results will be added below this
> pre-registration without changing it; any change to the design before the
> run is recorded as a dated amendment.

**Question.** For a state that deploys a model rather than a workbook (option
D, `research/methods/case_predictions/predict_cases.R`), do per-case models pick better
FY2024 cases than the blended rule lists, at the same review budget in each
state? Within the models: what do a state term, each state's own trees,
separate over- and underpayment models with FNS-set priors, and stacking add?

**Window and data.** Frame f1030 (staging `additional_data/reg_model_data.rds`,
e3714039). Fit on FY2022-23; score each state's FY2024 cases. No FY2024 label
enters any fit, offset or list. Label: the official definition (error over the
fiscal year's federal tolerance); error dollars are that error. Inputs:
VOCAB19, plus the state where an arm says so. Seeds 117, 118 and 119, every
arm refitted at each seed.

**Arms.**

| # | Arm | Ranked by |
|---|---|---|
| 1 | Stack (xgboost + ranger, miners' settings, logistic meta-model on 5-fold out-of-fold probabilities, one per household-size group), no state term | P(error); expected $ |
| 2 | Arm 1 plus a state term | P(error); expected $ |
| 3 | Two-stage: arm 2, then each state's own trees | P(error); expected $ |
| 4a | Separate overpayment and underpayment stacks with the state term, own level | expected $; P(any error) |
| 4b | Arm 4a with each state's FY2022 FNS over- and underpayment rates as priors | expected $; P(any error) |
| 5 | Plain xgboost: one national model, miners' settings, no household-size groups, no state term | P(error) |
| 6 | Blended list, re-mined on FY2022-23 | rule order |
| 7 | National-only list, re-mined on FY2022-23 | rule order |

- **Miners' settings.** xgboost 1,000 rounds, depth 4, eta 0.02, subsample
  0.20; ranger 1,000 trees, depth 4, mtry 2, minimum node 20 (read from the
  benchmark script through `v270_seed_replicates/common.R`).
- **State term.** xgboost: one indicator column per state. ranger: state as an
  unordered factor with `respect.unordered.factors = "order"`. No target
  encoding.
- **Expected $.** P(error) x E[$ | error], with the stack's gamma size model
  (log issued benefit and the stacked logit). Arm 3 uses arm 2's size model
  with its own logit.
- **Arm 3, the state trees.** Stage 1 is arm 2. Stage 2 fits, for each state,
  xgboost on that state's FY2022-23 cases with arm 2's out-of-fold stacked
  logit as the base margin (out-of-fold, so the state trees do not learn the
  stack's in-sample fit). Depth 2, eta 0.05, minimum child weight 10, lambda
  10, subsample 0.8. Rounds chosen by 5-fold cross-validation within the
  state's training cases, at most 200, early stopping after 20; a state whose
  best cross-validated log loss is not below the base margin's gets no trees.
  The number of trees per state is reported.
- **Arm 4, direction.** Overpayment = over the tolerance with issued above
  correct; underpayment = over the tolerance with issued below correct
  (the sign of the difference is a label, never an input). Each direction has
  its own stack and size model. P(any error) = P(over) + P(under); expected $
  = P(over) x E[$ | over] + P(under) x E[$ | under].
- **Arm 4b, the priors.** Two logit offsets per state, one per direction,
  solved so that the state's expected dollars in that direction over its
  issued benefits equal its FY2022 FNS rate for that direction
  (`additional_data/fns_payment_error_rates_fy2022.csv`, from FNS's table dated
  June 30, 2023). FY2022 is used because it was the latest year published
  when FY2024 cases were worked. The offsets are solved on the FY2024 cases'
  inputs and predictions only, as a state would solve them on its caseload.
  Unlike the single offset of the option-D deployment, two offsets change the
  order within a state.
- **Arms 6 and 7.** The shipped pipeline (`research/INCL_build_blended_delivery_list_v2.R`,
  default pairing `lcb99_workloadfill`; national-only from
  `research/methods/build_national_only_lists_v2.R`) run on FY2022-23 national pools and
  state mining at seeds 117-119 on f1030. This needs a new mine; no FY2022-23
  f1030 pools exist.

**Budget and selection.** In each state, k = round(budget x the state's FY2024
cases), budgets 5% and 10%. Model arms flag their top k, ties broken at random
by seed. A list flags cases in rule order; if it flags fewer than k cases, the
remaining slots are filled by the simple ordering (issued benefit x the
household-size group's FY2022-23 error rate), as a state would fill review
slots, and the filled share is reported.

**Measures.** Per state and budget: precision (share of flagged cases with an
error over the tolerance), error dollars per flagged case, and dollar recall
(share of the state's FY2024 error dollars that were flagged). Pooled: the sum
over states of error dollars among flagged cases over the sum of flags, and
the median state. Each figure is the mean of the three seeds.

**Uncertainty.** A paired bootstrap, 2,000 draws: FY2024 cases are resampled
within each state, the same draws for every arm and seed; each arm's top k is
taken within the resampled cases; the interval is for the seed-mean
difference. The bootstrap holds the fitted models fixed and so does not carry
fitting variance beyond the three seeds.

**Primary comparison and bar.** Arm 2 ranked by expected $ against arm 6, at
5%, on pooled error dollars per flagged case. The model is said to beat the
list if the 95% interval of the difference lies above zero. Arm 2 is named in
advance so that the best of several arms is not the one tested.

**Secondary comparisons** (5%, pooled error $ per flagged case; Holm across
the five, family alpha 0.05):

| Comparison | Asks |
|---|---|
| 2 vs 1 | what the state term adds |
| 3 vs 2 | what each state's own trees add |
| 4b vs 2 | whether the over/under stacks with FNS priors beat the combined stack |
| 4b vs 4a | what the FNS priors add, given the split models |
| 2 vs 5 | what the stack and household-size groups add over plain xgboost |

**Adoption rule for the deploy model.** A component (state term, state trees,
over/under with priors) is added to `predict_cases.R` only if its secondary
comparison passes Holm at 5% and its precision at 5% is not lower by more than
1 point. Arm 7 and the 10% budget are descriptive, as are precision, dollar
recall, the median state and the count of states where each model arm beats
arm 6.

**Expected noise.** A typical state has about 800 FY2024 cases, so its top 5%
is about 40 cases with 8 to 12 errors. Single-state differences will seldom be
distinguishable from noise and are reported as descriptive only.

**Run order.** (1) Mine FY2022-23 national pools and state lists on f1030 at
seeds 117-119 (a night run). (2) Fit model arms 1-5 at the three seeds. (3)
Score all arms and run the bootstrap. Nothing writes to
`archive/state_delivery_lists/`.

### Amendment 1 (2026-11-01, before any fit): a selection study for the best frozen per-case model

> **Status.** Approved by Eric on 2026-11-01. Nothing below has been fitted
> or scored, and no FY2019, FY2022 or FY2024 label has been opened for this
> study. This amendment replaces the question, arms, budget, measures,
> uncertainty, comparisons, adoption rule and run order above. The frame,
> the official label and the rule against outer-year labels before the run
> still apply.

**Why the design changed.** Eric set the goal as "absolutely, 100% the best
frozen model." The comparison with the workbook is dropped. That removes:
- list arms 6-7 and the list mines;
- the primary bar;
- Holm.

A principal data scientist and a senior statistician reviewed the selection
design in three rounds. Their memos and the decision page are at
https://claude.ai/artifact/CKZi4cc2tCCN6BLop8aPyz. Their checks used only two
pairs: fit FY2017 → score FY2018, and fit FY2022 → score FY2023. Eric decided
the nine open points on 2026-11-01. The decisions are cited below as (E1)-(E9).

**The leak this amendment closes.**
- **Where it comes from.** `rawben_rel_max` and `unc_rawben_rel_max` are built
  from the recreated benefit (munging lines 260, 1396 and 1419). Where
  recreation does not reproduce RAWBEN, about 2% of rows, the inputs still hold
  reviewer-corrected values.
- **How a model reads it.** A tree that also holds `lben` (log issued benefit),
  household size and state can read the gap between the two benefits.
- **How large it is.**
  - Rows with |RAWBEN − recreated| > $5 have an error rate of 0.41-0.51,
    against 0.09-0.10 elsewhere.
  - They hold 10-11% of error dollars.
  - Only 76 of their 973 errors are computation errors.
- **What it did to the early results.** The round-1 lead of the direct-dollar
  candidates fell from +23% / +3% to +5% / −2% once `lben` left the trees and
  the gap rows left scoring.

**Question.** There are eight pre-specified candidates. Which per-case model
should be frozen and given to states that deploy a model? Each candidate is
judged by the error dollars it finds per case reviewed, one to three years
after its training data.

**Label.**
- The official definition: an error is |RAWBEN − FSBEN| above the fiscal year's
  federal tolerance, and the dollars are that difference.
- Error-dollar training targets are deflated to a common year with
  `rawearn / rawearn_nominal`. Both reviewers were indifferent to this choice,
  which moved lift by 0.04 or less.
- Scores are scale-free within a test, and the tolerance stays nominal.

**Inputs.**
- **Fields.** The 18 fields of VOCAB19 without `count_divisible_by_100`, which
  is built from FS* reviewer fields (munging lines 1495-1497):
  - household: `HH_size_n`, `children_i`, `elderly_disabled_i`, `married`,
    `homeless`, `percent_abawd`;
  - income: `gross_by_hh_size`, `earned_by_hh_size`, `unearned_by_hh_size`;
  - deductions: `total_deductions_by_hh_size`, `medical_deductions`,
    `shelter_expenses_by_hh_size`, `utilities`;
  - benefit: `rawben_rel_max`, `unc_rawben_rel_max`;
  - case status: `expedited_i`, `bbce_state_i`, `months_since_cert_n`.
- **State.** A state one-hot where a candidate says so. An unseen state gets
  all zeros and a warning.
- **`lben` (E1).** Never a tree input. It may enter only as:
  - a fixed log-link offset from a GLM fit on training rows (xgboost
    `base_margin`); or
  - a term in a combining regression.

  Whether each size or dollar learner takes the offset is a stage-1 choice.
- **Fields checked and kept.** The statistician checked `children_i`,
  `elderly_disabled_i`, `married` and `percent_abawd`, which are built from
  member records, for the same leak. Dropping all four lowered lift (3.050 →
  3.009 on FY2018; 3.330 → 3.189 on FY2023). It also raised the
  household-size-path share of caught dollars. So their value does not sit on
  the leak path, and they stay.

**Candidates.** Each is a 10-seed bag (seeds 117-126). Complexity rank in
parentheses.

| | Candidate (rank) | Expected error $ |
|---|---|---|
| A | (1) xgboost P(error), no state; boosted gamma size model on error rows | P × size |
| B | (2) A with the state one-hot in both models | P × size |
| G | (2) One xgboost Tweedie model of error $, with state | direct |
| C | (3) B plus a ranger probability forest. A logistic meta-model with state fixed effects combines 5-fold out-of-fold xgboost logits and OOB ranger logits; it is scored on its slopes only | P × size (B's size model) |
| GC | (3) G plus a ranger regression forest on error $. A quasi-Poisson meta-model on out-of-fold log predictions plus `lben` | direct |
| E | (3) xgboost multinomial (no error / overpayment / underpayment) with state; a gamma size model per direction; FNS direction priors (below) (E6) | P(over)·E[$ \| over] + P(under)·E[$ \| under] |
| D | (4) C fit separately for households of 1, 2-3 and 4+, each stratum tuned on its own | P × size |
| F | (5) C plus a boosted adjustment per state on C's out-of-fold stacked margin | P × size |

- **Direction.** Overpayment means over the tolerance with issued above correct;
  underpayment means over the tolerance with issued below correct. The sign is
  a label, never an input.
- **E's priors.**
  - Each state's FNS over- and underpayment rates come from the latest table
    published before the scored year begins:
    - FY2017 for test 1;
    - FY2019 for test 2 (FNS published none for FY2020-21);
    - FY2022 for test 3;
    - FY2025 at deployment.
  - Each rate is rescaled by that direction's national ratio of the QC sample
    rate to the FNS rate in the test's training years.
  - The per-state, per-direction logit offset is solved to that rescaled rate.
    Its change from the model's own state rate is capped at ±1 logit.
  - The CSVs are `additional_data/fns_payment_error_rates_fyYYYY.csv`.
- **F's adjustment.** Per state: xgboost, depth 2, eta 0.05, minimum child
  weight 10, lambda 10, subsample 0.8.
  - Rounds come from 5-fold cross-validation within the state's training cases,
    taking the fewest rounds within one SE of the best, at most 50.
  - A state whose best cross-validated log loss is not below the base margin's
    gets no trees.
  - The tree count per state is reported.
- **Reference, not eligible.** Today's option-D model
  (`research/methods/case_predictions/predict_cases.R`), fit the same way in each test.

**Tests (windows).** Each test fits on earlier years only. The last training
year, or cross-validation within the training years, judges the settings.

| Test | Training years | Scored year | Weight (E5) |
|---|---|---|---|
| 1 | FY2017-18 | FY2019 | 0.20 |
| 2 | FY2017-19 | FY2022 | 0.40 |
| 3 | FY2022-23, plus FY2017-19 if chosen | FY2024 | 0.40 |

**Stage 1: settings, on each test's training years only.**
- **How settings are judged (E4).** There are two methods:
  - (i) Hold back the last training year. Fit on the earlier years, early-stop
    and judge on the held-back year, then refit on all training years with the
    rounds rescaled by the row ratio.
  - (ii) Grouped 5-fold cross-validation within the training years, with each
    state-year kept in one fold. Then refit with the mean best rounds scaled by
    5/4.
- **Which method is used.**
  - B is tuned and scored both ways in all three tests.
  - The method with the higher combined score Q_B is used for every candidate
    and for the deployed model. Method (i) wins a tie.
  - Choosing a method this way uses the outer labels, as selection does. It is
    disclosed.
- **xgboost P (and E's multinomial).**
  - Fixed: eta 0.03, subsample 0.8, lambda 5; patience 100, cap 4,000 rounds.
  - Grid: depth {3, 4, 5, 6} × minimum child weight {5, 25} × colsample
    {0.5, 0.8}.
  - Criterion: within-state log loss (multinomial for E).
- **Gamma size.**
  - Grid: depth {2, 3, 4} × minimum child weight {5, 25}, each with and without
    the `lben` offset.
  - Criterion: gamma deviance.
- **Tweedie (G, GC).**
  - Grid: the P grid, with and without the `lben` offset, judged by within-state
    Tweedie deviance at each p.
  - Then p ∈ {1.1, 1.2, 1.35, 1.5} is chosen by held-back-year lift on the gap
    reading.
- **ranger.**
  - Grid: 500 trees; mtry {4, 8, 14} × minimum node {25, 100} × sample fraction
    {0.5, 0.8} × maximum depth {none, 12}.
  - Criterion: the stack's within-state log loss (C, D) or Poisson deviance
    (GC).
  - Refit with 1,000 trees.
- **D.** The same grids within each household-size stratum.
- **On B, before the other candidates.**
  - **Percentiles.** State-year percentiles in or out.
  - **Older years in test 3 (E3).** The choice is between FY2022 alone and
    FY2017-19 + FY2022 pooled with no era column.
    - It is made by lift on FY2023 held back, and pooled must lead by 1%.
    - Test 3 then trains on FY2022-23 plus the chosen older years.
- **Freeze.**
  - The grids, seeds and this amendment are hashed before any outer year is
    scored.
  - The stage-1 log is hashed before stage 2 begins.

**Stage 2: scoring.**
- **Reading (E2).**
  - **Rows dropped.** Mismatch, pile and ELEMENT1 Step-7 rows, plus every row,
    error or not, with |RAWBEN − rawben_recreated| > $5.
  - **Flags per state.** k = round(b × the state's full case count). The top k
    are taken from the remaining rows.
- **Score.**
  - L_jw is the equal-state mean, over budgets b ∈ {2, 3, 5, 7.5, 10}%, of
    error dollars per flagged case. It is divided by test w's mean error dollars
    per case on the same reading.
  - Q_j = 0.20 L_j1 + 0.40 L_j2 + 0.40 L_j3.
- **SE.** √Σ w²(V_boot + V_seed).
  - V_boot comes from 2,000 paired within-state bootstrap draws, common to all
    candidates.
  - V_seed is the variance of the 10 single-seed scores, divided by 10.
- **How the SE is used.** It is reported, not used to select.
  - It omits training-sample variance, because tests 1 and 2 share FY2017-18.
  - The leave-one-test-out spread is the check on that.

**Rule and guards.**
- **Eligibility.** A candidate is eligible only if it meets all three:
  - **Precision.** At 5%, pooled and paired, no more than 1.5 points below A's.
  - **Calibration slope.** Within state, in [0.8, 1.25] in every test. The slope
    comes from regressing case error $ on predicted expected $ with state fixed
    effects.
  - **Shape ratio.** Within ±20%. The ratio is (top 5% over overall, actual) ÷
    (top 5% over overall, predicted), computed within each state and then
    averaged.
- **Point-mass detector.** It covers both P and size.
  - A cell is a fiscal year × size × value cell of a continuous input with at
    least 10 rows, at least 80% of them recreated.
  - If more than 2% of the winner's top-5% flags fall in such cells in any
    test, Eric decides before deployment.
- **Selection.**
  1. Let t be the eligible candidate with the highest Q.
  2. Choose the lowest-rank eligible candidate with Q_j ≥ 0.99 Q_t; within a
     rank, take the higher Q.
  3. If all three of that candidate's test leads over A are negative, choose A.

**Disclosure.**
- **Scores.**
  - every L_jw and Q_j;
  - the winner's Q − Q_A with its SE;
  - the tuning-method comparison on B.
- **The honest gain.** Pick the winner on two tests and score it on the third
  (leave one test out), and report the spread. Selecting on all three overstates
  the gain.
- **Companion readings.**
  - full;
  - clean without the gap filter;
  - path-robust;
  - the split by recreation path.
- **Sensitivities.**
  - the 5% budget alone;
  - equal test weights;
  - $1 and $20 gap cutoffs.
- **Contamination record.**
  - FY2018 and FY2023 were scored in the review checks.
  - FY2023 is the held-back year in test 3.
  - The tuning method is chosen on outer labels.

**Deploy.**
- **Settings.** Re-chosen by the stage-1 method, with FY2024 held back or in the
  cross-validation.
- **Fit.** On FY2022-24, plus FY2017-19 if test 3 chose them (E7). Bagged over
  ten seeds.
- **Level.** A per-state multiplicative factor sets each state's expected error
  dollars over issued dollars to its FY2025 FNS payment error rate. The factor
  does not change the order within a state.
- **Probabilities (E8).** P is anchored on FNS rates by a per-state logit
  offset.
  - For a direct-dollar winner (G, GC), P comes from B as a companion only.
  - For E, the direction offsets use the FY2025 over- and underpayment rates.
- **Hash.** The bundle and the munging commit are hashed.
- **No FY2025 check (E9).** There is no FY2025 QC case file; the frame holds
  FY2017-19 and FY2022-24. The expected gain reported to states is the
  leave-one-test-out figure.

**Run plan.**
- **Where outputs go.** Nothing writes to `archive/state_delivery_lists/`, the
  CHANGELOG or the version. Outputs go to `research/methods/case_predictions/s46/` on
  staging.
- **Order.**
  1. **Smoke test.** FY2017 → FY2018, one seed.
  2. **Run 1.**
     - B by both tuning methods in all three tests;
     - the percentile and training-year choices on B;
     - stage 1 for all candidates;
     - scoring A, B, G and C.
  3. **Run 2.**
     - scoring GC, E, D, F and the option-D reference;
     - the bootstrap;
     - the disclosure tables.
- **Estimated time.**
  - about 2.5 hours for stage 1;
  - about 1 hour for the tuning-method comparison;
  - 9-12 hours for scoring.

**Outside this study.** Two items need their own check before the WA, DC and MI
predictions are rerun:
- The shipped delivery lists and models still use `count_divisible_by_100`.
- Option D's size model pairs `lben` with a tree-based score.

### Results (run 2026-11-01/02): B is chosen

> **Takeaway.** B, the tuned xgboost P(error) with a state one-hot times a
> boosted gamma size model with state, is the frozen per-case model. It scores
> Q = 3.526 against A's 3.391 (+0.135, SE 0.048, +4.0%). Picked on two tests and
> scored on the third, the gain over A is +1.0%, +1.0% and +5.6%. B beats
> today's option-D model by 0.339 (SE 0.080, about 11%). F and C score as high
> as B but are more complex, and the 1% margin sends the choice to B.

**Frame.** f1030 (`additional_data/reg_model_data.rds`, frame e3714039), the
official label, the 18 VOCAB19 fields without `count_divisible_by_100`.

**Freeze.** `out/manifest_freeze.txt` (2026-11-01 20:36:47) hashes `s46_lib.R`
(7bd80ff2), `s46_models.R` (e4de46fa), `s46_run.R` (8da9c516) and this ledger
before any outer year was scored (4848ec48). A copy of the ledger as hashed is
`out/ledger_at_freeze.md`; only this section's heading status and the results
below have changed since. `out/manifest_freeze2.txt` (22:52:36) adds the
choices, the tuning method and the stage-1 settings before stage 2 began.

**Runs.**
- Run 1: choices 2 min, B tuning both ways 49 min, method scoring 11 min,
  stage 1 for all candidates 2 h 4 min, fits A, B, G, C 54 min, scoring 2 min.
- Run 2: fits GC, E, D, F 1 h 37 min, scoring with the bootstrap 3.5 min.
- Outputs: `research/methods/case_predictions/s46/out/` (`s46_window_scores.csv`,
  `s46_selection.csv`, `s46_lowo.csv`, `s46_log.txt`).

**Choices on B (stage 1, training years only).**
- Percentiles: in for test 1 (3.331 against 3.238 out), out for test 2 (3.451
  out against 3.349 in) and test 3 (3.754 out against 3.669 in).
- Older years in test 3: FY2022 alone 3.544, with FY2017-19 3.754. Pooled leads
  by 5.9%, above the 1% bar, so test 3 and the deployed model train on the
  older years too.
- Tuning method: Q_B is 3.5259 with the held-back year and 3.5228 with grouped
  cross-validation. The held-back year (method i) is used throughout.

**B's settings per test (held-back year; rounds after the refit rescaling).**

| Test | P: depth, min child weight, colsample, rounds | Size: depth, min child weight, `lben` offset, rounds |
|---|---|---|
| 1 | 4, 5, 0.5, 1,715 | 3, 25, yes, 535 |
| 2 | 5, 5, 0.8, 1,335 | 4, 25, no, 751 |
| 3 | 6, 5, 0.8, 1,086 | 4, 25, yes, 593 |

**Scores by test.** L is error dollars per flagged case, as a multiple of the
test's mean error dollars per case, on the pre-registered reading.

| | L test 1 | L test 2 | L test 3 | Q | prec5 pooled | Slope (1/2/3) | Shape (1/2/3) |
|---|---|---|---|---|---|---|---|
| A | 3.34 | 3.37 | 3.44 | 3.391 | 0.269 | 0.90 / 0.86 / 1.01 | 0.90 / 0.93 / 1.02 |
| **B** | **3.38** | **3.49** | **3.63** | **3.526** | **0.281** | 0.93 / 0.86 / 1.04 | 0.92 / 0.93 / 1.02 |
| G | 3.34 | 3.44 | 3.51 | 3.446 | 0.277 | 0.89 / **0.7995** / 0.99 | 0.91 / 0.94 / 0.95 |
| C | 3.47 | 3.40 | 3.67 | 3.526 | 0.278 | 1.02 / 0.91 / 1.06 | 1.00 / 0.95 / 1.04 |
| GC | 3.42 | 3.35 | 3.62 | 3.471 | 0.276 | 0.96 / 0.88 / 1.00 | 0.96 / 0.94 / 1.04 |
| E | 3.44 | 3.44 | 3.57 | 3.495 | 0.275 | 0.85 / 0.83 / 1.04 | 0.90 / 0.91 / 1.00 |
| D | 3.35 | 3.38 | 3.56 | 3.447 | 0.272 | 1.07 / 0.90 / 1.05 | 1.05 / 0.92 / 1.05 |
| F | 3.48 | 3.42 | 3.67 | 3.531 | 0.276 | 1.03 / 0.92 / 1.06 | 1.01 / 0.95 / 1.04 |

**Guards.**
- G fails the calibration guard: its test-2 slope is 0.7995, below 0.8. It is
  ineligible. Every other candidate passes all three guards.
- Precision: every eligible candidate's pooled precision at 5% is at or above
  A's.
- Point-mass detector: B's share of top-5% flags in recreated point-mass cells
  is 0.7%, 0.5% and 1.0% by test, under the 2% trigger. No decision is needed.

**Selection.**
1. The eligible candidate with the highest Q is F (3.531). The bar is
   0.99 × 3.531 = 3.496.
2. A (rank 1) is below the bar. At rank 2, G is ineligible and B (3.526)
   clears it. B is chosen.
3. B leads A in all three tests (+1.2%, +3.6%, +5.5%), so the fallback to A
   does not apply.

| | Q − A | SE vs A | Q, equal test weights |
|---|---|---|---|
| B | +0.135 | 0.048 | 3.501 |
| C | +0.135 | 0.051 | 3.517 |
| F | +0.139 | 0.051 | 3.521 |
| E | +0.104 | 0.056 | 3.486 |
| GC | +0.080 | 0.058 | 3.463 |
| D | +0.056 | 0.062 | 3.432 |
| G (ineligible) | +0.055 | 0.061 | 3.429 |

C, F and B are within 0.005 of one another, well inside one SE. The stacking
and per-state adjustments add nothing that the selection data can see.

**The honest gain (leave one test out).**

| Test left out | Chosen on the other two | Gain over A on the left-out test |
|---|---|---|
| 1 | B | +1.0% |
| 2 | C | +1.0% |
| 3 | B | +5.6% |

The in-sample gain of B over A is 4.0%. The leave-one-test-out gains average
2.6% unweighted and 2.9% on the test weights. The gain is largest on the
most recent test. The figure to report to states is about +3% over A, with a range of
+1% to +6%.

**Companion readings and sensitivities (Q on each reading).**

| | Pre-reg | 5% budget only | Full | Clean, no gap filter | Path-robust | $1 gap | $20 gap |
|---|---|---|---|---|---|---|---|
| A | 3.391 | 3.323 | 3.293 | 3.301 | 3.317 | 3.381 | 3.375 |
| B | 3.526 | 3.457 | 3.435 | 3.432 | 3.444 | 3.527 | 3.503 |
| C | 3.526 | 3.431 | 3.452 | 3.450 | 3.455 | 3.524 | 3.508 |
| F | 3.531 | 3.422 | 3.464 | 3.464 | 3.453 | 3.531 | 3.513 |
| GC | 3.471 | 3.481 | 3.501 | 3.488 | 3.431 | 3.468 | 3.454 |

- B's lead over A holds on every reading (+0.13 to +0.15).
- On the full and no-filter readings, which keep the gap rows, the
  direct-dollar GC moves up. That is the leak the gap filter was set to remove.
  It does not change the choice.
- By recreation path, B's top flags draw more of their dollars from the income
  path than A's in tests 2 and 3 (2.56 against 2.52; 2.44 against 2.28) and from
  the household-size path in all three tests.

**Option-D reference (comparison only, not eligible).** Today's option-D model
(`predict_cases.R`, fit on FY2017-18, FY2017-19 and FY2022-23) was scored by the
frozen code on the same rows (`out/s46_reference.csv`).

| | L test 1 | L test 2 | L test 3 | Q | prec5 pooled | Slope (1/2/3) | Shape (1/2/3) |
|---|---|---|---|---|---|---|---|
| Option D | 3.30 | 3.07 | 3.25 | 3.187 | 0.277 | 1.10 / 0.90 / 1.03 | 1.23 / 1.03 / 1.14 |
| B | 3.38 | 3.49 | 3.63 | 3.526 | 0.281 | 0.93 / 0.86 / 1.04 | 0.92 / 0.93 / 1.02 |

- B − option D = 0.339 (SE 0.080), about 11%.
- Option D would fail the shape guard in test 1 (1.23).
- The comparison is not like for like in three ways:
  - Option D still uses `count_divisible_by_100`, built from FS* reviewer
    fields. This favors option D.
  - Its test-3 fit uses FY2022-23 only. The older years raised B's
    held-back lift by 5.9%, so this likely works against option D.
  - It is one fit, so its seed variance is zero and the SE is slightly
    small.

**Deploy (B).**
- Fit on FY2017-19 + FY2022-24, 231,602 rows, percentiles out, settings
  re-chosen with FY2024 held back.
- Settings: P depth 6, minimum child weight 5, colsample 0.5, 1,485 rounds;
  size depth 4, minimum child weight 25, `lben` offset on, 575 rounds.
- Bagged over seeds 117-126.
- Seed fits took 0.3 minutes each; the whole deploy phase took 10 minutes.
- Levels, set on each state's FY2024 frame rows (49 states, all with an FY2025
  FNS rate):
  - The model's expected error dollars over issued dollars has a median of
    5.7% by state; the FY2025 FNS rates have a median of 9.4%. The frame's
    error rate runs below the published rates, so the dollar factor is above 1
    in 48 of 49 states (median 1.73, range 0.85 in Iowa to 2.97 in Kansas).
  - The P logit offset has a median of +0.73 (range −0.19 to +1.36). It moves
    the case-weighted mean P from 0.109 to 0.185.
  - Neither changes the order within a state. The P offset puts the whole gap
    between the model's rate and the FNS rate into the probability, none into
    the size. That follows E8 but is a choice; the anchored P should be read as
    a level consistent with the FNS rate, not as an estimate of how many cases
    are in error.
- Bundle sha256 8725b6b1; frame e3714039; staging commit 6a63a4d (the working
  tree also holds uncommitted staging changes).
- The bundle is `out/deploy_B_bundle.rds`; the per-state levels are
  `out/deploy_B_levels.csv`.
- **The deployed fit is on f1030 and must be refit.** Ben's donor-matching
  changes to the munging script are pending. When they land, the frame is
  rebuilt and the deploy phase (`s46_post.R deploy`) is rerun on the new frame.
  The selection itself is not rerun unless the rebuild moves the gap rows or
  the scored rows materially.

### Amendment 2 (2026-11-03, before any refit): `lben` from the recreated benefit, an offset-off check and a voted-workbook reference

> **Status.** Approved by Eric on 2026-11-03. He chose to rerun all eight
> candidates, to score the workbook reference on tests 2 and 3 at one seed,
> and to use the recreated benefit in the workbook's dollar term. Nothing
> below has been run. The Amendment-1 results above stay as the record of
> that run; this amendment's results will be added after this text without
> changing it.

**Why.**
- **The `lben` leak.** `lben`, the log benefit, enters B's size offset, GC's
  meta-model, the size models of A, D and E, and G's offset grid. It was built
  from RAWBEN, the issued benefit. Every other input uses the recreated benefit
  (munging line 1396, `raw_benefit_amount = rawben_recreated`). RAWBEN beside
  recreated inputs lets a model read the gap between the two benefits. That is
  the leak Amendment 1 closed for trees. Through a GLM offset the channel is
  narrower, but it is still a channel. Eric (2026-11-03): RAWBEN as an input
  is a leak.
- **The workbook reference.** Eric asked for the voted workbooks to be scored
  on the same basis as a reference point. The workbooks are expected to trail
  the models. They are reported, not chosen.

**Change 1: `lben`.**
- `s46_lib.R` now builds `lben` as `log1p(pmax(raw_benefit_amount, 0))`.
- `issued` stays RAWBEN. It serves only as a denominator: in E's rescaling and
  in the deploy levels.
- `predict_cases.R` follows the same rule through `lben_of()`. A state's own
  file has one benefit column, its issued amount, and uses that.
- **Unchanged:**
  - the frame (f1030) and the label;
  - the scoring rows (the gap and max-allotment filters still use RAWBEN,
    because they describe which labeled rows are trusted, not an input);
  - the training rows (all rows; Eric, 2026-11-03);
  - the weights, guards, margin and selection rule.

**The rerun.**
- **Scope.** All eight candidates are refit and rescored from stage 1, not
  only B. `lben` reaches every candidate's dollar side, and B, C and F were
  within 0.005 of each other in Q.
- **Held fixed from Amendment 1.** None of these uses `lben`, so they are copied
  into the new output folder:
  - the training-year and percentile choices (`choices_W*.rds`, made with the
    offset off);
  - the tuning method (the held-back year, `method.rds`).
  B's cross-validation tuning is not rerun.
- **Rerun as in Amendment 1:**
  - B's stage-1 tuning on the held-back year;
  - stage 1 for the other candidates;
  - stage-2 fits over seeds 117-126;
  - scoring with the bootstrap.
  The P tunings do not use `lben` and should come out the same. They are rerun
  anyway so that the run stands on its own.
- **Output.** `research/methods/case_predictions/s46/out_a2/`. The Amendment-1 outputs
  in `out/` are not touched.
- **Selection and deploy.** Amendment 1's selection rule picks again. If it
  picks B, B's deploy fit (`s46_post.R deploy`) is rerun into `out_a2/`. If it
  picks another candidate, the deploy waits for Eric.

**Change 2: the offset-off check (descriptive).**
- **What B0 is.** B with the size model's `lben` offset forced off. Its size
  settings are the best of the six offset-off rows in B's stage-1 size grid;
  its P model is B's.
- **How it is scored.** Beside A and B on all three tests with the frozen code.
- **What is reported.** Q, and Q_B − Q_B0 with its SE.
- **Status.** It cannot be chosen. In test 2, B chose no offset in Amendment 1,
  so B0 may equal B there.

**Change 3: the voted-workbook reference (WB, descriptive).**
- **What it scores.** The vote score that the state workbooks ship
  (`make_vote.py`, `vote_scoring/deploy_table.R`). Within a state, a case's
  expected error dollars equal:
  - the relative error rate for its household-size group and vote count, times
  - a gamma model (log link) of error size on log benefit, household size (6+
    pooled) and the vote.
  The state's FNS level is one constant per state, so it does not change the
  order.
- **Rules.**
  - 300 representative rules: the leading rule of each of the top 100 groups in
    each household-size group.
  - They come from one national mine at seed 117 on the test's training years.
  - Rules that use `count_divisible_by_100` are dropped, as in the workbook.
- **Test 2 (FY2022).**
  - Rules: mined on FY2017-19 (the existing f1030 pool,
    `v270_seed_replicates/fy2022/pools/admitted_f1030_seed117.rds`).
  - Curve and size model: fit on FY2019 votes from rules mined on FY2017-18.
    This needs a new f1030 mine at seed 117. Bins hold at least 50 errors, as
    in the vote study.
- **Test 3 (FY2024).**
  - Rules: mined on FY2022-23. This needs a new f1030 mine at seed 117. No such
    pool exists; the f1030 seed-117 pool in `vote_scoring/deploy/pools/`
    includes FY2024.
  - Curve and size model: as shipped. They are fit on FY2022 votes from
    FY2017-19 rules at seeds 117-119, stacked, with bins of at least 150
    errors.
  - The refit curve must reproduce `vote_scoring/deploy/vote_table.csv`, or
    the run stops.
- **Test 1 (FY2019) is not scored.** No year lies between FY2017-18 rules and
  FY2019, so any curve would be fit on the scored year.
- **Benefit.** The size model uses the recreated benefit, by the same rule as
  `lben`. The shipped workbook uses the issued benefit. That is right on a
  state's own file but would read the gap on the QC frame.
- **Household size.** `cert_HH_size_FS_n`, the case's reported unit size. It is
  the same field as B's `HH_size_n`.
- **Ties.** Broken by row, as for every candidate in the frozen scoring code.
  The workbook's tie-break on issued benefit is not used, for the same reason
  as the benefit.
- **What is reported.**
  - L on tests 2 and 3, and their equal-weight mean.
  - B − WB on the same two tests, with its SE. The workbook's seed variance is
    zero, since it comes from one mine.
  It is reported plainly, as a reference and not a headline (Eric,
  2026-11-03).

**Code and freeze.**
- **`s46_lib.R`.** Carries the `lben` change and an output-folder setting
  (`S46_OUT`). Its new hash is written to `out_a2/manifest_a2.txt` before
  anything runs.
- **`s46_models.R` and `s46_run.R`.** Unchanged (e4de46fa, 8da9c516).
  `s46_run.R` runs the freeze, stage 1, freeze2, fit and score phases into
  `out_a2/`.
- **New files:**
  - `s46_a2.R`: copies the choices, runs B's stage-1 tuning on the held-back
    year only, and scores B0 and WB;
  - `wb_ref.R`: votes, curves, size models and WB's expected dollars;
  - `run_a2.sh`: the night run.
- **Amendment-1 code.** Kept in `s46/frozen_amend1/`.
- **Not changed:**
  - The option-D reference is not rerun. Its own `lben` change in
    `predict_cases.R` takes effect at its next run.
  - The level calibration of the deploy bundle is open while Eric decides. The
    deploy writes the same level columns as before and applies none of them.

**Run order.** One night, about 7-8 hours, one job at a time:
1. Copy the choices and method, write `manifest_a2.txt`, and run
   `s46_run.R freeze`.
2. Run two f1030 mines at seed 117, about an hour each: FY2017-18 (window
   fy2019) and FY2022-23 (window fy2024).
3. Run `wb_ref.R`: votes, curves, size models, and WB's expected dollars on
   FY2022 and FY2024.
4. Run B's tuning (held-back year), stage 1, freeze2, the fits of all eight
   candidates, and the scoring.
5. Score B0 and WB beside A and B.
6. Refit B for deploy, if B is chosen.

A failure in steps 2-3 skips WB only; the rest of the run continues.

### Results of Amendment 2 (run 2026-11-03/04): B is chosen again

> **Takeaway.** With `lben` built from the recreated benefit, the selection
> rule again picks B. B's Q falls from 3.526 to 3.502. All of the fall is in
> test 3, where the issued-benefit offset had been adding about 0.07. GC now
> has the top Q (3.506), but B is within the 1% margin and simpler. Turning B's
> offset off changes Q by +0.017 (SE 0.019), which is not distinguishable from
> zero. The voted workbook scores 3.04 on tests 2 and 3, against B's 3.53 on
> the same tests.

**Run.** `out_a2/run_a2_phases.txt`, 21:34 to 03:59, no failures.
- Two f1030 mines at seed 117: FY2017-18 (33 min) and FY2022-23 (32 min).
- Workbook votes and scorers: 5 min. The refit test-3 curve reproduced
  `vote_scoring/deploy/vote_table.csv`.
- B tuning: 9 min. Stage 1: 2 h 3 min. Fits of all eight: 2 h 41 min.
  Scoring: 4 min. B0 and WB: 9 min. Deploy: 10 min.
- Freeze: `out_a2/manifest_a2.txt` and `out_a2/manifest_freeze.txt`
  (21:33-21:34) hash the code and this ledger before any fit. `s46_lib.R` is
  c852f8b2; `s46_models.R` and `s46_run.R` are unchanged (e4de46fa, 8da9c516).

**Scores by test.**

| | L test 1 | L test 2 | L test 3 | Q | Q under Amendment 1 | prec5 pooled | Eligible |
|---|---|---|---|---|---|---|---|
| A | 3.348 | 3.369 | 3.430 | 3.389 | 3.391 | 0.270 | yes |
| B | 3.397 | 3.495 | 3.561 | 3.502 | 3.526 | 0.280 | yes |
| G | 3.336 | 3.468 | 3.528 | 3.466 | 3.446 | 0.277 | no (test-2 slope 0.759) |
| C | 3.451 | 3.403 | 3.616 | 3.498 | 3.526 | 0.278 | yes |
| GC | 3.489 | 3.382 | 3.639 | 3.506 | 3.471 | 0.275 | yes |
| E | 3.415 | 3.422 | 3.576 | 3.482 | 3.495 | 0.277 | yes |
| D | 3.333 | 3.341 | 3.551 | 3.423 | 3.447 | 0.270 | yes |
| F | 3.446 | 3.416 | 3.620 | 3.504 | 3.531 | 0.277 | yes |

- **Selection.** GC tops Q at 3.506. The candidates within 1% of it are B,
  C, GC, E and F; B has the lowest complexity rank. B − A = 0.113 (SE 0.048).
- **Point-mass detector.** No candidate is near the 2% trigger (largest share
  of top-5% flags in recreated cells: 1.1%).
- **Leaving one test out.** The rule picks B (test 1 left out), GC (test 2)
  and B (test 3). The gains over A on the left-out test are +1.4%, +0.4% and
  +3.8% (Amendment 1: +1.0%, +1.0%, +5.6%).
- **What the change did to B.** In test 1, B's size model now chooses no
  offset (it chose one before), and its L rose from 3.378 to 3.397. In test
  2, B used no offset in either run, and L is unchanged at 3.495. In test 3,
  B still chooses the offset (now at depth 2, before at depth 4), and L fell
  from 3.631 to 3.561. The gap rows were already dropped from scoring, so part
  of the old test-3 score likely came from the issued benefit reading small
  gaps (under $5) or reordering nearby rows. The settings also changed, so the
  0.07 is not all leak: without the offset, test 3 scores 3.603 (B0 below).
- **The dollar side of the other candidates.** GC rose in all three tests
  (Q 3.471 → 3.506). C, D, E and F fell by 0.01-0.03.

**Offset-off check (B0).**
- B0's size settings: depth 3 / min child weight 25 / 533 rounds in test 1,
  4 / 25 / 751 in test 2, 4 / 25 / 616 in test 3.
- In tests 1 and 2, B already had no offset, so B0 equals B. In test 3, B0
  scores 3.603 against B's 3.561.
- Q_B − Q_B0 = −0.017 (SE 0.019). In test 3, B's size model with the offset
  (depth 2, minimum child weight 5) won stage 1 clearly on gamma deviance
  (0.3094 against 0.3254 for the best offset-off row). That win did not carry
  over to dollars per flag.

**Voted-workbook reference (WB; tests 2 and 3, one mine).**

| | L test 2 | L test 3 | Mean | L at 5%, test 2 / 3 | prec5, test 2 / 3 |
|---|---|---|---|---|---|
| WB | 2.900 | 3.182 | 3.041 | 3.008 / 3.240 | 0.244 / 0.300 |
| A | 3.369 | 3.430 | 3.399 | 3.295 / 3.421 | 0.257 / 0.298 |
| B | 3.495 | 3.561 | 3.528 | 3.417 / 3.516 | 0.268 / 0.310 |

- B − WB = 0.487 (SE 0.103); A − WB = 0.358 (SE 0.098).
- For scale, option D (the earlier reference, scored before the `lben`
  change and still holding `count_divisible_by_100`) had L 3.066 and 3.250 on
  these tests, a mean of 3.158.
- WB passes the slope guard (0.98, 1.06) and the shape guard (1.08, 1.15).
- The workbook votes flag 7.9% of FY2022 and 10.5% of FY2024 cases. The
  test-2 scorer is fit on FY2019 votes from FY2017-18 rules; the test-3
  scorer is the shipped one.
- On the size model fit on FY2022: the coefficient on log benefit is 0.138
  with the recreated benefit, against 0.204 with the issued benefit
  (`deploy/size_coefs.csv`).

**Deploy (B, refit).**
- The data, rows and procedure are as before. P settings: depth 6, minimum
  child weight 5, colsample 0.5, 1,485 rounds (unchanged). Size settings:
  depth 4, minimum child weight 25, offset on, 584 rounds (575 before).
- Levels: the model's expected dollar rate has a median of 5.6% by state; the
  dollar factor has a median of 1.75 (0.86-2.99); the P logit offset has a
  median of +0.74 (−0.18 to +1.37). No level is applied; calibration is still
  open.
- The bundle is `out_a2/deploy_B_bundle.rds` (sha256 7fe930be; frame
  e3714039). It replaces the Amendment-1 bundle (8725b6b1), which used the
  issued benefit. It must still be refit after Ben's donor-matching rebuild.
- The deploy's size model kept the offset, as the pre-registered stage-1 grid
  chose it. The B0 check suggests that the offset does not help ranking; the
  rule was not changed after the fact.

## 47. Frame f1104 (Ben's donor matching): the lists' head check is set to report, not halt, for this build by the project lead's ruling (2026-11-05)

Frame f1104 (sha256 4de2373e) is Ben's munging at 7d9fe2d, merged on staging at
cc051b4. Cases stuck at an imputation bound with fewer than 10 donors at every
matching level are dropped. That removes 51 error cases, 28 of them in FY2022-24,
and turns one FY2022-24 error into a clean case. FY2022-24 now has 115,528 cases,
13,135 errors and 212 pile rows. On f1104, a plain xgboost model and the vote
score rank cases about as well as they did on f1030: AUC within 0.004, and the
FY2023 vote gain at 5% is 12.4% against 12.5%.

The first list build on f1104 stopped at the displacement check (2026-08-12):
two mismatch-tagged rules sit in the national top 10, at ranks 4 and 8, where
the check allows none. Both are household 2-3 rules for a few dollars of earned
income per person, and 8 or 9 of each rule's roughly 21 errors are mismatch
rows. Only 1 of the pool's 58,951 rules is flag-tagged, far below the 2% pool
limit. The national top 10 shares no rule with f1030's. The pool's head is a
near tie of rules with 30 to 60 cases each, so which rules lead depends on small
changes in the data.

Ruling (Eric, 2026-11-05): build anyway, as long as rules tagged as known
artifacts are excluded. For this build only, `V250_HEAD_GATE=report` logs a
breach of the head check (national top 40 / top 10, and each state's blend
head) instead of halting. Rules tagged as mismatch or pile artifacts are still
dropped before the fill, the 2% pool-share gate still halts, and the runner
still checks that no list carries a tagged rule. The default is unchanged: the
check halts.

### Results (built 2026-11-05)

`run_f1104_resume.cmd` rebuilt the lists from the cached f1104 national pool and
then the WA, DC and MI vote workbooks. The head check logged 47 breaches: the
national pool and 46 of the 49 state blend heads. Every breach was the same two
national rules, and both were dropped before the fill. All 196 lists passed the
runner's checks: 35,427 list rows, no fill gaps, no tagged rule on any list,
and 3,919 rules on the rule sheet. The lists are in `research/methods/f1104_lists/`; they
are not shipped to `archive/state_delivery_lists/`.

**Lists, case level.** Both list sets were evaluated on the f1104 frame, on
each state's FY2022-24 cases. The comparison is in-sample, and it slightly
favors the f1104 lists: they were mined on this frame, while the f1030 lists
were also mined on 28 error cases that f1104 no longer has. Output:
`research/methods/f1104_lists/stats/list_compare_f1030_f1104.csv`.

| List | Cases flagged, f1030 -> f1104 | f1030 flags still flagged | Errors | Error $ | Precision | States more / fewer / same errors |
|---|---|---|---|---|---|---|
| Blended 5% | 17,150 -> 17,306 | 73% (57-85%) | 5,529 -> 5,764 | $1,044,336 -> $1,088,233 | 0.322 -> 0.333 | 33 / 11 / 5 |
| Blended 10% | 34,423 -> 34,639 | 80% (72-84%) | 8,656 -> 8,810 | $1,574,310 -> $1,607,770 | 0.251 -> 0.254 | 34 / 12 / 3 |
| National-only 5% | 17,176 -> 17,306 | 73% (67-81%) | 4,794 -> 4,969 | $900,198 -> $950,239 | 0.279 -> 0.287 | 34 / 10 / 5 |
| National-only 10% | 34,354 -> 34,639 | 80% (62-87%) | 7,671 -> 7,888 | $1,405,926 -> $1,432,364 | 0.223 -> 0.228 | 35 / 11 / 3 |

**Workbooks, testing-data comparison block** (5.2.b tab; each state's Step 2
cases, FY2022-24, in-sample; cases / errors / error $ per case, f1030 ->
f1104). The f1030 MI figures come from its last build
(`workbooks_f1030_mi_prior_year.log`), which has no fourth row.

| Row | WA | DC | MI |
|---|---|---|---|
| Top 10% of all cases by expected error $ | 196/51/$64.67 -> 196/48/$64.02 | 220/92/$118.94 -> 220/94/$121.34 | 254/79/$80.91 -> 254/79/$81.85 |
| Top 10% of each size group | 196/25/$30.26 -> 196/33/$39.96 | 221/65/$76.67 -> 221/77/$90.76 | 255/58/$44.25 -> 255/57/$40.85 |
| Rules with Include? = TRUE | 191/49/$59.87 -> 179/58/$69.08 | 219/152/$159.63 -> 215/142/$139.87 | 254/109/$98.26 -> 228/100/$100.04 |
| Top cases by expected $, as many as Include? flags | 191/50/$65.84 -> 179/46/$68.44 | 219/91/$119.01 -> 215/91/$121.93 | - -> 228/69/$80.58 |

Votes on Step 2 (expected and verified by the build): WA 392 -> 442, DC 314
-> 302, MI 659 -> 665; cases with a vote: WA 116 -> 137, DC 113 -> 117, MI
175 -> 208.

**Limits.** In-sample, one seed. Not committed; staging only.

## 48. Pre-registered: candidate B refit on frame f1104 with its frozen settings, scored as in §46 (2026-11-06)

Eric asked how the selected per-case model (§46 candidate B) performs on frame
f1104 at a 5% review workload. This is a descriptive re-run, not a new
selection: nothing is chosen from it, and the deploy bundle is not refit here.

- **Model.** B as frozen in Amendment 2: the P model (xgboost, logistic) times
  the gamma size model, with the state term, bagged over seeds 117-126. The
  stage-1 settings (`out_a2/S1_W*.rds`, B's elements only), the training-year
  and percentile choices (`out_a2/choices_W*.rds`) and the tuning method
  (holdout) are copied unchanged. Nothing is retuned on f1104.
- **Data.** f1104 (`additional_data/reg_model_data.rds`, 231,551 rows,
  sha256 4de2373e). The only code change is the frame `load_s46` reads; the
  driver `s46_f1104.R` swaps it at run time and leaves the frozen files as
  they are.
- **Tests.** The three §46 tests: test 1 (train FY2017-18, score FY2019),
  test 2 (train FY2017-19, score FY2022), test 3 (train FY2022-23 with the
  old years, score FY2024).
- **Reported, per test, at each state's top 5% of cases.** Precision
  (`prec5`), error dollars per flagged case, lift at 5% (`L_5pct`), the share
  of over-tolerance error dollars caught, and the §46 L over the five budgets.
  Scoring uses the frozen rules: the $5 gap filter, Step-7, pile and
  mismatch rows dropped (`keep_of`), the flag count set by each state's full
  case count.
- **Comparison.** B on f1030 (`out_a2`), recomputed with the same code so the
  5% figures are like for like. Differences between frames mix the data change
  with refitting noise; the seed variance of L is reported beside them.
- **Output.** `research/methods/case_predictions/s46/out_f1104/`. Staging only; not
  committed.

### Results (run 2026-11-06): B on f1104 at a 5% workload is within 2% of f1030 on the newer tests; test 1 is 4.7% lower

> **Takeaway.** Refit on f1104 with its frozen settings, B ranks cases about
> as well as on f1030. At each state's top 5% of FY2024 cases (test 3) it
> flags 1,981 cases, 31.0% of them over-tolerance errors, catching $74 of
> error per flagged case and 18.3% of all error dollars. On f1030 the same
> figures were 31.0%, $75 and 18.4%. On test 2 (FY2022) f1104 is 1.5% lower
> on L; on test 1 (FY2019) it is 4.7% lower.

**Run.** `s46_f1104.R` setup, fit and score, 10:35 to 10:50, no failures.
The fits took 10 minutes. The f1030 rows are rescored from `out_a2`'s fits
and reproduce Amendment 2's L and prec5 exactly. Output:
`s46/out_f1104/s48_B_f1104_vs_f1030.csv`; hashes in `manifest_f1104.txt`.

| Test (score year) | Frame | L | Precision at 5% | Error $ per flag | Share of error $ caught | Share of errors caught | Lift at 5% |
|---|---|---|---|---|---|---|---|
| 1 (FY2019) | f1104 | 3.236 | 0.238 | $37.96 | 16.9% | 12.9% | 3.23 |
| 1 (FY2019) | f1030 | 3.397 | 0.244 | $39.43 | 17.6% | 13.2% | 3.36 |
| 2 (FY2022) | f1104 | 3.442 | 0.267 | $55.02 | 17.3% | 13.4% | 3.37 |
| 2 (FY2022) | f1030 | 3.495 | 0.268 | $55.85 | 17.5% | 13.5% | 3.42 |
| 3 (FY2024) | f1104 | 3.495 | 0.310 | $74.22 | 18.3% | 14.2% | 3.51 |
| 3 (FY2024) | f1030 | 3.561 | 0.310 | $74.72 | 18.4% | 14.2% | 3.52 |

- The 5% workload is 1,910, 1,838 and 1,981 flags across 49 state-years.
  For scale, picking cases at random would find 9.4%, 10.1% and 11.2% errors
  and $11.51, $16.25 and $20.81 per case.
- The seed variance of a single seed's L is 0.0006-0.0013 on f1104, so the
  ten-seed bag's own noise is near 0.01. The test-1 gap (0.16) and the test-3
  gap in L (0.066) are larger than that. The test-3 gap sits in the four
  budgets other than 5%: at 5% the two frames differ by 0.01 in lift.
- Calibration guards: slopes 0.95, 0.88, 1.03 and shape ratios 0.93, 0.94,
  1.01, all inside §46's bounds (0.8-1.25 and 0.8-1.2).
- **Limits.** Settings were tuned on f1030 and not retuned, which can only
  disadvantage f1104. The frames differ in both training and scored cases, so
  the gap mixes the label and input changes with refitting. Not committed;
  staging only. The deploy bundle is still the f1030 fit.

**Addendum (2026-11-06, before running): the 10% workload by state.** Eric
asked for B's performance at a 10% workload across states (a README map
version is deferred to next week). `s46_f1104_states.R` reads the f1104 fits above
(nothing is refit) and, for each test and state, flags round(10% of the
state's cases) from the top of the kept rows. It reports precision, error $
per flag, the share of error $ caught (dollar recall) and that share divided
by 10%, the README map's "times random sampling". Output:
`out_f1104/s48_B_f1104_by_state_10pct.csv` and `s48_B_f1104_summary_5_10pct.csv`.

*Result of the addendum.* At a 10% workload in FY2024 (test 3), B flags 3,954
cases across 49 states: precision 0.272 (base rate 0.113), $61.27 of error per
flag, 30.2% of error dollars caught, 3.0 times random sampling. By state, the
median is 2.98 times random (10th-90th percentile 2.08-4.07; range 1.53 for
North Dakota to 5.27 for South Dakota), and median precision is 0.269
(0.156-0.411). No state falls below its base error rate. Tests 1 and 2 at 10%:
precision 0.225 and 0.245, 29.8% and 29.3% of error dollars, 2.98 and 2.93
times random; in test 2 one state (precision 0.037) falls below its base rate.

**Deploy on f1104 and predict_cases (2026-11-06).** B's deploy bundle was refit
on f1104 by `s46/s46_deploy_f1104.R`, which runs `s46_post.R`'s deploy step
with only the frame changed: `s46/out_f1104/deploy_B_bundle.rds` (sha256
9c702979; frame 4de2373e; staging commit cc051b4). Settings re-chosen with
FY2024 held back: P depth 6, minimum child weight 5, colsample 0.8, 1,367
rounds; size depth 4, minimum child weight 25, offset on, 713 rounds. The
f1030 bundle (7fe930be) is superseded. `case_predictions/predict_cases.R` now
scores cases with this bundle; the option-D stack is archived in
`case_predictions/archive_optionD/`. No level is applied: P and dollars are the
model's own, in FY2024 dollars. Check (`PC_MODE=check`): scoring each state's
FY2024 frame rows through predict_cases reproduces the bundle's own mean P and
dollar rate for all 49 states exactly (largest difference 0).

## 49. A benefit check for arithmetic errors (QC element 520) goes into every workbook: on the national data about two in three of its flags are element-520 errors, at 0.18% of cases (2026-11-09; staging, figures provisional on frame f1104)

**What is added.** Every state workbook gets a benefit check. It recalculates
each case's benefit from the case's own inputs, using the review year's maximum
allotment, standard deduction, shelter cap and minimum benefit. It flags the
case when the result differs from the issued benefit by more than that year's
federal tolerance ($56 in FY2024). The recalculation is the one the workbook
already makes for the benefit features (`_c_benrec`), capped at the maximum
allotment. A new optional input column, `ALLOTMENT_ADJUSTMENT` (1 none, 2
prorated, 3 other), lets a state skip cases whose issued benefit is not a full
month's benefit. When the column is blank, every case is checked. The check
ships as three rules, one per household-size group ("Benefit check (HH 1)" and
so on), with Include? set to TRUE. It is not part of the vote. Eric asked for
the check (2026-11-09) because these errors are common in some states and an
independent recalculation finds them directly.

**Why the data support it.** Three findings, all on FY2022-24, 49 states,
115,528 cases.

1. *Element-520 errors are rare nationally but concentrated in a few states.*
   350 of the 13,135 errors over the tolerance list element 520 among their
   elements: 2.7% of errors and 2.4% of error dollars. The share was 3.0% in
   FY2022, 3.7% in FY2023 and 1.4% in FY2024. The median state's share is
   0.8%. Six states are at 5% or more: West Virginia 38% (66 of 175 errors),
   the District of Columbia 9.3%, Michigan 8.2%, Illinois 6.8%, Rhode Island
   5.6% and Indiana 5.4%.

2. *The check is precise and flags very few cases.* We counted a flag as a
   catch only when the case's errors include element 520. The national
   estimate (`../../1_excel_workbook/excel_rules_for_states/benefit_check_national.R`) is:

   | Group | Flagged | Element-520 errors | Precision | Error $ per flag |
   |---|---|---|---|---|
   | All | 211 (0.18% of cases) | 136 | 0.645 | $86 |
   | HH 1 | 33 | 23 | 0.70 | $75 |
   | HH 2-3 | 106 | 66 | 0.62 | $82 |
   | HH 4+ | 72 | 47 | 0.65 | $98 |

   The base error rate is 0.114, and a randomly chosen case carries about $20
   of error. So a flag is about 5.7 times as likely as a random case to be an
   error, and it carries about 4.3 times the dollars. The check catches at
   least one element-520 error in 35 states. Michigan, Georgia, Illinois and
   Indiana hold 38% of the catches (52 of 136). The check finds 0.8% of all
   error dollars. It is a narrow tool that adds a kind of error the ranked
   lists are not built to find. It does not replace them.

3. *A state needs nothing new to use it.* The inputs are the ones the
   workbook already asks for. The adjustment column is optional.

**Why Step 2 cannot score it, and how the estimate is built.** The Step 2
testing data hold inputs reconstructed from the QC reviewer's values. Where the
reconstruction does not reach the issued benefit, the gap marks a failed
reconstruction, not an agency calculation error. Rows with such a gap have an
error rate of 0.48, against 0.11 overall. Scoring the check on Step 2 would
therefore reward it for finding reconstruction failures, which is a leak. The
Step 2 column is left blank, so the check never fires there. Step 3 shows the
national estimate instead, labeled as such. The check is left out of the Step 6
share-back (Eric, 2026-11-09). On Step 5.1, where a state pastes its own
pre-review records, the check runs like any other rule. The estimate counts
flags as follows:

- Of the 823 cases the recalculation flags on the frame, 136 are element-520
  errors (caught) and 75 are clean cases (false flags). The other 612 are
  errors that do not list element 520. These are left out, on the assumption
  that with a state's own records their inputs would reproduce the issued
  benefit. That assumption cannot be tested on public data. If some of those
  cases would still be flagged, precision against element-520 errors falls,
  but each such flag is still an error case.
- The 75 false flags are cases where the workbook's simplified calculation
  differs from the agency's correct one, for example because of a state
  option the workbook does not model. Those disagreements would also occur
  with a state's own records.
- 49 flags (39 of them catches) are cases the munging matched with last
  year's tables (nature 79, "incorrect use of allotment tables"). The check
  uses the review year's tables only, so it flags them as intended.
- 1,345 cases with adjustment code 2 or 3 are skipped.

**The estimate likely understates recall.** The check misses 214 of the 350
element-520 errors. For 180 of them, the munging moved an input (earnings down
in 51, unearned income down in 34, and so on) until the recreated benefit
equaled the issued one, so in the frame the arithmetic error looks like an
input difference. West Virginia shows this most: the check catches 2 of its 66
element-520 errors on the frame. With a state's own records the caseworker's
inputs would stand as entered, and those errors should show. We cannot measure
by how much from public data.

**Verification (WV test build, scratchpad only).**
- In real Excel, after a full recalculation, the Step 5.1 check matched an
  independent calculation on all 200 sample rows. Seventeen rows were altered
  to test it:
  - issued benefit raised by $100: flagged;
  - raised by $100 with adjustment code 2, or with 3 entered as text: not
    flagged;
  - raised by $5: not flagged;
  - raised by $100 with code 1: flagged.
- Excel's recalculated benefit equals the frame's recreated benefit on every
  row.
- `crosscheck_rules.py WV` reports 0 mismatches. The Step 2 union counts are
  unchanged, because the check never fires there.
- Caveat: the Step 5.1 demo block is a reconstructed FY2024 sample, so the
  check can fire on a reconstruction failure there. In the WV demo it flags
  one unaltered case (issued $438, recalculated $535).

**Files (staging-v2.7 worktree, uncommitted).**
- New: `../../1_excel_workbook/excel_rules_for_states/benefit_check_national.R` and its output,
  `benefit_check_national.csv`.
- Changed: `rule_selection.py`, `build_workbook_v2.py`, `make_live.py`,
  `make_input_workbook.py`, `crosscheck_rules.py`, `workbook_layout.py` and
  `export_state_frame.R`.
- The national figures are from frame f1104 (sha256 4de2373e). They must be
  recomputed on the next frame before the workbooks are rebuilt.

## 50. Pre-registered: a proration flag (`prorated_i`, ALLADJ = 2) as a candidate input, in place of `initial_month_i`; to run on the post-munging frame (2026-11-09; not yet run)

**Decision (Eric, 2026-11-09).** If a proration input is tested, it is
`prorated_i` = 1 when the allotment-adjustment code is 2 (prorated), and 0
otherwise. It is not Ben's `initial_month_i` (prorated and certified in the
sample month). `initial_month_i` stays in the frame as Ben defines it, but it
is not a model input. `prorated_i` passes the leak test: ALLADJ comes from the
case record, and a state has it before any review. In the workbooks it can be
computed from the ALLOTMENT_ADJUSTMENT column (§49).

**Why this variable.** These figures are from FY2022-24 on frame f1104.
- *What the flag captures is proration, not new applicants.* Among cases
  certified in the sample month, new certifications without proration err
  at about 0.10 and renewals at about 0.125. The prorated ones err at 0.157
  (153 new certifications) and 0.309 (55 renewals, mostly households that
  lapsed and reapplied).
- *The prorated errors are disproportionately arithmetic.* Of the 41 errors
  among initial-month cases, 8 have element 520 (arithmetic computation) as
  their first element. That is 20%, against under 1% of all errors.
- *Requiring the sample-month certification adds little.* Prorated cases
  certified earlier err at 0.148, against 0.197 for those certified in the
  sample month. The broader flag doubles the group: 417 cases, error rate
  0.172, against 0.114 overall.
- *No current input shows proration.* ALLADJ is not an input, and the frame
  restores prorated benefits to a full month, so the benefit ratios don't
  show it either.

**Expected size.** Small. On f1104 there are 547 prorated cases in the
training years FY2017-19, with error rates near the base rate in each year:

| Year | Prorated | Their error rate | All cases |
|---|---|---|---|
| FY2017 | 189 | 0.106 | 0.087 |
| FY2018 | 183 | 0.137 | 0.094 |
| FY2019 | 175 | 0.103 | 0.101 |

FY2022-24 has 417 prorated cases. Ben's 2026-11-09 proration changes keep
more prorated cases (his CHANGELOG: 964 to 6,972 reaching Step 8, all years),
so the counts must be taken again on the new frame. We expect no detectable
gain if the group stays this small.

**Design.**
1. On the new frame, first report the prorated count and error rate by year.
   The label must be settled first (AMTERR-based `over_threshold`, and
   whether nature 97 / agency 26 cases count as errors).
2. If FY2017-19 holds fewer than 1,000 prorated cases, stop and record "too
   few cases to test."
3. Otherwise run the §42 screen unchanged except for the frame:
   - ranger alone (1,000 trees, depth 4, minimum node 20);
   - mined on FY2017-19, scored on FY2022;
   - 49 states, the national pool and the shipped fill walk;
   - budgets of 5% and 10%;
   - three seeds;
   - arms: A = the shipped 19 features; B = A + `prorated_i`.

**Rule set before running.** B counts as a candidate only if it catches more
FY2022 errors than A at both budgets on all three seeds. A candidate then
needs the shipped engines (xgboost + ranger) and a one-year-ahead check
before it can ship. If B fails, the question is closed for the lists. Any use
in the per-case model (§46 candidate B) would need its own pre-registration.

## 51. The shipped per-case model on frame f1109: held-out results at 5% and 10% workloads, the state package's checks, the workbook vote score on the same cases, and what a missing input column does (2026-11-11)

> **Takeaway (about our pipeline).** Refit on f1109 with its frozen §46
> settings, candidate B ranks cases about as well as on f1104. At each state's
> top 10% of FY2024 cases (one year ahead), 27.2% of flagged cases have an
> over-tolerance error against 11.1% at random, and the flags hold 30.7% of
> error dollars; three years ahead (FY2022) the figures are 24.3% against
> 10.0%, and 29.7%. On the same FY2024 cases and flag counts, the workbook
> vote score catches 26.9% of error dollars at 10% and 16.2% at 5%,
> against B's 30.7% and 18.3%. The state package built from the deployed
> model reproduces the repo's own scoring, and a column a state does not
> record changes the ranking far less filled with 0 than left blank.

**Why this entry.** The state model package
(`4_prediction_model/snap_case_model/`, commit 8b39309) ships B's deploy
bundle refit on f1109. Its guide and model card quote held-out figures from a
run on 2026-11-10 that no section recorded. This entry records that run, the
deploy refit, the package's checks, and two measurements made for the guide.
It is descriptive: nothing was chosen from these numbers.

**Terms.**
- *B*: §46's selected per-case model. A P model (xgboost, binary logistic)
  gives each case's probability of an error over the year's federal tolerance;
  a size model (xgboost, gamma, fit on error cases only) gives the error amount
  if there is one. Both carry a one-hot state term and are bagged over seeds
  117-126. Cases are ranked within a state by expected error dollars, P times
  size.
- *Workload*: the share of a state's cases flagged, from the top of the
  ranking. Flags = round(5% or 10% of the state's full case count).
- *Precision*: share of flagged cases with an error over the tolerance. *Base
  rate*: that share among all scored cases. *Dollar recall*: share of all
  error dollars that fall in the flagged cases. *Times random*: dollar recall
  divided by the workload, so 1.0 is what random review would catch.

**Design (the §48 rerun with only the frame changed).** Driver
`research/methods/case_predictions/s46/s46_f1109.R` (setup, fit, score) and
`s46_f1109_states.R` (by state, 5% and 10%); outputs in
`research/methods/case_predictions/s46/out_f1109_eval/`; code, ledger and both frames
hashed in `manifest_f1109.txt` (2026-11-10 10:42) before scoring.
- **Model.** B as frozen in §46 Amendment 2. Each test's stage-1 settings,
  training-year choice and percentile choice are copied from `out_a2`; nothing
  is retuned. Test 1 uses within-state percentile inputs, tests 2 and 3 do
  not; test 3 adds the older years to FY2022-23.
- **Data.** f1109 (`additional_data/reg_model_data.rds`, 237,557 rows, sha256
  08e0e825). Its label is AMTERR over the tolerance; f1104's was |RAWBEN -
  FSBEN| over the tolerance (driver header), so the frame comparison below
  mixes a label change with the data change.
- **Tests.** Each scores a later year than any training year; none is
  interpolated. Test 1: train FY2017-18, score FY2019. Test 2: train
  FY2017-19, score FY2022, three years ahead, the gap the shipped model faces
  on FY2027 cases. Test 3: train FY2017-19 and FY2022-23, score FY2024, one
  year ahead.
- **Scoring rows.** As in §46 (`keep_of`), rows with an income pile, a
  maximum-benefit mismatch, a Step-7 recreation, or a recreated-versus-issued
  gap over the cut are set aside before scoring: 937 of 39,239 cases (2.4%),
  892 of 37,680 (2.4%) and 1,026 of 40,497 (2.5%) in tests 1-3. Training used
  all rows. Error dollars are nominal dollars of the scored year.

### Results: pooled over 49 states

`out_f1109_eval/B_f1109_summary_5_10pct.csv`; medians and percentiles over
states from `B_f1109_by_state_5_10pct.csv`.

| Test | Workload | Flags | Precision | Base rate | Error $ per flag | Dollar recall | Times random, pooled | Times random, median state (10th-90th pct) | Median state precision |
|---|---|---|---|---|---|---|---|---|---|
| 1 (FY2019) | 5% | 1,961 | 0.247 | 0.093 | $39.39 | 17.8% | 3.56 | 3.48 (1.90-4.79) | 0.233 |
| 1 (FY2019) | 10% | 3,926 | 0.221 | 0.093 | $32.67 | 29.5% | 2.95 | 3.08 (1.89-3.85) | 0.207 |
| 2 (FY2022) | 5% | 1,883 | 0.253 | 0.100 | $51.96 | 16.6% | 3.32 | 3.37 (2.08-5.14) | 0.273 |
| 2 (FY2022) | 10% | 3,765 | 0.243 | 0.100 | $46.47 | 29.7% | 2.97 | 2.85 (2.15-4.22) | 0.260 |
| 3 (FY2024) | 5% | 2,027 | 0.309 | 0.111 | $73.20 | 18.3% | 3.66 | 3.65 (2.35-5.10) | 0.290 |
| 3 (FY2024) | 10% | 4,049 | 0.272 | 0.111 | $61.35 | 30.7% | 3.07 | 2.94 (2.12-4.06) | 0.265 |

**Weakest and strongest states (times random).**
- Test 1: lowest Nebraska, 1.22 at 5% (6 errors in 45 flags) and 1.23 at 10%
  (10 in 91); highest Nevada 6.70 (5%) and Louisiana 5.39 (10%). One state
  below its base rate at 5%, none at 10%.
- Test 2: Wyoming 0.00 at 5% (0 errors in 14 flags) and 0.32 at 10% (1 in 28);
  Delaware 0.98 at 10%; next lowest at 5% Maryland 1.58. Highest Vermont 7.86
  (5%) and South Dakota 7.21 (10%). One state below its base rate at 5%, two at
  10%.
- Test 3: New Hampshire 1.41 at 5% (2 errors in 32 flags); North Dakota 1.69
  at 10% (7 in 45). Highest South Dakota 7.02 (5%) and Kentucky 4.95 (10%). One
  state below its base rate at 5%, none at 10%; no state below 1.0 at either.

**Against f1104 (§48), at the 5% workload** (`out_f1109_eval/B_f1109_vs_f1104.csv`,
both frames scored with the same code):

| Test | Precision f1104 / f1109 | Error $ per flag f1104 / f1109 | Dollar recall f1104 / f1109 |
|---|---|---|---|
| 1 (FY2019) | 0.238 / 0.247 | $37.96 / $39.39 | 16.9% / 17.8% |
| 2 (FY2022) | 0.267 / 0.253 | $55.02 / $51.96 | 17.3% / 16.6% |
| 3 (FY2024) | 0.310 / 0.309 | $74.22 / $73.20 | 18.3% / 18.3% |

At 10%, f1104 (§48 addendum) had precision 0.225, 0.245 and 0.272 and dollar
recall 29.8%, 29.3% and 30.2% in tests 1-3, against f1109's 0.221, 0.243 and
0.272 and 29.5%, 29.7% and 30.7%. Test 3 is unchanged; test 2 is lower at 5%
and level at 10%; test 1 is higher at 5% and level at 10%. The two frames keep
different cases and carry different labels, so these differences cannot be
assigned to either cause.

### Against the workbook vote score (test 3, FY2024)

**What was compared.** *WB* is the vote score the state workbooks ship: each
case's count of rule votes is turned into an expected error amount by a vote
curve and a size model, and cases are ranked within a state by that amount.
We rebuilt it on f1109 as §46 Amendment 2 built it on the earlier frame, and
scored it on test 3 only:
- **Votes on FY2024** come from a national mine of FY2022-23 f1109 cases at
  one seed (117); 11.3% of FY2024 cases have at least one vote.
- **The scorer** (vote curve and size model) is fit on FY2022 votes from the
  FY2017-19 f1109 rule pools (seeds 117-119). The refit vote curve matched
  the shipped `vote_scoring/deploy/vote_table.csv`.
- **Vote cap.** The size model caps votes at 7, as the shipped workbook does.
  The uncapped score is reported beside it.
- **Benefit.** The size model reads the recreated benefit; the shipped
  workbook reads the issued benefit.
- **Rows.** Both scores flag the same number of cases per state from the same
  kept rows (2,027 at 5%, 4,049 at 10%, of 40,497 cases). The by-state script
  stops unless each state's cases, kept rows, flags, errors and error dollars
  match B's file; it ran through.

| Score | Workload | Errors caught | Precision (base 0.111) | Error $ per flag | Dollar recall | Pooled times random | Median state times random (10th-90th pct) | Lowest state |
|---|---|---|---|---|---|---|---|---|
| B | 5% | 627 | 0.309 | $73.20 | 18.3% | 3.66 | 3.65 (2.35-5.10) | New Hampshire 1.41 (2 errors in 32 flags) |
| WB | 5% | 595 | 0.294 | $64.58 | 16.2% | 3.23 | 3.24 (1.72-4.73) | Maryland 1.01 (7 in 34) |
| WB, uncapped | 5% | 599 | 0.296 | $65.03 | 16.3% | 3.26 | 3.21 (1.66-4.73) | Maryland 1.01 (7 in 34) |
| B | 10% | 1,100 | 0.272 | $61.35 | 30.7% | 3.07 | 2.94 (2.12-4.06) | North Dakota 1.69 (7 in 45) |
| WB | 10% | 1,001 | 0.247 | $53.76 | 26.9% | 2.69 | 2.74 (1.55-3.46) | Idaho 1.10 (6 in 97) |
| WB, uncapped | 10% | 997 | 0.246 | $53.55 | 26.8% | 2.68 | 2.74 (1.50-3.44) | Idaho 1.10 (6 in 97) |

- **State by state.** B's times random is higher than WB's in 33 of 49
  states at 5% and 36 of 49 at 10%. The median state difference (B minus WB)
  is 0.47 at both workloads (10th-90th percentile -0.90 to 2.05 at 5%, -0.45
  to 1.06 at 10%).
- **Where WB does better.** WB leads by more than 0.5 in 10 states at 5% and
  4 at 10%. The largest at 5% are Utah (4.82 against 2.65; 8 errors against
  7 in 51 flags), Nebraska (4.70 against 3.02) and Kentucky (5.03 against
  3.38); at 10%, Illinois (3.17 against 2.46), New Jersey (3.27 against 2.59)
  and Oregon (3.32 against 2.74). At 5% these rest on 32-51 flags per state.
- **No state below random.** Neither score falls below 1.0 times random in
  any state at either workload.
- **In §46's terms.** L (error dollars per flagged case as a multiple of the
  mean per case, averaged over the 2%, 3%, 5%, 7.5% and 10% workloads): B
  3.522, WB 2.983, WB uncapped 3.011. At 5% alone: 3.512, 3.071 and 3.091.
- **The cap.** Capping votes at 7 changes little: 595 against 599 errors
  caught at 5%, 1,001 against 997 at 10%.
- **Limits.** WB's votes rest on one mine seed, so its seed-to-seed spread is
  not measured here. Tests 1 and 2 were not scored for WB on f1109. The
  comparison was run after B was chosen and decided nothing.
- **Artifacts.** `research/methods/case_predictions/s46/wb_ref_f1109.R` (votes, curve,
  size model and WB's expected dollars; `wb_ref.R` with the frame set to
  f1109, the vote cap, and test 3 only), `s46_f1109_wb_states.R` (by state
  and national figures) and the runner `run_wb_f1109.cmd`. Outputs in
  `s46/out_f1109_wb/`: `WB_f1109_by_state_5_10pct.csv`,
  `WB_f1109_uncapped_by_state_5_10pct.csv`, `WB_f1109_national.csv`, and
  `s46_log.txt` and `phases.txt` (run 2026-11-11, 14:11 to 15:08; the step
  logs `1_wb_votes_fy2022.log` to `5_states.log` are gitignored). The FY2022-23 rule pool is
  `research/methods/v270_seed_replicates/pools/admitted_f1109_seed117.rds`
  (gitignored).

### The deploy refit on f1109

`research/methods/case_predictions/s46/s46_deploy_f1109.R` runs `s46_post.R`'s deploy
step with only the frame changed: `s46/out_f1109/deploy_B_bundle.rds` (sha256
cf317959, built 2026-11-10 from staging commit 8b8d99f; committed in
4c51de0). Settings were re-chosen with FY2024 held back (197,060 fitting
rows): P depth 6, minimum child weight 5, column sample 0.5, 1,250 rounds best
on the holdout and 1,507 in the fit on all 237,557 rows; size depth 4, minimum
child weight 25, offset on, 850 rounds. The size model's starting value is
log(size) = 3.894 + 0.227 x log(1 + recomputed benefit). The f1104 bundle
(9c702979) is superseded. The deployed settings themselves were not scored on
a held-out year: the tests above rerun the fitting procedure with each test's
frozen settings.

### The state package's checks

`research/methods/case_predictions/validate_case_model_package.R`; log and CSVs in
`research/methods/case_predictions/case_model_validation/`. The package (built by
`make_case_model_package.R`) rebuilds the 18 inputs from the 21 raw columns
of the workbook's Step 2 with an R port of the workbook's feature code.
- **Model file.** The package's model (`snap_case_model.rds`, sha256 08591382)
  holds the bundle's twenty fitted models, inputs, states, offset and CPI
  values unchanged.
- **Features.** Built from the raw columns, all 18 inputs match the frame for
  99.919% of FY2022-24 cases (118,247) and 99.769% of FY2017-19 cases
  (119,310). Every difference is in the two benefit ratios (`rawben_rel_max`
  99.964% and 99.841%; `unc_rawben_rel_max` 99.919% and 99.769%). Lowest
  states: Utah 99.702% and Indiana 99.544% in FY2022-24; Michigan 96.656% and
  96.616% in FY2017-19.
- **Scores.** P identical for 99.929% (FY2022-24) and 99.864% (FY2017-19) of
  cases; largest P difference 0.029 and 0.030; largest expected-dollar
  difference $10.84 and $6.70. Lowest state Spearman correlation of expected
  dollars 0.9999 in both. Lowest state overlap of the top 10%: 0.985
  (Maryland, FY2022-24) and 1.000 (FY2017-19).
- **Against the repo's scoring script.** On Washington's 710 FY2024 cases the
  package and `predict_cases.R` give the same P and expected dollars (largest
  difference 0), the same rank for every case, and the same rules listed.

### What a missing input column does

Training data hold few blank inputs: the largest blank shares are
`months_since_cert_n` 0.062%, `homeless` 0.020% and `expedited_i` 0.007%. On
each state's FY2024 frame cases (a training year), one raw column at a time
was set blank, or set to 0, for every case, and the state's top 10% compared
with its top 10% with every column present
(`case_model_validation/column_effects_fy2024.csv`). Cells give the median
state's overlap (lowest state in brackets).

| Column | Left blank | Filled with 0 |
|---|---|---|
| HOMELESS_DEDUCTION | 0.54 (0.32) | 1.00 (0.99) |
| HOMELESS_FLAG | 0.86 (0.65) | 1.00 (0.89) |
| CHILD_SUPPORT_EXPENSES | 0.54 (0.32) | 0.99 (0.95) |
| NUM_ABAWD | 0.68 (0.53) | 0.98 (0.83) |
| EXPEDITED | 0.88 (0.79) | 0.98 (0.92) |
| DEPENDENT_CARE_DEDUCTION | 0.54 (0.32) | 0.97 (0.89) |
| MEDICAL_DEDUCTION | 0.46 (0.24) | 0.97 (0.86) |
| MARRIED_FLAG | 0.66 (0.40) | 0.96 (0.85) |
| NUM_ELDERLY | 0.39 (0.15) | 0.94 (0.80) |
| NUM_DISABLED | 0.39 (0.15) | 0.94 (0.89) |
| CATEGORICALLY_ELIGIBLE | 1.00 (0.77) | 0.92 (0.87) |
| NUM_CHILDREN | 0.67 (0.48) | 0.88 (0.74) |
| MONTHS_SINCE_CERT | 0.78 (0.64) | 0.81 (0.59) |
| UTILITY_COSTS | 0.47 (0.27) | 0.75 (0.62) |
| EARNED_INCOME | 0.48 (0.26) | 0.68 (0.46) |
| RENT | 0.48 (0.30) | 0.67 (0.52) |
| UNEARNED_INCOME | 0.50 (0.30) | 0.32 (0.08) |
| ORIGINAL_BENEFIT_AMOUNT | 1.00 (1.00) | not run |

The package stops on a column blank for every case. For the first ten rows it
tells the state to fill 0 (median overlap 0.94-1.00 filled, 0.39-0.88 blank);
without the next seven it says the model should not be used (0.32-0.92 even
filled with 0). The issued benefit enters the score only as a fallback for the
size model's starting value, which is why blanking it changes nothing here.

### The gap between published error rates and the model's dollar rate

`research/methods/case_predictions/rate_gap_fy2024.R` (output
`case_model_validation/rate_gap_fy2024.csv`), on each state's FY2024 cases, a
year the model was trained on, with every amount in FY2024 dollars:
- FNS FY2025 payment error rate / the model's dollar error rate (sum of P x
  size over sum of issued benefit): median 1.89 (0.92 to 3.28).
- FNS rate / the error dollars visible in the public file over the same
  issued benefit: median 1.53 (0.96 to 3.17).
- Visible error dollars / the model's predicted error dollars: median 1.20
  (0.74 to 1.83). The cause of this part has not been found.
- Across states, FNS / model falls as the share of a state's FY2022-24 error
  cases visible in the public file rises (Spearman -0.34; shares from
  `research/methods/state_error_accounting/visibility_by_state_2022_2024.csv`). If the
  missing error cases were the size of the visible ones on average, missing
  cases alone would give a median of 1.37 (100 / share visible). The FNS rate
  is also for FY2025 and weighted by the QC sample design; neither difference
  is separated here.

**Caveats.**
- The same three tests chose B from eight candidates (§46), so these figures
  carry selection optimism; §46 reports a leave-one-test-out check.
- Test 1 uses within-state percentile inputs, which the deployed model and the
  package do not build.
- Public QC files omit households found ineligible (each state's file shows
  43-81% of its error cases, `research/methods/state_error_accounting/`); the model
  learns from, and is scored on, the visible errors only.
- Neither the tests nor the package checks use a state's own case records.
- Wyoming and Delaware in test 2 and New Hampshire in test 3 rest on 13-32
  flags; at that size one or two cases move a state's figure.

## 52. Rule lists against the vote score on frame f1109, held out: which one does better in a state does not carry from FY2023 to FY2024; letting the rules a state includes vote comes within 0.07 of the lists on errors and leads both on error dollars at a 10% workload, and the workbooks adopt it (2026-11-12; counting corrected the same day)

> **Takeaway (about our pipeline).** Held out on FY2024 with each state
> reviewing 10% of its cases, the rule lists find 2.32 times as many errors
> per reviewed case as random review and 2.57 times the error dollars; the
> v2.8.0 vote score finds 2.22 and 2.69. Which of the two does better in a
> given state does not carry from FY2023 to FY2024 (correlation of the
> state gaps +0.14 to +0.17 at 10%, -0.04 to +0.01 at 5%). Letting the rules
> a state includes vote, alongside the 300 national vote rules and with
> each rule counted once, gives one ranking that at a 10% workload comes
> within 0.07 of the rule lists on errors and finds 0.11-0.13 more error
> dollars (times random) than the vote score in all three settings tested:
> 2.33 and 2.81 times random on FY2024 and 2.25 and 2.73 on FY2023 (rules
> mined on FY2017-19 and FY2022; lists 2.32 and 2.53, vote score 2.09 and
> 2.60). At 5% it does not: it trails the rule lists on errors in every
> setting and the vote score on dollars on FY2024 (2.54 and 3.14 against
> 2.64 and 3.23). Letting the lists' buffer rules vote as well costs errors
> in every setting (2.12-2.37 times random). The project lead adopted the
> included-rules version for the workbooks on 2026-11-12. Figures corrected
> the same day: the first version counted a list rule that is also a vote
> rule twice.

**Correction (2026-11-12).** The first version of this section, the v2.8.1
CHANGELOG entry, the v2.8.1 release notes and the results map counted a
core list rule that is also one of the 300 vote rules twice: once as a vote
rule and once as a list rule. The workbook counts it once
(`rule_selection.py` merges a list rule that duplicates a vote rule into one
row that votes once), so the shipped workbooks were not affected; the
held-out figures were. The overlap is large because the lists and the vote
rules come from the same national pool: a median of 37 of a state's 10% core
rules (range 1-62) are also vote rules in the map setting, and 67 (26-86) in
the year-to-year setting. The fresh senior-statistician review of the
vote-table refit (§53) found the double count. `research/methods/included_rules_vote/dedup/`
reruns the list counts with the vote rules' keys (each rerun first
reproduces the stored lists: all 98 map-setting lists and all 196
year-to-year lists) and rescores every core-rule ranking with each rule
counted once. The tables below carry the corrected figures. The adopted
design moved by 0.04 or less in every cell: at 10%, 2.34 / 2.81 to 2.33 /
2.81 (map, FY2024), 2.27 / 2.75 to 2.25 / 2.73 (year to year, FY2023) and
2.30 / 2.80 to 2.28 / 2.80 (year to year, FY2024); at 5%, 2.51 / 3.13 to
2.54 / 3.14, 2.44 / 3.04 to 2.43 / 3.06 and 2.50 / 3.12 to 2.47 / 3.08. The
rankings with the lists' buffer rules ("all" below) still count such rules
twice; they were not adopted and were not rerun.

**Why this entry.** Three runs made for the results map and the workbook,
2026-11-11 and 12: (1) the rule lists' held-out benchmark on f1109; (2) a
check of whether the better of rules and votes in a state stays the better
one a year later (Eric: "We're just trying to see if there's consistency in
what works for states over time"); (3) ways of letting a workbook's list
rules vote, so that one ranking carries both. No pass bar was set for (3)
(Eric: "no passing bar"); the design was chosen after the three settings
below were seen.

**Terms.**
- *Kept cases*: the cases the vote score and model B are scored on in §51:
  not a reconstruction-mismatch case, not on an income pile, not rebuilt from
  the prior year's tables, and a rebuilt benefit within $5 of the issued one.
  FY2024: 39,471 of 40,497 cases; FY2023: 39,061 of 40,070.
- *Workload and flags*: each method flags max(1, round(5% or 10% of the
  state's cases)), filled from kept cases only. Errors and error dollars are
  counted over kept cases.
- *Times random*: for errors, precision divided by the state's error-case
  rate (pooled: total errors caught over total flags, over total errors over
  total kept cases); for dollars, the share of error dollars caught divided
  by the workload. 1.0 is what random review finds. Error-case rate on kept
  cases: 0.111 in FY2024.
- *Rule list*: a state's delivery list, flagging cases rule by rule; a rule
  is taken whole or skipped, and an unused flag counts as a flag that found
  no error.
- *Vote score*: the ranking on the v2.8.0 workbooks' 5.2.b tab. A case's
  votes are the number of the 300 national vote rules that flag it; its
  expected error dollars are a fixed relative error rate for its household-
  size group and vote count times a gamma model of error size (both fit on
  FY2022 votes from FY2017-19 rules; votes capped at 7 in the size model).
  Here it is §46's WB, test 3, as rebuilt on f1109 in §51.
- *Included rules*: in a workbook, the list rules with Include? = TRUE. In
  these held-out tests, the 10% list's core rules. A core rule that is also
  one of the 300 vote rules counts once, as in the workbook.

**1. The rule lists on f1109, one year ahead.**
`shared/runners/run_f1109_list_bench.R` runs the benchmark recipe on f1109 (stage
`bench`: fresh national and 49 state pools mined at seed 117 on FY2022-23,
77,750 cases and 8,477 errors; BH at FDR 10% and n >= 30; 99% LCB order;
artifact gate; fresh-share walk; 3x buffer), then the gate stage
(`gate_removal_test.R`, window w2224). The national pool admits 53,325
rules. On all FY2024 cases the median state's precision is 0.277 at 5% and
0.264 at 10% (median 2.49 and 2.38 times its error-case rate); one state of
49 falls below its error-case rate at each workload. The ungated blended
lists reproduce stage 1 in all 98 state-budget cells.
- **The pile gate tags no rule on f1109.** Gated and ungated lists score
  identically in all 196 state-budget-list cells.
- **State pools add nothing measurable.** Blended against national-only
  lists on all FY2024 cases: 588 against 607 errors at 5% (1,993 and 2,003
  flags), 1,105 against 1,109 at 10% (4,030 flags each). By state the
  difference runs from -5 to +6 errors at 5% and -7 to +12 at 10%.

On kept cases (`shared/runners/run_f1109_list_bench_kept.R`, which stops unless
every state's kept cases, errors, error dollars and flag counts equal the
vote file's, and they do in all 98 cells), FY2024, 49 states:

| Method | 5% precision | 5% times random, errors / dollars | 10% precision | 10% times random, errors / dollars |
|---|---|---|---|---|
| Rule lists, blended | 0.284 | 2.55 / 2.88 | 0.258 | 2.32 / 2.57 |
| Rule lists, national only | 0.286 | 2.57 / 2.87 | 0.260 | 2.33 / 2.57 |
| Vote score (v2.8.0) | 0.294 | 2.64 / 3.23 | 0.247 | 2.22 / 2.69 |
| Model B (§51) | 0.309 | 2.78 / 3.66 | 0.272 | 2.44 / 3.07 |

The blended lists leave 4 of 2,027 flags unused at 5% and none at 10%.

**2. Does the better of rules and votes in a state stay the better one?**
`research/methods/stability_fy2324/` (`run_stability.cmd`). One national mine at seed
117 on FY2017-19 + FY2022 (156,990 cases, 15,070 errors; 61,077 rules
admitted). National lists only, built and gated as in part 1. The vote
score's 300 rules are allotted from the same pool and scored with the v2.8.0
scorer. Both are scored separately on FY2023 and FY2024 kept cases. For each
state and year, the gap is rules minus votes in times random. Across the 49
states, the FY2023 gap against the FY2024 gap (one-sided permutation p,
10,000 shuffles, seed 117; ties dropped from the winner count):

| Workload | Measure | Pearson (p) | Spearman | Same winner both years | Expected if the years were independent |
|---|---|---|---|---|---|
| 10% | errors | +0.17 (0.11) | +0.23 | 27 of 41 | 57% |
| 10% | dollars | +0.14 (0.17) | +0.08 | 29 of 48 | 49% |
| 5% | errors | +0.01 (0.46) | +0.08 | 21 of 33 | 52% |
| 5% | dollars | -0.04 (0.60) | -0.09 | 20 of 46 | 52% |

Pooled across states the order held in both years: the lists ahead on
errors (10%: 2.32 against 2.09 in FY2023, 2.33 against 2.16 in FY2024; 5%:
2.56 against 2.39, 2.58 against 2.54) and the vote score ahead on dollars
(10%: 2.60 against 2.53, 2.69 against 2.57; 5%: 3.03 against 2.87, 3.22
against 2.94). A state has about 800 cases a year, so about 80 flags at 10%.

**3. Letting a workbook's list rules vote.** `research/methods/included_rules_vote/`
(`run_included_rules_vote.cmd`). Three settings, all on kept cases with the
flag counts above: the map setting (part 1's blended lists and §51's vote
rules, FY2022-23, scored on FY2024) and the year-to-year setting (part 2's
national lists and vote rules, scored on FY2023 and on FY2024). The vote
score's table and size model are not refit (§53 tests a refit). Rankings:
- *Flagged first*: cases flagged by a vote rule or a list rule first, then
  the vote score.
- *Each list rule votes*: a case's votes are its national vote rules plus
  each list rule that flags it; ranked by the resulting expected error
  dollars alone. With the core rules, this is the adopted design.
- *The list as one vote*: the national votes plus one if any list rule
  flags the case; ranked by expected error dollars alone.

List rule sets: *core* (the 10% list's core rules) and *all* (both lists'
core and buffer rules; the 10% list's core and buffer rules alone score
within 0.01 of it in every cell). On FY2024 kept cases the 300 vote rules
give 11.2% of cases a vote, the core rules 8.4%, and the two together 14.1%;
a kept case averages 0.41 votes from the vote rules and 0.48 with the core
rules added, each rule counted once (0.53 with duplicates counted twice).

Times random, errors / dollars, 49 states pooled:

| 10% workload | Map, FY2024 | Year to year, FY2023 | Year to year, FY2024 |
|---|---|---|---|
| Rule lists | 2.32 / 2.57 | 2.32 / 2.53 | 2.33 / 2.57 |
| Vote score (v2.8.0) | 2.22 / 2.69 | 2.09 / 2.60 | 2.16 / 2.69 |
| Flagged first, all | 2.30 / 2.67 | 2.26 / 2.65 | 2.32 / 2.71 |
| Flagged first, core | 2.37 / 2.67 | 2.32 / 2.66 | 2.34 / 2.65 |
| **Each list rule votes, core (adopted)** | **2.33 / 2.81** | **2.25 / 2.73** | **2.28 / 2.80** |
| Each list rule votes, all | 2.19 / 2.64 | 2.12 / 2.59 | 2.23 / 2.72 |
| The list as one vote, core | 2.32 / 2.80 | 2.25 / 2.73 | 2.28 / 2.80 |
| The list as one vote, all | 2.20 / 2.71 | 2.11 / 2.61 | 2.18 / 2.69 |

| 5% workload | Map, FY2024 | Year to year, FY2023 | Year to year, FY2024 |
|---|---|---|---|
| Rule lists | 2.55 / 2.88 | 2.56 / 2.87 | 2.58 / 2.94 |
| Vote score (v2.8.0) | 2.64 / 3.23 | 2.39 / 3.03 | 2.54 / 3.22 |
| Flagged first, all | 2.63 / 3.18 | 2.42 / 3.01 | 2.54 / 3.15 |
| Flagged first, core | 2.64 / 3.19 | 2.45 / 3.02 | 2.53 / 3.11 |
| **Each list rule votes, core (adopted)** | **2.54 / 3.14** | **2.43 / 3.06** | **2.47 / 3.08** |
| Each list rule votes, all | 2.23 / 2.89 | 2.24 / 3.01 | 2.37 / 3.17 |
| The list as one vote, core | 2.54 / 3.14 | 2.45 / 3.06 | 2.50 / 3.11 |
| The list as one vote, all | 2.29 / 3.03 | 2.27 / 3.06 | 2.32 / 3.15 |

In both tables the "core" rows count each rule once (corrected 2026-11-12);
the "all" rows count a list rule that is also a vote rule twice, as first
run. The flagged-first rankings do not depend on the count: they score the
same either way.

- **Buffer rules are what hurt.** With both lists' rules voting, errors run
  2.12-2.37 times random: below the rule lists in all six cells and below
  the vote score in four. With the core rules only, errors at 10% are within
  0.07 of the rule lists (+0.01, -0.07 and -0.05 in table order) and above
  the vote score in all three settings; at 5% they are 0.10 and 0.07 below
  the vote score on FY2024 and 0.04 above it on FY2023.
- **By state, adopted design.** At 10% it catches at least as many errors as
  the rule list in 23, 27 and 28 of 49 states (the three settings in table
  order) and as the vote score in 37, 40 and 41; it is within 2 errors of
  the better of the two in 33, 39 and 36 states. At 5%: 30, 25 and 23
  against the lists, 25, 36 and 30 against the vote score, within 2 errors
  in 34, 39 and 36.
- **Order of discovery.** The first design tried, flagged first with all
  list rules, was picked on the map setting alone. On FY2023 it trailed the
  rule lists on errors (2.26 against 2.32 at 10%, 2.42 against 2.56 at 5%).
  The core-rule designs were then scored in all three settings, and the
  adopted one was chosen from all of them.

**Decision.** Adopted 2026-11-12 by the project lead ("included rules are
voting rules. this solves all the usability issues, too."). The workbook
shows one list, ranked by expected error dollars, instead of a flagged set
and a voted set. Changes on staging-v2.7: `build_workbook_v2.py` writes each
list rule's Vote? cell as a formula on its Include? cell (the national vote
rules, and list rules that are also national vote rules, keep Vote? = TRUE);
`make_vote.py` rewrites the 5.2.b text and points the "Start Here" figures
at the 5.2.b ranking on the testing data; `make_input_workbook.py` describes
Step 5.2.a as the tab for states that apply rules one at a time;
`make_vote_state.py` counts the included rules in its vote check. The note
on 5.2.b's comparison block and a line under the "Start Here" figures say
that the list rules were chosen on the workbook's own FY2022-24 cases, so
Step 3's figures look better than they would on new cases, and recommend
5.2.b (Eric's wording); `patch_v281_text.py` put that wording into the v2.8.1
workbooks built before it reached `make_vote.py`. A test
build for Vermont passed every probe: 933 votes on the Step 2 cases and 242
cases with a vote, both equal to the counts from the static rule matrix; the
union of the included rules unchanged at 199 cases and 38 errors; no formula
errors in the .xlsx or .xlsb. Setting one included rule (Rule 80) to FALSE
in Excel turned its Vote? to FALSE and cut the counts to 894 votes and 228
cases. The v2.8.1 batch (`research/methods/vote_scoring/run_f1109_v281_all.cmd`)
rebuilt all 49 workbooks with every probe passing. The first 25 in the batch
(Alabama through Montana) were built before the wording reached
`make_vote.py`; `patch_v281_text.py` added it, and they passed the same
probes again in .xlsx and .xlsb.

**Caveats.**
- The fixed table and size model were fit on vote counts from the 300
  national rules. Votes from list rules are read off the same table. A refit
  with list rules as voters was tested afterward and not adopted: it moved
  error dollars by -0.021 to +0.030 times random and cleared no bar (§53).
- The held-out included rules are the 10% list's core rules as the benchmark
  walk builds them. A workbook's included rules also pass `rule_selection.py`
  (it drops `count_divisible_by_100` rules and other fragile rules and
  promotes buffer rules to refill); in Vermont's build 88 core rules became
  81, plus 2 promoted buffer rules.
- Not tested three years ahead (FY2017-19 rules on FY2022 cases): the table
  is fit on FY2022.
- The year-to-year setting uses national lists only; in part 1 national-only
  and blended lists were within 0.02 of each other.
- The benefit-check rules (§49) ship included and now vote. They flag no
  case in the public data, so these tests say nothing about them.
- One mine seed for the lists and the vote rules; per-state figures rest on
  about 40-90 flags.

**Artifacts.**
- Part 1: `research/methods/f1109_list_bench/` (`1_bench.log`, `2_gate.log`,
  `3_kept.log`, `gate_scores_w2224.csv`, `gate_scores_w2224_kept.csv`,
  `bench/`); runners `shared/runners/run_f1109_list_bench.R` and
  `shared/runners/run_f1109_list_bench_kept.R`.
- Part 2: `research/methods/stability_fy2324/` (`run_stability.cmd`, `votes_stab.R`,
  `rules_stab.R`, `readout_stab.R`, `stability_by_state.csv`,
  `stability_summary.csv`, logs); windows `stab23` and `stab24` in
  `research/methods/v270_seed_replicates/common.R`.
- Part 3: `research/methods/included_rules_vote/` (`list_flags_f1109.R`,
  `list_flags_y2y.R`, `votes_cases_y2y.R`, `score_variants.R`,
  `variants_by_state.csv`, `IR_f1109_by_state_5_10pct.csv`, logs). These
  files hold the first scoring, with duplicates counted twice.
- Counting correction: `research/methods/included_rules_vote/dedup/`
  (`vote_keys_s52.R`, `list_flags_dedup.R`, `score_dedup.R`,
  `variants_by_state_dedup.csv` with the `*_core10nv` rankings, and
  `IR_f1109_by_state_5_10pct_dedup.csv`, the adopted ranking by state that
  the results map reads; logs `1_vote_keys_*.log` to `3_score_dedup.log`).
  `vote_keys_s52.R map` and `y2y` run first; `list_flags_dedup.R` and
  `score_dedup.R` run from `research/methods/included_rules_vote/refit/run_refit_and_dedup.sh`.

## 53. Pre-registered: refitting the vote table with the included rules voting moves error dollars by -0.02 to +0.03 times random and clears no bar; not adopted, the v2.8.1 table stays (2026-11-12)

> **Takeaway (about our pipeline).** Since v2.8.1 a case's votes count the
> state's included list rules as well as the 300 national vote rules, but
> the table that turns votes into an error rate, and the size model, were
> fit on national votes alone. Refitting both on the combined votes, each
> rule counted once, did not find more error dollars. On kept cases, two
> test years pooled and three mine seeds averaged, error dollars went from
> 3.14 to 3.17 times random at a 5% workload (paired 95% interval for the
> change -0.05 to +0.09) and from 2.73 to 2.71 at 10% (-0.03 to +0.01) with
> the table fit on FY2022 and tested on FY2023-24; fit on FY2023 instead,
> 3.12 to 3.12 and 2.76 to 2.76. The pre-set bar, a gain of at least +0.05
> with the interval above zero at either workload, was not met in either
> window, and the project lead decided not to ship the refit.

**Why this entry.** §52's caveat: the shipped table (relative error rate by
household-size group and vote count) and size model were fit on votes from
the 300 national vote rules only, and v2.8.1 reads list-rule votes off them.
Two in-sample looks suggested a refit could help: on FY2023, households of
4+ with 4-6 and 7+ combined votes produced 1.21 and 1.44 times the error
dollars the table predicts (senior statistician), and a quick refit on
FY2023 scored on FY2024 gave 3.34 against 3.13 times random on dollars at 5%
(principal data scientist; both looks counted duplicated rules twice). Eric
decided to refit, with error dollars as the goal ("we want to maximize error
dollars, not precision"), and to drop a state x household-size term tested
the same day. The design note
(`research/methods/included_rules_vote/design_note_table_refit_2026-11-12.md`) fixed
the windows, checks and bars before the run; a fresh senior-statistician
review asked for revisions (among them the double count, which also
corrected §52) and approved the revised note.

**Terms.**
- *Combined votes*: a case's national vote rules plus the 10% list's core
  rules that are not among the 300 vote rules, so each rule counts once, as
  in the workbook. Both arms rank on the same combined votes.
- *Table*: for each household-size group (1, 2-3, 4+), the error-case rate
  by vote count, made non-decreasing in votes, with bins pooled from the top
  until each holds 150 errors (three seeds stacked); read as a rate relative
  to the fit year's national error rate.
- *Size model*: a gamma model of the error amount on log benefit, household
  size and votes (capped at 7), fit on error cases.
- *Kept cases, flags, times random*: as in §52.
- *Harmed*: a state whose dollar recall falls by more than 0.05.

**Design.** Rules: per seed (117, 118, 119), the 300 national vote rules
allotted from that seed's FY2017-19 pool
(`research/methods/v270_seed_replicates/fy2022/pools/`), and each state's national
10% list walked from the same pool (core rules; artifact and pile gates on;
no `rule_selection.py` filters). No FY2017-19 state pools exist on f1109,
so the lists are national only. Frame f1109; evaluation on the recreated
benefit, as in §52.

| Window | Fit year | Test years | Refit arm | Baseline arm |
|---|---|---|---|---|
| A (deployment order) | FY2022 | FY2023, FY2024 | table and size model fit on combined votes | the shipped table with §52's size model, on the combined votes (the v2.8.1 design) |
| B (years swapped) | FY2023 | FY2022, FY2024 | the same, fit on FY2023 | a national-only table and size model fit on FY2023 by the same rules, on the combined votes |

Paired 95% intervals: 2,000 bootstrap draws of kept cases within state and
test year, seeds averaged inside each draw. They are conditional on the
fitted tables and leave out fit-year and mining variance. FY2023 and FY2024
had been read for this question before the run (the quick look), so neither
window is confirmatory; FY2022, window B's first test year, had not.

Bars, on the window's two test years pooled and averaged over seeds: (1)
error dollars no worse than -0.05 at either workload; (2) error dollars up
at least +0.05 at 5% or 10%, interval above zero; (3) errors no worse than
-0.05; (4) at the budget that rises, the within-state mean and median change
in dollar recall each at least 0; (5) at most 3 harmed states at each
workload. Decision rule: pass A and B, ship window A's fit (refit on the
issued benefit); pass A only, the project lead decides; fail A, do not ship.

**Checks (all passed; the run stops on any failure).** (1) With list votes
set to zero, the window A fit reproduces the shipped `vote_table.csv`
(tolerance 1e-9), §52's size model (`scorer_W3.rds`, recreated benefit) and
the shipped `size_coefs.csv` (issued benefit), each to 1e-6. (2) Seed 117's
FY2022 national votes equal `votes_W2.rds`. (3) Every state's 10% list fills
its budget on FY2017-19 (shortfall 0); a state's list has a median of 99
core rules, of which a median of 60 (62%) are also vote rules. (4) The three
seeds hold the same 118,247 FY2022-24 cases in the same order, with the same
kept flags.

Per seed and test year, 8.7-10.0% of cases have a national vote, 3.9-5.0%
a list vote from a rule that is not a vote rule, and 11.2-12.2% either; list
rules add 0.052-0.068 votes per case (0.130-0.142 if duplicates counted
twice).

**Results.** Times random, two test years pooled, three seeds averaged;
change with its paired 95% interval. The rule lists alone and the national
votes alone (the v2.8.0 design) are context, scored on the same flags.

| Window, workload | Error dollars: baseline to refit (change; interval) | Errors: baseline to refit (change; interval) | Rule lists, errors / dollars | National votes alone, errors / dollars |
|---|---|---|---|---|
| A, 5% | 3.138 to 3.168 (+0.030; -0.049 to +0.091) | 2.474 to 2.499 (+0.025; -0.026 to +0.074) | 2.470 / 2.781 | 2.436 / 3.017 |
| A, 10% | 2.734 to 2.714 (-0.021; -0.029 to +0.012) | 2.269 to 2.276 (+0.006; -0.001 to +0.029) | 2.299 / 2.524 | 2.184 / 2.656 |
| B, 5% | 3.124 to 3.124 (+0.001; -0.082 to +0.097) | 2.450 to 2.481 (+0.031; -0.009 to +0.096) | 2.461 / 2.749 | 2.449 / 2.995 |
| B, 10% | 2.756 to 2.760 (+0.004; -0.028 to +0.021) | 2.273 to 2.293 (+0.020; -0.003 to +0.033) | 2.299 / 2.527 | 2.196 / 2.681 |

- **Bars.** Both windows pass 1, 3 and 5 and fail 2: no workload gains
  +0.05 with the interval above zero. Bar 4 is read at the workload that
  passes bar 2, so it fails with it. Window A fails, so by the decision rule
  the refit does not ship.
- **Within states.** No state is harmed in any cell. Mean and median change
  in dollar recall: A 5% +0.0003 and +0.0025 (29 states up, 18 down); A 10%
  -0.0024 and 0.0000 (19 up, 24 down); B 5% +0.0010 and -0.0017 (23 up, 26
  down); B 10% -0.0001 and 0.0000 (24 up, 18 down).
- **By test year and seed** (change in error dollars). A 5%: FY2023 +0.019,
  FY2024 +0.040; seeds -0.017, +0.041, +0.067. A 10%: FY2023 -0.006, FY2024
  -0.033; seeds -0.035, -0.020, -0.007. B 5%: FY2022 -0.044, FY2024 +0.033;
  seeds -0.035, -0.003, +0.040. B 10%: FY2022 -0.020, FY2024 +0.022; seeds
  +0.008, -0.004, +0.009. FY2022, the year not read before, is negative at
  both workloads.
- **California and Texas** (errors / error dollars caught, two test years
  summed, seeds averaged). A 10%: California 37.0 / $7,821 to 37.3 /
  $7,916; Texas 45.7 / $8,002 to 45.3 / $7,865. A 5%: California 20.3 /
  $4,307 to 18.7 / $3,997; Texas 26.3 / $4,507 to 22.0 / $3,804. B 10%:
  California 40.7 / $7,498 to 40.3 / $7,350; Texas 41.0 / $7,483 to 40.3 /
  $7,408.
- **The pair that would have shipped** (the shipped table and
  `size_coefs.csv` against window A's refit, both on the issued benefit;
  reported, not judged): error dollars 3.158 to 3.192 at 5%, 2.722 to 2.714
  at 10%.
- **Against the context arms.** In window A the v2.8.1 design (the baseline)
  finds more error dollars than the rule lists (3.138 against 2.781 at 5%,
  2.734 against 2.524 at 10%) and than the national votes alone (3.017,
  2.656); on errors it ties the lists at 5% (2.474 against 2.470) and trails
  them by 0.030 at 10% (2.269 against 2.299). This repeats §52's pattern on
  rules a year older, with each rule counted once.

**What the refit changed in the table.** Error-case rate on FY2022 by vote
count, shipped table against window A's refit (the refit's curve is the same
on either benefit basis):

| Votes | 1 person: shipped | 1 person: refit | 2-3: shipped | 2-3: refit | 4+: shipped | 4+: refit |
|---|---|---|---|---|---|---|
| 0 | 6.7% | 6.7% | 12.0% | 11.9% | 16.6% | 15.3% |
| 1 | 17.2% | 16.9% | 23.1% | 23.6% | 24.6% | 22.5% |
| 2 | 21.9% | 20.8% | 27.0% | 27.0% | 25.0% | 25.5% |
| 3 | 21.9% | 20.8% | 27.0% | 27.0% | 25.0% | 25.6% |
| 4-6 | 27.8% | 27.6% | 29.2% | 28.2% | 25.0% | 25.6% |
| 7+ | 31.7% | 32.0% | 31.3% | 32.1% | 25.0% | 25.6% |

- One-person and 2-3 person rates move by at most 1.1 points. The list
  rules add almost no votes to one-person cases: cases per seed at 1, 2-3,
  4-6 and 7+ votes are 478, 303, 181 and 174 in the shipped fit and 478,
  306, 183 and 186 in the refit.
- In 4+ households about 680 cases per seed leave the 0-vote bin (4,010 to
  3,328) and 1-vote cases rise from 603 to 903; the 0- and 1-vote rates fall
  from 16.6% and 24.6% to 15.3% and 22.5%. From 2 votes up the refit is flat
  at 25.6%: the raw rates at 3, 4-5 and 6+ votes (26.6%, 27.4%, 23.2%) were
  pooled to keep the curve non-decreasing.
- Window B's refit (fit on FY2023) differs from window A's by more than A's
  differs from the shipped table: one person at 1 vote 19.9% (A 16.9%); 2-3
  people at 2-6 votes 24.0% (A 27.0-28.2%); 4+ at 5 or more votes 29.1% (A
  25.6%).
- Size model, vote coefficient on the log scale: shipped -0.0119 and refit
  -0.0126 on the issued benefit (log-benefit coefficient 0.205 in both);
  -0.0106 and -0.0114 on the recreated benefit used for evaluation.

**What did not move.** Errors (changes of +0.006 to +0.031 in the four
cells), the harmed tail (0 everywhere), and the two
named states at 10%.

**Caveats.**
- The intervals leave out fit-year and mining variance. Window B's table
  differs from window A's more than either differs from the shipped one,
  so that variance is not small.
- Neither window is confirmatory: FY2023 and FY2024 were read for this
  question before the bars were set. There is no FY2025 case data.
- The lists are national-only lists from FY2017-19 pools without the
  workbook's `rule_selection.py` filters; the shipped workbooks use blended
  FY2022-24 lists. A list vote is assumed to mean the same in both.
- The quick look that prompted the study (5%: 3.34 against 3.13) was
  in-sample for the question and counted duplicated rules twice; it did not
  hold up.
- One frame (f1109), three seeds of one mining recipe.

**Decision.** Eric, 2026-11-12: "Okay, let's not ship it."
`research/methods/vote_scoring/deploy/vote_table.csv` and `size_coefs.csv` stay as
shipped in v2.8.1.

**Artifacts.** `research/methods/included_rules_vote/design_note_table_refit_2026-11-12.md`
(design, bars, and the result in its section 10);
`research/methods/included_rules_vote/refit/`: `refit_votes.R`, `refit_lists.R`,
`refit_fit_score.R`, runner `run_refit_and_dedup.sh`, logs
(`votes_seed*.log`, `lists_seed*.log`, `fit_score.log`, `run_progress.txt`),
`refit_summary.csv`, `refit_by_state.csv`, `refit_by_year_seed.csv`. The
vote, list and scorer files (`votes_seed*.rds`, `lists_seed*.rds`,
`votekeys_seed*.rds`, `scorer_A.rds`, `scorer_A_issued.rds`,
`scorer_B.rds`) are local only (`*.rds` is not tracked).

## 54. Other learners and changes to model B's structure, on B's three tests: none is distinguishable from B; a blend of xgboost and CatBoost is kept as a candidate, not adopted (2026-11-14)

> **Takeaway (about our pipeline).** No other learner and no change to the
> per-case model's structure found more error dollars than model B (§46,
> §51) on its three held-out tests. On the national share of error dollars
> caught, weighted as on the results map, B catches 18.1% at a 5% workload
> and 29.5% at 10%. LightGBM (29.3% at 10%), CatBoost (30.1%), BART (30.0%;
> 29.7% in a longer run), an EBM with pair terms (29.0%), TabNet (28.3%)
> and a re-tuned xgboost (29.2%) are all within two standard errors of B;
> an EBM with main effects only is behind (27.6%). Ratio inputs, an era
> indicator and a size exponent, each chosen on held-back training years,
> fit the test years better but left the share where it was (29.5%). A
> blend of xgboost and CatBoost was the nearest to a gain (30.2% at 10%,
> +0.7 points, standard error 0.5) and read "promising" on three further
> years by a rule written beforehand, with no gain at 10% in FY2023 or
> FY2024; it is kept as a documented candidate, not adopted. Standard
> errors are about half a point, so a real gain of a few tenths cannot be
> ruled out or confirmed on these data.

**Why this entry.** Model B is xgboost. Eric asked (2026-11-12) what it
would take to benchmark other learners against it, with runs "comparable to
what we're already doing", scored on the reference evaluation dataset
(`additional_data/eval_benchmark_f1109.rds`, built the same day) and read on
three top metrics: the share of error dollars caught at a 5% workload, the
share added between 5% and 10%, and the share at 10%. States were to count
as they do in the results map's national figure, by their actual error
dollars, not reweighted for balance. The work ran in four steps over three
days: a first benchmark of six learners; two reviews of its half-point
leads; a follow-up run of changes to B's structure, CatBoost variants, a
longer BART run and a blend; and a validation of the blend on three further
years. A state-by-state reading was added afterwards.

**Terms.**
- *Model B*: the per-case model of §46 and §51 on frame f1109. Score =
  P(error over tolerance) x error size, both xgboost with 49 state
  indicators, a bag of 10 seeds.
- *The three tests*: test 1 trains on FY2017-18 and scores FY2019 (39,239
  cases); test 2 trains on FY2017-19 and scores FY2022 (37,680); test 3
  trains on FY2017-19 and FY2022-23 and scores FY2024 (40,497). These are
  the tests that chose B.
- *Flags*: each state flags the top 5% or 10% of its own kept cases by
  score (B's flag rule, §51).
- *National share, map weights*: each state's share of its own error
  dollars caught, averaged over 48 states with weights equal to the state's
  FNS payment error rate times its FY2024 issuance (the results map's
  nationwide line; the District of Columbia has no weight). The three tests
  are combined with weights 0.2 / 0.4 / 0.4. This is the reading measure.
- *Sample-pooled share*: error dollars caught over all QC sample cases in
  49 states, the model card's basis (B: 30.07% at 10%).
- *Band*: the share at 10% minus the share at 5%.
- *Points*: percentage points of share. *SE*: paired standard error of the
  difference from B, from a bootstrap of test cases within state plus a
  seed term. *z*: difference over SE.
- *Twin*: B's recipe refit in the benchmark's own code (`xgb_ref`,
  `xgb_es`), the check that the harness reproduces B.
- *Held-back years*: FY2018 (the last training year of test 1) and FY2023
  (the last training year of test 3), used to choose settings, rounds and
  promoted pieces. No test-year label was used for any choice.
- *Harmed*: a state whose share of error dollars caught falls by more than
  5 points against B.
- *Ratio inputs*: eight columns built from B's inputs, which are amounts
  scaled by household size: earned income as a share of earned plus
  unearned income; shelter expenses over gross income; total deductions
  over gross income; the uncapped reconstructed benefit minus the capped
  one, both relative to the maximum benefit; gross income minus total
  deductions; gross income times household size; a flag for any medical
  deduction; a flag for zero gross income.

### Step 1: six learners on B's rows and inputs (run 2026-11-12/13)

Every learner was fit on exactly the rows and input columns B used
(exported from the frozen §46 code), tuned on the held-back training year,
refit on all training years and scored once on the test years. Design note
and two pre-run reviews: `research/methods/challenger_blend_candidate/design_note_first_run.md`.
TabPFN and Synthefy Nori were not run: both need a GPU at these training
sizes and the machine has none; TabPFN's current weights also bar
production use without a commercial license.

| Learner | Fits | At 5% (diff, SE) | Band | At 10% (diff, SE) | z at 10% | Sample-pooled at 10% |
|---|---|---|---|---|---|---|
| B, stored scores | 10 | 18.12 | 11.39 | 29.51 | | 30.07 |
| xgboost twin (`xgb_ref`) | 10 | 18.28 (+0.15, 0.31) | 11.19 | 29.46 (-0.05, 0.34) | -0.1 | 30.08 |
| xgboost re-tuned on f1109 | 10 | 18.12 (-0.00, 0.33) | 11.12 | 29.24 (-0.27, 0.38) | -0.7 | 30.04 |
| LightGBM | 10 | 17.77 (-0.35, 0.44) | 11.55 | 29.32 (-0.19, 0.50) | -0.4 | 30.22 |
| CatBoost | 5 | 17.80 (-0.32, 0.48) | 12.25 | 30.05 (+0.54, 0.54) | +1.0 | 30.03 |
| BART (4 chains, default priors) | 4 | 17.53 (-0.59, 0.67) | 12.44 | 29.97 (+0.46, 0.73) | +0.6 | 29.68 |
| EBM with pair terms | 3 | 16.99 (-1.13, 0.58) | 12.01 | 29.00 (-0.50, 0.63) | -0.8 | 29.46 |
| EBM, main effects only | 3 | 15.75 (-2.37, 0.66) | 11.87 | 27.63 (-1.88, 0.80) | -2.4 | 28.18 |
| TabNet | 3 | 16.76 (-1.36, 0.72) | 11.55 | 28.31 (-1.19, 0.82) | -1.4 | 29.69 |

- No learner is 2 standard errors above B on any of the three metrics. At
  5% no learner's figure is above B's except the twin's.
- The additive EBM is behind B at 10% (z -2.4) and at 5% (z -3.6). Pair
  terms recover most of the gap at 10% and not at 5%.
- Re-tuning xgboost on f1109 changed nothing measurable, so B's
  carried-over settings are not costing it.
- Seed noise alone, for scale: B from its first 5 seeds reads -0.03 at 10%
  (SE 0.22) against the 10-seed B.
- Pooled precision at 5% is within 1.2 points of B's 27.4% for every
  learner.

### Step 2: two reviews of the half-point leads (2026-11-13)

A senior statistician and a principal data scientist, both fresh to the
work, asked whether CatBoost and BART were tuned well and whether their
half point at 10% was real
(`research/methods/challenger_blend_candidate/reviews/followup_statistician_review.md`,
`followup_principal_ds_review.md`).

- The half point is carried by California, New York and Florida on the map
  weights. Without those three states CatBoost reads -0.15 and BART -0.30
  against B; sample-pooled, -0.03 and -0.39.
- More seeds cannot settle differences this small. The bootstrap over test
  cases is 93% of the variance of the CatBoost difference at 10% and 91% of
  BART's; 30 seeds would move the standard error from 0.55 to 0.54
  (CatBoost) and from 0.75 to 0.70 (BART). On these three tests an observed
  difference clears 2 standard errors at about 1.0 to 1.2 points; a true
  gain needs to be about 1.5 points to be detected four times in five.
- CatBoost's tuning was adequate. BART was under-run: default priors, log
  loss still falling at sweep 1,500.
- The first run's scorer understated a bag's seed variance by about a
  factor of 2 at five fits; its standard errors, the ones in the step 1
  table, are 7 to 21% low (rescored in step 3: twin 0.41 for 0.34,
  re-tuned 0.43 for 0.38, CatBoost 0.58 for 0.54, BART 0.81 for 0.73). No
  reading changes. The follow-up scorer uses half-bag seed terms.
- Leads found on held-back years, all changes to B's structure and none
  specific to a learner: eight ratio inputs; up-weighting FY2022-on training
  rows or an indicator for them (test 3 only); a size exponent, score = P x
  size^b with b near 1.2.

### Step 3: the follow-up run (2026-11-13/14)

Design, reading rules and the two pre-run reviews:
`research/methods/challenger_blend_candidate/design_note_followup.md`. Each piece was
judged on the held-back years by a written rule (seed-paired mean
difference better by more than 2 standard errors on both FY2018 and FY2023,
5 seeds; era pieces on FY2023 only), frozen in `results/promoted.json`,
then fit once on the test years and scored in one read.

Promoted: ratio inputs and the era indicator for the xgboost P model (log
loss t -4.9 and -27.4; era t -9.9); the era indicator for the size model (t
-46.5); a size exponent of 1.153 (1.222 on FY2018, 1.115 on FY2023; each
year's value improves the other year); the era indicator for CatBoost (t
-3.8); the blend against an average of two xgboost fits (t -6.9 and -3.8);
BART at prior scale k = 1 with exponent 1.330. Not promoted: ratio inputs
for the size model (worse on FY2018, t +8.0); CatBoost regularisation
(passes FY2018 at t -3.6, misses FY2023 at t -1.8); CatBoost ratio inputs;
the CatBoost exponent. The era indicator beat row weights of 2, 3 and 5.

Reading rules fixed before the run: ahead of B at z >= 1.96 at 10% for the
primary arm and 2.39 for each of three secondary arms; "supported, not
confirmed" at z >= 1.645 (primary) or 2.13 (secondary) on the mean of the
shares at 5%, 7.5% and 10%, with guards on the 5% share, pooled precision
and the sample-pooled share.

| Arm | Fits | At 5% (diff) | Band | At 10% (diff, SE) | z | Mean of 5/7.5/10% (diff, SE) | Sample-pooled at 10% (diff) | States harmed |
|---|---|---|---|---|---|---|---|---|
| B, stored scores | 10 | 18.12 | 11.39 | 29.51 | | 23.87 | 30.07 | |
| xgboost twin (`xgb_es`) | 10 | 18.34 (+0.22) | 11.22 | 29.56 (+0.05, 0.41) | +0.1 | 24.05 (+0.18, 0.22) | 30.18 (+0.11) | 0-5 |
| Twin with the exponent only | 10 | 18.28 (+0.16) | 11.40 | 29.68 (+0.17, 0.39) | +0.4 | 24.04 (+0.17, 0.22) | 30.34 (+0.27) | 0-2 |
| xgboost, all promoted pieces (primary) | 10 | 18.22 (+0.09) | 11.26 | 29.47 (-0.03, 0.49) | -0.1 | 23.89 (+0.01, 0.32) | 30.56 (+0.49) | 1-4 |
| The same without the exponent | 10 | 18.20 (+0.08) | 11.59 | 29.79 (+0.28, 0.48) | +0.6 | 24.06 (+0.19, 0.32) | 30.57 (+0.51) | 1-4 |
| CatBoost with the era indicator | 5 | 18.06 (-0.07) | 12.07 | 30.12 (+0.62, 0.59) | +1.0 | 24.26 (+0.39, 0.37) | 30.29 (+0.22) | 4-9 |
| Blend of xgboost and CatBoost | 5 | 18.26 (+0.13) | 11.97 | 30.22 (+0.72, 0.48) | +1.5 | 24.33 (+0.46, 0.30) | 30.89 (+0.83) | 1-4 |
| BART, k = 1, 8 chains x 4,500 sweeps | 8 | 17.30 (-0.82) | 12.44 | 29.73 (+0.23, 0.79) | +0.3 | 23.72 (-0.15, 0.60) | 29.87 (-0.20) | 4-11 |
| The same with its exponent | 8 | 17.35 (-0.77) | 12.42 | 29.77 (+0.26, 0.83) | +0.3 | 23.45 (-0.42, 0.59) | 29.96 (-0.10) | 7-9 |

- **No arm is distinguishable from B** by the rules above.
- **Better fit did not buy share.** The primary arm's dollar deviance on
  the test years is lower than B's (z -3.2) and its P log loss lower than
  the twin's (z -2.7), yet its share at 10% is B's (-0.03). FY2024 alone,
  the only test the era pieces change: +0.06 at 10%, -0.37 at 5%.
- **The blend** is +0.72 at 10% (z +1.5), +0.99 without the three largest
  states (z +2.3) and +0.83 sample-pooled (z +2.3), with all guards met. It
  missed the bars (2.39 at 10%, 2.13 on the mean share). Its fit is better
  than every other arm's (dollar deviance z -5.6 against B, P log loss z
  -4.8 against the twin).
- **The longer BART run did not help**: 29.73 at 10% against 29.97 for the
  short run, 0.8 points behind B at 5%, a worse fit than the twin (P log
  loss z +6.2), and it missed the sample-pooled guard.
- **Power.** With a standard error near 0.5 the primary arm would show a
  gain of 1.5 points about 85 to 90% of the time, 1.0 point 55 to 60%, 0.5
  point 17 to 20%.

### Step 4: the blend, reviewed and validated (2026-11-14)

Eric asked whether there is a conceptual reason to expect the combination
to rank better, and for a check that it is "at least promising on at least
one other held-out test" before it is kept for others to test. Two fresh
reviews worked from the saved files
(`reviews/blend_review_statistician.md`, `blend_review_principal_ds.md`).

*The blend*: each bag member averages P over one xgboost fit and one
CatBoost fit, and averages size the same way; score = P x size^1.153; a bag
is 5 members. *Matched xgboost arm*: the same with two xgboost fits per
member, so the blend gets no credit for the number of fits.

- **Reason to expect a gain.** An xgboost bag and a CatBoost bag share 76
  to 81% of the top-10% list; two xgboost bags share 92 to 96%. The two
  learners are about equally accurate, and the blend fits better than the
  matched xgboost arm (dollar deviance z -3.2). Averaging two xgboost fits
  adds 0.00 to the share. The gain is in P; blending size alone gives 0.00.
- **How the +0.72 splits depends on the exponent.** With the exponent the
  xgboost arm is -0.03 against B, so the second learner accounts for all of
  the +0.72; without it the xgboost changes are +0.28 against B. Against the matched xgboost arm on the three tests the
  blend is +0.74 at 10% (SE 0.40, statistician's pairing of fits) or +0.82
  (SE 0.45, the validation script's pairing), +0.04 to +0.06 at 5%. By
  test: +1.0 to +1.5 (FY2019), +1.5 to +1.6 (FY2022), -0.2 to -0.3
  (FY2024). With exponent 1 on the same fits: 0.00 to +0.23. On B's own
  inputs without the promoted pieces: +0.20. Both reviewers expect a true
  gain of 0.2 to 0.4 points at 10% and none at 5%.

*Validation* (`design_note_blend_validation.md`, written before the read;
the statistician's design). Blend minus the matched xgboost arm on three
years no test had used: FY2017, scored backward from new fits on FY2018-19
(78,296 training rows, 41,014 scored; no FY2017 label had chosen
anything); FY2018 and FY2023, from predictions saved on the held-back
years (those years chose the rounds, settings and pieces, on fit, for both
arms alike). Weights 0.25 / 0.25 / 0.5. Rule: *promising* if the difference
at 10% is at least +0.25 points and the difference on the mean of the
shares at 5%, 7.5% and 10% is above zero. By the statistician's simulation
the rule reads promising 23% of the time when the true gain is zero, 69%
at half a point and 87% at three quarters. That simulation assumed a
standard error of 0.42 at 10%; at the realised 0.55 a null arm passes
about three times in ten.

| Blend minus matched xgboost | Combined (SE) | FY2023 | FY2018 | FY2017 |
|---|---|---|---|---|
| At 5% | +0.59 (0.59) | +0.18 | -0.27 | +2.29 |
| Band | -0.06 (0.83) | -0.31 | +0.51 | -0.14 |
| At 10% | +0.53 (0.55) | -0.13 | +0.24 | +2.15 |
| Mean of 5 / 7.5 / 10% | +0.57 (0.32) | +0.37 | -0.09 | +1.64 |
| Sample-pooled at 10% | +0.49 (0.33) | +0.51 | +0.57 | +0.38 |

Levels at 10%, blend / matched xgboost / twin: FY2023 29.67 / 29.80 /
27.72; FY2018 27.25 / 27.02 / 26.46; FY2017 31.72 / 29.57 / 31.07. With
exponent 1 the combined difference at 10% is +0.70 (SE 0.60).

- **Reading: promising**, by the written rule.
- **FY2017 carries the figure at 10%.** There the matched xgboost arm
  (ratio inputs and exponent) was itself 1.5 points below the twin. On
  FY2018 and FY2023 alone the difference at 10% is 0.0 and the mean-share
  difference is +0.2.
- **FY2023 and FY2024 show no gain at 10%** (-0.20 together, SE 0.51).
  These are the years with the most training data; both are
  one-year-ahead tests. FY2022, the only three-years-ahead test and the
  gap the ledger treats as primary (§41), reads +1.53 at 10% (SE 0.85),
  +0.97 on the mean share (SE 0.46), +0.22 sample-pooled (SE 0.60) and
  +0.30 at 10% with exponent 1 (SE 0.81). By year the difference at 10%
  is +1.5 (FY2019), +1.5 (FY2022), -0.3 (FY2024), -0.1 (FY2023), +0.2
  (FY2018) and +2.2 (FY2017).
- **All six years combined**, weighted by precision (the senior
  statistician's inclusion review): +0.65 at 10% (SE 0.32), +0.47 on the
  mean share (SE 0.19), +0.43 sample-pooled (SE 0.23), +0.12 at 5% (SE
  0.31). With exponent 1: +0.38 at 10% (SE 0.34), +0.32 on the mean share
  (SE 0.20). Without FY2017: +0.54 at 10% (SE 0.34). The test-year half
  was the best of several arms, which flatters the combination.
- **The sample-pooled difference** at 10% is positive in five of the six
  years.

### State by state (added 2026-11-14, descriptive)

The reading measure weights states by error dollars. The same scores read
state by state: the median over 49 states of the state's share of its own
error dollars caught, and the median and mean of the paired state changes
against B. Three tests combined 0.2 / 0.4 / 0.4; bootstrap SE over cases.
No rule was written for this reading, and it covers 13 arms. B's median
state share is 17.51% at 5% and 29.32% at 10%.

| Arm | Median state share at 5% | Median paired change at 5% (SE) | Mean paired change at 5% (SE) | Median state share at 10% | Median paired change at 10% (SE) | Mean paired change at 10% (SE) | States harmed at 10%, by test |
|---|---|---|---|---|---|---|---|
| xgboost twin (`xgb_es`) | 16.95 | +0.00 (0.03) | +0.17 (0.24) | 29.75 | +0.03 (0.05) | +0.04 (0.25) | 5, 2, 0 |
| xgboost re-tuned | 17.08 | +0.00 (0.03) | +0.03 (0.26) | 29.60 | +0.00 (0.07) | -0.21 (0.27) | 3, 5, 1 |
| LightGBM | 17.76 | +0.12 (0.15) | -0.12 (0.34) | 30.40 | +0.15 (0.24) | +0.06 (0.38) | 4, 2, 1 |
| CatBoost (step 1) | 17.38 | +0.13 (0.20) | -0.06 (0.38) | 30.70 | +0.06 (0.32) | -0.41 (0.40) | 9, 9, 4 |
| CatBoost with the era indicator | 17.92 | +0.10 (0.21) | +0.19 (0.38) | 30.73 | +0.18 (0.31) | -0.27 (0.41) | 9, 9, 4 |
| EBM with pair terms | 15.78 | -0.42 (0.31) | -0.98 (0.40) | 28.95 | -0.98 (0.42) | -1.13 (0.49) | 12, 11, 8 |
| EBM, main effects only | 15.70 | -1.58 (0.49) | -1.66 (0.50) | 28.04 | -2.45 (0.60) | -1.66 (0.58) | 11, 16, 12 |
| TabNet | 17.63 | +0.11 (0.42) | -0.01 (0.51) | 29.40 | +0.09 (0.51) | -0.15 (0.55) | 14, 10, 5 |
| BART (step 1) | 16.60 | +0.06 (0.37) | -0.43 (0.44) | 29.50 | -0.60 (0.47) | -0.43 (0.52) | 9, 7, 8 |
| BART, long run | 16.66 | +0.09 (0.38) | -0.45 (0.45) | 29.81 | -0.19 (0.46) | -0.26 (0.50) | 9, 8, 4 |
| xgboost, all promoted pieces | 17.42 | +0.52 (0.22) | +0.84 (0.36) | 29.64 | +0.45 (0.25) | +0.47 (0.38) | 4, 1, 2 |
| The same without the exponent | 17.74 | +0.82 (0.24) | +0.74 (0.37) | 29.86 | +0.26 (0.24) | +0.58 (0.37) | 4, 1, 1 |
| Blend of xgboost and CatBoost | 17.59 | +0.22 (0.19) | +0.50 (0.35) | 30.98 | +0.34 (0.21) | +0.61 (0.35) | 4, 1, 2 |

The same paired changes on the three validation years, against the twin
(5 fits each; weights 0.25 / 0.25 / 0.5):

| Arm | Median paired change at 5% (SE) | Mean at 5% (SE) | Median at 10% (SE) | Mean at 10% (SE) | States harmed at 10% (FY2017, FY2018, FY2023) |
|---|---|---|---|---|---|
| xgboost, promoted pieces, no exponent | +0.05 (0.14) | +0.35 (0.34) | +0.17 (0.22) | +0.06 (0.40) | 5, 3, 6 |
| xgboost, promoted pieces | +0.01 (0.12) | +0.25 (0.34) | +0.21 (0.25) | -0.05 (0.41) | 7, 2, 4 |
| CatBoost | -0.06 (0.22) | +0.16 (0.42) | +0.77 (0.40) | +0.49 (0.46) | 5, 7, 4 |
| Blend of xgboost and CatBoost | +0.29 (0.16) | +0.66 (0.36) | +0.86 (0.29) | +0.69 (0.40) | 3, 4, 3 |

- No learner clearly raises the typical state. EBM lowers it.
- CatBoost, BART and TabNet move states around more than the xgboost arms
  and the blend do: 4 to 14 states harmed per test at 10% against 0 to 5.
- The promoted xgboost pieces raised the median paired change at 5% on the
  test years (+0.82 without the exponent, z +3.4; +0.52 with it, z +2.3) while the national figure
  was flat. On the validation years the same contrast is +0.05 (z +0.4).
  Not replicated.
- The blend's mean paired state change at 10% is about +0.6 points on both
  sets of years (+0.61, SE 0.35; +0.69, SE 0.40). The validation figures
  are against the twin, and FY2018 and FY2023 chose the xgboost pieces
  inside the blend; those pieces alone read +0.21 (median) and -0.05
  (mean) on the same years, so they do not explain it. The median figure
  there (+0.86, z +2.9) is the largest z in the blend's record and comes
  from a reading with no rule.

**What did not move.** The share at 5% for any learner; the share at any
workload for ratio inputs, the era indicator or the size exponent; BART
with four times the sweeps and a tuned prior; xgboost re-tuned on f1109.

**Caveats.**
- The three tests are the tests that chose B, and all six years have now
  been read on the blend contrast. There is no FY2025 case data. Further
  work on these years is descriptive.
- Standard errors of a difference at 10% are 0.4 to 0.5 points for the
  xgboost arms and the blend, 0.5 to 0.6 for CatBoost and LightGBM, 0.6 to
  0.8 for BART, EBM and TabNet. A gain under about one point would not
  register in one comparison. Nearly all of that variance is case
  sampling, so more seeds do not help.
- The blend was the largest of several arms on the test years, which
  flatters it. Its validation reads promising under a rule that passes a
  null arm about one time in four at the planned standard error and about
  three in ten at the realised one.
- FY2017 is a backward test within the pre-pandemic years; FY2018 trains
  on one year, which B never does; the FY2018 and FY2023 predictions come
  from fits early-stopped on those years (both arms alike). The principal
  data scientist would have refit FY2023 forward with rounds chosen on
  FY2022; the statistician judged that unnecessary and it was not run.
- The state-by-state reading was made after the fact.
- The follow-up run was stopped twice for low memory. `dbarts::bart` holds
  about 2 x training rows x sweeps x chains x 8 bytes during burn-in (38 to
  94 GB at 8 chains x 4,000 sweeps here). The BART test stage was changed
  to run the burn-in in pieces of 250 sweeps, which reproduces the draws to
  1e-14; that change was made after promotion was frozen and was not
  reviewed. It touches only BART.
- The ratio inputs carry two untested cautions from the design note. A
  ratio of two reconstructed amounts could mark a reconstructed case (the
  ledger's pile hazard). In the state package a zero-filled gross income
  column would set the zero-income flag for every case and blank two
  ratios. The blend as tested includes the ratio inputs.
- TabPFN and Nori are untested.
- One frame (f1109); B's stored scores and settings as shipped.

**Decision.** Eric, 2026-11-14, on the blend: "Agree - keep it as a
documented candidate." Model B and the state package are unchanged. The
exploration of other learners is closed until new data arrive.

**Artifacts.** `research/methods/challenger_blend_candidate/`: `README.md` (the
candidate, its evidence and how to test it); `design_note_first_run.md`,
`design_note_followup.md`, `design_note_blend_validation.md`;
`benchmark_README.md` (the working folder's full record); `reviews/` (the
pre-run design reviews, the two follow-up reviews, the two blend reviews,
and the statistician's decomposition and overlap outputs); `scripts/`
(`01_export.R`, `02_fit.py`, `03_fit_bart.R`, `04_score.R`,
`05_followup.py`, `06_bart_proper.R`, `07_score_followup.R`,
`08_blend_validation.py`, `09_state_medians.py`,
`09b_state_medians_validation.py`, `lib.py`, runners, `settings_B.csv`,
`tuning/`); `results/`: `first_run_top_metrics.csv` and
`first_run_04_score_log.txt` (step 1), `promoted.json`, `run_score.out` and
`top_metrics.csv` (step 3), `blend_validation_result.txt` and
`blend_validation_dry_run.txt` (step 4), `state_medians.csv` and
`state_medians_validation.csv`. The scripts are copies as run from a
working folder outside the repo, which also holds the exported data and the
per-fit score files (not tracked). Two further reviews
(`reviews/inclusion_review_statistician.md`,
`reviews/inclusion_review_principal_ds.md`) checked this section against
the result files; their corrections are applied.
