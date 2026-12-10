# Changelog

All notable changes to this repository are recorded here, newest first.
The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/);
version numbers follow the policy in [VERSIONING.md](VERSIONING.md).

If you only read one thing before updating: the **Changed** and **Removed**
sections of each release tell you whether anything you currently run or read
moved or behaves differently.

## [Unreleased]

Nothing a state downloads has changed: the v2.8.1 workbooks, lists and case
model stand. The fixes below correct figures reported about them. If you
run the code, though, almost every script and folder has moved: see
**Changed** and the table in it.

### Changed
- **The repository is reorganized into numbered folders, one per thing a
  state can do with it** (2026-12). The numbered folders hold what a state
  runs: `1_excel_workbook/`, `2_blend_with_national/`,
  `3_exclusion_rules/`, `4_prediction_model/` and `5_regression_trees/`.
  `shared/` holds the code they all use, `research/` holds the studies and
  the findings record, and `archive/` holds the v1 material and superseded
  outputs. No script's logic changed; files moved, and every path inside
  them was updated to match. Earlier entries in this changelog keep the
  paths as they were when written. The table translates them.

  | Was (through v2.8.1) | Now |
  |---|---|
  | `rule_mining_helpers.R`, `features.R`, `1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R` | `shared/` |
  | `runners/` | `shared/runners/` |
  | `methods/excel_rules_for_states/` | `1_excel_workbook/excel_rules_for_states/` (its README is now `1_excel_workbook/README.md`) |
  | `INCL_mine_internal_and_optionally_blend_with_national_v2.R` | `2_blend_with_national/` |
  | `state_delivery_lists/national_rule_pool_2022_2024_v270.rds` | `2_blend_with_national/` |
  | `EXCL_find_exclusion_rules_by_hh_size_v2.R` | `3_exclusion_rules/` |
  | `exclusion_rules_by_hh_size_v2/` | `3_exclusion_rules/exclusion_rules_by_hh_size_v2/` |
  | `methods/case_predictions/snap_case_model/` | `4_prediction_model/snap_case_model/` |
  | `visualize_national_regression_trees_by_type_of_error.R`, `visualize_state_regression_trees_predicting_dollar_amounts.R` | `5_regression_trees/` |
  | `tree_visualization_helpers/` | `5_regression_trees/helpers/` |
  | `income_error_trees/`, `state_income_error_trees_any_timeper/` | `5_regression_trees/output/` |
  | `INCL_find_inclusion_rules_by_hh_size_v2.R`, `INCL_build_blended_delivery_list_v2.R`, `state_threshold_gridsearch_v2.R` | `research/` |
  | `inclusion_rules_by_hh_size_v2/` | `research/inclusion_rules_by_hh_size_v2/` |
  | `methods/` (everything not listed above: the studies, the findings documents, `test_rule_mining_helpers.R`) | `research/methods/` |
  | `GUIDANCE.md`, `PIPELINE.md`, `Definitions for variables used.txt` | `research/` |
  | `presentation_figures/`, `slides/` | `research/presentations/` |
  | `state_delivery_lists/` (the state lists) | `archive/state_delivery_lists/` |
  | The eight v1 scripts in the repository root: `INCL_find_inclusion_rules_multi_model_by_hh_size.R` (and `_c50`, `_xrf`), `EXCL_find_exclusion_rules_by_hh_size.R`, and the four `INCL_optimize_*_for_a_state.R` / `EXCL_optimize_*_for_a_state.R` | `archive/v1_scripts/` |
  | `qc_data/` | `additional_data/qc_data/` |
  | `reg_model_data.rds` in the repository root (a local copy of the frame) | `additional_data/reg_model_data.rds` (the tracked frame; runners load it and the munging script saves over it) |
  | `CLAUDE.md` | `.claude/CLAUDE.md` |

  Not moved: `README.md`, `CHANGELOG.md`, `VERSIONING.md`,
  `DATA_DICTIONARY.md`, `LICENSE`, the rest of `additional_data/`, and what
  was already in `archive/`.

  Commands are still run from the repository root, with the new paths. The
  regression test is `Rscript research/methods/test_rule_mining_helpers.R`
  and a runner is, for example, `Rscript shared/runners/run_incl_v2.R`.
- **If you use the v1 scripts, their path changed.** They are in
  `archive/v1_scripts/`; their contents and their output folders
  (`archive/inclusion_rules_by_hh_size/`, `archive/exclusion_rules/`) are
  unchanged.
- **Study scripts no longer name a folder on one machine.** About 130
  scripts under `research/methods/` and `shared/runners/` set their root
  to a fixed path (`C:/Users/.../snap_qc` or `.../snap_qc_v27`) and could
  run nowhere else. Each now uses the checkout it sits in: R scripts
  through `here::here()`, which looks upward from the working directory
  for `.git` (so they need the `here` package, as the munging script
  already did); `.sh`, `.cmd` and Python scripts through their own
  location. In R the `SR_ROOT` environment variable still names a
  different checkout. A few studies read files from two checkouts at once
  (archived frames under `archive_data/`, which is not tracked); they now
  expect all of them under the one root, and their row-count and checksum
  guards stop them if a frame is not the one the study used.

### Fixed
- **The held-out figures for the v2.8.1 ranking counted some rules twice**
  (findings section 52). A list rule that is also one of the 300 national
  vote rules was counted once as a vote rule and again as a list rule. The
  workbook counts it once (`rule_selection.py` merges the two into one row
  that votes once), so the shipped workbooks were not affected. Rescored
  with each rule counted once, the figures move by 0.04 or less: at 10% on
  FY2024, 2.33 times random on errors and 2.81 on error dollars (first
  published as 2.34 and 2.81); at 5%, 2.54 and 3.14 (2.51 and 3.13); on
  FY2023 at 10%, 2.25 and 2.73 (2.27 and 2.75). At 10% the ranking comes
  within 0.07 of the rule lists on errors (first reported as within 0.05).
  Corrected in section 52, in the 2.8.1 entry below, in the v2.8.1 release
  notes and in the results map's data. The rescoring is in
  `methods/included_rules_vote/dedup/`.
- **The 2.8.0 entry gave the wrong reason the frame grew.** It said f1109
  has more rows than v2.7.0's frame mostly because nature 97 / agency 26
  cases are now kept. All 6,006 rows added since frame f1104 are prorated
  cases restored by backing out the proration (see the proration entry
  under 2.8.0); 580 of them also have only 97 / 26 variances, while the
  37,171 such cases already in f1104 were kept there too. Corrected in the
  2.8.0 entry.

### Added
- **An evaluation benchmark,** `additional_data/eval_benchmark_f1109.rds`:
  one row per case of frame f1109 with its error label, error dollars and
  whether held-out scoring counts it (the "kept" cases of findings sections
  46-53). `methods/eval_benchmark/score_ranking.R` scores a ranking on it
  the way those sections do, and `check_eval_benchmark.R` confirms that it
  reproduces the published tables for the case model and the vote score
  exactly. See "Evaluation benchmark" in `additional_data/README.md`.
- **Error rates by state and year against the public QC files**
  (`methods/eval_benchmark/state_year_rates.R`, output
  `state_year_rates_f1109.csv`): each state-year's case and dollar error
  rates on the public file, on the frame and on the kept cases, with the
  cases and errors each step drops.
- **Findings section 53: a refit of the vote table with the included rules
  voting, tested and not adopted.** Error dollars moved by -0.021 to +0.030
  times random, short of the pre-set +0.05 bar in both test windows. The
  v2.8.1 table and size model stay.

## [2.8.1] - 2026-11-12

If you use the state workbooks, re-download them: the "5.2.b Expected Error
Amounts" tab ranks cases differently. The delivery lists, the rules on
Step 3 and their numbers are unchanged from v2.8.0. Released as a patch
because it follows v2.8.0 by a day, although the ranking change is a
behavior change.

### Changed
- **The rules a state includes now vote** (findings section 52). On the
  Step 3 tab, a list rule's Vote? cell follows its Include? cell, so every
  rule a state keeps counts toward its cases' votes on the "5.2.b Expected
  Error Amounts" tab, along with the 300 national vote rules. A state can
  still type TRUE or FALSE over a Vote? cell. In v2.8.0 only the national
  vote rules voted. Expected error dollars still come from the same fixed
  table and size model. Held out, with each state reviewing 10% of its
  cases (rules mined on FY2022-23, FY2024 cases), the ranking with included
  rules voting found 2.33 times as many errors per reviewed case as random
  review and 2.81 times the error dollars, against 2.22 and 2.69 for the
  v2.8.0 ranking and 2.32 and 2.57 for the rule lists alone. At 5% the
  figures were 2.54 and 3.14, against 2.64 and 3.23, and 2.55 and 2.88.
  On FY2023 cases (rules mined on FY2017-19 and FY2022), at 10%: 2.25 and
  2.73, against 2.09 and 2.60, and 2.32 and 2.53. (Figures corrected
  2026-11-12 to count each rule once, as the workbook does; first published
  as 2.34 and 2.81, 2.51 and 3.13, and 2.27 and 2.75. See Unreleased.)
- **"Start Here" leads with the 5.2.b ranking.** Its figures for cases,
  errors, precision and error dollars per case now describe the top share of
  the testing cases by expected error dollars (the share in cell E4 of
  5.2.b, 10% as shipped), not the cases the selected rules flag. The
  selected rules' figures stay on the Step 3 tab and in the comparison block
  on 5.2.b. A line under the figures says why Step 3's differ (its rules
  were chosen on the same FY2022-24 cases the workbook carries) and
  recommends 5.2.b. The comparison block's note says the same, and its last
  row, the ranking given as many cases as the rules flag, is labeled as the
  row to compare with the rules.
- **Start Here points most states to 5.2.b.** It describes Step 5.2.a as
  the tab for states that apply the rules one at a time.

### Added
- **`make_vote_state.py` reads `SNAP_VOTE_DEST_DIR`**, a folder for test
  builds, so they do not overwrite the workbook in
  `custom_one_off/<state>/`.

## [2.8.0] - 2026-11-11

If you use the delivery lists or the state workbooks, re-download them:
every list was re-mined on a rebuilt frame, so rules and rule numbers differ
from v2.7.0. The workbooks are on the v2.8.0 release page, under the same
file names as v2.7.0 (`SNAP_flagging_rules_XX.xlsb`), and now cover all 49
states in the data, DC and Georgia included.

### Changed
- **All delivery lists re-mined on frame f1109**
  (`additional_data/reg_model_data.rds`, sha256 `08e0e825`, 2026-11-09):
  98 blended lists, 98 national-only lists, the rule sheet and the national
  pool in `state_delivery_lists/`. The walk and gates, the income-pile gate
  included, are v2.7.0's. The frame carries the reconstruction and labelling
  changes below. It has 237,557 rows against v2.7.0's 231,619 (`1dbe8733`):
  6,006 prorated cases (2,719 of them in FY2022-24, of which 179 have an
  over-threshold error) are restored by backing out the proration instead
  of being dropped (see the proration entry below), and 68 cases fewer come
  through the rebuild (51 stuck at an imputation bound with fewer than 10
  donors, findings section 47, and 17 dropped in the 2026-10-30 rebuild,
  15 of them issued the maximum benefit). FY2022-24 has 118,247 cases and
  13,297 over-threshold errors. Cases on a reconstructed income pile fall
  from 1,399 to 208. (Corrected 2026-11-12: this entry first credited the
  growth to nature 97 / agency 26 cases; 37,171 cases with only 97 / 26
  variances were already in frame f1104.)
- **Delivery lists carry `pile_share_flags` and `pile_share_errors`**
  after `mm_inflation` (columns 15 and 16 of 25), so every later column
  sits two places to the right; read the lists by column name. The columns
  came with the income-pile gate (see 2.7.0), which reached the lists the
  day after the v2.7.0 tag: lists checked out at that tag do not have them.
- **The workbooks rank new cases by expected error dollars from rule
  votes** (issues #16 and #21; findings sections 43-45). Step 3 adds 300
  national rules, 100 per household-size group, that vote rather than
  flag. A case's votes, its household-size group and
  issued benefit give its expected error dollars from a fixed table: rules
  mined on FY2017-19 and fitted on FY2022, times a size model of the error
  amount. Dollars are scaled so they add up to the state's FY2025 payment
  error rate as FNS published it; the scaling does not change the order.
  Step 5.2 is now "Step 5.2.a Flagged New Cases", and the new tab "5.2.b
  Expected Error Amounts" lists the Step 5.1 cases from the highest expected
  error dollars down, all cases together and by household-size group. Seven
  or more votes count as seven and show as "7+". In the confirmation test
  (on the v2.7.0 frame), a state's top 5% by this ranking held 41.9% more
  error dollars per case on FY2024 cases than ranking by issued benefit
  times the group's error rate (FY2022: 27.6%, 95% interval 5.9-49.4%).
- **Step 2 takes the error amount QC recorded** in a new input column,
  `ERROR_AMOUNT` (AMTERR), matching the frame. Total error amount falls
  back to |original - corrected benefit| when it is blank.
- **Blank inputs stay blank.** `EXPEDITED`, `HOMELESS_FLAG` and
  `MONTHS_SINCE_CERT` are no longer read as 0 when missing, and a rule on a
  missing input does not flag the case, as in the mining code.
- **`INCL_mine_internal_and_blend_with_national_v2.R` is renamed
  `INCL_mine_internal_and_optionally_blend_with_national_v2.R`.** Update
  any runner or link that calls it by the old name. A new setting,
  `NATIONAL`, picks the national side: `"published"` (the default, and the
  only behavior before this release) blends with the published pool;
  `"remine"` first mines the national pool from the public frame
  (`PUBLIC_FRAME`, years `NATIONAL_YEARS`) with the recipe that built the
  published pool, saving it to `REMINED_POOL` for reuse; and
  `"internal_rules_only"` skips the national pool and writes only the
  rules admitted from the internal file.
- **Initial-month proration is backed out before the AMTERR check:**
  prorated cases (`ALLADJ = 2`) get RAWBEN + AMTADJ when that reconciles
  with AMTERR. QC records AMTERR two ways: as the full-month error (used
  as is) or the prorated one (scaled to the full month by the share of the
  month paid). Prorated errors at or under the threshold as recorded stay
  in as under-threshold errors, even when the scaled full-month error is
  over it.
  Prorated cases reaching Step 8 go
  from 964 to 6,972.
- **`over_threshold` and `total_error_amount` come only from QC's AMTERR:**
  `over_threshold` is AMTERR over the review year's threshold, and
  `total_error_amount` is AMTERR, for every case. Previously both came from
  |RAWBEN - FSBEN|, which differs from AMTERR by up to $5 and could put a
  case on the other side of the threshold. AMTERR is never changed: the
  full-month amount used to reconstruct restored prorated cases is the new
  working column `amterr_full_month`; `amterr_qc` is gone (it equals
  AMTERR). The frame now also keeps `absbendiff`.
- **Household size rises by one person** where the issued benefit exceeds
  the maximum allotment for the corrected size (and does not equal the
  prior year's maximum): 337 cases, 299 of them errors. 163 move from the
  one-person stratum to 2-3, and 40 from 2-3 to 4+.
- **Benefit reconstruction follows one path for every case:** discrete
  variables are set first (household size, the homeless deduction, then
  utilities, from any element slot), then the continuous ones (earned and
  unearned income, rent, medical, dependent care, child support) close the
  rest of the gap to RAWBEN, largest AMOUNT first; a single-element case is
  the one-variable version. Previously only ELEMENT1 was corrected. Where a
  multi-element case's AMOUNTs add up to its error, each element moves the
  benefit by its own AMOUNT (`cascade_type`, `amount_pattern`). Later
  elements are also corrected after an ELEMENT1 household size or homeless
  correction. Notes list every variable moved (`util_down+med_up`,
  `hhsize_up+earn_down`), with `+cascade_error` when RAWBEN is not reached.
- **No leftover amounts in benefit reconstruction:** a variable cut to $25
  or less, or by 90% or more, goes to $0 instead (rather than keeping, say,
  $4 of $500 in earnings) when that lands within $5 of RAWBEN or a later
  variable can take up the rest. Likewise a variable at $0 is not raised to
  $25 or less.
- **Utilities in benefit reconstruction** move only between published
  allowances by state, month and household size (new
  `additional_data/utilities/`). Cited alone, a utility moves to the
  allowance closest to RAWBEN; with other elements, to the closest one at
  least $50 away that does not pass RAWBEN. When ELEMENT1 is not recreated
  (standard deduction, arithmetic computation, ...), a utility in a later
  slot follows its nature code alone (52: one step down; 53: the top
  allowance).
- **Medical in standard medical deduction (SMD) states** only takes $0,
  the state's SMD, or an actual deduction above it, chosen in the
  reconstruction with the other variables. It was previously snapped to the
  SMD after the fact, which could undo a match.
- **Direction codes in benefit reconstruction:** a correction never moves a
  variable in a direction that none of its recorded codes support (E_FINDG:
  overissuance or underissuance; the nature code). When the two disagree,
  the one that points the way QC's own benefit result does lets the move
  through. For ELEMENT2-9 of multi-element cases whose AMOUNTs do not add
  up, the nature code decides: states usually copy the case's E_FINDG into
  every slot. A blocked variable keeps the QC value (`_error` when it is the
  only one).
- **Household size in benefit reconstruction:** household size errors in
  any element slot shift household size before the other corrections:
  unit composition (150) and the person-eligibility elements (111 student,
  130 citizenship, 151 disqualification, 160-166 work rules, 170 SSN), in
  the direction of the nature (eligible person excluded: one fewer;
  ineligible person included: one more). A case shifts by one person (two
  only on an exact match; see element 150 below), and cases whose elements
  disagree are left alone. Cases paid
  above the maximum allotment for their size get one more person.
- **Element 150 natures 13 and 15** (eligible member with income or
  expenses excluded): one fewer person. When ELEMENT1 is an eligible person
  excluded who may have had income (150 nature 13, or a person element with
  nature 6), the income of the member whose removal brings the benefit
  closest to RAWBEN, within $5, is also taken out of FSEARN/FSUNEARN
  (`hhsize_up+income_down`), retrying with a utility error in a later slot
  set by its nature code. When one fewer person is still more than $5 off
  after the rest of the reconstruction (so QC's other cited elements go
  first), a second person comes off instead if that lands within $5: on its
  own for natures 12 / 16, with one or two members' income for nature 13 and
  person elements with nature 6 (the closest; left alone if different
  amounts tie) (`hhsize_up_2`).
- **Arithmetic computation (520) and standard deduction (361) errors in
  ELEMENT1** that still miss RAWBEN are tried with the previous fiscal
  year's maximum allotment, standard deduction and shelter cap (alone, in
  pairs, then all three), kept only on an exact match
  (`prior_year_tables`). Most matches are October-December reviews, just
  after the annual update.
- **Unit composition "other" (element 150 nature 99)** in ELEMENT1 takes
  its direction from E_FINDG1 when the case still misses RAWBEN (one more
  person on an overissuance, one fewer on an underissuance), kept when the
  benefit then lands within $5 of RAWBEN.
- **Homeless shelter deduction errors (element 362)** are corrected in any
  element slot: nature 53 gives the agency side the homeless standard for
  the review's fiscal year, nature 52 gives it $0 (notes `homeless_up` /
  `homeless_down`). Homeless cases with a rent or utility error no longer
  keep the homeless shelter deduction.
- **Nature 97 / agency 26 variances** (change not required to be reported or
  acted on) are flagged, not removed: `no_action_required_i` when every
  variance is 97 / 26, `no_action_partial_i` when some are and some are not.
  Their elements are recreated like any other, and the QC record (QC side,
  error amount, finding, variance fields) is left as published. Filter on the
  flags for analyses of errors.
- **Smoothing of reconstructed values at the maximum and minimum benefit:**
  cases whose RAWBEN is the maximum allotment, or the minimum benefit for
  1-2 person units, only give a bound and were left exactly on the limit.
  The last continuous variable moved is now redrawn from cases with the same
  correction between the limits, far enough to leave the limit, matched
  across states on the kind of mistake QC recorded (for example, a missed
  income source rather than a wrong amount), household size, 3-year group
  (FY2017-19, FY2022-24), elderly or disabled members and children, then on
  mistake, size and years, then years alone; the few cases with fewer than
  10 such donors are dropped from the data (fixed seed; flagged in
  `imputed_at_bound`); rent moved up to the shelter cap (or the last few
  dollars below it) is redrawn above it the same way. The benefit cannot
  change. Utilities, household size, the homeless deduction and medical at
  the SMD are left as reconstructed. Replaces the earlier rules ($5 amounts
  to $0, large income cuts at the max to $0, deductions scaled to
  `no_change` means), which left about a fifth of these cases on the max and
  did nothing at the minimum.

### Added
- **A benefit check in every workbook** (rules 2001-2003, one per
  household-size group, after the deployed rules on Step 3): it flags a
  case whose benefit, recalculated from its inputs with the review year's
  tables, differs from the issued benefit by more than the federal
  tolerance, the pattern of arithmetic computation errors (QC element 520).
  The rule text gives its national precision, recall and dollars per
  flagged case. It is blank on the sample cases shipped in the workbook,
  whose IDs now start `SAMPLE-`: their inputs are reconstructed from the
  QC findings, so the check would flag reconstruction gaps rather than
  errors. It scores a state's own pre-QC records. An optional
  `ALLOTMENT_ADJUSTMENT` input column lets it skip prorated and restored
  benefits (codes 2 and 3).
- **Workbooks for DC and Georgia.**
- `research/methods/case_predictions/predict_cases.R`: per-case error probability
  and expected error dollars for states that deploy a model rather than a
  workbook (findings sections 46 and 48), with the delivery-list rules
  that flag each case as an explanation.
- **A state model package**, `snap_case_model_v2.8.0.zip` on the release
  page: the model behind `predict_cases.R`, already trained, with a script
  that scores a state's own case file in R (one package to install,
  xgboost). The input is one row per case with the 21 columns of the
  workbook's Step 2; the output gives each case's error probability,
  predicted error amount, expected error dollars and rank, and the state's
  workbook rules that flag it. `MODEL_CARD.md` inside says how the model
  was built and tested. Built by
  `research/methods/case_predictions/make_case_model_package.R` and checked by
  `validate_case_model_package.R`.
- Proration columns, including `initial_month_i`: a prorated benefit
  (`ALLADJ = 2`) certified in the sample month (`LASTCERT = 0`), both from
  the case record.
- `additional_data/bbce_income.csv` and `bbce_asset.csv`: BBCE income and
  asset limits by state and fiscal year, FY1996-FY2027 (ERS SNAP Policy
  Database, QC Technical Documentation, SNAP Screener).

### Fixed
- **Benefit reconstruction now reaches the issued benefit more often.**
  Rebuilds that miss it by more than $1 fall from 9,348 to 8,853 cases
  (from 21.8% to 18.1% of error dollars), and cases issued the maximum
  benefit whose rebuilt benefit falls below it drop from 579 to 359 in
  FY2022-24. The changes: the earned-income rebuild no longer adjusts the
  earned-income deduction element (321) and runs up to 11,000 steps;
  shelter and other deduction rebuilds stop at the maximum benefit; the
  homeless deduction is set to zero on cases with a rent or utility error;
  utility allowances are matched by fiscal year, not calendar year; the
  rent smoothing step scales rent, not the shelter deduction; and rebuilds
  that changed nothing are labelled `*_no_change` instead of up or down.
  The list builders' income-pile count check is updated for this frame
  (1,399 FY2022-24 pile rows, was 1,394).
- **Benefit reconstruction:** a unit with the homeless shelter deduction
  gets no excess shelter deduction (FS and raw side, and the workbook);
  reported child support counts only where the file allowed it as a
  deduction or exclusion. These were the 44 rows where the recreated
  benefit missed `FSBEN`.
- **Lookup tables corrected against the FY2016-FY2024 QC Technical
  Documentation** (delivery lists not yet rebuilt):
  error thresholds for FY2016 and FY2020; standard medical deductions for
  Iowa, New Hampshire and Georgia; FY2024 element and nature codes added.
  `state_sua.csv` now holds the lower value where a standard changed
  mid-year (17 state-years).

## [2.7.0] - 2026-10-06

If you use the delivery lists or the state workbooks, re-download them:
every list was re-mined, so rules and rule numbers differ from v2.6.0. The
workbooks are on the v2.7.0 release page.

### Changed
- **Rule cutoffs on dollar amounts are in 2026 dollars.** This covers
  income, deductions, rent and utilities. The workbooks adjust pasted
  amounts automatically, based on each case's fiscal year. If you apply
  the rules outside the workbook, or build features from your own case file
  for `INCL_mine_internal_and_blend_with_national_v2.R`, convert amounts the
  way the munging script's CPI step does (the `cpi_inflate_vars` block; CPI
  values in `additional_data/year_data.csv`). On rules applied three years
  after their data, this raised precision about 7% and error dollars caught
  14-16% (findings section 41).
- **Total deductions include the standard and homeless deductions**, so
  rules on `total_deductions_by_hh_size` are not comparable with v2.6.0
  rules on the same variable.
- **The SUA tier counts utility costs within $10 of the state standard as
  at the standard.**
- **All delivery lists re-mined** on the updated data: 98 blended lists, 98
  national-only lists, and the rule sheet.
- **Rules that rest on a reconstruction artifact are excluded** (issue
  #29). In the public files, many downward income corrections on cases
  issued the maximum benefit end up at one shared amount; rules with 25%
  or more of their training flags or errors on those cases are dropped
  before the lists are filled. Every list carries two new columns after
  `mm_inflation`, `pile_share_flags` and `pile_share_errors`.
- **Every state gets a national-only list at both budgets**, beside its
  blended list (v2.6.0 shipped national-only lists only where a
  one-year-ahead test favored them). The blended list stays the default and
  the workbooks use it; check both against your own newer cases (see
  `state_delivery_lists/README.md`).

### Added
- Workbooks for every state except DC and Georgia, as `.xlsb` files, with
  federal tables through FY2027. Illinois is included.

### Moved
- The national pool artifact is now
  `state_delivery_lists/national_rule_pool_2022_2024_v270.rds`; the v2.5.0
  pool moved to `archive/`. `INCL_mine_internal_and_blend_with_national_v2.R`
  reads the new one.

## [2.6.0] - 2026-08-24

If you use the ready-built blended lists, re-download them: every blended
list was replaced with the SUA-tier vocabulary version. Filenames and
columns are unchanged. The per-state Excel workbooks debut in this release
as downloadable release assets.

### Changed
- **All 98 blended delivery lists replaced with the SUA-tier vocabulary
  versions**: `utilities_sua` (a three-level standard-utility-allowance
  tier) replaces raw `utilities` dollars among the mined features, so
  utility rules keep meaning the same thing when SUA levels reset each
  October. The one-year-ahead benchmark behind the swap is
  `methods/v250_benchmark_2024_utilrel/result_2026-08-22.md` (the utility
  family's held-out reach-collapse fell from about 3.0x the non-utilities
  reference to 0.16x, list medians non-inferior at both budgets).
  Filenames, schema, walk, and gates are unchanged.
- **`utilities_sua` is redefined to an external anchor**: the tier now
  compares a case's utility amount to the state's published
  heating/cooling standard for the review year (new
  `additional_data/state_sua.csv`), replacing the modal anchor computed
  from the data and its $200 band. A state-year with no published
  standard yields a missing tier. The benchmark above ran under the
  earlier definition; its replication under this one is pending.
- **Feature construction consolidated into `features.R`**
  (`add_external_data`, `standardize_data`): the error threshold and
  flag, standard medical deduction, Medicare Part B premium, maximum
  shelter deduction, and child-support standardization moved out of the
  munging script. Gross income is now recomputed as earned plus unearned
  for every row (previously only for child-support-exclusion rows); the
  frame's row universe and error rate are unchanged.
- **Delivery-transform gates in the workbook build** (2026-08-22): the
  rule list a workbook carries is the state's delivery list after four
  quality gates. Rules conditioning on `count_divisible_by_100` are
  dropped; `bbce_state_i` conditions trivially true for the state are
  stripped (a single state's data is single-regime), with rules that
  then never fire dropped; rules whose `medical_deductions` threshold
  falls in the state's standard-medical-deduction dead zone (between the
  training-era and current SMD, where meaning silently shifts when the
  SMD moves) are dropped; rules testing a dollar interval with
  relative width under 5% are dropped (pre-registered bar in
  `methods/width_floor_rewalk/`); and rules whose interval on
  `rawben_rel_max` or `unc_rawben_rel_max` spans less than 0.10 absolute
  are dropped unless the interval contains 1.0, the at/over-maximum
  boundary (2026-08-24; the relative floor cannot see thin ratio slices
  near 1.0); and rules with a two-sided dollar interval sitting entirely
  at or below $5 (e.g. earned income per person between $0.06 and $1.27)
  are dropped — the crumbs-not-income region, an artifact signature
  under investigation, held out pending a pipeline fix (2026-08-24).
  The delivery CSVs themselves are untransformed.
- The Step 3 tab of the state workbooks drops its sort/overlap note row
  (headers move up one row), and instruction text throughout the
  workbook was rewritten for clarity.

### Added
- **Per-state Excel workbooks as release assets**: one
  `SNAP_flagging_rules_<ST>.xlsx` per state with a delivery list,
  downloadable from this release's Assets section (46 states at release;
  Illinois's workbook joined the same Assets on 2026-09-15 once its
  formulas carried the state's standard-deduction offset, see Unreleased;
  the District of Columbia and Georgia are held back pending review of
  their unusually short rule lists). Paste internal cases
  into the yellow columns and every figure recomputes; rules are kept or
  dropped in the Include? column. Built by
  `1_excel_workbook/excel_rules_for_states/make_state.py`; the workbook carries
  the new `utilities_sua` definition with the state's per-year standard
  on a hidden reference sheet.
- **National-only delivery lists** (`national_delivery_<State>_2022_2024_budgetXX.csv`)
  in `state_delivery_lists/`, for the 43 states (5% budget; 36 at 10%)
  where a three-arm one-year-ahead evaluation showed the national pool
  alone matching or beating the blend. Same schema, walk, artifact
  gates, and characterization columns as the blended lists; the folder
  README documents the selection rule and its single-test-year limit.
  Four more cells (Michigan at both budgets, California and Maine at
  10%) carry one because their national-vs-blended verdict reversed
  between the July study and the current evaluation - not stable, so
  both list types ship. Blended lists are unchanged and remain the
  default.
- `additional_data/state_sua.csv`: the per-state, per-year heating/cooling
  standard utility allowance table that anchors `utilities_sua`.
- `INCL_mine_internal_and_blend_with_national_v2.R` (2026-08-18): mines a
  state's INTERNAL case file with the shipped recipe and blends the
  result with the published national pool artifact
  (`state_delivery_lists/national_rule_pool_2022_2024_v250.rds`); no
  public frame needed, with validity judged only by the state's held-out
  internal period.

### Fixed
- The munging script's tail referenced `df` before it was assigned after
  the feature-construction refactor; the feature output now lands in
  `df` directly.

### Removed
- `first5_splits_by_state.csv` (unused).

## [2.5.0] - 2026-08-14

If you use the ready-built lists, re-download them: every list was rebuilt
from a fresh mine on corrected data. Filenames are unchanged; every
previous column is still present with its previous name and meaning, with
new columns appended and `rank`/`role` moved to the front.

### Fixed
- **The benefit-reconstruction defect behind the near-maximum artifact**
  (findings section 28) was repaired in the munging script: unreversed
  sub-threshold benefit corrections, an earned-income deduction flooring
  difference, two shelter-deduction floors, and an Illinois-specific
  standard-deduction offset. Cases where the recorded benefit sits at or
  above the maximum while the reconstruction lands below (the failure
  signature) fell from 4,011 to 571 on 2022-24, and clean-case agreement
  within $1 rose from 95.6% to 97.9% (findings section 38). The frame,
  and everything mined from it, is rebuilt on the corrected code.

### Changed
- **All 49 states' delivery lists rebuilt with a fresh 2022-24 mine on
  the corrected frame.** On the one-year-ahead benchmark (recipe mined on
  2022-23, walked on each state's 2024), the new lists beat the shipped
  v2.4.0 lists paired per state: median delivered precision +0.0232 at
  the 5% review budget (mean +0.0124; 8 of 49 states worse than -0.05,
  14 better than +0.05) and +0.0300 at 10% (mean +0.0227; 3 worse, 15
  better), with dollar recall also up at both budgets (findings
  section 39).
- **The mining vocabulary adds per-household-size income amounts and
  replaces the case-level categorical-eligibility code with a state-level
  BBCE regime flag** (`bbce_state_i`: does the state run broad-based
  categorical eligibility). The case-level code was recoded in the
  FY2024 public file, which made rules built on it read the data era
  instead of the case; the regime flag is stable across 2022-24 and
  agrees with the USDA state-options file in 98 of 98 state-years.
- **Rules that key on the remaining reconstruction-failure cases are
  dropped before the fill.** Any rule with at least 25% of its training
  flags or caught errors on those cases is removed: 21 of 60,920
  national rules (0.03%) trip the flag-share trigger, 1,864 more the
  caught-errors trigger, about 2.7% of the median blended pool in all.
  No tagged rule reaches any list's top 10; re-walking every list with
  the tagged rules removed changes the median state's benchmark
  precision by 0.000 (findings section 38).
- Indicator-variable conditions in rule text are canonicalized to
  `>= 1` / `<= 0` (previously they rendered with arbitrary split points
  such as `>= 0.5030899`), collapsing 194 cosmetic variants of the same
  conditions.

### Added
- **Rule-characterization columns on every delivery list** (findings
  section 29): what each rule's error cases look like nationally --
  `n_error_cases_national`, element and nature group headlines,
  `found_in_case_record`, `share_overissuance`,
  `timing_at_certification`, `cause_agency`. The full sheet (every share
  with its Wilson interval) ships alongside as
  `state_delivery_lists/rule_characterization.csv`, joinable on
  (`hh`, `rule`).
- Measurement-artifact audit columns on every list (`mm_share_flags`,
  `mm_share_errors`, `mm_inflation`), so the residue of the
  reconstruction defect stays visible per rule.
- Findings 38-39: the reconstruction fix and artifact-gate record, and
  the v2.5.0 benchmark behind this release.

### Notes
- The state pools are mined per household-size stratum on the same
  19-feature vocabulary as the national pool; 23 of 49 states contribute
  their own rules to at least one core list.
- As with v2.4.0, the lists are one fresh mine of the current recipe
  (findings 31: the deep pool is stable across mining draws; the top of
  any one list is one of many near-equivalent orderings).

## [2.4.0] - 2026-08-07

If you use the ready-built lists, re-download them: every list was rebuilt.
Filenames, columns, and script interfaces are unchanged.

### Changed
- **The delivery builder's fill walk applies a fresh-share floor.** A rule
  now earns its list slot only if at least half of the cases it flags are
  not already flagged by higher-ranked rules (fresh share
  f = new cases / flagged cases >= 0.50); slots that would have gone to
  mostly-redundant rules refill from deeper ranks at unchanged review
  workload. Validated on two independent eras with pre-registered bars at
  every stage (`methods/modeling_findings.md` sections 33-34). On the
  deployment benchmark (mined 2022-23, scored on each state's 2024) the
  floor improves the median state's delivered precision by +0.012 at the
  5% review budget (mean across states +0.015) and +0.006 at 10% (mean
  +0.009), at review workload unchanged by construction and dollar recall
  essentially unchanged at both budgets; 3 of 49 states move worse than
  -0.05 at the 5% budget. Two new builder knobs:
  `SORT_WALK_USE_FRESH_SHARE` (TRUE by default; FALSE restores the
  previous walk exactly and ignores the threshold) and
  `SORT_WALK_MIN_FRESH_SHARE` (0.50, the threshold that cleared both eras'
  pre-registered bars; the section 34 addendum records why the
  higher-median 0.60 alternative was not shipped).
- **All 49 states' delivery lists rebuilt with the fresh-share walk**,
  under the existing filenames, from the same cached rule pools as the
  previous lists: the vocabulary, admission, and ranking are unchanged;
  only which rules earn list slots moved.
- State delivery lists rebuilt with a uniform 13-column schema (carried
  from the pre-release period): every list carries
  `dollars_per_flag_train`, and 14 states still built under the
  pre-v2.3.0 raw-precision admission now use the v2.3.0
  Benjamini-Hochberg admission (findings 19), matching every other state.

### Added
- Findings 27-34: the studies behind this release, including the
  evaluation-cost certificate (27), the near-max reconstruction artifact
  (28), rule characterization (29), the ordering and seed-stability
  studies (30-31), the marginal-precision diagnostic that motivated the
  floor (32), and the floor's two-era validation (33-34).
- `methods/findings_ledger.md` (one row per claim: status and tested
  scope), `methods/known_constraints.md`, and GUIDANCE.md rebuilt as a
  rendering of the ledger's deployment-relevant rows.

### Notes
- The lists are one fresh mine of the current recipe. The ranger forest is
  not thread-pinned, so re-mining on a different machine gives a different
  draw; xgboost and the filters are deterministic. Findings 31 measured
  this directly: different mining draws cover 96% the same errors by depth
  20,000, while any single budget-sized list catches about half the same
  errors as another draw's - the deep pool is stable, the top of any one
  list is one of many near-equivalent orderings.

## [2.3.0] - 2026-07-17

No action needed: filenames, columns, and script interfaces are unchanged.

### Changed
- **The delivery builder's admission test.** A candidate rule was
  previously admitted if it flagged at least 30 training cases, had raw
  precision of at least 0.05, and was above its stratum's base error
  rate. It is now admitted if a Benjamini-Hochberg test (false-discovery
  rate 10%) rejects "precision at or below the stratum base rate" and it
  flags at least 30 training cases. The new test sets its own bar from
  the number of candidates and the strength of their evidence, which
  matters when the code runs on data of a different size than ours. On
  two held-out years it matched the previous filter at the 5% review
  budget and was slightly better at 10% (`methods/modeling_findings.md`
  section 19). The previous filter remains available (`ADMISSION <-
  "legacy"` in the builder).
- **All 19 states' delivery lists rebuilt with the new admission test**,
  under the existing filenames. Differences from the previous lists are
  small; the evidence for the change is in the findings file, not in
  large deliverable movements.

### Added
- Findings 17-22: the selection-method studies behind this release,
  including the approaches that were tested and not adopted.

## [2.2.0] - 2026-07-16

No action needed: filenames, columns, and script interfaces are unchanged.

### Changed
- **All 19 states' delivery lists refreshed onto one recipe and one
  schema**: the any-error vocabulary with the 12-column provenance schema,
  under the existing filenames. This replaces the 10 lists briefly
  published from five-frame mining, a vocabulary change that a
  train-2022-23/test-2024 benchmark showed was worse at the 5% review
  budget (median precision 0.306 vs 0.324) and that three rescue attempts
  (higher stringency, near-duplicate collapse, shrinkage estimates) did
  not repair. Details in `methods/design_selection_layers_v3.md`.

### Added
- The machinery/goal separation made explicit: a "Statistics and goal
  metrics" section in the README and breadcrumbs in the driver scripts.
  The mining and evidence machinery is general purpose; the ranking
  statistic + goal metric are a module the user chooses. The default,
  validated pairing keeps the plain filenames; any future non-default
  pairing will carry its label in the filename, so an unlabeled file
  always means "the recommended list."
- Pipeline and process figures in the README
  (`presentation_figures/pipeline_option_B.png`, `refinement_loop.png`).
- Measured: per-rule error-dollar size persists from training to a future
  year more strongly than precision does (`dollar_persistence_check_v2.R`),
  which is groundwork for a dollar-prioritizing pairing.

Work in progress on a revised rule-selection method (see
`methods/design_selection_layers_v3.md`): admission by false-discovery-rate
control instead of a fixed confidence cutoff, grouping of near-duplicate
rules into families with labeled substitutes, and shrinkage-based precision
estimates. Nothing ships until it passes validation on held-out years;
current scripts and lists are unaffected.

## [2.1.0] - 2026-07-14

### Added
- `state_delivery_lists/`: ready-built, ranked rule lists per state (5% and
  10% review budgets), with a README defining every column. This folder is
  the recommended starting point for states.
- Rule provenance columns in newly built delivery lists: which engine(s) and
  which mining pass(es) produced each rule, plus per-state flag counts
  (`pool`, `engines`, `mined_frames`, `n_flagged_state`, `n_new_at_rank`).
- `INCL_build_blended_delivery_list_v2.R` promoted to a top-level script:
  it is self-contained (mines its own rule pools) and is the recommended
  v2 entry point.

### Changed
- Repository layout: v1 output folders moved to `archive/`
  (`inclusion_rules_by_hh_size`, `exclusion_rules`,
  `inclusion_rules_combined_hh_sizes`, `code_for_single_model_combined_HH_sizes`,
  `state_rules_v2`); two v1-era study folders moved into `methods/`
  (`compare_models_by_HHsize_vs_pooled`, `parameter_tuning`). File contents
  are unchanged; only locations moved, and all in-repo references were
  updated.
- `state_delivery_lists/` currently contains two column layouts (10 states
  on the newer provenance schema, 9 on the original 8-column schema); the
  folder README documents both. A single-schema rebuild will follow the
  selection-method validation.

### Deprecated
- Per-state threshold tuning (`state_threshold_gridsearch_v2.R`) as a default
  workflow: an 18-state test on a future year showed it does not beat
  deploying the national ranking as-is for the median state. The script
  remains available; treat tuning as a fallback and validate on your own
  held-out year.

## [2.0.0] - 2026-07-06

### Added
- The v2 rule-mining pipeline: `rule_mining_helpers.R` (shared five-stage
  machinery), `INCL_find_inclusion_rules_by_hh_size_v2.R`,
  `EXCL_find_exclusion_rules_by_hh_size_v2.R`, regression test, and the
  validation studies under `methods/` with results in
  `methods/modeling_findings.md`.
- Selection on the Wilson lower confidence bound of training precision,
  which fixed the overstatement in raw-precision shortlists (a nominal
  "20% precision" list had delivered ~10% out of sample).

### Changed
- v1 remains fully intact and documented; nothing v1 was removed or renamed
  in this release. New projects should start with v2.

## [1.x] - 2026-03 through 2026-06

The original RuleFit/{pre}-based pipeline (initial commit 2026-03-16),
preserved as documented in the README's legacy section. Changes in this
period predate this changelog and are visible in the git history.
