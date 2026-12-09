# Known constraints for the pipeline files

Operational rules derived from measured findings. Each line carries its source:
`§N` is a section of `research/methods/modeling_findings.md` (and its detailed
companion); other sources are named. The findings docs own the evidence; this
file is the distillate that must be in front of anyone editing these files.
A hook in `.claude/settings.json` injects the matching section whenever one of
these files is edited in Claude Code; the header of each protected file points
here. Update this file through the `log-finding` skill when a new finding adds
or changes a constraint.

## rule_mining_helpers.R {#rule-mining-helpers}

- Never rank or shortlist rules on raw training precision or on holdout
  performance. Ordering is the one-sided 99% Wilson LCB of train precision
  (`wilson_lcb()`, `LCB_Z = 2.326`), settled on two eras (§1, §20, §22).
- Admission is Benjamini-Hochberg at FDR 10% vs the stratum base rate AND
  n >= 30 flagged training cases. The two guards do different jobs; neither
  replaces the other, and floorless admission is refuted (§19, §26).
- The BH call is ONE joint pass across all of a frame's candidate rules,
  with each rule's stratum base rate inside its p-value. Running BH per
  stratum is a different multiplicity correction and admits a different
  set (smoke: 393 vs 436 rules on one state's any-error frame); it was
  caught in review before the state re-mine (§37).
- Dedup deliberately keeps overlapping rules of different structure (states
  want substitutes). Never re-prune a pooled rule set with a joint lasso
  (.claude/CLAUDE.md, design decision).
- `flags_for_rules()` OOMs this 29 GB host on national-scale pools. Heavy
  callers must go through `reduce_flags_for_rules()`, the chunked reducer
  (RESUME.md, 2026-07-22 builder fix).
- After ANY change to this file, run
  `Rscript research/methods/test_rule_mining_helpers.R` and get 29 of 29 PASS
  (27 through 2026-08-12; +2 on 2026-08-13 covering per-element threshold
  formatting and binary-indicator normalization).

## INCL_find_inclusion_rules_by_hh_size_v2.R {#incl-finder}

- Strata are coarse household size 1 / 2-3 / 4+ from `cert_HH_size_FS_n`;
  finer splits add compute, not signal (§11). elderly/disabled is a feature,
  not a stratum (§8).
- `second_element_i` must never enter the feature set; state reporting of it
  is inconsistent (.claude/CLAUDE.md, 2026-07-07 frame rebuild).
- Verify every name in the `features` vector against the frame's columns
  before mining: `prep_features()` drops unknown names silently. The
  vector's three `raw*_by_hh_size` names never existed in the frame, so
  every v2 mine has used 16 features, not the listed 19 (§35).
- Vocabulary results (2026-08-09, one era, EXPLORATORY): replacing the
  per-size representation with FROZEN train-year percentiles (cutoffs fit
  on FY2022-23 only, applied unchanged to FY2024; defined in §35) cost a
  moderate, sign-consistent amount (mean negative in every seed, both
  budgets, ten evaluation states); `shelter_expenses_p` added nothing.
  The pooled-years within-state percentile construction (shared/features.R,
  the as-built `_p` columns) was NOT what those arms tested; §37 tested
  it 2026-08-11 (EXPLORATORY, 48 states, single seed): precision a wash
  at 5%, and of 495 deployed `_p` conditions only 2 are high-tail - the
  miner does not use the construction as an outlier detector. The
  per-size vocabulary (16 + gross/earned/unearned per size) is the
  v2.5.0 re-mine candidate, a regen-time decision (§35-§37; made in v2.5.0, §39).
- This script calls the flag evaluator 3x per frame x 5 frames x 3 strata.
  Before any heavy regeneration it must use the chunked reducer or it OOMs
  (RESUME.md A1-F1 caveat).
- The delivery vocabulary is the any-error frame; typed frames are mined for
  research completeness, not delivery (§17).
- Mines checkpoint to `.rds`; honor `RESUME_FROM_CHECKPOINT` rather than
  re-mining from scratch.

## EXCL_find_exclusion_rules_by_hh_size_v2.R {#excl-finder}

- Exclusion settings: 95% Wilson LCB on the clean rate, support floor 25,
  and an excluded pocket may carry at most 1/5 of its stratum's base error
  rate (§23).
- Validation depth is a single holdout year (2023). Do not describe or treat
  the exclusion list as validated like the inclusion deliverable (§23).
- Same OOM constraint as the inclusion finder: chunked reducer before any
  heavy regeneration (RESUME.md A1-F1 caveat).

## INCL_build_blended_delivery_list_v2.R {#delivery-builder}

- The deliverable is the blended frozen list: state and national rules on one
  99%-LCB scale, core filled to the review budget, buffer to 3x depth, walked
  in rank order outcome-free (§15, §16).
- Window pruning must keep the slack-zero check. Never cap the pool at a
  fixed rank as policy: the median state's core alone reaches rank 969 at the
  10% budget (§27).
- The national pool must be scored through `reduce_flags_for_rules()`
  (RESUME.md, 2026-07-22; the unpatched path OOM'd this host).
- `archive/state_delivery_lists/` is a public, user-consumed artifact. Any schema,
  filename, or content change is a MINOR version bump and a project-lead decision;
  present it, do not push it (VERSIONING.md; .claude/CLAUDE.md).
- Every delivery build must keep the reconstruction-artifact gates on until
  the residual mismatch rows are gone (571 rows at error rate 0.750 as of
  the 2026-08-13 frame): tag at >= 0.25 mm-share of flags or errors, drop
  tagged rules from each pool before blend dedup, head gates (no tagged
  rule in a top 10, at most one in a top 40) on the national pool and blend
  heads, and the removal-invariance re-walk. The mm_ audit columns stay on
  the lists (§38).

## 1_data_munging_and_raw_variable_reconstruction_for_using_public_qc_data.R {#munging}

- `reg_model_data.rds` is saved by this script and only this script. Never
  hand-build or hand-save the frame; one code path writes it (§10;
  .claude/CLAUDE.md).
- FY2020 and FY2021 stay excluded (decision, not measurement), and the
  benefit-reconciliation filter stays on; the exclusions are validity guards,
  additive-only on the six kept years (§24).
- AMOUNT1-9 are not always reported: about half of element slots are $0
  (varying by state), and many multi-element cases repeat AMTERR in every slot.
- E_FINDG and NATURE sometimes disagree on direction (~7% of cases). Step 7
  blocks a move only when neither supports it, so QC's benefit result breaks
  the tie (+130 recreated cases). For ELEMENT2-9 of multi-element cases whose
  AMOUNTs do not add up, NATURE decides: E_FINDG there is usually copied.
- Multi-element error cases are KEPT; deduction-field NAs are zero-filled
  (`ded_fields_imputed`), not dropped (§10).
- Paths resolve through `here()`; no hardcoded machine paths
  (RESUME.md, 2026-07-27 merge).
- The 2026-08-12/13 reconstruction repairs are load-bearing: the
  earned-income deduction floors like the recorded field, the two removed
  shelter floors stay removed, child-support fields are standardized before
  use, and Illinois's standard-deduction offset comes from the `IL_OFFSET`
  column of `additional_data/standard_deductions.csv`. Reintroducing any of
  them re-opens the mismatch families (4,011 rows pre-fix vs 571 post; §38).
- The CPI step (`cpi_inflate_vars <- TRUE`, dollar amounts in
  `modeling_target_year` prices keyed on fiscal year) stays on. Measured
  against the same code with it off: no cost one year ahead, +7% list
  precision and +14-16% error dollars caught three years ahead (§41).
  Building with `cpi_inflate_vars <- FALSE` is how the clean comparison
  frame was made (a copy of this script with outputs redirected, so the
  live frame is never overwritten); never flip it in the tracked script.
- `cat_elig` is a valid frame column but must NOT be a mining feature: the
  FY2024 file recoded it, so rules on it read the data era. The mining
  feature is `bbce_state_i`, computed here as the state-year share of
  `cat_elig >= 1` reaching 0.5 (§39).
- `utilities_sua` (the SUA tier) is defined ONCE, in `shared/features.R`
  (`add_sua_tier`: the review year's `max_sua` anchor from
  `additional_data/state_sua.csv` and a $10 tolerance), and written into
  the frame by this script. Changing the anchor table or the tolerance
  there is the intended revision path, and every change must be followed
  by: a frame rebuild; updating the Excel mirror in
  `make_input_workbook.py` (`mirror_features`, the `_c_tier` formula,
  `SUA_TOLERANCE` and the FederalTables max-SUA block) so the workbook
  validation gate passes; re-mining or re-walking the delivery lists,
  since rules on the tier change meaning; and re-running the era-1
  readouts before any era-2 launch. `frame_tier_equivalence.R` tests the
  retired v1 study definition and is not a gate. Never recompute the tier
  downstream: the study-local copies were removed at promotion so the
  definition cannot drift.
- **`reg_model_data.rds` is the source of truth; the CSV export is lossy**
  (15 significant digits, does not round-trip; ruling of 2026-08-06).
  Threshold comparisons against `reg_model_data.csv` flipped rule flags on
  cases sitting 1-2 ULP from a rule literal, and pandas' default float
  parser lands 1 ULP low on many 17-digit decimals. Any consumer comparing
  thresholds must read the rds, or parse the CSV with
  `float_precision="round_trip"`, or take a `%.17g` export.

## research/methods/add_refill_metrics_v2.R {#refill-metrics}

- The stratum comes from `cert_HH_size_FS_n` via `hh_group_of` (<=1, <=3,
  else 4+). Using `HH_size_n` is wrong (handoff 2026-08-04; Michigan
  reproduction).
- Rule strings evaluate with NA comparisons as FALSE, matching the R flag
  evaluator.
- The refill walk is core then buffer in rank order, capacity
  `floor(budget * n_rows)`. Assert results against
  `research/methods/anyerror_blended_holdout_2024/holdout_metrics.json`; Michigan at
  the 10% budget must reproduce 19 rules, 86 cases, 24 errors, precision
  0.2791 (handoff 2026-08-04).

## New study scripts under research/methods/ or shared/runners/ {#new-study}

- Invoke the `principal-data-scientist` skill before writing the script;
  study scripts are written under that framing (routing rule below).
- Read `research/methods/findings_ledger.md` before designing; check the retired and
  hazard rows for every component the study touches.
- The four-item design note goes to the project lead before any run that costs a night:
  the question in one sentence; what varies with exactly one component
  varying; support after the split (rows AND events per unit), computed; what
  the ledger and findings already say, cited.
- A 50/50 split is not required for out-of-fold scoring: K-fold mines on
  (K-1)/K of the data. Halving state pools to 48-140 errors is what
  invalidated the 2026-08-04 cross-fit study (RESUME.md; §30).
- Evaluate at review budgets (5% / 10% of caseload) as well as filter floors
  (§12, §14), and quote any-error precision beside frame-relative (§6).
- Study outputs stay in `research/methods/`: no writes to `archive/state_delivery_lists/`, no
  CHANGELOG entry, no version bump. Promotion is a project-lead decision
  (VERSIONING.md).
- **Mandatory shipping companions** (2026-08-07): the pre-registered
  decision statistic stays the within-state MEDIAN, and every shipping
  readout must carry two companions: the within-state MEAN and the
  HARMED-TAIL count (states whose paired change is worse than -0.05). A
  median win contradicted by both companions does not ship. Origin: the
  0.60-vs-0.50 threshold adjudication (findings 34 addendum), where the
  median lens alone would have shipped a threshold that doubled the harmed
  tail on all six harness-budget readouts.
- **Engineering artifacts are not failure modes** (2026-08-06): a
  pre-stated bar or guard must test the analytical question. Any outcome
  preventable by a design change or an incremental engineering parameter
  that does not overturn the approach under test is a design requirement
  (engineer it away, or assert it by construction), never a judged failure
  mode. A pre-registration that could close a line of work over such an
  artifact is an invalid design.
- Before the run launches, the script and its design note go to a fresh
  senior-statistician review (routing rule below).

## Routing: who writes, who reviews {#routing}

Adopted 2026-08-05. Two treatments, applied to three classes of work: new
study scripts under `research/methods/` or `shared/runners/`, edits to the six protected
pipeline files above, and any script that precedes an overnight run.
Everything else (figure regens, doc tooling, one-off reshapes) runs without
this ceremony.

- **Written under the principal-data-scientist skill.** Invoke it before
  writing; it loads the ledger and the pipeline discipline into the session.
- **Reviewed by a fresh senior-statistician.** Before the run launches (for
  studies) or before the change is committed (for pipeline edits), spawn a
  SEPARATE agent with no shared conversation context. Give it the script or
  diff and the four-item design note, and instruct it to load the
  senior-statistician skill and `research/methods/findings_ledger.md`. It verifies:
  exactly one component varies; support after any split is computed (rows AND
  events per unit); no retired or hazard ledger row is re-opened; results
  will be read at review budgets with any-error metrics beside
  frame-relative. The reviewer is fresh-context on purpose: an author
  reviewing its own script inherits the assumptions that produced the
  mistake. The review verdict (approve, or revise with reasons and ledger
  citations) goes to the project lead with the design note.
