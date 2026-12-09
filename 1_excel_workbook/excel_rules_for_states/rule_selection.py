"""Build-time transform of a state's delivery list into the workbook's
effective rule list (decision 2026-08-18). The tracked delivery CSVs in
archive/state_delivery_lists/ are untouched; this reshapes what the WORKBOOK ships:

  1. DROP every rule that conditions on count_divisible_by_100. It is the one
     input column a state cannot derive from the paste-in contract's totals
     (it counts round-$100 amounts across 28 underlying QC fields), so
     carrying such rules forces a custom precompute on every state. 563 of
     14,538 blended rows (3.9%) used it as of 2026-08-18.
  2. STRIP bbce_state_i conjuncts that are trivially true for this state's
     own rows: a state's list already applies only to that state, so "rule
     applies to BBCE states" carries no information there. A rule whose
     bbce_state_i conjunct is satisfied by NO row of the state frame can
     never fire and is dropped; a mixed (state-year flip) case keeps the
     conjunct and warns (zero flips observed FY2022-24, findings ledger).
  2a. DROP rules whose narrowest two-sided dollar interval has relative
     width under 5% (2026-08-21): the fragile tail of findings section 40
     (excess held-out decay, 8-36% reach collapse on two eras); the
     49-state re-walk shipped the floor as removal-invariant hygiene
     (median paired change +0.0000, zero states harmed).
  2a''. DROP rules with a two-sided dollar interval sitting entirely at or
     below $5 (2026-08-24): the crumbs-not-income region, an artifact
     signature under investigation; dropped pending the pipeline fix.
  2a'. DROP rules whose two-sided interval on rawben_rel_max or
     unc_rawben_rel_max spans less than 0.10 absolute (2026-08-24; a span
     of exactly 0.10 passes) unless the interval contains 1.0, the
     at/over-maximum boundary. The relative floor in 2a cannot see these:
     near 1.0 a 0.01-wide ratio slice still has ~1% relative width.
  2b. DROP rules whose medical_deductions threshold falls in the state's SMD
     dead zone [min FY2022-24 SMD, max SMD in the table] (2026-08-21): a
     threshold between the training-era standard medical deduction and the
     current one silently changes meaning when the SMD level moves. Zone
     from additional_data/standard_medical_deductions.csv; appending new
     year rows widens it automatically (the table currently ends at 2024).
  3. REFILL the review budget: the drops above free capacity, so buffer
     rules are promoted in delivery-rank order (transformed the same way)
     while the union workload on the state frame stays at or below the
     ORIGINAL core list's union workload. Stop before overshoot; the walk
     never looks at outcomes, matching the delivery builder's fill.
  4. SORT the final list descending by error dollars caught on the state
     frame at delivered thresholds (the Step 3 tab's static order).

  0. PINNED rules (role = "pinned" in the CSV; opt-in, 2026-10-07): a rule a
     state validated on its own data, placed at the top by hand. Pinned
     rules pass the same gates (the build stops if one would be dropped)
     and take capacity first: the core rules then enter in delivery-rank
     order only while the union stays within the ORIGINAL core list's
     workload (a rule that would overshoot is skipped, the walk continues),
     so the review budget holds. Core rules that no longer fit stay in the
     workbook with Include? = FALSE. Pinned rules always sort first, in
     their CSV rank order. No standard delivery list carries the role, so
     standard builds are unchanged.

Rule ids ("num") stay the delivery-CSV rank, so an id refers to the same
rule across workbook releases regardless of the sort. The result is also
written to .build/effective_rules_<ABBR>.csv in the delivery-CSV schema
(with rule text regenerated after stripping) — crosscheck_rules consumes
that file, not the raw delivery CSV.
"""
import os
import re

import numpy as np
import pandas as pd

COND_PAT = re.compile(r'([A-Za-z_][A-Za-z0-9_]*)\s*(>=|<=|>|<|==)\s*(-?[0-9.]+)')
NSLOTS = 4                        # condition slots in the workbook's engines
DROP_VARS = {'count_divisible_by_100'}
STRIP_VAR = 'bbce_state_i'
VOTE_NUM0 = 1000                  # vote-only rules are numbered 1001-1300
# the benefit check (element 520, Eric 2026-11-09): one rule per household-size
# group, numbered 2001-2003, in every workbook with Include? = TRUE. Its
# feature is blank on the shipped sample (make_input_workbook.SAMPLE_PREFIX),
# so on the frame the rule flags nothing; Step 3's rule text quotes
# benefit_check_national.csv.
CHECK_VAR = 'benefit_calc_off'
CHECK_NUM0 = 2000
CHECK_HH = ('1', '2-3', '4+')


def is_check(rule):
    return any(c['var'] == CHECK_VAR for c in rule['conds'])

# Narrow-interval width floor (shipped 2026-08-21 after clearing its
# pre-registered bar: research/methods/width_floor_rewalk/, median paired change
# +0.0000 at both budgets for both metrics, zero of 49 states harmed,
# unfiltered arm reproduced the committed benchmark 98/98 cells). Rules
# whose narrowest two-sided DOLLAR interval has relative width below the
# floor are the fragile tail measured in findings section 40 (excess
# held-out decay at matched support; 8-36% reach collapse on two eras);
# buffer refill replaces them at unchanged capacity. Ratio-boundary
# intervals (e.g. unc_rawben_rel_max) are exempt by construction: the
# width test covers dollar-denominated variables only.
WIDTH_FLOOR = 0.05
DOLLAR_VARS = {'medical_deductions', 'utilities', 'earned_by_hh_size',
               'unearned_by_hh_size', 'gross_by_hh_size',
               'shelter_expenses_by_hh_size', 'total_deductions_by_hh_size'}


# Low-dollar band drop (2026-08-24): a two-sided interval on a dollar
# variable that sits entirely at or below $5 (e.g. earned_by_hh_size in
# (0.0556, 1.27]) selects the "recorded amount is crumbs, not income"
# region — a reconstruction/proration artifact signature under
# investigation, not a risk signal. Dropped pending the pipeline fix;
# one-sided conditions (e.g. medical_deductions < 3) are untouched.
LOW_DOLLAR_CAP = 5.0


def low_dollar_band(conds, cap=LOW_DOLLAR_CAP):
    """True when a two-sided dollar interval has its upper bound <= cap."""
    for v in DOLLAR_VARS:
        lo = [c['thr'] for c in conds if c['var'] == v and c['op'] in ('>', '>=')]
        hi = [c['thr'] for c in conds if c['var'] == v and c['op'] in ('<', '<=')]
        if lo and hi and min(hi) > max(lo) and min(hi) <= cap:
            return True
    return False


# Absolute span floor on the two benefit-ratio variables (2026-08-24):
# a two-sided interval on rawben_rel_max or unc_rawben_rel_max must span
# at least 0.10 (a span of exactly 0.10 passes; _SPAN_EPS absorbs float
# error in stored thresholds) unless the interval contains 1.0 — the
# at/over-maximum boundary, whose straddling intervals capture the
# at-max cluster and stay exempt. Containment is op-aware: a strict
# "> 1.0" lower bound excludes the point and gets no exemption. The
# relative width floor above cannot see these: near 1.0 a 0.01-wide
# ratio slice still has ~1% relative width against min(hi) ~ 1.
RATIO_VARS = {'rawben_rel_max', 'unc_rawben_rel_max'}
RATIO_SPAN_FLOOR = 0.10
_SPAN_EPS = 1e-9


def _holds_at(x, c):
    if c['op'] == '>':  return x > c['thr']
    if c['op'] == '>=': return x >= c['thr']
    if c['op'] == '<':  return x < c['thr']
    return x <= c['thr']


def ratio_span_too_small(conds, floor=RATIO_SPAN_FLOOR):
    """True when a two-sided interval on a benefit-ratio variable spans
    less than `floor` (absolute) and does not contain 1.0."""
    for v in RATIO_VARS:
        vc = [c for c in conds if c['var'] == v]
        lo = [c['thr'] for c in vc if c['op'] in ('>', '>=')]
        hi = [c['thr'] for c in vc if c['op'] in ('<', '<=')]
        if lo and hi and min(hi) > max(lo):
            if all(_holds_at(1.0, c) for c in vc):
                continue
            if (min(hi) - max(lo)) < floor - _SPAN_EPS:
                return True
    return False


def narrow_interval(conds, floor=WIDTH_FLOOR):
    """True when the narrowest two-sided dollar interval in `conds` has
    relative width (hi - lo) / hi below the floor (section-40 definition:
    binding bounds are max(lo) and min(hi))."""
    for v in DOLLAR_VARS:
        lo = [c['thr'] for c in conds if c['var'] == v and c['op'] in ('>', '>=')]
        hi = [c['thr'] for c in conds if c['var'] == v and c['op'] in ('<', '<=')]
        if lo and hi and min(hi) > 0 and min(hi) > max(lo):
            if (min(hi) - max(lo)) / min(hi) < floor:
                return True
    return False


def cond_mask(df, conds):
    """Row mask for a condition list; NaN never satisfies a condition."""
    m = np.ones(len(df), bool)
    for c in conds:
        assert c['op'] in ('>=', '>', '<=', '<'), c
        xv = df[c['var']].values.astype(float)
        if   c['op'] == '>=': cm = xv >= c['thr']
        elif c['op'] == '>':  cm = xv > c['thr']
        elif c['op'] == '<=': cm = xv <= c['thr']
        else:                 cm = xv < c['thr']
        m &= np.where(np.isnan(xv), False, cm)
    return m


def rule_mask(df, rule):
    return (df['hh_group'] == rule['hh']).values & cond_mask(df, rule['conds'])


def rule_text(conds):
    return ' & '.join(f"{c['var']} {c['op']} {c['thr']:g}" for c in conds)


def _parse_rows(csv_path, char_keys):
    """Every row of the delivery CSV (all roles), rank order, conds parsed."""
    rdf = pd.read_csv(csv_path).sort_values('rank').reset_index(drop=True)
    out = []
    for _, rr in rdf.iterrows():
        conds = [{'var': v, 'op': op, 'thr': float(t)}
                 for v, op, t in COND_PAT.findall(rr['rule'])]
        assert 1 <= len(conds) <= NSLOTS, rr['rule']
        out.append({'num': int(rr['rank']), 'hh': str(rr['hh']), 'conds': conds,
                    'role': str(rr['role']),
                    'prec_train': float(rr['precision_train']),
                    'prec_lcb': float(rr['precision_train_lcb']),
                    'engine': rr['engines'], 'frame': rr['mined_frames'],
                    'char': {k: rr.get(k) for k in char_keys},
                    '_row': rr})
    return out


def smd_dead_zone(state_name, repo):
    """[lo, hi] for the state's standard-medical-deduction dead zone, or None.

    A medical_deductions threshold between the training-era SMD and the
    current SMD silently changes meaning when the SMD level moves (2026-08-21
    decision; e.g. Vermont: a threshold that separated SMD cases at 116 from
    higher actuals includes every SMD case once the SMD is 156). lo = the
    minimum of the state's FY2022-2024 SMD values (the training era); hi =
    the maximum over ALL year columns present in
    additional_data/standard_medical_deductions.csv, so appending 2025/2026
    rows widens the zone with no code change. NB the table currently ends at
    2024, so the zone is the training-era range until those rows land."""
    import os
    path = os.path.join(repo, 'additional_data',
                        'standard_medical_deductions.csv')
    if not (state_name and os.path.isfile(path)):
        return None
    smd = pd.read_csv(path)
    row = smd[smd['state_name'] == state_name]
    if not len(row):
        return None
    train_cols = [c for c in ('2022', '2023', '2024') if c in smd.columns]
    all_cols = [c for c in smd.columns if c.strip().isdigit()]
    train = pd.to_numeric(row.iloc[0][train_cols], errors='coerce').dropna()
    allv = pd.to_numeric(row.iloc[0][all_cols], errors='coerce').dropna()
    if not len(train) or not len(allv):
        return None
    lo, hi = float(train.min()), float(allv.max())
    # no zone when the state has no SMD program (value 0: a "> 0" threshold
    # means "any medical deduction" and is not SMD-dependent), or when the
    # SMD never moved (zero-width zone: nothing can drift)
    if lo <= 0 or hi <= lo:
        return None
    return lo, hi


def _transform(rules, df, log, med_zone=None):
    """Steps 1-2 on one role's rules: div-100 drop + bbce strip/drop, plus
    the SMD dead-zone drop when a zone is known for this state."""
    out, n_div, n_strip, n_never = [], 0, 0, 0
    n_smd = n_narrow = n_ratio = n_lowd = 0
    for r in rules:
        if any(c['var'] in DROP_VARS for c in r['conds']):
            n_div += 1
            continue
        if narrow_interval(r['conds']):
            n_narrow += 1
            continue
        if ratio_span_too_small(r['conds']):
            n_ratio += 1
            continue
        if low_dollar_band(r['conds']):
            n_lowd += 1
            continue
        if med_zone and any(
                c['var'] == 'medical_deductions'
                and med_zone[0] <= c['thr'] <= med_zone[1]
                for c in r['conds']):
            n_smd += 1
            continue
        bb = [c for c in r['conds'] if c['var'] == STRIP_VAR]
        if bb:
            sat = cond_mask(df, bb)
            other = [c for c in r['conds'] if c['var'] != STRIP_VAR]
            if sat.all():
                if not other:
                    # a bare "applies to this state" rule would flag everything
                    n_never += 1
                    continue
                r = dict(r, conds=other)
                n_strip += 1
            elif not sat.any():
                n_never += 1
                continue
            else:
                log(f'  warn: rule {r["num"]} keeps its {STRIP_VAR} conjunct '
                    f'(mixed within the state frame: {int(sat.sum())}/{len(sat)} rows)')
        out.append(r)
    return out, n_div, n_strip, n_never, n_smd, n_narrow, n_ratio, n_lowd


def effective_rules(csv_path, df, char_keys, out_csv=None, log=print,
                    state_name=None, repo=None):
    """The workbook's rule list: transformed core + promoted buffer, sorted by
    error dollars caught on the state frame. See the module docstring."""
    rows = _parse_rows(csv_path, char_keys)
    pinned = [r for r in rows if r['role'] == 'pinned']
    core   = [r for r in rows if r['role'] == 'core']
    buffer = [r for r in rows if r['role'] not in ('core', 'pinned')]

    # capacity target: what the delivered core list flags on this frame
    orig_union = np.zeros(len(df), bool)
    for r in core:
        orig_union |= rule_mask(df, r)
    target = int(orig_union.sum())

    med_zone = smd_dead_zone(state_name, repo) if repo else None
    if med_zone:
        log(f'SMD dead zone for {state_name}: '
            f'[{med_zone[0]:g}, {med_zone[1]:g}]')

    kept, n_div_c, n_strip_c, n_never_c, n_smd_c, n_nar_c, n_rat_c, n_lowd_c = _transform(
        core, df, log, med_zone)
    promotable, n_div_b, n_strip_b, n_never_b, n_smd_b, n_nar_b, n_rat_b, n_lowd_b = _transform(
        buffer, df, log, med_zone)
    log(f'core: {len(core)} -> {len(kept)} '
        f'(dropped {n_div_c} count_divisible_by_100, {n_never_c} never-firing, '
        f'{n_smd_c} in the SMD dead zone, {n_nar_c} narrow dollar intervals '
        f'(< {WIDTH_FLOOR:.0%} rel width), {n_rat_c} thin benefit-ratio intervals '
        f'(span < {RATIO_SPAN_FLOOR} off 1.0), {n_lowd_c} low-dollar bands '
        f'(<= ${LOW_DOLLAR_CAP:.0f}); stripped {STRIP_VAR} from {n_strip_c})')

    displaced = []
    if pinned:
        kept_p = _transform(pinned, df, log, med_zone)[0]
        if len(kept_p) != len(pinned):
            raise SystemExit('a pinned rule fails the delivery gates; fix it in the CSV')
        u = np.zeros(len(df), bool)
        for r in kept_p:
            u |= rule_mask(df, r)
        n_pin = int(u.sum())
        fit = []
        for r in kept:                      # transformed core, delivery-rank order
            cand = u | rule_mask(df, r)
            if int(cand.sum()) <= target:
                u = cand
                fit.append(r)
            else:
                displaced.append(dict(r, ship=False))
        kept = [dict(r, pinned=True) for r in kept_p] + fit
        log(f'pinned: {len(kept_p)} rule(s) placed first (ids '
            f'{", ".join(str(r["num"]) for r in kept_p)}) flagging {n_pin} of target {target}; '
            f'core rules within the original workload {len(fit)}, moved to Include? = FALSE {len(displaced)}')

    union = np.zeros(len(df), bool)
    for r in kept:
        union |= rule_mask(df, r)
    promoted = 0
    for r in promotable:
        cand = union | rule_mask(df, r)
        if int(cand.sum()) > target:
            break                          # stop before overshoot
        union = cand
        kept.append(dict(r, promoted=True))
        promoted += 1
    log(f'buffer promoted: {promoted} of {len(promotable)} '
        f'(union {int(union.sum())} of target {target} flagged rows, '
        f'{int(union.sum())/max(len(df),1):.1%} of the frame)')
    kept += displaced                      # pinned builds only: Include? = FALSE

    # measurement tier (2026-08-27, share_back_transfer_plan.md): rules
    # appended for the Step 6 read-out only. They ship Include? = FALSE and
    # are appended AFTER the capacity walk above, so the deployed
    # core+promoted set is byte-identical with or without them. Same
    # transform gates apply; duplicates of deployed rules are skipped.
    mcsv = os.environ.get('SNAP_MEASURE_CSV')
    if mcsv and os.path.isfile(mcsv):
        mrows = _parse_rows(mcsv, char_keys)
        mkept = _transform(mrows, df, log, med_zone)[0]
        seen = {(r['hh'], rule_text(r['conds'])) for r in kept}
        added = 0
        for r in mkept:
            key = (r['hh'], rule_text(r['conds']))
            if key in seen:
                continue
            r['ship'] = False
            kept.append(r)
            seen.add(key)
            added += 1
        log(f'measurement tier: {added} of {len(mrows)} appended from '
            f'{os.path.basename(mcsv)} (Include? = FALSE, zero deployed '
            'capacity)')

    # national vote rules (2026-10-29, research/methods/vote_scoring/deploy_table.R and
    # export_vote_rules.R): the representative rules of the shipped vote
    # score. They ship Include? = FALSE and Vote? = TRUE and are appended
    # after the capacity walk, like the measurement tier. No quality gates:
    # the vote table was fitted on these rules as mined. Only the
    # state-constant bbce conjunct is resolved: stripped where it always
    # holds; where it never holds the rule cannot vote here and is left out.
    # A vote rule that duplicates a list rule marks that rule Vote? = TRUE.
    vcsv = os.environ.get('SNAP_VOTE_RULES_CSV')
    if vcsv and os.path.isfile(vcsv):
        vrows = _parse_rows(vcsv, char_keys)
        gid = {int(k): str(g) for k, g in zip(pd.read_csv(vcsv)['rank'], pd.read_csv(vcsv)['group'])}
        seen = {(r['hh'], rule_text(r['conds'])): r for r in kept}
        added = merged = never = 0
        for r in vrows:
            bb = [c for c in r['conds'] if c['var'] == STRIP_VAR]
            other = [c for c in r['conds'] if c['var'] != STRIP_VAR]
            if bb:
                sat = cond_mask(df, bb)
                if not sat.any():
                    never += 1
                    continue
                if sat.all() and other:
                    r = dict(r, conds=other)
            key = (r['hh'], rule_text(r['conds']))
            g = gid[r['num']]
            if key in seen:
                seen[key]['vote'] = True
                seen[key]['group'] = g
                merged += 1
                continue
            r = dict(r, ship=False, vote=True, vote_only=True, group=g, num=VOTE_NUM0 + r['num'])
            kept.append(r)
            seen[key] = r
            added += 1
        log(f'vote rules: {added} appended, {merged} already on the list, {never} never '
            f'applicable here, of {len(vrows)} in {os.path.basename(vcsv)} (Include? = FALSE, Vote? = TRUE)')

    # the benefit check, appended after the capacity walk like the tiers
    # above, so the delivered list's own rules are unchanged by it
    cols = rows[0]['_row'].index
    for k, hh in enumerate(CHECK_HH, 1):
        conds = [{'var': CHECK_VAR, 'op': '>=', 'thr': 1.0}]
        own = {'rank': CHECK_NUM0 + k, 'role': 'check', 'rule': rule_text(conds), 'hh': hh}
        rec = pd.Series({c: own.get(c, np.nan) for c in cols}, dtype=object)
        kept.append({'num': CHECK_NUM0 + k, 'hh': hh, 'conds': conds, 'role': 'check',
                     'prec_train': np.nan, 'prec_lcb': np.nan, 'engine': '', 'frame': '',
                     'char': {}, '_row': rec, 'ship': True, 'check': True})
    log(f'benefit check: {len(CHECK_HH)} rules appended ({CHECK_VAR} >= 1, Include? = TRUE)')

    # dollars caught on the frame at delivered thresholds -> Step 3 sort order
    is_err = (pd.to_numeric(df['over_threshold'], errors='coerce')
              .fillna(0).values == 1) if 'over_threshold' in df else \
             (pd.to_numeric(df['is_error'], errors='coerce').fillna(0).values == 1)
    ed = np.where(is_err,
                  pd.to_numeric(df['total_error_amount'], errors='coerce')
                  .fillna(0).abs().values, 0.0)
    for r in kept:
        r['dollars_frame'] = 0.0 if r.get('check') else float(ed[rule_mask(df, r)].sum())
    # pinned rules first in their CSV order (2026-10-07); then deployed rules
    # (Include? = TRUE) by dollars caught; then the benefit check, after the
    # rules it does not resemble (Eric, 2026-11-10: confusing at the top);
    # then measurement-only rules, then vote-only rules, each by dollars
    # caught (2026-09-17; 2026-10-29)
    kept.sort(key=lambda r: (0, r['num'], 0, 0.0) if r.get('pinned') else
              (1, 0, 1, float(r['num'])) if r.get('check') else
              (1, int(not bool(r.get('ship', True))), int(bool(r.get('vote_only'))), -r['dollars_frame']))

    for r in kept:
        assert not any(c['var'] in DROP_VARS for c in r['conds'])

    if out_csv:
        recs = []
        for r in kept:
            rec = r['_row'].copy()
            rec['rule'] = rule_text(r['conds'])
            rec['ship'] = bool(r.get('ship', True))
            if vcsv:
                rec['vote'] = bool(r.get('vote', False))
                rec['group'] = r.get('group', '')
            recs.append(rec)
        pd.DataFrame(recs).to_csv(out_csv, index=False)
        log(f'effective list written: {out_csv} ({len(recs)} rules)')
    for r in kept:
        r.pop('_row', None)
    return kept


if __name__ == '__main__':
    # self-check: run the transform for a couple of states against their
    # cached frames (no workbook build). Usage: python rule_selection.py WA VA
    import os
    import sys
    import states as STATE_REGISTRY
    PKG = os.path.dirname(os.path.abspath(__file__))
    for abbr in (sys.argv[1:] or ['WA']):
        cfg = STATE_REGISTRY.get(abbr)
        frame = os.path.join(PKG, '.frames', f'{abbr.lower()}_frame.csv')
        if not os.path.isfile(frame):
            print(f'{abbr}: no cached frame at {frame}; build it first')
            continue
        df = pd.read_csv(frame)
        df['over_threshold'] = pd.to_numeric(df['is_error'], errors='coerce') \
            .fillna(0).astype(int)
        csv = os.path.join(os.path.dirname(PKG), '..', cfg['delivery_csv'])
        if not os.path.isfile(csv):
            csv = os.path.join(os.path.dirname(os.path.dirname(PKG)),
                               'state_delivery_lists',
                               os.path.basename(cfg['delivery_csv']))
        print(f'== {abbr} ==')
        repo = os.path.dirname(os.path.dirname(PKG))
        rules = effective_rules(csv, df, char_keys=[],
                                state_name=cfg['name'], repo=repo)
        assert all(STRIP_VAR not in rule_text(r['conds'])
                   or not cond_mask(df, [c for c in r['conds']
                                         if c['var'] == STRIP_VAR]).all()
                   for r in rules)
        print(f'{abbr}: {len(rules)} effective rules; '
              f'top dollars {rules[0]["dollars_frame"]:.0f}')
