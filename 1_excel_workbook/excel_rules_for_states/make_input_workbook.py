"""
Reconstruction stage: the workbook accepts RAW case fields and computes every
model feature with live formulas, so a state that can run neither Python nor R
can still use it. The input columns carry generic reported-value concept names
in features.R's state_col_map style (HOUSEHOLD_SIZE, EARNED_INCOME, RENT, ...)
that a state maps its own system's fields onto; the Data Dictionary tab
carries the crosswalk to the SNAP QC technical documentation's variables.

Data tab layout (one Excel table, columns bound by name; see workbook_layout):
  [ input contract ]    what a state pastes (workbook_layout.RAW_COLS, on the
                        LEFT): unit counts and indicators, income totals,
                        deductions, shelter costs, and the QC review outcome
                        (ORIGINAL_BENEFIT_AMOUNT, CORRECTED_BENEFIT_AMOUNT,
                        STATUS, ERROR_AMOUNT). The error amount is
                        ERROR_AMOUNT (QC's AMTERR), and the over-threshold flag
                        compares it with the FederalTables error-threshold table. Headers exist
                        from the first build stage; this stage fills the
                        values.
  [ feature columns ]   the model features, in the SAME columns the built
                        workbook put them, now formulas — positional
                        references from the other sheets stay valid
  [ hit columns ]       per-case rule tests, carried over from the LIVE build
  [ helper columns ]    the benefit-recomputation chain, appended here, hidden

Federal parameter tables (standard deduction, max allotment, shelter cap,
minimum allotment and QC error threshold, by fiscal year x household size)
live on a hidden FederalTables sheet; formulas look them up by year and
size. The sheet also carries the state's USDA state-options rows (BBCE and
the other options) as reference; unhide it to inspect or extend.

The demo input block carries the research frame's RECONSTRUCTED
(pre-QC-review) values — the same scale the rules were mined on — so the
workbook's figures match the research pipeline's. A state pasting its own
data supplies its ordinary as-reported fields (internal data carries no QC
corrections, so nothing needs reconstructing there). The built-in validation
prints the per-feature match rate against the frame on every build.

Usage:  python make_input_workbook.py <LIVE_workbook.xlsx> -o <out.xlsx> [--state WA]
Then:   python postprocess_workbook.py <out.xlsx>   (drops the stale calc chain)
"""
from copy import copy
import argparse
import json
import os
import shutil

import numpy as np
import pandas as pd
import openpyxl
from openpyxl.comments import Comment
from openpyxl.styles import Alignment, PatternFill, Font
from openpyxl.utils import get_column_letter as CL
from openpyxl.worksheet.datavalidation import DataValidation

import states as STATE_REGISTRY
from rule_selection import CHECK_VAR
from workbook_layout import VOTE_SHEET, VOTE_RULES_BUILD
from workbook_layout import (DATA_SHEET, BLENDED_SHEET, DICT_SHEET,
                             EXPORT_SHEET, SCREEN_SHEET, FLAGGED_SHEET, PRIORITY_SHEET,
                             SHARE_SHEET, VIEWER_SHEET, RAW_COLS, qref)
from live_formulas import (countifs, make_table, read_delivery_tab,
                           rule_term, selection_refs)

TABLE = 'CaseData'
PKG = os.path.dirname(os.path.abspath(__file__))


def find_repo(start):
    cands = [os.environ['SNAP_REPO']] if os.environ.get('SNAP_REPO') else []
    d = start
    for _ in range(6):
        cands += [d, os.path.join(d, 'snap_qc')]
        d = os.path.dirname(d)
    for c in cands:
        if (os.path.isfile(os.path.join(c, 'additional_data', 'reg_model_data.rds'))
                and os.path.isfile(os.path.join(c, 'shared', 'rule_mining_helpers.R'))):
            return os.path.abspath(c)
    raise SystemExit('cannot find the snap_qc checkout; set SNAP_REPO')


REPO = find_repo(PKG)

# The raw input contract (one row per reviewed case) lives in
# workbook_layout.RAW_COLS, shared with build_workbook_v2, which writes the
# headers into the Data tab's left block; this stage fills the values.


def raw_frame(cfg, frame_csv):
    """The input block for exactly the frame's rows, in the frame's row order.

    The demo carries the research frame's RECONSTRUCTED (pre-QC-review)
    values — the same scale the rules were mined on — so the workbook's
    figures match the research pipeline's (decision 2026-08-16). A state
    pasting its own data supplies its ordinary as-reported fields; internal
    data carries no QC corrections, so no reconstruction is needed there.
    Everything comes from the frame export; the .sav files are not read.
    """
    frame = pd.read_csv(frame_csv, dtype={'hhldno': str, 'stratum': str})
    # dollar inputs in the review year's own dollars (2026-09-28): the frame's
    # raw* amounts are CPI-inflated to the modeling year, so the demo block
    # takes the munging's pre-inflation copies and the workbook formulas
    # repeat the inflation, exactly as a state's pasted data will go through
    need = ['rawearn_nominal', 'rawunearn_nominal', 'rawmedded_nominal',
            'rawdepded_nominal', 'rawcsded_nominal', 'rawrent_nominal',
            'rawutil_nominal', 'rawhomeless_ded_nominal', 'fsnkid', 'fsnelder', 'fsndis',
            'count_abawd', 'cat_elig', 'rawben', 'benefit_amount_FS', 'status']
    missing = [c for c in need if c not in frame.columns]
    assert not missing, (f'frame export lacks reconstructed input fields '
                         f'{missing}; re-export it (make_state.py --refresh)')

    g = lambda c: pd.to_numeric(frame[c], errors='coerce')
    out = pd.DataFrame({
        'CASE_ID': SAMPLE_PREFIX + frame['hhldno'].astype(str).str.strip(),
        'REVIEW_FISCAL_YEAR': g('fiscal_year'),
        'HOUSEHOLD_SIZE': g('hh_size_raw'),
        'NUM_CHILDREN': g('fsnkid'),
        'NUM_ELDERLY': g('fsnelder'),
        'NUM_DISABLED': g('fsndis'),
        'NUM_ABAWD': g('count_abawd'),
        'MARRIED_FLAG': g('married').fillna(0).astype(int),
        'EXPEDITED': g('expedited_i'),
        'CATEGORICALLY_ELIGIBLE': (g('cat_elig') >= 1).fillna(False).astype(int),
        'HOMELESS_FLAG': g('homeless'),
        'MONTHS_SINCE_CERT': g('months_since_cert_n'),
        'EARNED_INCOME': g('rawearn_nominal'),
        'UNEARNED_INCOME': g('rawunearn_nominal'),
        'MEDICAL_DEDUCTION': g('rawmedded_nominal'),
        'DEPENDENT_CARE_DEDUCTION': g('rawdepded_nominal'),
        # the frame's standardized child-support amount: features.R reads the
        # pasted expenses as the deduction input (state_col_map, 2026-08-27),
        # and on QC data the expense and deduction fields agree in most cases
        # — see the dictionary entry
        'CHILD_SUPPORT_EXPENSES': g('rawcsded_nominal'),
        'HOMELESS_DEDUCTION': g('rawhomeless_ded_nominal'),
        'RENT': g('rawrent_nominal'),
        'UTILITY_COSTS': g('rawutil_nominal'),
        # QC outcome: the benefit as issued (QC manual RAWBEN — the reported
        # value, exactly what a state's own system holds), the QC-corrected
        # benefit (FSBEN) and QC's error amount (AMTERR). Since Ben's
        # 2026-11-09 munging the frame's total_error_amount IS AMTERR and
        # over_threshold is AMTERR over the tolerance, so the workbook reads
        # the error from ERROR_AMOUNT (Eric, 2026-11-10); |RAWBEN - FSBEN|
        # agrees exactly on only 86% of FY2022-24 errors (mostly $1 apart).
        'ORIGINAL_BENEFIT_AMOUNT': g('rawben'),
        'CORRECTED_BENEFIT_AMOUNT': g('benefit_amount_FS'),
        # review disposition: 2 = overissuance, 3 = underissuance,
        # 4 = ineligible (never present in public files); 1 = correct
        'STATUS': g('status'),
        'ERROR_AMOUNT': g('total_error_amount'),
        # optional; blank when the frame predates the column (benefit check)
        'ALLOTMENT_ADJUSTMENT': (g('alladj') if 'alladj' in frame.columns
                                 else pd.Series(np.nan, index=frame.index)),
    })
    assert list(out.columns) == RAW_COLS
    # the demo block must carry COMPLETE rows: in the workbook a blank cell
    # means missing (the per-row feature guards blank the case), while the
    # frame's reconstruction already zero-imputes its missing inputs — write
    # those zeros explicitly so the shipped figures match the frame. STATUS
    # and ALLOTMENT_ADJUSTMENT are excluded: 0 is not a code, blank = unknown.
    # EXPEDITED, HOMELESS_FLAG and MONTHS_SINCE_CERT are excluded too: the
    # frame leaves them NA (not imputed), and the research code's rules never
    # match an NA, so the workbook must see a blank there, not a 0 that
    # satisfies "<= 6.5" (Eric, 2026-11-10; found on FL, f1109)
    for c in out.columns:
        if c not in ('CASE_ID', 'STATUS', 'ALLOTMENT_ADJUSTMENT', 'EXPEDITED',
                     'HOMELESS_FLAG', 'MONTHS_SINCE_CERT'):
            out[c] = out[c].fillna(0)
    # with reconstructed inputs there is no restoration gap; keep the
    # element-free split trivially all-True for the validation report
    return out, np.ones(len(frame), bool), frame


def federal_tables(wb, state_name=None, offset_col=None, visible=False):
    """Hidden reference sheet (hidden again 2026-08-19 by request): the
    year-level parameters (max shelter, minimum allotment, QC error
    threshold), the year x size tables (standard deduction, max allotment),
    and the state's USDA state-options rows (BBCE and the other options).
    Formulas look values up by year with MATCH(..,1), so unhiding and
    appending a row per new fiscal year updates everything.

    `offset_col` (states.py OVERRIDES std_ded_offset_col; Illinois) names the
    standard_deductions.csv column subtracted from the federal standard
    deduction for this state's cases, written as the table's state_offset
    column (0 elsewhere). `visible` ships the sheet unhidden."""
    ad = os.path.join(REPO, 'additional_data')
    yd = pd.read_csv(os.path.join(ad, 'year_data.csv')).dropna(axis=1, how='all')
    yd.columns = [str(c).strip() for c in yd.columns]
    sd = pd.read_csv(os.path.join(ad, 'standard_deductions.csv')).dropna(axis=1, how='all')
    ma = pd.read_csv(os.path.join(ad, 'max_allotments.csv')).dropna(axis=1, how='all')
    for t in (sd, ma):
        t.columns = [str(c).strip() for c in t.columns]

    ws = wb.create_sheet('FederalTables')
    # reference plumbing, hidden by default; unhide to inspect or to append
    # a new fiscal year. A state with a standard-deduction offset (Illinois)
    # ships it visible so the offset is in view (2026-09-15).
    ws.sheet_state = 'visible' if visible else 'hidden'
    ws.sheet_view.showGridLines = False
    blue = PatternFill('solid', fgColor='2F5496')
    gray = PatternFill('solid', fgColor='F2F2F2')
    ws.merge_cells('A1:J1')
    c = ws['A1']
    c.value = 'Federal SNAP parameters by fiscal year'
    c.fill = blue; c.font = Font(bold=True, size=14, color='FFFFFF')
    ws.row_dimensions[1].height = 26
    ws['A2'] = ('Every formula in the workbook looks these up by fiscal year. To use a '
                'new fiscal year, append one row to each table below; everything '
                'updates automatically. error_threshold is the federal QC tolerance: a '
                'case is a payment error when its error amount EXCEEDS this dollar '
                'amount for its review year. The benefit ratios and the SUA tier use '
                "each case's review year; the other dollar features are inflated "
                "to the modeling year in L3 by the CPI table and use that year's "
                'tables (see K4).')
    ws['A2'].font = Font(size=10)
    ws['A2'].alignment = Alignment(wrap_text=True, vertical='top')
    ws.merge_cells('A2:J2')
    ws.row_dimensions[2].height = 42
    for ci, h in enumerate(('year', 'max_shelter', 'min_allotment',
                            'error_threshold'), 1):
        hc = ws.cell(row=5, column=ci, value=h)
        hc.fill = gray; hc.font = Font(bold=True, size=10)
    years = sorted(yd['year'])
    for i, y in enumerate(years):
        r = yd[yd.year == y].iloc[0]
        ws.cell(row=6 + i, column=1, value=int(y))
        ws.cell(row=6 + i, column=2, value=float(r['max_shelter_deduction']))
        ws.cell(row=6 + i, column=3, value=float(r['min_allotment']))
        ws.cell(row=6 + i, column=4, value=float(r['error_threshold']))
    ny = len(years)
    for cl, w in (('A', 8), ('B', 12), ('C', 13), ('D', 15)):
        ws.column_dimensions[cl].width = w

    def block(df, row0, label):
        hc = ws.cell(row=row0, column=5, value=label)
        hc.font = Font(bold=True, size=10)
        ws.cell(row=row0 + 1, column=5, value='year').fill = gray
        for s in range(1, 21):
            sc = ws.cell(row=row0 + 1, column=5 + s, value=s)
            sc.fill = gray; sc.font = Font(bold=True, size=10)
        yrs = sorted(df['year'])
        for i, y in enumerate(yrs):
            ws.cell(row=row0 + 2 + i, column=5, value=int(y))
            r = df[df.year == y].iloc[0]
            for s in range(1, 21):
                ws.cell(row=row0 + 2 + i, column=5 + s, value=float(r[str(s)]))
        return len(yrs), row0 + 2
    n_sd, sd0 = block(sd.reset_index(), 5, 'standard deduction')
    # state_offset (2026-09-15, Illinois): subtracted from the federal
    # standard deduction for every household size, mirroring the munging
    # script's get_standard_deduction(), which subtracts the csv's IL_OFFSET
    # column for Illinois cases. Zero for every other state, so the
    # _c_stdded formula is the same everywhere and only the values differ.
    sd_years = sorted(int(y) for y in sd['year'])
    if offset_col:
        assert offset_col in sd.columns, (
            f'{offset_col} is not a column of standard_deductions.csv')
        offsets = {int(y): float(sd.loc[sd.year == y, offset_col].iloc[0])
                   for y in sd_years}
    else:
        offsets = {y: 0.0 for y in sd_years}
    hc = ws.cell(row=sd0 - 1, column=26, value='state_offset')
    hc.fill = gray; hc.font = Font(bold=True, size=10)
    for i, y in enumerate(sd_years):
        ws.cell(row=sd0 + i, column=26, value=offsets[y])
    ws.cell(row=sd0 - 2, column=26, value=(
        'state_offset: subtracted from every size\'s standard deduction for '
        'this state\'s cases'
        + (f' ({state_name}: the {offset_col} column of '
           'additional_data/standard_deductions.csv)' if offset_col
           else ' (0: this state uses the federal table as is)'))
    ).font = Font(size=9, italic=True)
    ws.column_dimensions['Z'].width = 13
    n_ma, ma0 = block(ma.reset_index(), 5 + n_sd + 4, 'max allotment')

    # the state's rows from the USDA state-options panel, as reference only
    # (nothing computes from them; BBCE membership is already baked into the
    # delivered rules by the rule_selection transform)
    opt0 = ma0 + n_ma + 3
    try:
        so = pd.read_csv(os.path.join(ad, 'snap_state_options_all_years.csv'))
        rows = so[so['State'] == state_name] if state_name else so.iloc[0:0]
    except OSError:
        rows = None
    if rows is not None and len(rows):
        hc = ws.cell(row=opt0, column=1,
                     value=f'USDA state options — {state_name} (reference only; '
                           'BBCE membership is already reflected in the rule list)')
        hc.font = Font(bold=True, size=10)
        ws.merge_cells(start_row=opt0, start_column=1, end_row=opt0, end_column=10)
        for ci, h in enumerate(rows.columns, 1):
            hc = ws.cell(row=opt0 + 1, column=ci, value=str(h))
            hc.fill = gray; hc.font = Font(bold=True, size=9)
        for ri, (_, rr) in enumerate(rows.iterrows()):
            for ci, h in enumerate(rows.columns, 1):
                v = rr[h]
                if pd.isna(v):
                    v = None
                elif hasattr(v, 'item'):        # numpy scalar -> python scalar
                    v = v.item()
                ws.cell(row=opt0 + 2 + ri, column=ci, value=v).font = Font(size=9)
    # hidden per-year max-SUA block (2026-08-23, state-options merge): the
    # SUA tier anchors on the state's heating/cooling standard utility
    # allowance (additional_data/state_sua.csv, features.R add_sua_tier),
    # not on a mode computed from the pasted data, so the block is static
    # values. A 0 in the csv means no published standard for that year;
    # the tier formula reads any <= 0 anchor as "no standard" and leaves
    # the tier blank.
    sua0 = opt0 + (len(rows) + 3 if rows is not None and len(rows) else 0) + 2
    sua = pd.read_csv(os.path.join(ad, 'state_sua.csv'))
    sua.columns = [str(c).strip() for c in sua.columns]
    srow = sua[sua['state_name'] == state_name]
    sua_years = sorted(int(c) for c in sua.columns if c != 'state_name')
    ws.cell(row=sua0, column=12, value='max SUA (heating/cooling standard) by '
            'fiscal year (hidden helper; state_sua.csv)').font = Font(bold=True, size=9)
    ws.cell(row=sua0 + 1, column=12, value='year').fill = gray
    ws.cell(row=sua0 + 1, column=13, value='max_sua').fill = gray
    for i, y in enumerate(sua_years):
        ws.cell(row=sua0 + 2 + i, column=12, value=int(y))
        v = float(srow.iloc[0][str(y)]) if len(srow) else 0.0
        ws.cell(row=sua0 + 2 + i, column=13, value=v)
    ws.column_dimensions['L'].width = 8
    ws.column_dimensions['M'].width = 30
    # the state's standard medical deduction by fiscal year (2026-09-28;
    # standard_medical_deductions.csv, features.R smd_amt): the CPI step
    # raises a positive medical amount below the modeling year's SMD to it.
    # 0 in the csv means no SMD (R reads it as NA: no raise).
    smd = pd.read_csv(os.path.join(ad, 'standard_medical_deductions.csv'))
    smd.columns = [str(c).strip() for c in smd.columns]
    mrow = smd[smd['state_name'] == state_name]
    smd_years = sorted(int(c) for c in smd.columns if c != 'state_name')
    ws.cell(row=sua0, column=15, value='standard medical deduction by fiscal year '
            '(hidden helper; standard_medical_deductions.csv)').font = Font(bold=True, size=9)
    ws.cell(row=sua0 + 1, column=15, value='year').fill = gray
    ws.cell(row=sua0 + 1, column=16, value='smd').fill = gray
    for i, y in enumerate(smd_years):
        ws.cell(row=sua0 + 2 + i, column=15, value=int(y))
        v = float(mrow.iloc[0][str(y)]) if len(mrow) else 0.0
        ws.cell(row=sua0 + 2 + i, column=16, value=v)
    # CPI and homeless standard by year (2026-09-28; year_data.csv columns
    # cpi and homeless_standard), beside the standard-deduction offset
    for ci, h in enumerate(('year', 'cpi', 'homeless_standard'), 28):
        hc = ws.cell(row=5, column=ci, value=h)
        hc.fill = gray; hc.font = Font(bold=True, size=10)
    for i, y in enumerate(years):
        r = yd[yd.year == y].iloc[0]
        ws.cell(row=6 + i, column=28, value=int(y))
        ws.cell(row=6 + i, column=29, value=float(r['cpi']))
        ws.cell(row=6 + i, column=30, value=float(r['homeless_standard']))
    ws.column_dimensions['AD'].width = 18
    # modeling year: the year every inflated dollar feature is expressed in
    # (munging modeling_target_year); see MODELING_YEAR below
    ws.cell(row=3, column=11, value='modeling_year').font = Font(bold=True, size=10)
    ws.cell(row=3, column=12, value=MODELING_YEAR)
    ws.cell(row=4, column=11, value=(
        "Pasted dollar amounts are in each case's own review-year dollars. "
        'The benefit ratios and the SUA tier use them as pasted, with the '
        "review year's tables. Every other dollar feature is inflated to this "
        'year by the cpi column (cpi at this year / cpi at the review year, '
        "rounded down) and uses this year's standard deduction, shelter cap, "
        'homeless standard, SUA and standard medical deduction, as the research '
        'pipeline does. A review year after the last cpi row uses the last '
        'row.')).font = Font(size=9)
    ws.freeze_panes = 'A3'
    return {
        'MODYR':  'FederalTables!$L$3',
        'CPIYRS': f'FederalTables!$AB$6:$AB${5 + ny}',
        'CPI':    f'FederalTables!$AC$6:$AC${5 + ny}',
        'HLSTD':  f'FederalTables!$AD$6:$AD${5 + ny}',
        'SMDYRS': f'FederalTables!$O${sua0 + 2}:$O${sua0 + 1 + len(smd_years)}',
        'SMD':    f'FederalTables!$P${sua0 + 2}:$P${sua0 + 1 + len(smd_years)}',
        'SUAYRS':  f'FederalTables!$L${sua0 + 2}:$L${sua0 + 1 + len(sua_years)}',
        'SUAMAX':  f'FederalTables!$M${sua0 + 2}:$M${sua0 + 1 + len(sua_years)}',
        'YEARS':  f'FederalTables!$A$6:$A${5 + ny}',
        'MAXSH':  f'FederalTables!$B$6:$B${5 + ny}',
        'MINAL':  f'FederalTables!$C$6:$C${5 + ny}',
        'ERRTHR': f'FederalTables!$D$6:$D${5 + ny}',
        'SDYRS':  f'FederalTables!$E${sd0}:$E${sd0 + n_sd - 1}',
        'SDBLK':  f'FederalTables!$F${sd0}:$Y${sd0 + n_sd - 1}',
        'SDOFF':  f'FederalTables!$Z${sd0}:$Z${sd0 + n_sd - 1}',
        'MAYRS':  f'FederalTables!$E${ma0}:$E${ma0 + n_ma - 1}',
        'MABLK':  f'FederalTables!$F${ma0}:$Y${ma0 + n_ma - 1}',
        'HOLDOUT': 'FederalTables!$B$3',
    }


# ── Start Here: KPIs, how-to, and background ─────────────────────────────────
GITHUB = 'https://github.com/giannella/snap_qc'


def background_tab(wb, state_name, note=None):
    """`note` = (title, body): a state-specific warning placed directly under
    the summary (KPI) block (states.py OVERRIDES start_here_note)."""
    ws = wb.create_sheet('Start Here', 0)
    ws.sheet_view.showGridLines = False
    ws.sheet_properties.tabColor = '2F5496'
    blue = PatternFill('solid', fgColor='2F5496')
    # orange (accent 6, lighter 60%): matches the rules tabs' overall-results rows
    accent = PatternFill('solid', fgColor='F8CBAD')
    ws.column_dimensions['A'].width = 60
    ws.column_dimensions['B'].width = 58
    ws.merge_cells('A1:B1')
    c = ws['A1']; c.value = f'SNAP QC payment-error rule lists — {state_name}'
    c.fill = blue; c.font = Font(bold=True, size=16, color='FFFFFF')
    ws.row_dimensions[1].height = 30

    r = 3

    def para(txt, bold=False, height=None):
        nonlocal r
        ws.merge_cells(f'A{r}:B{r}')
        c = ws.cell(row=r, column=1, value=txt)
        # explainer text at 12pt black (feedback 2026-08-21)
        c.font = Font(bold=bold, size=14 if bold else 12)
        c.alignment = Alignment(wrap_text=True, vertical='top')
        # ~100 wrapped chars per line across the A:B merge at 12pt, 15pt per line
        ws.row_dimensions[r].height = height or (
            20 if bold else max(30, 15 * -(-len(txt) // 100)))
        r += 2

    def link(label, url):
        nonlocal r
        c = ws.cell(row=r, column=1, value=label)
        c.hyperlink = url
        c.font = Font(color='0563C1', underline='single')
        r += 1

    # live KPI block: reads the rules tab's union row, recomputes on paste
    kpis = [
        ('Cases in this workbook',
         f'=COUNTA({TABLE}[CASE_ID])', '#,##0'),
        ('Cases flagged by the selected rules',
         f"='{BLENDED_SHEET}'!G5", '#,##0'),
        ('Errors flagged by the selected rules',
         f"='{BLENDED_SHEET}'!H5", '#,##0'),
        ('Precision: share of flagged cases that are true errors',
         f"='{BLENDED_SHEET}'!D5", '0.0%'),
        ('Base error rate, all cases (compare precision against this)',
         f'=COUNTIF({TABLE}[over_threshold],1)/COUNTA({TABLE}[CASE_ID])', '0.0%'),
        # feedback 2026-08-21: the per-case average reads better than the
        # raw total (K5 = the union row's error dollars caught / cases flagged)
        ('Average error $ per case flagged (includes $0 error cases)',
         f"='{BLENDED_SHEET}'!K5", '$#,##0'),
        # overissuance share from the benefit pair (revision 2026-08-18): the
        # demo fills it automatically because the shipped input block carries
        # ORIGINAL/CORRECTED_BENEFIT_AMOUNT for every case
        ('Share of error cases that are overissuances',
         f'=IFERROR(SUMPRODUCT(({TABLE}[over_threshold]=1)'
         f'*({TABLE}[ORIGINAL_BENEFIT_AMOUNT]>{TABLE}[CORRECTED_BENEFIT_AMOUNT]))'
         f'/COUNTIF({TABLE}[over_threshold],1),"")', '0.0%'),
    ]
    for label, f, fmt in kpis:
        ws.cell(row=r, column=1, value=label).font = Font(size=13)
        c = ws.cell(row=r, column=2)
        c.value = f
        c.font = Font(bold=True, size=18)
        c.number_format = fmt
        c.fill = accent
        ws.row_dimensions[r].height = 26
        r += 1
    r += 1

    if note:
        title, body = note
        ws.merge_cells(f'A{r}:B{r}')
        c = ws.cell(row=r, column=1, value=title)
        c.font = Font(bold=True, size=14, color='C00000')
        ws.row_dimensions[r].height = 20
        r += 1
        ws.merge_cells(f'A{r}:B{r}')
        c = ws.cell(row=r, column=1, value=body)
        c.font = Font(size=12)
        c.fill = PatternFill('solid', fgColor='FCE4D6')   # accent 2, lighter 80%
        c.alignment = Alignment(wrap_text=True, vertical='top')
        ws.row_dimensions[r].height = max(30, 15 * -(-len(body) // 100))
        r += 2

    para('What this is', bold=True)
    # wording agreed 2026-08-21; split into two paragraphs at "Paste in" and
    # the review-budget sentence added per the same day's feedback
    para('This workbook helps you test potential rules for flagging cases at risk of '
         'payment errors using your own internal data. It then allows you to either '
         'a) export those rules for use somewhere else or b) apply the rules to new '
         'cases here in Excel (i.e., this workbook will flag cases based on the rules '
         'you\'ve selected). It is critical to test rules before implementing them - '
         'you have access to more recent and more comprehensive data about errors '
         'than what was used to generate these rules. Some rules may no longer catch '
         'errors, others may flag too many cases without errors.')
    para('Paste in your own recent data (e.g., FY2025/FY2026 QC or QA cases), see '
         'how every rule performs on it, and keep the rules that perform well (e.g., '
         'at least 3-4 in 10 cases flagged have errors) and that make sense given '
         'what you know about your secondary review processes (e.g., can the types '
         'of errors flagged by the rule be found and fixed?). Add or remove rules to '
         'get to your "review budget" (the percentage of cases you can review '
         'annually). Each rule is a short, readable condition on case fields (for '
         'example: household size, income per person, deductions, benefit relative '
         f'to the maximum), selected from national and {state_name} rules mined on '
         'the public USDA SNAP Quality Control (QC) files for FY2022-2024.')
    para('Yellow highlighting means a cell is interactive: the yellow columns on the '
         f'"{DATA_SHEET}" tab are where you paste your data, and the yellow "Include?" '
         f'column on the "{BLENDED_SHEET}" tab (TRUE/FALSE) is where you keep or drop '
         'each rule. Everything else recomputes automatically.')

    para('How to use this workbook', bold=True)
    # step structure and wording agreed 2026-08-21: steps 1-3 are the core
    # path; steps 4 and 5 are ALTERNATIVE paths to using the selected rules,
    # indented under step 3; step 6 applies to any path
    for step in [
        f'1.  Map your data to the dictionary: the "{DICT_SHEET}" tab defines every '
        'input column and gives the QC technical-manual crosswalk.',
        f'2.  Import your testing data: paste your cases into the yellow columns of '
        f'the "{DATA_SHEET}" tab. Every figure in the workbook recomputes on your '
        'data. The gray columns to the right of the yellow ones are computed '
        'values (the variables the rules actually test, such as income per '
        'person), which the rules rely on. We encourage leaving the gray '
        'columns as-is.',
        f'3.  Select rules on the "{BLENDED_SHEET}" tab: set the yellow Include? cell '
        'to FALSE for any rule you do not want. The combined results update in the '
        'orange rows at the top of that tab and in the figures above. At any point, '
        f'use the "{VIEWER_SHEET}" tab to pick a rule and see the actual cases it '
        'flags in your data, with the columns the rule uses highlighted in blue: an '
        'easy way to sanity-check a rule before keeping it.',
        'Steps 4 and 5 are alternative paths to using the rules to flag new '
        'high-risk cases: step 4 is for exporting them to use somewhere else, and '
        'step 5 is to use them here in Excel.',
        f'      4.  Export the selected rules (the "{EXPORT_SHEET}" tab): the rules '
        'still set to TRUE, with their exact logic. Filter your caseload in Excel, '
        'turn them into a query, or send them to your vendor.',
        f'      5.1  Input new cases to screen (the "{SCREEN_SHEET}" tab): paste '
        'cases with no review outcome into its yellow columns. The tab starts with '
        f'{SCREEN_SAMPLE_N} randomly drawn FY{SCREEN_SAMPLE_FY} cases from the public QC data for your state as an '
        'example; delete them before pasting your own.' if SCREEN_SAMPLE_N else
        'cases with no review outcome into its yellow columns.',
        f'      5.2{".a" if VOTE_RULES_BUILD else ""}  See the flagged cases (the "{FLAGGED_SHEET}" tab): every new '
        'case a selected rule flags, with the rule that flagged it.' + (
            ' This tab is for states that apply the rules one at a time.' if VOTE_RULES_BUILD else ''),
    ] + ([f'      5.2.b  See the expected error amounts (the "{VOTE_SHEET}" tab): the new cases with '
          'the highest expected error $, ranked across all new cases (and, beside them, within each household-size '
          'group), from the rules that flag them (the rules you include and the national vote rules), household '
          'size and benefit. Most states should review new cases from this tab. The figures at the top of the '
          '"Start Here" tab show how its ranking does on your testing data.']
         if VOTE_RULES_BUILD else []) + [
    ] + ([f'      5.3  Prioritize the flagged cases (the "{PRIORITY_SHEET}" tab): every new '
          'case any rule in the list flags (rules set to FALSE count too), ranked by how many rules flag it times its benefit '
          'amount, with a running share of the pasted cases so you can stop at your review budget.']
         if os.environ.get('SNAP_PRIORITY_SHEET') == '1' else []) + [
        f'6.  Optional: share aggregate results back (the "{SHARE_SHEET}" tab): '
        'whichever path you took, this tab summarizes each rule\'s performance on '
        'your data. You can send this tab back to us and we\'ll gladly send a '
        'revised set of rules back based on which rules performed well versus '
        'poorly. We\'ll also use this to improve the models and results for other '
        'states. Please copy/paste as values into a new workbook (do not send '
        'internal case-level data) to share results back. If you have trouble, '
        'please reach out to eric.giannella@georgetown.edu.',
    ]:
        ws.merge_cells(f'A{r}:B{r}')
        c = ws.cell(row=r, column=1, value=step)
        c.font = Font(size=12)
        c.alignment = Alignment(wrap_text=True, vertical='top')
        # ~100 wrapped chars per line across the A:B merge at 12pt, 15pt per line
        ws.row_dimensions[r].height = max(28, 15 * -(-len(step) // 100))
        r += 1
    r += 1

    para('Why to use internal data, not just rely on the public file', bold=True)
    para('The public QC files are only available through FY24 and do not contain cases '
         'that were deemed ineligible, which in a few states represents a large share of '
         'errors. In addition, there are not that many observations per state per year '
         '(several hundred to a little over 1,000) so most state-derived rules are based '
         'on a small number of cases. Pasting the state\'s own internal data into the '
         f'"{DATA_SHEET}" tab makes every figure recompute so that you can select '
         'rules based on their performance with more comprehensive and recent data. '
         'You could try pasting QA data in to see what rules might work for QA '
         '(i.e., rules that address the subset of QC errors that can be found and '
         'fixed in QA).')
    para('How the rule lists were made', bold=True)
    # wording agreed 2026-08-21
    para('Candidate rules come from decision trees built by machine learning algorithms '
         '(xgboost and ranger) fitted to the QC data within household-size strata '
         '(1 / 2-3 / 4+), then filtered on a conservative lower confidence bound of '
         'training precision, filtered with a false-discovery-rate test against the '
         'stratum base rate, ranked using a stringent reliability measure of precision, '
         'and filled to a 10% review budget (i.e., enough rules to cover reviewing up '
         'to 10% of cases per year). Documentation can be found at the sources below:')
    link('The pipeline that builds these workbooks (GitHub)',
         f'{GITHUB}/tree/main/1_excel_workbook/excel_rules_for_states')
    link('The delivery rule lists, one CSV per state (GitHub)',
         f'{GITHUB}/tree/main/state_delivery_lists')
    link('Download latest state workbooks',
         f'{GITHUB}/releases/latest')
    r += 2
    para('Made by the Better Government Lab at Georgetown University and the '
         'University of Michigan', bold=True)
    ws.cell(row=r, column=1, value='Contributors:').font = Font(size=11)
    r += 1
    for name in ('Eric Giannella', 'Ziyu Shu', 'Ben Molin', 'Rachael Zuppke'):
        ws.cell(row=r, column=1, value=name).font = Font(size=11)
        r += 1
    ws.freeze_panes = 'A2'
    return ws


# ── data dictionary: one line per column on the Data tab ─────────────────────
# Input names follow features.R's state_col_map style; each description cross-
# references the SNAP QC technical documentation's variables (Origin R =
# reported on the QC Review Schedule, C = constructed during editing). A state
# supplies its own as-reported value for each concept; the public demo carries
# the research frame's RECONSTRUCTED (pre-QC-review) value, which puts the
# workbook's figures on the same scale the rules were mined on.
RAW_DESC = {
    'CASE_ID':   'case / review identifier — row identity only. QC manual: HHLDNO. '
                 'The sample cases shipped with the workbook start SAMPLE-.',
    'REVIEW_FISCAL_YEAR': ('federal fiscal year of the review month (Oct-Sep). Also '
                           'sets the inflation of the dollar amounts to FY2026 dollars: '
                           'paste every amount in its own review year\'s dollars.'),
    'HOUSEHOLD_SIZE': 'certified SNAP unit size: household members ON THE CASE, as '
                      'reported. QC manual: CERTHHSZ (Origin R, reported); FSUSIZE is '
                      'the post-QC corrected household size. The included data has a '
                      'reconstructed pre-QC-review unit size.',
    'NUM_CHILDREN': 'children in the unit. QC manual: FSNKID.',
    'NUM_ELDERLY': 'members aged 60+. QC manual: FSNELDER.',
    'NUM_DISABLED': 'disabled members. QC manual: FSNDIS.',
    'NUM_ABAWD': 'members with ABAWD status. QC manual: count of ABWDST1-18 coded 2..5.',
    'MARRIED_FLAG':   '1 if a spouse is present in the unit. QC manual: any REL1-16 = 2.',
    'EXPEDITED': '1 if the case received expedited service. QC manual: EXPEDSER in (1, 2).',
    'CATEGORICALLY_ELIGIBLE': '1 if the unit is categorically eligible. '
                              'QC manual: CAT_ELIG >= 1.',
    'HOMELESS_FLAG':  '1 if the unit is homeless. QC manual: HOMEDED present and not 1.',
    'MONTHS_SINCE_CERT': 'months since the last certification. QC manual: LASTCERT.',
    'EARNED_INCOME': 'total earned income, $/month, as reported. QC manual: FSEARN '
                     '(= FSWAGES + FSSLFEMP + FSOTHERN) is the QC-corrected total; the '
                     'demo carries the reconstructed pre-QC-review value.',
    'UNEARNED_INCOME': 'total unearned income, $/month, as reported. QC manual: FSUNEARN '
                       '(the sum of the ~30 unearned income-type fields, FY2024 '
                       'definition) is the QC-corrected total; the demo carries the '
                       'reconstructed pre-QC-review value.',
    'MEDICAL_DEDUCTION': 'medical expense deduction, $/month. QC manual: FSMEDDED; the '
                         'demo carries the reconstructed pre-QC-review value.',
    'DEPENDENT_CARE_DEDUCTION': 'dependent care deduction, $/month. QC manual: FSDEPDED.',
    'CHILD_SUPPORT_EXPENSES': 'child support payments, $/month. QC manual: FSCSEXP. '
                              'In most cases, this value is the same as the child '
                              'support deduction amount (FSCSDED). Providing the '
                              'original expenses is recommended to account for cases '
                              'in which child support payments are excluded instead '
                              'of deducted.',
    'HOMELESS_DEDUCTION': 'homeless household shelter deduction, $/month. '
                          'QC manual: HOMELESS_DED.',
    'RENT':      'rent / mortgage, $/month. QC manual: RENT; the demo carries the '
                 'reconstructed pre-QC-review value.',
    'UTILITY_COSTS': 'utilities, $/month, including standard allowances. QC manual: '
                     'UTIL; the demo carries the reconstructed pre-QC-review value.',
    'ORIGINAL_BENEFIT_AMOUNT': 'the benefit amount the case was actually issued for the '
                               'review month, $ — before any review correction. QC '
                               'manual: RAWBEN. In a state\'s own data this is simply '
                               'the benefit paid.',
    'CORRECTED_BENEFIT_AMOUNT': 'the correct benefit amount as determined by the review, '
                                '$. QC manual: FSBEN. Used for the error amount only '
                                'when ERROR_AMOUNT is blank.',
    'STATUS': 'review disposition code: 2 = overissuance, 3 = underissuance, '
              '4 = ineligible household (the entire benefit is in error), 1 = correct. '
              'QC manual: STATUS. The public demo data carries no code-4 cases (the '
              'public QC files exclude ineligible households); include them when '
              'pasting internal data so ineligibility catches can be counted.',
    'ERROR_AMOUNT': 'the dollar amount in error as determined by the review, $ (whole '
                    'dollars). QC manual: AMTERR. The workbook flags a payment error when '
                    "it exceeds the review year's federal QC tolerance (hidden "
                    'FederalTables sheet). For a prorated benefit QC records the error on '
                    'the amount actually paid. If left blank, the workbook uses the '
                    'difference between ORIGINAL_BENEFIT_AMOUNT and '
                    'CORRECTED_BENEFIT_AMOUNT instead.',
    'ALLOTMENT_ADJUSTMENT': 'optional. Allotment adjustment code from the case record: '
                            '1 = no adjustment, 2 = prorated benefit (initial month), '
                            '3 = other adjustment. QC manual: ALLADJ. The benefit check '
                            '(benefit_calc_off) skips cases coded 2 or 3, whose issued '
                            "benefit is not a full month's benefit. Leave the column "
                            'blank and every case is checked.',
}
FEAT_DESC = {
    'fiscal_year': 'REVIEW_FISCAL_YEAR, unchanged',
    'hh_size_raw': 'HOUSEHOLD_SIZE, unchanged',
    'hh_group':    'household-size stratum: 1 / 2-3 / 4+ (every rule applies within one stratum)',
    'HH_size_n':   'HOUSEHOLD_SIZE as a number, used inside rules',
    'bbce_state_i': 'state-year flag: 1 when at least half the year\'s cases are '
                    'CATEGORICALLY_ELIGIBLE (the state runs Broad-Based Categorical '
                    'Eligibility)',
    'children_i':  '1 if NUM_CHILDREN > 0',
    'elderly_disabled_i': '1 if NUM_ELDERLY + NUM_DISABLED > 0',
    'expedited_i': 'EXPEDITED, unchanged',
    'homeless':    'HOMELESS_FLAG, unchanged',
    'married':     'MARRIED_FLAG, unchanged',
    'medical_deductions': ('MEDICAL_DEDUCTION inflated to FY2026 dollars; a positive '
                           'amount below the FY2026 standard medical deduction is raised '
                           'to it (see FederalTables K4)'),
    'months_since_cert_n': 'MONTHS_SINCE_CERT, unchanged',
    'percent_abawd': 'NUM_ABAWD / HOUSEHOLD_SIZE (the research frame divides by the same '
                     'reconstructed unit size since 2026-09-25)',
    'earned_by_hh_size':   'EARNED_INCOME / HOUSEHOLD_SIZE, in FY2026 dollars (see FederalTables K4)',
    'unearned_by_hh_size': 'UNEARNED_INCOME / HOUSEHOLD_SIZE, in FY2026 dollars (see FederalTables K4)',
    'gross_by_hh_size':    '(EARNED_INCOME + UNEARNED_INCOME) / HOUSEHOLD_SIZE, in FY2026 dollars (see FederalTables K4)',
    'rawben_rel_max':      'recomputed benefit / maximum allotment for the unit size '
                           '(via the hidden benefit-recomputation chain, on the amounts as '
                           'pasted, with the review year\'s FederalTables values)',
    'unc_rawben_rel_max':  'recomputed benefit BEFORE the minimum/maximum caps / maximum '
                           'allotment (see Uncapped Benefit Analysis pdf on '
                           'bettergovernmentlab.org/resources/snap for more background)',
    'shelter_expenses_by_hh_size': '(RENT + UTILITY_COSTS) / HOUSEHOLD_SIZE, in FY2026 dollars (see FederalTables K4)',
    'total_deductions_by_hh_size': ('(dependent care + child support + recomputed shelter + medical '
                                    '+ earned-income + standard + homeless deductions) / '
                                    'HOUSEHOLD_SIZE, with every amount in FY2026 dollars and '
                                    'the FY2026 standard deduction, shelter cap and homeless '
                                    'standard (see FederalTables K4)'),
    'utilities':   ('UTILITY_COSTS inflated to FY2026 dollars; an amount at SUA tier 2 '
                    '(within $10 of the review year\'s heating/cooling standard, or '
                    'above it) is set to the FY2026 standard (see FederalTables K4)'),
    'utilities_sua': 'standard utility allowance tier: UTILITY_COSTS compared to the '
                     'state\'s heating/cooling standard utility allowance for the '
                     'review year (the hidden FederalTables sheet carries the '
                     'per-year standard): 0 = no utility amount; 1 = positive and '
                     'more than $10 below the standard; 2 = within $10 of the '
                     'standard or above it (the $10 covers standards that change '
                     'during a fiscal year). Rules use '
                     'this tier instead of utility dollars so they keep meaning the '
                     'same thing when SUA levels reset each October. A year with no '
                     'published standard leaves the tier blank (rules that use it '
                     'do not flag).',
    'over_threshold':     '1 when total_error_amount exceeds the review year\'s federal '
                          'QC tolerance (FederalTables error_threshold) — what the rules '
                          'aim to catch',
    'total_error_amount': 'ERROR_AMOUNT rounded to whole dollars (QC manual: AMTERR); '
                          'ABS(ORIGINAL_BENEFIT_AMOUNT - CORRECTED_BENEFIT_AMOUNT) '
                          'when ERROR_AMOUNT is blank',
    'benefit_calc_off': ('benefit check (benefit calculation errors, QC element 520): 1 when '
                         'the benefit recomputed from the pasted amounts with the review '
                         "year's tables differs from ORIGINAL_BENEFIT_AMOUNT by more than "
                         "the review year's federal QC tolerance, else 0; 0 for a case "
                         'with ALLOTMENT_ADJUSTMENT 2 or 3. Blank on the sample cases shipped '
                         'with the workbook (case IDs starting SAMPLE-): their inputs are '
                         'reconstructed from review findings, so a gap there mostly marks a '
                         'failed reconstruction rather than an agency miscalculation. Your '
                         "own pre-QC records are scored. The rule's description on Step 3 "
                         'gives its national precision, recall and $ per flagged case'),
}
HELPER_NOTE = ('_c_* columns (hidden): two chains. The benefit-recomputation chain '
               'works on the amounts as pasted with the review year\'s values from the '
               'hidden FederalTables sheet: fiscal year, gross income, earned-income '
               'deduction, standard deduction and maximum allotment by year x size (the '
               'standard deduction less that sheet\'s state_offset column, which is 0 '
               'unless the state\'s standard deduction differs from the federal table; '
               'currently Illinois), net income before and after shelter, the shelter '
               'deduction with its elderly/disabled uncapping, the recomputed benefit, '
               'and the SUA tier. The _i columns are the same amounts inflated to FY2026 '
               'dollars by the cpi column, with the FY2026 standard deduction, shelter '
               'cap and homeless standard; they feed the other dollar features.')


# data type + example per input column (feedback 2026-08-22)
RAW_TYPE = {
    'CASE_ID': ('text or number', 'A123456'),
    'REVIEW_FISCAL_YEAR': ('whole number', '2025'),
    'HOUSEHOLD_SIZE': ('whole number', '3'),
    'NUM_CHILDREN': ('whole number', '2'), 'NUM_ELDERLY': ('whole number', '0'),
    'NUM_DISABLED': ('whole number', '1'), 'NUM_ABAWD': ('whole number', '0'),
    'MARRIED_FLAG': ('0 or 1', '1'), 'EXPEDITED': ('0 or 1', '0'),
    'CATEGORICALLY_ELIGIBLE': ('0 or 1', '1'), 'HOMELESS_FLAG': ('0 or 1', '0'),
    'MONTHS_SINCE_CERT': ('whole number', '7'),
    'EARNED_INCOME': ('dollars, monthly', '1450'),
    'UNEARNED_INCOME': ('dollars, monthly', '0'),
    'MEDICAL_DEDUCTION': ('dollars, monthly', '0'),
    'DEPENDENT_CARE_DEDUCTION': ('dollars, monthly', '250'),
    'CHILD_SUPPORT_EXPENSES': ('dollars, monthly', '0'),
    'HOMELESS_DEDUCTION': ('dollars, monthly', '0'),
    'RENT': ('dollars, monthly', '950'), 'UTILITY_COSTS': ('dollars, monthly', '459'),
    'ORIGINAL_BENEFIT_AMOUNT': ('dollars, monthly', '512'),
    'CORRECTED_BENEFIT_AMOUNT': ('dollars, monthly', '468'),
    'STATUS': ('code 1 / 2 / 3 / 4', '2'),
    'ERROR_AMOUNT': ('dollars, monthly', '44'),
    'ALLOTMENT_ADJUSTMENT': ('code 1 / 2 / 3, or blank', '1'),
}
FEAT_TYPE = {
    'fiscal_year': ('whole number', '2025'), 'hh_size_raw': ('whole number', '3'),
    'hh_group': ('text: 1, 2-3 or 4+', '2-3'), 'HH_size_n': ('whole number', '3'),
    'bbce_state_i': ('0 or 1', '1'), 'children_i': ('0 or 1', '1'),
    'elderly_disabled_i': ('0 or 1', '1'), 'expedited_i': ('0 or 1', '0'),
    'homeless': ('0 or 1', '0'), 'married': ('0 or 1', '1'),
    'medical_deductions': ('dollars', '0'), 'months_since_cert_n': ('whole number', '7'),
    'percent_abawd': ('share 0 to 1', '0.33'), 'earned_by_hh_size': ('dollars', '483.33'),
    'unearned_by_hh_size': ('dollars', '0'), 'gross_by_hh_size': ('dollars', '483.33'),
    'rawben_rel_max': ('ratio', '0.62'), 'unc_rawben_rel_max': ('ratio', '0.62'),
    'shelter_expenses_by_hh_size': ('dollars', '469.67'),
    'total_deductions_by_hh_size': ('dollars', '312.50'),
    'utilities': ('dollars', '459'), 'utilities_sua': ('tier 0 / 1 / 2', '2'),
    'over_threshold': ('0 or 1', '1'), 'total_error_amount': ('dollars', '44'),
    'benefit_calc_off': ('0 or 1', '1'),
}

# the Step 3 tab's columns, one dictionary row each (feedback 2026-08-22:
# a per-column dictionary instead of a long box at the top of the chart;
# the headers on Step 3 hyperlink to these rows). Characterization
# definitions follow archive/state_delivery_lists/README.md.
STEP3_COLS = [
    ('Rule', 'text', 'Rule 42',
     'The rule\'s id: its rank in the delivery list it came from. Stable across '
     'workbook versions, so you can refer to a rule by number.'),
    ('HH size', 'text: 1, 2-3 or 4+', '2-3',
     'The household-size group the rule applies to. Every rule is mined and '
     'applied within one group; a case outside it is never flagged by the rule.'),
    ('What the rule says', 'text', 'no children present; earned income per person over $526',
     'The rule\'s conditions in plain English; all conditions must hold for a '
     'case to be flagged. The exact query-like expression is in the last column.'),
    ('Precision', 'text: counts', '12 errors of 30 cases flagged',
     'On the pasted data: of the cases this rule flags, how many are payment '
     'errors (regardless of overlapping with other rules). Shown as counts so '
     'small numbers are not misleading.'),
    ('Recall', 'percent', '6.4%',
     'On the pasted data: the share of ALL error cases that this rule would '
     'catch by itself. Rules overlap, so these do not add up to the combined rows.'),
    ('$ Recall', 'percent', '8.1%',
     'On the pasted data: the share of ALL error dollars that this rule '
     'catches by itself.'),
    ('Flagged', 'whole number', '30',
     'Cases this rule flags in the pasted data.'),
    ('Errors', 'whole number', '12',
     'Of those flagged cases, how many are payment errors.'),
    ('Error $ caught', 'dollars', '$4,120',
     'The sum of error dollars on the flagged cases.'),
    ('Workload %', 'percent', '2.5%',
     'Flagged cases as a share of the rule\'s own household-size group on the '
     'pasted data (in the orange combined rows: a share of ALL cases).'),
    ('Expected error $ by case', 'dollars', '$137',
     'Error $ caught divided by cases flagged: the average error dollars per '
     'case you would review under this rule. "no flags" means the rule flags '
     'none of the pasted cases; $0 means it flags cases but none is an error '
     'above the federal tolerance.'),
    ('Include?', 'TRUE / FALSE', 'TRUE',
     'Set to FALSE to drop the rule from the combined results and from the '
     'export. These yellow cells are the only thing to edit on this tab.'),
] + ([
    ('Vote?', 'TRUE / FALSE', 'TRUE',
     "Set to FALSE to stop the rule from counting toward a case's vote: the "
     'number of Vote? = TRUE rules that flag the case, which sets its expected '
     'error $ on the "' + VOTE_SHEET + '" tab. ' + (
         'By default only the 300 national vote rules vote ("Vote rule 1.001" on, and list rules '
         'marked "(vote 1.001)" and so on); the '
         'error rates on the "' + VOTE_SHEET + '" tab were estimated for exactly those '
         'rules, so changing Vote? makes them approximate. '
         if os.environ.get('SNAP_VOTE_RULES_CSV') else
         'Every rule votes by default, including rules set to FALSE under Include?. ') +
     'Vote? does not change the export.'),
] if os.environ.get('SNAP_VOTE') == '1' else []) + [
    ('Rule source pool', 'text', 'national',
     'Where the rule was mined: "national" (all 49 states\' public QC data) or '
     '"state" (this state\'s own public QC data).'),
    ('Train precision (natl.)', 'percent', '77.6%',
     'Precision when the rule was mined, on the national training data '
     '(FY2022-2024). Fixed context; does not recompute from pasted data.'),
    ('Train precision lower bound', 'percent', '61.4%',
     'A conservative (99% lower confidence bound) version of train precision; '
     'the statistic the rules were ranked on. Fixed context.'),
    ('Train error $ per flagged case', 'dollars', '$210',
     'Average error dollars per flagged case on the national training data. '
     'Fixed context.'),
    ('Natl. error cases behind rule', 'whole number', '38',
     'How many error cases nationwide (FY2022-2024) the rule matched; the '
     'sample behind the four share columns that follow. NOT this state\'s count.'),
    ('Error elements caught (to 75%)', 'text: element and share',
     'shelter deduction 0.49; medical deduction 0.19; earned income 0.17',
     'Of the rule\'s national error cases, which QC error ELEMENTS (the part of '
     'the case that was wrong) they involved, with each element\'s share, '
     'listed until 75% of the cases are covered. "shelter deduction 0.49" '
     'means 49% of the rule\'s error cases involved the shelter deduction.'),
    ('Error natures caught (to 75%)', 'text: nature and share',
     'wrong amount, known item 0.39; wrong include/exclude decision 0.20; '
     'unreported source of income 0.19',
     'Same, for the QC error NATURE (how the error happened): for example '
     'the item was known but the amount was wrong, or an include/exclude '
     'decision was wrong. Shares listed until 75% of the cases are covered.'),
    ('Share overissuance', 'percent', '100%',
     'Of the rule\'s national error cases, the share that were overissuances '
     '(the household was paid more than the correct amount).'),
    ('Share agency-caused', 'percent', '60%',
     'Of the rule\'s national error cases, the share QC coded as agency-caused '
     '(client-caused makes up nearly all of the rest).'),
    ('Share discovered in case file', 'percent', '34%',
     'Of the rule\'s national error cases, the share the QC reviewer found '
     'from the case record itself rather than from client contact or a fresh '
     'data match: a potential proxy for which errors a desk review can find.'),
    ('Share at certification', 'percent', '79%',
     'Of the rule\'s national error cases, the share that arose at the '
     'agency\'s certification or recertification action rather than later.'),
    ('Exact expression', 'text', 'children_i <= 0 & earned_by_hh_size > 526',
     'The rule\'s conditions in query form, using the constructed-variable '
     'names defined above. The expressions for all of the rules that have TRUE '
     'under "Include?" will show up in the "Step 4. Export Rules" tab. The '
     'Step 4 tab also adds the appropriate HH_size_n parameter to the '
     'expression.'),
]


def data_dictionary(wb, hdr, ft_hidden=True):
    """A visible tab documenting every Data column (the input fields a state
    supplies and the constructed model variables), then every column of the
    Step 3 rules tab. Returns {Step 3 header text: dictionary row} so the
    rules tab's headers can hyperlink to their definitions. `ft_hidden`
    False drops the word "hidden" from FederalTables references (a workbook
    that ships the sheet visible)."""
    def wording(txt):
        return txt if ft_hidden else txt.replace('hidden FederalTables',
                                                 'FederalTables')
    ws = wb.create_sheet(DICT_SHEET, wb.sheetnames.index(DATA_SHEET) + 1)
    ws.sheet_view.showGridLines = False
    blue = PatternFill('solid', fgColor='2F5496')
    gray = PatternFill('solid', fgColor='F2F2F2')
    wrap = Alignment(wrap_text=True, vertical='top')
    for cl, w in (('A', 30), ('B', 20), ('C', 26), ('D', 100)):
        ws.column_dimensions[cl].width = w
    ws.merge_cells('A1:D1')
    c = ws['A1']
    c.value = (f'Step 1: Data Dictionary for "{DATA_SHEET}" as well as Column '
               f'Definitions for "{BLENDED_SHEET}"')
    c.fill = blue; c.font = Font(bold=True, size=14, color='FFFFFF')
    ws.row_dimensions[1].height = 28

    def header(r, txt):
        ws.merge_cells(f'A{r}:D{r}')
        c = ws.cell(row=r, column=1, value=txt)
        c.fill = blue; c.font = Font(bold=True, color='FFFFFF'); c.alignment = wrap
        ws.row_dimensions[r].height = max(18, 15 * -(-len(txt) // 150))
        return r + 1

    def cols(r):
        for ci, t in enumerate(('column', 'data type', 'example', 'definition'), 1):
            c = ws.cell(row=r, column=ci, value=t)
            c.fill = gray; c.font = Font(bold=True, size=10)
        return r + 1

    def entry(r, name, typ, example, definition):
        ws.cell(row=r, column=1, value=name).font = Font(bold=True, size=10)
        ws.cell(row=r, column=2, value=typ).font = Font(size=10)
        ws.cell(row=r, column=3, value=example).font = Font(size=10)
        definition = wording(definition)
        c = ws.cell(row=r, column=4, value=definition)
        c.font = Font(size=10); c.alignment = wrap
        ws.row_dimensions[r].height = max(15, 13 * -(-len(definition) // 115))
        return r + 1

    r = header(3, f'Data you will need to input into the "{DATA_SHEET}" tab. To '
                  'establish some 1:1 correspondence, we cross-reference '
                  'definitions to the SNAP QC technical documentation, but be '
                  'sure to use uncorrected data (i.e., has not gone through '
                  'SNAP QC). The demo data included uses reconstructed '
                  'pre-QC-review values. Note that blank cells are treated as '
                  'missing (not zero). Some missing values or an entire column '
                  'missing is all right if the variable is less commonly used '
                  'in rules (e.g., CATEGORICALLY_ELIGIBLE, HOMELESS_FLAG, '
                  'NUM_ABAWD, MARRIED_FLAG, CHILD_SUPPORT_EXPENSES, '
                  'DEPENDENT_CARE_DEDUCTION, HOMELESS_DEDUCTION). As soon as '
                  'you paste in new data, you\'ll see the overall results at '
                  f'the top of the "Start Here" and the "{BLENDED_SHEET}" tabs.')
    r = cols(r)
    for name in RAW_COLS:
        typ, ex = RAW_TYPE.get(name, ('value', ''))
        r = entry(r, name, typ, ex, RAW_DESC.get(name, ''))
    r = header(r + 1, 'Constructed variables (gray block) — computed by formula from the '
                      'input fields; the rules reference these. Do not paste over them.')
    r = cols(r)
    for name in hdr:
        if name.startswith('_') or name not in FEAT_DESC:
            continue
        typ, ex = FEAT_TYPE.get(name, ('formula', ''))
        r = entry(r, name, typ, ex, FEAT_DESC[name])
    r += 1
    ws.merge_cells(f'A{r}:D{r}')
    c = ws.cell(row=r, column=1, value=wording(HELPER_NOTE))
    c.font = Font(size=9, color='808080')
    r += 2
    r = header(r, f'Columns on the "{BLENDED_SHEET}" tab — one row per column. The '
                  'first twelve recompute from the pasted data; the columns from '
                  '"Rule source pool" onward describe each rule as mined on NATIONAL '
                  'data and do not change when you paste. Click a column header on '
                  f'the "{BLENDED_SHEET}" tab to jump to its row here.')
    r = cols(r)
    step3_rows = {}
    for name, typ, ex, definition in STEP3_COLS:
        step3_rows[name] = r
        r = entry(r, name, typ, ex, definition)
    ws.freeze_panes = 'A2'
    return step3_rows


# ── Step 5.1 / 5.2: screen new cases, list the flagged case x rule pairs ─────
SCREEN_TABLE = 'ScreenData'
# same paste contract minus the outcome columns: new cases have no review
# outcome yet, and the corrected benefit / status only exist after a review
SCREEN_COLS = [c for c in RAW_COLS
               if c not in ('CORRECTED_BENEFIT_AMOUNT', 'STATUS', 'ERROR_AMOUNT')]
FLAG_CAP = 5000               # case x rule pairs displayed on Step 5.2
# Step 5.1 starts with a sample of the state's own FY2024 cases (Eric, 2026-11-05), so
# Steps 5.2.a and 5.2.b show something before a state pastes its own cases. The rows are
# from the Data tab's reconstructed (pre-QC-review) inputs, which validate() checks;
# FY2024 is a training year, so how these cases are flagged is not an out-of-sample result.
SCREEN_SAMPLE_N = int(os.environ.get('SNAP_SCREEN_SAMPLE', '200'))
SCREEN_SAMPLE_FY = 2024
SCREEN_SAMPLE_SEED = 20261105


def screening_tabs(wb, R, dat_hdr, prior_year=False, sample=None):
    """Step 5.1: a second input table with the Step 2 contract minus the
    outcome columns, the same feature formulas, and one hidden 0/1 column per
    rule (weighted by that rule's Include? flag). Step 5.2: one row per
    flagged case x rule pair, enumerated with a binary-search MATCH on the
    running pair count plus AGGREGATE for the j-th matching rule (pattern
    COM-verified 2026-08-18). Both tables auto-extend on paste."""
    from openpyxl.utils import get_column_letter
    bq = qref(BLENDED_SHEET)
    rules = read_delivery_tab(wb[BLENDED_SHEET])
    sel = selection_refs(wb, BLENDED_SHEET)
    nr = len(rules)
    assert nr and len(sel) == nr, 'rules tab / RuleFlags selection mismatch'

    helpers, feats = feature_formulas(R, SCREEN_TABLE, prior_year)
    feat_cols = [h for h in dat_hdr
                 if h in feats and h not in ('over_threshold', 'total_error_amount')]
    # SNAP_PRIORITY_SHEET=1 (2026-09-17, built for one state): four visible priority columns right after the inputs,
    # one hidden unweighted counting column per rule (_v = the rule's test, 0/1; _r = Include? x _v), a hidden
    # tie-broken score, and the Step 5.3 case priority list. OFF by default: the error-rate constants below were
    # measured for one state's rule list (all states FY2017-19) and must be re-measured for another rule set
    # (size_group_hit_curves.txt in the gitignored .build/ share-back folder) before the sheet ships to another state.
    PRIO_ON = os.environ.get('SNAP_PRIORITY_SHEET') == '1'
    PRIO = ['Rules flagging this case', 'Priority score', 'Priority rank', 'Priority rank in size group'] if PRIO_ON else []
    if PRIO_ON:
        hdr = (SCREEN_COLS + PRIO + feat_cols + [h for h, _ in helpers]
               + [f'_v{j + 1}' for j in range(nr)] + [f'_r{j + 1}' for j in range(nr)] + ['_hits', '_cum', '_ps', '_hship'])
        # the shipped rules (Include? = TRUE) come first on the rules tab (rule_selection sorts them first); their hit
        # count feeds the error-size multiplier below
        ship_flags = [wb[BLENDED_SHEET].cell(row=10 + j, column=12).value in (True, 'True', 'TRUE') for j in range(nr)]
        n_ship = sum(ship_flags)
        assert all(ship_flags[:n_ship]) and not any(ship_flags[n_ship:]), 'shipped rules must lead the rules tab'
    else:
        hdr = (SCREEN_COLS + feat_cols + [h for h, _ in helpers]
               + [f'_r{j + 1}' for j in range(nr)] + ['_hits', '_cum'])
    ws = wb.create_sheet(SCREEN_SHEET)
    yellow = PatternFill('solid', fgColor='FFFF99')
    gray = PatternFill('solid', fgColor='D9D9D9')
    for ci, name in enumerate(hdr, 1):
        c = ws.cell(row=1, column=ci, value=name)
        c.font = Font(bold=True)
        if name in SCREEN_COLS:
            c.fill = yellow
        elif name in PRIO:
            c.fill = PatternFill('solid', fgColor='C6E0B4')
        elif not name.startswith('_'):
            c.fill = gray
    hlet = lambda name: get_column_letter(hdr.index(name) + 1)
    # the single seeded row: its formulas define the table's calculated
    # columns, which Excel fills down when a state pastes cases
    for name, f in list(helpers) + [(n, feats[n]) for n in feat_cols]:
        ws.cell(row=2, column=hdr.index(name) + 1, value=f)
    for j, (conds, hh) in enumerate(rules):
        if PRIO_ON:
            ws.cell(row=2, column=hdr.index(f'_v{j + 1}') + 1,
                    value=(f'={rule_term(conds, hh, SCREEN_TABLE)}' if conds else '=0'))
            ws.cell(row=2, column=hdr.index(f'_r{j + 1}') + 1,
                    value=f'={sel[10 + j]}*{SCREEN_TABLE}[[#This Row],[_v{j + 1}]]')
        else:
            ws.cell(row=2, column=hdr.index(f'_r{j + 1}') + 1,
                    value=(f'={sel[10 + j]}*{rule_term(conds, hh, SCREEN_TABLE)}' if conds else '=0'))
    T5 = lambda col: f'{SCREEN_TABLE}[[#This Row],[{col}]]'
    if PRIO_ON:
      ws.cell(row=2, column=hdr.index('Rules flagging this case') + 1,
              value=f'=SUM({SCREEN_TABLE}[[#This Row],[_v1]:[_v{nr}]])')
      ws.cell(row=2, column=hdr.index('_hship') + 1,
              value=(f'=SUM({SCREEN_TABLE}[[#This Row],[_v1]:[_v{n_ship}]])' if n_ship else '=0'))
      # priority = error rate for that many flagging rules, for the case's household-size group, x benefit amount. The
      # rates are the error rates of cases flagged by exactly 1, 2, ... 7 and by 8 or more of the rules in this workbook
      # (36 yield + 138 counting rules) on public QC data the rules never saw (all states FY2017-19), by size group,
      # monotone-smoothed (size_group_hit_curves.txt; unflagged cases ran 0.05 / 0.09 / 0.09). Out of sample, size-specific
      # curves beat one pooled curve at a 0.5% budget ($48 vs $38 per case; score_variants_out_of_sample.txt). Zero when no
      # rule flags the case or the benefit amount is not a number.
      c = ws.cell(row=2, column=hdr.index('Priority score') + 1, value=(
          f'=IF(OR({T5("Rules flagging this case")}=0,NOT(ISNUMBER({T5("ORIGINAL_BENEFIT_AMOUNT")}))),0,'
          f'CHOOSE(MATCH({T5("hh_group")},{{"1","2-3","4+"}},0),'
          f'LOOKUP({T5("Rules flagging this case")},{{1,2,3,4,5,6,7,8}},{{0.12,0.18,0.18,0.26,0.32,0.36,0.37,0.37}}),'
          f'LOOKUP({T5("Rules flagging this case")},{{1,2,3,4,5,6,7,8}},{{0.15,0.21,0.21,0.21,0.21,0.27,0.28,0.40}}),'
          f'LOOKUP({T5("Rules flagging this case")},{{1,2,3,4,5,6,7,8}},{{0.15,0.18,0.21,0.22,0.23,0.24,0.24,0.24}}))'
          f'*{T5("ORIGINAL_BENEFIT_AMOUNT")}*1.085^MIN({T5("_hship")},3))'))
      # x 1.085 per flag from a shipped rule, capped at three: among error cases on the same public data (benefit and size
      # held fixed) each such flag multiplied the error amount by 1.065-1.085; observed 1.12 / 1.05 / 1.23 / 1.32 at 1-4
      # flags, 21 errors at 4 and 1 at 5, so the cap sits where the data end (severity_term_test.txt)
      c.number_format = '$#,##0'
      ws.cell(row=2, column=hdr.index('_ps') + 1,
              value=f'=IF({T5("Priority score")}>0,{T5("Priority score")}+ROW()/1E9,0)')
      ws.cell(row=2, column=hdr.index('Priority rank') + 1, value=(
          f'=IF({T5("Priority score")}=0,"",COUNTIF({SCREEN_TABLE}[_ps],">"&{T5("_ps")})+1)'))
      ws.cell(row=2, column=hdr.index('Priority rank in size group') + 1, value=(
          f'=IF({T5("Priority score")}=0,"",COUNTIFS({SCREEN_TABLE}[hh_group],{T5("hh_group")},'
          f'{SCREEN_TABLE}[_ps],">"&{T5("_ps")})+1)'))
    ws.cell(row=2, column=hdr.index('_hits') + 1,
            value=f'=SUM({SCREEN_TABLE}[[#This Row],[_r1]:[_r{nr}]])')
    ws.cell(row=2, column=hdr.index('_cum') + 1,
            value=f'=${hlet("_hits")}2+N(${hlet("_cum")}1)')
    for ci, name in enumerate(hdr, 1):
        if name in feats:
            ws.cell(row=2, column=ci).fill = gray
        if name in PRIO:
            ws.cell(row=2, column=ci).fill = PatternFill('solid', fgColor='E2EFDA')
            ws.column_dimensions[get_column_letter(ci)].width = 16
        if name.startswith('_'):
            ws.column_dimensions[get_column_letter(ci)].hidden = True
    # the FY2024 sample: input values in the yellow columns, row 2's formulas in every
    # other column (structured [#This Row] references, except the running count _cum)
    last = 2
    if sample is not None and len(sample):
        ns = len(sample)
        for ci, name in enumerate(hdr, 1):
            f2 = ws.cell(row=2, column=ci).value
            fill2 = ws.cell(row=2, column=ci).fill
            for k in range(ns):
                r = 2 + k
                if name in SCREEN_COLS:
                    v = sample[name].iloc[k]
                    ws.cell(row=r, column=ci, value=None if (isinstance(v, float) and np.isnan(v)) else v)
                elif f2 is not None and r > 2:
                    ws.cell(row=r, column=ci, value=(f'=${hlet("_hits")}{r}+N(${hlet("_cum")}{r - 1})'
                                                     if name == '_cum' else f2))
                    if name in feats or name in PRIO:
                        ws.cell(row=r, column=ci).fill = copy(fill2)
        last = 1 + ns
    make_table(ws, SCREEN_TABLE, f'A1:{get_column_letter(len(hdr))}{last}')
    ws.freeze_panes = 'B2'
    ws.cell(row=1, column=1).comment = Comment(
        (f'Rows 2-{1 + len(sample)} hold {len(sample)} randomly drawn FY{SCREEN_SAMPLE_FY} cases from the '
         'public QC data for this state, as an example, so the next tabs show results; delete those rows before '
         'pasting your own cases. ' if sample is not None and len(sample) else '') +
        'Optional: paste NEW cases to screen against the selected rules. Same '
        f'yellow input columns as the "{DATA_SHEET}" tab minus the outcome '
        'columns (new cases have no review outcome yet); definitions on the '
        f'"{DICT_SHEET}" tab. The gray columns are formulas — do not paste '
        f'over them. Flagged cases appear on the "{FLAGGED_SHEET}" tab' + (('; the green '
        'columns give each case a priority (how many rules flag it, counting rules set to FALSE '
        'included, times its benefit '
        f'amount), listed best-first on the "{PRIORITY_SHEET}" tab') if PRIO_ON else '') + '. NB '
        'bbce_state_i recomputes from the pasted rows themselves, so paste '
        'full years rather than a handful of cases.', 'snap_dashboard')

    # ── Step 5.2 ─────────────────────────────────────────────────────────────
    blue = PatternFill('solid', fgColor='2F5496')
    grayF = PatternFill('solid', fgColor='F2F2F2')
    wrap = Alignment(horizontal='left', vertical='top', wrap_text=True)
    wsf = wb.create_sheet(FLAGGED_SHEET)
    wsf.sheet_view.showGridLines = False
    for cl, w in {'A': 16, 'B': 12, 'C': 14, 'D': 9, 'E': 70}.items():
        wsf.column_dimensions[cl].width = w
    for cl in ('G', 'H', 'I'):
        wsf.column_dimensions[cl].hidden = True
    wsf.merge_cells('A1:E1')
    c = wsf['A1']; c.value = 'Flagged New Cases'
    c.fill = blue; c.font = Font(bold=True, size=16, color='FFFFFF')
    wsf.row_dimensions[1].height = 30
    wsf.merge_cells('A2:E2')
    c = wsf['A2']
    c.value = (f'One row per case x rule: every case pasted into the "{SCREEN_SHEET}" '
               'tab that a rule currently set to TRUE flags, with the rule that '
               f'flagged it. A case flagged by several rules appears once per rule. '
               f'Showing the first {FLAG_CAP:,} pairs; cell B3 holds the total.')
    c.fill = grayF; c.font = Font(size=12); c.alignment = wrap
    wsf.row_dimensions[2].height = 46
    wsf['A3'] = 'Flagged case x rule pairs:'
    wsf['A3'].font = Font(bold=True)
    wsf['B3'] = f'=SUM({SCREEN_TABLE}[_hits])'
    wsf['B3'].font = Font(bold=True)
    wsf['B3'].number_format = '#,##0'
    for ci, txt in enumerate(['Case ID', 'Household size', 'Benefit amount',
                              'Rule', 'What the rule says'], 1):
        c = wsf.cell(row=4, column=ci, value=txt)
        c.fill = grayF; c.font = Font(bold=True, size=10)
    RBLK = f'{SCREEN_TABLE}[[_r1]:[_r{nr}]]'
    for k in range(1, FLAG_CAP + 1):
        r = 4 + k
        g = f'ROW()-4'
        wsf.cell(row=r, column=7, value=(
            f'=IF({g}>$B$3,"",IFERROR(MATCH({g}-1,{SCREEN_TABLE}[_cum],1),0)+1)'))
        wsf.cell(row=r, column=8, value=(
            f'=IF($G{r}="","",{g}-(INDEX({SCREEN_TABLE}[_cum],$G{r})'
            f'-INDEX({SCREEN_TABLE}[_hits],$G{r})))'))
        wsf.cell(row=r, column=9, value=(
            f'=IF($G{r}="","",_xlfn.AGGREGATE(15,6,'
            f'(COLUMN({RBLK})-COLUMN({SCREEN_TABLE}[_r1])+1)'
            f'/(INDEX({RBLK},$G{r},0)>0),$H{r}))'))
        wsf.cell(row=r, column=1, value=(
            f'=IF($I{r}="","",INDEX({SCREEN_TABLE}[CASE_ID],$G{r}))'))
        wsf.cell(row=r, column=2, value=(
            f'=IF($I{r}="","",INDEX({SCREEN_TABLE}[HOUSEHOLD_SIZE],$G{r}))'))
        c = wsf.cell(row=r, column=3, value=(
            f'=IF($I{r}="","",INDEX({SCREEN_TABLE}[ORIGINAL_BENEFIT_AMOUNT],$G{r}))'))
        c.number_format = '$#,##0'
        wsf.cell(row=r, column=4, value=(
            f'=IF($I{r}="","",INDEX({bq}!$A$10:$A${9 + nr},$I{r}))'))
        c = wsf.cell(row=r, column=5, value=(
            f'=IF($I{r}="","",INDEX({bq}!$C$10:$C${9 + nr},$I{r}))'))
        c.font = Font(size=10)
    wsf.freeze_panes = 'A5'

    if not PRIO_ON:
        return nr

    # ── Step 5.3 (2026-09-17): every pasted case with a priority > 0, best first ─
    PRIO_CAP = 1000
    wsp = wb.create_sheet(PRIORITY_SHEET)
    wsp.sheet_view.showGridLines = False
    for cl, w in {'A': 8, 'B': 16, 'C': 12, 'D': 14, 'E': 14, 'F': 14, 'G': 18}.items():
        wsp.column_dimensions[cl].width = w
    for cl in ('I', 'J'):
        wsp.column_dimensions[cl].hidden = True
    wsp.merge_cells('A1:G1')
    c = wsp['A1']; c.value = 'Case Priority List'
    c.fill = blue; c.font = Font(bold=True, size=16, color='FFFFFF')
    wsp.row_dimensions[1].height = 30
    wsp.merge_cells('A2:G2')
    c = wsp['A2']
    c.value = (f'Every case pasted into the "{SCREEN_SHEET}" tab that at least one rule flags, best first. '
               'Priority = the error rate for that many flagging rules, times the benefit amount. On public QC data '
               'the rules never saw (all states, FY2017-19), the error rate rose with the number of rules in this workbook flagging a case: '
               'for size 4+ households from 0.15 (one rule) to 0.24 (six or more); for size 2-3 from 0.15 to 0.40 (eight or more); '
               'for one-person households from 0.12 to 0.37 (seven or more); against 0.05 to 0.09 for cases no rule '
               'flagged. Each flag from a rule set to TRUE also raises the expected size of an error by about 8%, up to three '
               'flags, because on the same data those rules pointed to larger errors. '
               'The size of an error tracks the benefit amount. Every rule in the list adds to the number '
               'flagging a case, whatever its Include? setting: rules set to FALSE act as counting rules and do not '
               'appear on Step 5.2 by themselves. To review a share of your caseload, take the '
               f'rows down to where column G reaches that share. Showing the first {PRIO_CAP:,} cases.')
    c.fill = grayF; c.font = Font(size=12); c.alignment = wrap
    wsp.row_dimensions[2].height = 96
    wsp['A3'] = 'Cases with a priority:'
    wsp['A3'].font = Font(bold=True)
    wsp['B3'] = f'=COUNTIF({SCREEN_TABLE}[_ps],">0")'
    wsp['B3'].font = Font(bold=True); wsp['B3'].number_format = '#,##0'
    wsp['D3'] = 'Cases pasted:'
    wsp['D3'].font = Font(bold=True)
    wsp['E3'] = f'=COUNTA({SCREEN_TABLE}[CASE_ID])'
    wsp['E3'].font = Font(bold=True); wsp['E3'].number_format = '#,##0'
    for ci, txt in enumerate(['Rank', 'Case ID', 'Household size', 'Benefit amount', 'Rules flagging',
                              'Priority score', 'Share of pasted cases (this row and above)'], 1):
        c = wsp.cell(row=4, column=ci, value=txt)
        c.fill = grayF; c.font = Font(bold=True, size=10); c.alignment = wrap
    wsp.row_dimensions[4].height = 32
    for k in range(1, PRIO_CAP + 1):
        r = 4 + k
        wsp.cell(row=r, column=9, value=f'=IF(ROW()-4>$B$3,"",LARGE({SCREEN_TABLE}[_ps],ROW()-4))')
        wsp.cell(row=r, column=10, value=f'=IF($I{r}="","",MATCH($I{r},{SCREEN_TABLE}[_ps],0))')
        wsp.cell(row=r, column=1, value=f'=IF($J{r}="","",ROW()-4)')
        wsp.cell(row=r, column=2, value=f'=IF($J{r}="","",INDEX({SCREEN_TABLE}[CASE_ID],$J{r}))')
        wsp.cell(row=r, column=3, value=f'=IF($J{r}="","",INDEX({SCREEN_TABLE}[HOUSEHOLD_SIZE],$J{r}))')
        c = wsp.cell(row=r, column=4, value=f'=IF($J{r}="","",INDEX({SCREEN_TABLE}[ORIGINAL_BENEFIT_AMOUNT],$J{r}))')
        c.number_format = '$#,##0'
        wsp.cell(row=r, column=5, value=f'=IF($J{r}="","",INDEX({SCREEN_TABLE}[Rules flagging this case],$J{r}))')
        c = wsp.cell(row=r, column=6, value=f'=IF($J{r}="","",INDEX({SCREEN_TABLE}[Priority score],$J{r}))')
        c.number_format = '$#,##0'
        c = wsp.cell(row=r, column=7, value=f'=IF($J{r}="","",(ROW()-4)/$E$3)')
        c.number_format = '0.0%'
    wsp.freeze_panes = 'A5'
    return nr


def share_tab(wb, state_name):
    """Step 6: aggregate per-rule performance on the pasted Step 2 data, in a
    block a state can copy back to us — every rule alone (independent of
    Include?), with the denominators that make results poolable across
    states, plus the ineligible-household catches the public files can never
    show (STATUS = 4)."""
    bq = qref(BLENDED_SHEET)
    rules_ws = wb[BLENDED_SHEET]
    rules = read_delivery_tab(rules_ws)
    # SNAP_SUPPRESS_SMALL=1: every count cell self-suppresses (0 shows 0,
    # 1-9 shows "-", 10+ shows the number) so the state can share the tab
    # without a small-cell review; ratio cells built on a suppressed
    # errors-caught count show "-" too, or they would reveal it
    suppress = os.environ.get('SNAP_SUPPRESS_SMALL') == '1'

    def cens(expr):
        if not suppress:
            return f'={expr}'
        return f'=IF({expr}=0,0,IF({expr}<10,"-",{expr}))'
    blue = PatternFill('solid', fgColor='2F5496')
    grayF = PatternFill('solid', fgColor='F2F2F2')
    yellow = PatternFill('solid', fgColor='FFFF99')
    orange = PatternFill('solid', fgColor='F8CBAD')
    wrap = Alignment(horizontal='left', vertical='top', wrap_text=True)
    ws = wb.create_sheet(SHARE_SHEET)
    ws.sheet_view.showGridLines = False
    for cl, w in {'A': 30, 'B': 9, 'C': 60, 'D': 11, 'E': 12, 'F': 11,
                  'G': 11, 'H': 18, 'I': 16}.items():
        ws.column_dimensions[cl].width = w
    ws.merge_cells('A1:I1')
    c = ws['A1']; c.value = f'Share aggregate results back — {state_name}'
    c.fill = blue; c.font = Font(bold=True, size=16, color='FFFFFF')
    ws.row_dimensions[1].height = 30
    ws.merge_cells('A2:I2')
    c = ws['A2']
    # wording from Eric's WA edits 2026-08-23
    c.value = ('Optional: this tab displays aggregate performance of every rule on the '
               f'data pasted into the "{DATA_SHEET}" tab. If you want a refined list '
               'of rules based on performance with your internal data, send these '
               'aggregate numbers back to us and we\'ll send you new rules. This will '
               'also help us improve the models and rules for other states. Fill in '
               'the yellow cells so we know what the numbers cover. If you have more '
               'than one kind of review data (for example QC and QA), paste each set '
               f'into the "{DATA_SHEET}" tab in turn and send us this tab\'s results '
               'separately for each, noting in the yellow cell which data it covers. '
               'Ineligible cases '
               'are not included in the public QC sample, which is why we want a '
               'separate count of them and which rule might capture them. To send the '
               'results back to us, please copy / paste the whole sheet into a new '
               'excel workbook (paste as values). See the "Start Here" tab for more '
               'background and our contact information.')
    if suppress:
        c.value += (' Small cells are suppressed automatically: a count of '
                    '0 shows as 0, counts of 1-9 show as "-", and counts of '
                    '10 or more are shown.')
    c.fill = grayF; c.font = Font(size=12); c.alignment = wrap
    ws.row_dimensions[2].height = 80
    meta = [('State', state_name, False),
            ('Fiscal years pasted into Step 2 (e.g., 2025-2026)', '', True),
            ('Data pasted (QC / QA / pre-auth / other)', '', True)]
    for i, (label, val, editable) in enumerate(meta):
        r = 4 + i
        ws.cell(row=r, column=1, value=label).font = Font(bold=True)
        c = ws.cell(row=r, column=2, value=val)
        ws.merge_cells(start_row=r, start_column=2, end_row=r, end_column=3)
        if editable:
            c.fill = yellow
    dv = DataValidation(type='list',
                        formula1='"QC review data,QA review data,pre-auth data,other"',
                        allow_blank=True)
    ws.add_data_validation(dv)
    dv.add('B6')
    err_dollar = (f'SUMIFS({TABLE}[total_error_amount],'
                  f'{TABLE}[over_threshold],1)')
    dens = [('Total cases', cens(f'COUNTA({TABLE}[CASE_ID])'), '#,##0'),
            ('Error cases', cens(f'COUNTIF({TABLE}[over_threshold],1)'),
             '#,##0'),
            ('Error $', (f'=IF($B$9="-","-",{err_dollar})' if suppress
                         else f'={err_dollar}'), '$#,##0'),
            ('Ineligible-household cases (STATUS = 4)',
             cens(f'COUNTIF({TABLE}[STATUS],4)'), '#,##0')]
    for i, (label, f, fmt) in enumerate(dens):
        r = 8 + i
        ws.cell(row=r, column=1, value=label).font = Font(bold=True)
        c = ws.cell(row=r, column=2, value=f)
        c.fill = orange; c.number_format = fmt
    # 'Average error $ per flagged case' (Eric 2026-09-16): error dollars caught
    # divided by cases flagged, the same quantity Step 3 shows as 'Expected
    # error $ by case'; blank when the rule flags nothing
    hdrs = ['Rule', 'HH size', 'What the rule says', 'Flagged', 'Errors caught',
            'Precision', '$ Recall', 'Ineligible households flagged (STATUS=4)',
            'Average error $ per flagged case']
    HR = 13
    for ci, txt in enumerate(hdrs, 1):
        c = ws.cell(row=HR, column=ci, value=txt)
        c.fill = grayF; c.font = Font(bold=True, size=10)
    tot_ed = f'SUMIFS({TABLE}[total_error_amount],{TABLE}[over_threshold],1)'
    r = HR
    for j, (conds, hh) in enumerate(rules):
        # the benefit check is left out: we don't ask states to send it back
        # (Eric, 2026-11-09)
        if conds is not None and any(v == CHECK_VAR for v, _, _ in conds):
            continue
        r += 1
        src = 10 + j
        # rule id / stratum / plain text are static on the rules tab — copy
        # the values so this block pastes cleanly as text
        ws.cell(row=r, column=1, value=rules_ws.cell(row=src, column=1).value)
        ws.cell(row=r, column=2, value=rules_ws.cell(row=src, column=2).value)
        c = ws.cell(row=r, column=3, value=rules_ws.cell(row=src, column=3).value)
        c.font = Font(size=10); c.alignment = wrap
        if conds is None:
            continue
        n = countifs(conds, hh)
        e = countifs(conds, hh, extra=f'{TABLE}[over_threshold],1')
        d = countifs(conds, hh, extra=f'{TABLE}[over_threshold],1',
                     col='total_error_amount', fn='SUMIFS')
        i4 = countifs(conds, hh, extra=f'{TABLE}[STATUS],4')
        # a suppressed errors-caught cell ("-") must blank both ratios; a
        # suppressed Flagged with a visible 0 errors still shows 0% (errors
        # caught, being <= Flagged, is only suppressed when it is 1-9)
        prec = (f'=IF($E{r}="-","-",IFERROR($E{r}/$D{r},0))' if suppress
                else f'=IFERROR($E{r}/$D{r},0)')
        drec = (f'=IF($E{r}="-","-",IFERROR({d}/{tot_ed},0))' if suppress
                else f'=IFERROR({d}/{tot_ed},0)')
        # average error $ per flagged case: dollars caught / cases flagged,
        # from the raw counts (not the displayed cells); blank when nothing
        # is flagged, $0 when flagged cases hold no error
        avg = (f'=IF($E{r}="-","-",IFERROR({d}/({n}),""))' if suppress
               else f'=IFERROR({d}/({n}),"")')
        for ci, (f, fmt) in enumerate([
                (cens(n), '#,##0'), (cens(e), '#,##0'),
                (prec, '0.0%'), (drec, '0.0%'),
                (cens(i4), '#,##0'), (avg, '$#,##0')], 4):
            c = ws.cell(row=r, column=ci, value=f)
            c.number_format = fmt
    ws.freeze_panes = f'A{HR + 1}'
    return r - HR


# ── feature inputs: which raw columns each feature needs ─────────────────────
# Blank means MISSING, never zero: a feature only computes for a case when
# every input it needs holds a number on that row; otherwise the feature goes
# blank and no rule condition can match it (mirroring the R pipeline, where a
# missing value never matches). Deleting a whole input column therefore
# disables every rule that needs it. The demo block carries the research
# frame's reconstructed values with its zero-imputation already applied, so
# the shipped figures are unchanged. The QC outcome features are guarded
# (2026-08-18; ERROR_AMOUNT added 2026-11-10): a case with no ERROR_AMOUNT and
# either benefit amount missing gets a blank error amount and a blank
# over-threshold flag, so it counts as neither an error nor a clean case.
# Modeling year: pasted dollar amounts are in each case's own review-year
# dollars, and the workbook repeats the munging script's CPI step itself. The benefit ratios (rawben_rel_max,
# unc_rawben_rel_max) and the SUA tier come from the pasted amounts with the
# review year's tables, as the munging computes them before the CPI step.
# Every other dollar feature is inflated to MODELING_YEAR by fiscal year
# (cpi_inflate(): FLOOR(x * cpi[MODELING_YEAR] / cpi[review year]), with a
# positive medical amount below the modeling year's SMD raised to it and a
# tier-2 utility amount set to the modeling year's SUA) and uses the
# modeling year's standard deduction, shelter cap and homeless standard.
# The validation gate compares every feature with the frame's canonical
# column, so a drift from the munging script fails the build.
MODELING_YEAR = 2026
# SUA tier 2 = utility costs within this many dollars of the review year's
# heating/cooling standard, or above it (features.R add_sua_tier tolerance)
SUA_TOLERANCE = 10
# last year's tables tried on a case whose inputs miss the issued benefit, in
# the munging's order (combn over maximum allotment, standard deduction, shelter cap)
PRIOR_YEAR_SETS = [('max',), ('std',), ('sh',), ('max', 'std'), ('max', 'sh'),
                   ('std', 'sh'), ('max', 'std', 'sh')]
BEN_INPUTS = ['REVIEW_FISCAL_YEAR', 'HOUSEHOLD_SIZE', 'EARNED_INCOME',
              'UNEARNED_INCOME', 'MEDICAL_DEDUCTION', 'DEPENDENT_CARE_DEDUCTION',
              'CHILD_SUPPORT_EXPENSES', 'HOMELESS_DEDUCTION', 'RENT',
              'UTILITY_COSTS', 'NUM_ELDERLY', 'NUM_DISABLED']
FEATURE_INPUTS = {
    'fiscal_year': ['REVIEW_FISCAL_YEAR'],
    'hh_size_raw': ['HOUSEHOLD_SIZE'],
    'hh_group': ['HOUSEHOLD_SIZE'],
    'HH_size_n': ['HOUSEHOLD_SIZE'],
    'bbce_state_i': ['REVIEW_FISCAL_YEAR', 'CATEGORICALLY_ELIGIBLE'],
    'children_i': ['NUM_CHILDREN'],
    'elderly_disabled_i': ['NUM_ELDERLY', 'NUM_DISABLED'],
    'expedited_i': ['EXPEDITED'],
    'homeless': ['HOMELESS_FLAG'],
    'married': ['MARRIED_FLAG'],
    'medical_deductions': ['MEDICAL_DEDUCTION', 'REVIEW_FISCAL_YEAR'],
    'months_since_cert_n': ['MONTHS_SINCE_CERT'],
    'percent_abawd': ['NUM_ABAWD', 'HOUSEHOLD_SIZE'],
    'earned_by_hh_size': ['EARNED_INCOME', 'HOUSEHOLD_SIZE', 'REVIEW_FISCAL_YEAR'],
    'unearned_by_hh_size': ['UNEARNED_INCOME', 'HOUSEHOLD_SIZE', 'REVIEW_FISCAL_YEAR'],
    'gross_by_hh_size': ['EARNED_INCOME', 'UNEARNED_INCOME', 'HOUSEHOLD_SIZE',
                         'REVIEW_FISCAL_YEAR'],
    'rawben_rel_max': BEN_INPUTS,
    'unc_rawben_rel_max': BEN_INPUTS,
    'shelter_expenses_by_hh_size': ['RENT', 'UTILITY_COSTS', 'HOUSEHOLD_SIZE',
                                    'REVIEW_FISCAL_YEAR'],
    'total_deductions_by_hh_size': BEN_INPUTS,
    'utilities': ['UTILITY_COSTS', 'REVIEW_FISCAL_YEAR'],
    'utilities_sua': ['UTILITY_COSTS', 'REVIEW_FISCAL_YEAR'],
    # the error amount needs ERROR_AMOUNT or else the benefit pair; the formula
    # itself blanks a case with neither (_erramt in feature_formulas)
    'over_threshold': ['REVIEW_FISCAL_YEAR'],
    'benefit_calc_off': BEN_INPUTS + ['ORIGINAL_BENEFIT_AMOUNT'],
}
# the shipped sample's case IDs carry this prefix. benefit_calc_off is blank on
# those rows (Step 2 and the Step 5.1 sample): their inputs are reconstructed
# from review findings, so a recomputation gap there mostly marks a failed
# reconstruction (611 non-520 error cases nationally, FY2022-24), not an agency
# miscalculation. A state's own pre-QC records carry no prefix and are scored
# (Eric, 2026-11-10); Step 3's rule text quotes benefit_check_national.csv.
SAMPLE_PREFIX = 'SAMPLE-'


def T(col, table=TABLE):
    return f'{table}[[#This Row],[{col}]]'


def feature_formulas(R, table=TABLE, prior_year=False):
    """name -> formula for every feature the current delivery vocabulary uses,
    mirroring 1_data_munging_..._for_using_public_qc_data.R. Helpers are
    prefixed '_c_'; order matters (left to right). Each feature carries a
    per-row guard (FEATURE_INPUTS): a case missing any input the feature
    needs gets a blank, never a zero, so no rule condition can match it.
    `table` parameterizes the structured references so the Step 5.1
    screening table reuses the exact same formulas (2026-08-18).
    `prior_year` adds the last-year's-tables helpers (states.py
    prior_year_tables); off, the benefit ratios use the review-year chain."""
    T = lambda col: f'{table}[[#This Row],[{col}]]'   # noqa: E731 — shadow on purpose
    sz = f'MIN(MAX({T("HOUSEHOLD_SIZE")},1),20)'
    hh = f'MAX({T("HOUSEHOLD_SIZE")},1)'
    fy1 = f'{T("_c_fy")}-1'
    orig = T('ORIGINAL_BENEFIT_AMOUNT')
    # QC's error amount (AMTERR); |RAWBEN - FSBEN| if blank; blank if both are
    ea, corr = T('ERROR_AMOUNT'), T('CORRECTED_BENEFIT_AMOUNT')
    _erramt = (f'IF(ISNUMBER({ea}),ROUND(ABS({ea}),0),'
               f'IF(COUNT({orig},{corr})=2,ROUND(ABS({orig}-{corr}),0),""))')
    minben = (f'IF({T("HOUSEHOLD_SIZE")}<3,'
              f'INDEX({R["MINAL"]},MATCH({T("_c_fy")},{R["YEARS"]},1)),0)')

    def uncapped(netbs, maxsh, benmax):
        """the uncapped benefit from these helper columns (the _c_sltded ->
        _c_netan -> _c_benunc chain in one expression)"""
        slt = (f'IF({T("HOMELESS_DEDUCTION")}>0,0,MIN(MAX({T("RENT")}+{T("UTILITY_COSTS")}'
               f'-MAX({T(netbs)}*0.5,0),0),{T(maxsh)}))')
        netan = f'_xlfn.FLOOR.MATH({T(netbs)}-({slt}+{T("HOMELESS_DEDUCTION")}))'
        return f'_xlfn.FLOOR.MATH({T(benmax)}-0.3*{netan})'
    # (net income, shelter cap, maximum) helper columns for each PRIOR_YEAR_SETS entry
    py_cols = [('_c_netbs_p' if 'std' in s else '_c_netbs', '_c_maxsh_p' if 'sh' in s else '_c_maxsh',
                '_c_benmax_p' if 'max' in s else '_c_benmax') for s in PRIOR_YEAR_SETS]
    # last year's tables (munging Step 7 "prior_year_tables"; mirrored in
    # mirror_features), on for states.py prior_year_tables states only: when
    # the pasted amounts miss the issued benefit with the review year's maximum
    # allotment, standard deduction and shelter cap, try last year's
    # (PRIOR_YEAR_SETS order) and keep the first that hits it exactly.
    # _c_pyk = the combination used (0 = none).
    fin = '_f' if prior_year else ''     # final benefit columns
    prior_helpers = [
        ('_c_stdded_p', f'=INDEX({R["SDBLK"]},MATCH({fy1},{R["SDYRS"]},1),{sz})'
                        f'-INDEX({R["SDOFF"]},MATCH({fy1},{R["SDYRS"]},1))'),
        ('_c_benmax_p', f'=INDEX({R["MABLK"]},MATCH({fy1},{R["MAYRS"]},1),{sz})'),
        ('_c_maxsh_p', f'=IF({T("_c_eld")}=1,1000000000,'
                       f'INDEX({R["MAXSH"]},MATCH({fy1},{R["YEARS"]},1)))'),
        ('_c_netbs_p', f'={T("_c_gross")}-({T("_c_ernded")}+{T("DEPENDENT_CARE_DEDUCTION")}'
                       f'+{T("MEDICAL_DEDUCTION")}+{T("CHILD_SUPPORT_EXPENSES")}+{T("_c_stdded_p")})'),
        *[(f'_c_pyu{k}', '=' + uncapped(*cols)) for k, cols in enumerate(py_cols, 1)],
        ('_c_pyk',     f'=IFERROR(IF(OR(NOT(ISNUMBER({orig})),{T("_c_benrec")}={orig}),0,'
                       + ''.join(f'IF(MIN(MAX({T(f"_c_pyu{k}")},{minben}),{T(cols[2])})={orig},{k},'
                                 for k, cols in enumerate(py_cols, 1))
                       + '0' + ')' * len(py_cols) + '),0)'),
        ('_c_benmax_f', f'=CHOOSE({T("_c_pyk")}+1,{T("_c_benmax")},'
                        + ','.join(T(cols[2]) for cols in py_cols) + ')'),
        ('_c_benunc_f', f'=CHOOSE({T("_c_pyk")}+1,{T("_c_benunc")},'
                        + ','.join(T(f'_c_pyu{k}') for k in range(1, len(py_cols) + 1)) + ')'),
        ('_c_benrec_f', f'=MIN(MAX({T("_c_benunc_f")},{minben}),{T("_c_benmax_f")})'),
    ]
    helpers = [
        ('_c_fy',      f'={T("REVIEW_FISCAL_YEAR")}'),
        ('_c_eld',     f'=IF({T("NUM_ELDERLY")}+{T("NUM_DISABLED")}>0,1,0)'),
        ('_c_gross',   f'={T("EARNED_INCOME")}+{T("UNEARNED_INCOME")}'),
        # _xlfn. prefix: post-2007 functions written straight into the XML
        # need it, or Excel renders #NAME?
        ('_c_ernded',  f'=_xlfn.FLOOR.MATH({T("EARNED_INCOME")}*0.2)'),
        # -- nominal chain: the pasted review-year amounts with the review
        # year's tables (munging calculate_raw_benefits before the CPI step);
        # feeds the two benefit ratios.
        # the federal standard deduction for the year x size, less the
        # FederalTables state_offset column (0 except where states.py sets a
        # std_ded_offset_col: Illinois), mirroring get_standard_deduction()
        ('_c_stdded',  f'=INDEX({R["SDBLK"]},MATCH({T("_c_fy")},{R["SDYRS"]},1),{sz})'
                       f'-INDEX({R["SDOFF"]},MATCH({T("_c_fy")},{R["SDYRS"]},1))'),
        ('_c_benmax',  f'=INDEX({R["MABLK"]},MATCH({T("_c_fy")},{R["MAYRS"]},1),{sz})'),
        ('_c_netbs',   f'={T("_c_gross")}-({T("_c_ernded")}+{T("DEPENDENT_CARE_DEDUCTION")}'
                       f'+{T("MEDICAL_DEDUCTION")}+{T("CHILD_SUPPORT_EXPENSES")}+{T("_c_stdded")})'),
        ('_c_maxsh',   f'=IF({T("_c_eld")}=1,1000000000,'
                       f'INDEX({R["MAXSH"]},MATCH({T("_c_fy")},{R["YEARS"]},1)))'),
        # NB: the munging script does NOT floor the shelter deduction; only the
        # net incomes and the benefit are floored (calculate_raw_benefits)
        # no excess shelter deduction with the homeless shelter deduction
        ('_c_sltded',  f'=IF({T("HOMELESS_DEDUCTION")}>0,0,MIN(MAX({T("RENT")}+{T("UTILITY_COSTS")}'
                       f'-MAX({T("_c_netbs")}*0.5,0),0),{T("_c_maxsh")}))'),
        ('_c_netan',   f'=_xlfn.FLOOR.MATH({T("_c_netbs")}-({T("_c_sltded")}'
                       f'+{T("HOMELESS_DEDUCTION")}))'),
        ('_c_benunc',  f'=_xlfn.FLOOR.MATH({T("_c_benmax")}-0.3*{T("_c_netan")})'),
        ('_c_benrec',  f'=MIN(MAX({T("_c_benunc")},{minben}),{T("_c_benmax")})'),
        *(prior_helpers if prior_year else []),
        # SUA tier on the pasted amount against the review year's standard
        # (add_sua_tier runs before the CPI step): 2 within SUA_TOLERANCE of
        # the standard or above it; blank when the year has no published
        # standard, mirroring the NA tier in features.R
        ('_c_tier',    f'=IF({T("UTILITY_COSTS")}<=0,0,IF('
                       f'INDEX({R["SUAMAX"]},MATCH({T("_c_fy")},{R["SUAYRS"]},0))'
                       f'<=0,"",IF({T("UTILITY_COSTS")}+{SUA_TOLERANCE}'
                       f'<INDEX({R["SUAMAX"]},MATCH({T("_c_fy")},{R["SUAYRS"]},0)),1,2)))'),
        # -- CPI step (munging cpi_inflate block): amounts inflated to the
        # modeling year by fiscal year, then deductions with that year's
        # tables. A review year past the last cpi row uses the last row.
        ('_c_cpif',    f'=INDEX({R["CPI"]},MATCH({R["MODYR"]},{R["CPIYRS"]},1))'
                       f'/INDEX({R["CPI"]},MATCH({T("_c_fy")},{R["CPIYRS"]},1))'),
        ('_c_earn_i',  f'=_xlfn.FLOOR.MATH({T("EARNED_INCOME")}*{T("_c_cpif")})'),
        ('_c_unearn_i', f'=_xlfn.FLOOR.MATH({T("UNEARNED_INCOME")}*{T("_c_cpif")})'),
        ('_c_dep_i',   f'=_xlfn.FLOOR.MATH({T("DEPENDENT_CARE_DEDUCTION")}*{T("_c_cpif")})'),
        ('_c_cs_i',    f'=_xlfn.FLOOR.MATH({T("CHILD_SUPPORT_EXPENSES")}*{T("_c_cpif")})'),
        ('_c_rent_i',  f'=_xlfn.FLOOR.MATH({T("RENT")}*{T("_c_cpif")})'),
        # a positive medical amount below the modeling year's standard medical
        # deduction is raised to it, not inflated (0 = the state has no SMD)
        ('_c_smd',     f'=INDEX({R["SMD"]},MATCH({R["MODYR"]},{R["SMDYRS"]},0))'),
        ('_c_med_i',   f'=IF(AND({T("_c_smd")}>0,{T("MEDICAL_DEDUCTION")}>0,'
                       f'{T("MEDICAL_DEDUCTION")}<{T("_c_smd")}),_xlfn.FLOOR.MATH({T("_c_smd")}),'
                       f'_xlfn.FLOOR.MATH({T("MEDICAL_DEDUCTION")}*{T("_c_cpif")}))'),
        # a tier-2 utility amount is set to the modeling year's SUA, not
        # inflated; with no modeling-year SUA R leaves it missing (blank here)
        ('_c_util_i',  f'=IF({T("_c_tier")}=2,IF(INDEX({R["SUAMAX"]},MATCH({R["MODYR"]},'
                       f'{R["SUAYRS"]},0))>0,_xlfn.FLOOR.MATH(INDEX({R["SUAMAX"]},'
                       f'MATCH({R["MODYR"]},{R["SUAYRS"]},0))),""),'
                       f'_xlfn.FLOOR.MATH({T("UTILITY_COSTS")}*{T("_c_cpif")}))'),
        ('_c_hless_i', f'=IF({T("HOMELESS_DEDUCTION")}>0,'
                       f'INDEX({R["HLSTD"]},MATCH({R["MODYR"]},{R["CPIYRS"]},1)),'
                       f'{T("HOMELESS_DEDUCTION")})'),
        ('_c_stdded_i', f'=INDEX({R["SDBLK"]},MATCH({R["MODYR"]},{R["SDYRS"]},1),{sz})'
                        f'-INDEX({R["SDOFF"]},MATCH({R["MODYR"]},{R["SDYRS"]},1))'),
        ('_c_ernded_i', f'=_xlfn.FLOOR.MATH({T("_c_earn_i")}*0.2)'),
        ('_c_gross_i', f'={T("_c_earn_i")}+{T("_c_unearn_i")}'),
        ('_c_netbs_i', f'={T("_c_gross_i")}-({T("_c_ernded_i")}+{T("_c_dep_i")}'
                       f'+{T("_c_med_i")}+{T("_c_cs_i")}+{T("_c_stdded_i")})'),
        ('_c_maxsh_i', f'=IF({T("_c_eld")}=1,1000000000,'
                       f'INDEX({R["MAXSH"]},MATCH({R["MODYR"]},{R["YEARS"]},1)))'),
        ('_c_sltded_i', f'=IF({T("HOMELESS_DEDUCTION")}>0,0,MIN(MAX({T("_c_rent_i")}+{T("_c_util_i")}'
                        f'-MAX({T("_c_netbs_i")}*0.5,0),0),{T("_c_maxsh_i")}))'),
    ]
    # a row with blank inputs must never surface an ERROR cell: the year
    # lookups return #N/A on a blank fiscal year and cascade down the chain
    # (seen on Step 5.1's empty seeded row, 2026-08-18). IFERROR blanks the
    # helper instead; with complete inputs it is a no-op (the validation
    # gate re-verifies), and the guarded features ignore blank helpers.
    helpers = [(n, f'=IFERROR({f[1:]},"")') for n, f in helpers]
    feats = {
        'fiscal_year': f'={T("REVIEW_FISCAL_YEAR")}',
        'hh_size_raw': f'={T("HOUSEHOLD_SIZE")}',
        'hh_group':    f'=IF({T("HOUSEHOLD_SIZE")}>=4,"4+",'
                       f'IF({T("HOUSEHOLD_SIZE")}>=2,"2-3","1"))',
        'HH_size_n':   f'={T("HOUSEHOLD_SIZE")}',
        'bbce_state_i':
            # state-year regime flag: share of the year's cases categorically
            # eligible reaching 0.5 (munging script, 2026-08-13 decision)
            f'=IF(COUNTIFS({table}[REVIEW_FISCAL_YEAR],{T("REVIEW_FISCAL_YEAR")},'
            f'{table}[CATEGORICALLY_ELIGIBLE],1)'
            f'/COUNTIFS({table}[REVIEW_FISCAL_YEAR],{T("REVIEW_FISCAL_YEAR")})>=0.5,1,0)',
        'children_i':  f'=IF({T("NUM_CHILDREN")}>0,1,0)',
        'elderly_disabled_i': f'={T("_c_eld")}',
        'expedited_i': f'={T("EXPEDITED")}',
        'homeless':    f'={T("HOMELESS_FLAG")}',
        'married':     f'={T("MARRIED_FLAG")}',
        'medical_deductions':  f'={T("_c_med_i")}',
        'months_since_cert_n': f'={T("MONTHS_SINCE_CERT")}',
        'percent_abawd': f'={T("NUM_ABAWD")}/{hh}',
        'earned_by_hh_size':   f'={T("_c_earn_i")}/{hh}',
        'unearned_by_hh_size': f'={T("_c_unearn_i")}/{hh}',
        'gross_by_hh_size':    f'={T("_c_gross_i")}/{hh}',
        'rawben_rel_max':      f'={T(f"_c_benrec{fin}")}/{T(f"_c_benmax{fin}")}',
        'shelter_expenses_by_hh_size': f'=({T("_c_rent_i")}+{T("_c_util_i")})/{hh}',
        'total_deductions_by_hh_size':
            f'=({T("_c_dep_i")}+{T("_c_cs_i")}+{T("_c_sltded_i")}+{T("_c_med_i")}'
            f'+{T("_c_hless_i")}+{T("_c_ernded_i")}+{T("_c_stdded_i")})/{hh}',
        'unc_rawben_rel_max': f'={T(f"_c_benunc{fin}")}/{T(f"_c_benmax{fin}")}',
        'utilities':   f'={T("_c_util_i")}',
        # SUA tier (features.R add_sua_tier; helper _c_tier above): 0 = no
        # utility amount, 1 = more than SUA_TOLERANCE below the state's
        # heating/cooling standard for the REVIEW year, 2 = within it or
        # above. The anchor is the
        # static per-year max_sua block on FederalTables (state_sua.csv).
        'utilities_sua': f'={T("_c_tier")}',
        # the QC outcome as the munging script defines it since Ben's
        # 2026-11-09 change: error amount = QC's AMTERR (ERROR_AMOUNT) rounded,
        # error flag = amount STRICTLY OVER the year's federal QC tolerance
        # (FederalTables error_threshold). A blank ERROR_AMOUNT falls back to
        # |RAWBEN - FSBEN| (Eric, 2026-11-10)
        'over_threshold':
            f'=IF(ISNUMBER({_erramt}),IF({_erramt}'
            f'>INDEX({R["ERRTHR"]},MATCH({T("REVIEW_FISCAL_YEAR")},{R["YEARS"]},1)),1,0),"")',
        'total_error_amount': f'={_erramt}',
        # the benefit check (element 520, Eric 2026-11-09): the benefit
        # recomputed with the REVIEW year's tables (_c_benrec, never the
        # last-year's-tables _c_benrec_f, so a case budgeted on last year's
        # tables is flagged) against the issued benefit, over the year's
        # federal tolerance. ALLOTMENT_ADJUSTMENT 2 (prorated) or 3 (other)
        # skips the case; IFERROR(--x) reads a typed "2" as 2 and a blank as 0.
        # blank on the shipped sample's rows (SAMPLE_PREFIX)
        'benefit_calc_off':
            f'=IF(LEFT({T("CASE_ID")},{len(SAMPLE_PREFIX)})="{SAMPLE_PREFIX}","",'
            f'IF(OR(IFERROR(--{T("ALLOTMENT_ADJUSTMENT")},0)=2,'
            f'IFERROR(--{T("ALLOTMENT_ADJUSTMENT")},0)=3),0,'
            f'IF(ROUND(ABS({T("_c_benrec")}-{orig}),0)'
            f'>INDEX({R["ERRTHR"]},MATCH({T("_c_fy")},{R["YEARS"]},1)),1,0)))',
    }
    for name, f in list(feats.items()):
        cols = list(dict.fromkeys(FEATURE_INPUTS.get(name, [])))
        if cols:
            # IFERROR inside the guard (2026-08-18 review): inputs that are
            # numeric but unusable (e.g. a "25" fiscal-year typo) pass the
            # COUNT guard yet blank the helper chain, and an error-valued
            # feature cell would poison every per-case rule term it touches.
            # Degrade to blank instead — same meaning as a missing input.
            # A real formula bug still cannot hide: the validation gate
            # compares values against the frame on every build.
            guard = f'COUNT({",".join(T(c) for c in cols)})={len(cols)}'
            feats[name] = f'=IF({guard},IFERROR({f[1:]},""),"")'
    return helpers, feats


# ── validation: mirror every formula in pandas, score against the frame ──────
def _excel_floor(x, sig=1.0):
    return np.floor(np.asarray(x, float) / sig) * sig


def mirror_features(raw, ftabs, sua_by_year, sd_offset_by_year=None,
                    smd_by_year=None, prior_year=False):
    """Compute what the Excel formulas will produce, from the raw block.
    `sua_by_year` maps fiscal year -> the state's max SUA (state_sua.csv);
    `sd_offset_by_year` maps fiscal year -> the state's standard-deduction
    offset (FederalTables state_offset; None or empty means 0);
    `smd_by_year` maps fiscal year -> the state's standard medical deduction
    (standard_medical_deductions.csv; 0 or absent means none)."""
    g = lambda c: raw[c].fillna(0).astype(float).values     # Excel blank -> 0
    yd, sd, ma = ftabs
    fy = g('REVIEW_FISCAL_YEAR').astype(int)
    sz20 = np.clip(g('HOUSEHOLD_SIZE'), 1, 20).astype(int)
    hh = np.maximum(g('HOUSEHOLD_SIZE'), 1)
    lk = lambda tbl, col: np.array([tbl.loc[tbl.year <= y, col].iloc[-1] for y in fy])
    my = np.full(len(fy), MODELING_YEAR, dtype=int)
    lkm = lambda tbl, col: np.array([tbl.loc[tbl.year <= y, col].iloc[-1] for y in my])

    def stdded_at(years):
        v = np.array([sd.loc[sd.year <= y, str(s)].iloc[-1] for y, s in zip(years, sz20)])
        if sd_offset_by_year:
            # same MATCH(..,1) year rule as the deduction itself
            yrs = sorted(sd_offset_by_year)
            v = v - np.array([sd_offset_by_year[max(y0 for y0 in yrs if y0 <= y)]
                              for y in years], dtype=float)
        return v

    eld = ((g('NUM_ELDERLY') + g('NUM_DISABLED')) > 0).astype(int)
    # nominal chain: pasted review-year amounts, review-year tables
    stdded = stdded_at(fy)
    benmax = np.array([ma.loc[ma.year <= y, str(s)].iloc[-1] for y, s in zip(fy, sz20)])
    ernded = _excel_floor(g('EARNED_INCOME') * 0.2)
    maxsh = np.where(eld == 1, 1e9, lk(yd, 'max_shelter_deduction'))
    minal = lk(yd, 'min_allotment')

    def ben_chain(stdded, benmax, maxsh):
        netbs = (g('EARNED_INCOME') + g('UNEARNED_INCOME')
                 - (ernded + g('DEPENDENT_CARE_DEDUCTION') + g('MEDICAL_DEDUCTION')
                    + g('CHILD_SUPPORT_EXPENSES') + stdded))
        sltded = np.minimum(np.maximum(g('RENT') + g('UTILITY_COSTS')
                                       - np.maximum(netbs * 0.5, 0), 0), maxsh)
        sltded = np.where(g('HOMELESS_DEDUCTION') > 0, 0, sltded)
        netan = _excel_floor(netbs - (sltded + g('HOMELESS_DEDUCTION')))
        benunc = _excel_floor(benmax - 0.3 * netan)
        benrec = np.minimum(np.maximum(
            benunc, np.where(g('HOUSEHOLD_SIZE') < 3, minal, 0)), benmax)
        return benunc, benrec

    benunc, benrec = ben_chain(stdded, benmax, maxsh)
    if prior_year:
        # Last year's tables (munging Step 7 "prior_year_tables"): a case whose
        # inputs miss the issued benefit with the review year's maximum
        # allotment, standard deduction and shelter cap, but hit it exactly with
        # last year's (alone, in pairs, then all three; first hit kept), takes
        # last year's. The munging limits this to ELEMENT1 361 / 520, which a
        # state's data does not carry; the issued benefit is known before review.
        issued = pd.to_numeric(raw['ORIGINAL_BENEFIT_AMOUNT'], errors='coerce').values
        py = fy - 1
        prev = {'max': np.array([ma.loc[ma.year <= y, str(s)].iloc[-1] for y, s in zip(py, sz20)]),
                'std': stdded_at(py),
                'sh': np.where(eld == 1, 1e9, np.array(
                    [yd.loc[yd.year <= y, 'max_shelter_deduction'].iloc[-1] for y in py]))}
        cur = {'max': benmax, 'std': stdded, 'sh': maxsh}
        todo = ~np.isnan(issued) & (benrec != issued)
        for combo in PRIOR_YEAR_SETS:
            t = {k: (prev if k in combo else cur)[k] for k in cur}
            u, r = ben_chain(t['std'], t['max'], t['sh'])
            hit = todo & (r == issued)
            benunc, benrec = np.where(hit, u, benunc), np.where(hit, r, benrec)
            benmax = np.where(hit, t['max'], benmax)
            todo &= ~hit
    # SUA tier: pasted amount against the review year's standard. A year
    # with no published standard (csv value 0) gives a blank tier (NaN).
    util = g('UTILITY_COSTS')
    anchor = np.array([sua_by_year.get(int(y), 0.0) for y in fy], dtype=float)
    tier = np.where(util <= 0, 0.0,
                    np.where(anchor <= 0, np.nan,
                             np.where(util + SUA_TOLERANCE < anchor, 1.0, 2.0)))
    # CPI step (munging cpi_inflate block), by fiscal year; a year past the
    # last cpi row uses the last row, like MATCH(..,1)
    cpif = lkm(yd, 'cpi') / lk(yd, 'cpi')
    infl = lambda c: _excel_floor(g(c) * cpif)
    earn_i, unearn_i = infl('EARNED_INCOME'), infl('UNEARNED_INCOME')
    dep_i, cs_i, rent_i = (infl('DEPENDENT_CARE_DEDUCTION'),
                           infl('CHILD_SUPPORT_EXPENSES'), infl('RENT'))
    smd = float((smd_by_year or {}).get(MODELING_YEAR, 0.0))
    med = g('MEDICAL_DEDUCTION')
    med_i = np.where((smd > 0) & (med > 0) & (med < smd),
                     _excel_floor(np.full(len(med), smd)), _excel_floor(med * cpif))
    sua_my = float(sua_by_year.get(MODELING_YEAR, 0.0))
    util_i = np.where(tier == 2,
                      _excel_floor(sua_my) if sua_my > 0 else np.nan,
                      _excel_floor(util * cpif))
    hless_i = np.where(g('HOMELESS_DEDUCTION') > 0,
                       lkm(yd, 'homeless_standard'), g('HOMELESS_DEDUCTION'))
    stdded_i = stdded_at(my)
    ernded_i = _excel_floor(earn_i * 0.2)
    gross_i = earn_i + unearn_i
    netbs_i = gross_i - (ernded_i + dep_i + med_i + cs_i + stdded_i)
    maxsh_i = np.where(eld == 1, 1e9, lkm(yd, 'max_shelter_deduction'))
    sltded_i = np.minimum(np.maximum(rent_i + util_i
                                     - np.maximum(netbs_i * 0.5, 0), 0), maxsh_i)
    sltded_i = np.where(g('HOMELESS_DEDUCTION') > 0, 0, sltded_i)
    fyshare = pd.Series(g('CATEGORICALLY_ELIGIBLE')).groupby(fy).transform('mean')
    out = {
        'fiscal_year': fy, 'hh_size_raw': g('HOUSEHOLD_SIZE'),
        'HH_size_n': g('HOUSEHOLD_SIZE'),
        'hh_group': np.where(g('HOUSEHOLD_SIZE') >= 4, '4+',
                             np.where(g('HOUSEHOLD_SIZE') >= 2, '2-3', '1')),
        'bbce_state_i': (fyshare.values >= 0.5).astype(int),
        'children_i': (g('NUM_CHILDREN') > 0).astype(int),
        'elderly_disabled_i': eld,
        'expedited_i': g('EXPEDITED'),
        'homeless': g('HOMELESS_FLAG'),
        'married': g('MARRIED_FLAG'),
        'medical_deductions': med_i,
        'months_since_cert_n': g('MONTHS_SINCE_CERT'),
        'percent_abawd': g('NUM_ABAWD') / hh,
        'earned_by_hh_size': earn_i / hh,
        'unearned_by_hh_size': unearn_i / hh,
        'gross_by_hh_size': gross_i / hh,
        'rawben_rel_max': benrec / benmax,
        'shelter_expenses_by_hh_size': (rent_i + util_i) / hh,
        'total_deductions_by_hh_size': (dep_i + cs_i + sltded_i + med_i + hless_i
                                        + ernded_i + stdded_i) / hh,
        'unc_rawben_rel_max': benunc / benmax,
        'utilities': util_i,
        'utilities_sua': tier,
    }
    # QC outcome mirroring the Excel formulas (and the munging script's own
    # definition): ERROR_AMOUNT (AMTERR), or |ORIGINAL - CORRECTED| where blank
    ea = pd.to_numeric(raw['ERROR_AMOUNT'], errors='coerce').values
    errdiff = np.round(np.abs(np.where(
        np.isnan(ea), g('ORIGINAL_BENEFIT_AMOUNT') - g('CORRECTED_BENEFIT_AMOUNT'), ea)))
    out['total_error_amount'] = errdiff
    out['over_threshold'] = (errdiff > lk(yd, 'error_threshold')).astype(int)
    out = pd.DataFrame(out)
    # the workbook's per-row guard: a feature is blank where any of its inputs
    # is blank (g() above reads a blank as 0, as Excel arithmetic does)
    for name, cols in FEATURE_INPUTS.items():
        if name in out.columns:
            gap = raw[[c for c in cols if c in raw.columns]].isna().any(axis=1).values
            if gap.any():
                out[name] = out[name].astype(float).where(~gap, np.nan)
    return out


def validate(raw, frame, elem_free, feat_names, state_name, offset_col=None,
             prior_year=False):
    ad = os.path.join(REPO, 'additional_data')
    yd = pd.read_csv(os.path.join(ad, 'year_data.csv')).sort_values('year')
    sd = pd.read_csv(os.path.join(ad, 'standard_deductions.csv')).sort_values('year')
    ma = pd.read_csv(os.path.join(ad, 'max_allotments.csv')).sort_values('year')
    for t in (sd, ma):
        t.columns = [str(c).strip() for c in t.columns]
    sua = pd.read_csv(os.path.join(ad, 'state_sua.csv'))
    sua.columns = [str(c).strip() for c in sua.columns]
    srow = sua[sua['state_name'] == state_name]
    sua_by_year = ({int(c): float(srow.iloc[0][c]) for c in sua.columns
                    if c != 'state_name'} if len(srow) else {})
    # a state with an SUA standard in a review year but none at the modeling
    # year would pin tier-2 utilities to a missing value, where R's
    # rowSums(na.rm) and the workbook's blank diverge; excluded by
    # construction (none in state_sua.csv as of 2026-09-28)
    review_years = {int(y) for y in raw['REVIEW_FISCAL_YEAR'].dropna()}
    assert not (any(sua_by_year.get(y, 0.0) > 0 for y in review_years)
                and sua_by_year.get(MODELING_YEAR, 0.0) <= 0), (
        f'{state_name}: SUA standard in a review year but none for '
        f'{MODELING_YEAR} in state_sua.csv')
    sd_offset_by_year = ({int(y): float(v) for y, v in zip(sd['year'], sd[offset_col])}
                         if offset_col else None)
    smd = pd.read_csv(os.path.join(ad, 'standard_medical_deductions.csv'))
    smd.columns = [str(c).strip() for c in smd.columns]
    mrow = smd[smd['state_name'] == state_name]
    smd_by_year = ({int(c): float(mrow.iloc[0][c]) for c in smd.columns
                    if c != 'state_name'} if len(mrow) else {})
    mir = mirror_features(raw, (yd, sd, ma), sua_by_year, sd_offset_by_year,
                          smd_by_year, prior_year)
    print(f'\nformula validation vs the munged frame '
          f'({len(frame)} rows, reconstructed pre-QC-review inputs):')
    print(f'  {"feature":32s} {"all rows":>9s}')
    worst = []
    for c in feat_names:
        if c not in mir.columns or c not in frame.columns:
            continue
        if c == 'hh_group':
            ok = mir[c].astype(str).values == frame[c].astype(str).values
        elif c == 'utilities_sua':
            # NaN-aware: a blank tier (no published standard for the year)
            # must match the frame's NA, and never match a real 0
            a = mir[c].astype(float).values
            bn = pd.to_numeric(frame[c], errors='coerce').values
            ok = ((np.isnan(a) & np.isnan(bn)) |
                  np.isclose(np.nan_to_num(a, nan=-1.0),
                             np.nan_to_num(bn, nan=-2.0), atol=1e-6, rtol=1e-9))
        else:
            a = mir[c].astype(float).values
            # over_threshold / total_error_amount live in the workbook in
            # build_workbook_v2's transformed form; compare against that
            if c == 'over_threshold':
                b = frame['is_error'].astype(float).values
            elif c == 'total_error_amount':
                b = np.round(np.abs(pd.to_numeric(
                    frame[c], errors='coerce').fillna(0).values))
            else:
                # NaN-aware: a frame NA must meet a blank feature, never a 0
                # (a 0 would satisfy a "<=" rule the research code skips)
                b = pd.to_numeric(frame[c], errors='coerce').values
            ok = ((np.isnan(a) & np.isnan(b)) |
                  np.isclose(np.nan_to_num(a, nan=-1.0),
                             np.nan_to_num(b, nan=-2.0), atol=1e-6, rtol=1e-9))
            if c == 'total_error_amount':
                # the workbook sums error dollars only over over_threshold
                # rows. Below the tolerance the f1030 frame zeroes the error
                # on nature 97 / agency 26 "no action required" cases while
                # FSBEN still differs from RAWBEN (intentional, Eric
                # 2026-10-30), so compare the error cases only
                ok = ok[frame['is_error'].astype(bool).values]
        r_all = ok.mean()
        print(f'  {c:32s} {r_all:9.1%}')
        worst.append((c, r_all))
    bad = [c for c, r in worst if r < 0.995]
    if bad:
        print(f'  WARNING: match below 99.5% for: {", ".join(bad)}')
    return not bad


def effective_rule_counts(abbr):
    """{n_rules, n_benefit_rules} for a state note: every rule on the Step 3
    tab (the build's effective list, .build/effective_rules_<ABBR>.csv) and
    those whose text tests a variable computed through the standard
    deduction (rawben_rel_max, unc_rawben_rel_max, total_deductions_by_hh_size).
    Zeros if the list is absent."""
    p = os.path.join(PKG, '.build', f'effective_rules_{abbr}.csv')
    if not os.path.isfile(p):
        return {'n_rules': 0, 'n_benefit_rules': 0}
    rules = pd.read_csv(p)['rule'].astype(str)
    hit = rules.str.contains('rawben_rel_max|total_deductions_by_hh_size', regex=True)
    return {'n_rules': int(len(rules)), 'n_benefit_rules': int(hit.sum())}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('live_workbook')
    ap.add_argument('-o', '--out', required=True)
    ap.add_argument('--state', default=os.environ.get('SNAP_STATE', 'WA'))
    a = ap.parse_args()
    cfg = STATE_REGISTRY.get(a.state.upper())
    frame_csv = os.path.join(PKG, '.frames', f'{cfg["abbr"].lower()}_frame.csv')

    raw, elem_free, frame = raw_frame(cfg, frame_csv)
    print(f'raw extract: {len(raw)} rows x {len(RAW_COLS)} input fields')

    shutil.copy(a.live_workbook, a.out)
    wb = openpyxl.load_workbook(a.out)
    # the Dashboard (per-rule threshold tuner) stays hidden: engine plumbing;
    # unhide it in Excel to tune thresholds interactively
    dat = wb[DATA_SHEET]
    NROW = dat.max_row
    assert NROW - 1 == len(raw), f'workbook has {NROW-1} cases, extract {len(raw)}'

    hdr = [c.value for c in next(dat.iter_rows(min_row=1, max_row=1))]
    ncol0 = len(hdr)
    offset_col = cfg.get('std_ded_offset_col')          # Illinois: IL_OFFSET
    ft_visible = bool(cfg.get('federal_tables_visible'))
    R = federal_tables(wb, cfg['name'], offset_col=offset_col, visible=ft_visible)
    prior_year = bool(cfg.get('prior_year_tables'))   # Michigan
    helpers, feats = feature_formulas(R, prior_year=prior_year)

    missing = [h for h in hdr
               if not h.startswith('_') and h not in feats and h not in RAW_COLS]
    assert not missing, f'no formula for Data columns: {missing}'
    # Excel table column names are case-insensitively unique; a collision makes
    # Excel reject the whole file as damaged, so fail here instead
    # (RAW_COLS are already in hdr: the build stage writes them on the left)
    names = hdr + [h for h, _ in helpers]
    low = [n.lower() for n in names]
    dups = sorted({n for n in low if low.count(n) > 1})
    assert not dups, f'case-insensitive duplicate Data columns: {dups}'
    ok = validate(raw, frame, elem_free, [h for h in hdr if h in feats],
                  cfg['name'], offset_col=offset_col, prior_year=prior_year)
    if not ok:
        # HARD GATE (2026-08-16): the demo must sit on the reconstructed
        # pre-QC-review scale the rules were mined on — a state's internal
        # data is effectively that scale, and scoring rules against
        # QC-corrected values misleads (v1 post-mortem: 21 of 114 WA rules
        # never fired). With reconstructed inputs the match is 100%; any
        # shortfall means corrected values crept back into the input block.
        if os.environ.get('SNAP_ALLOW_VALIDATION_MISMATCH') == '1':
            print('  SNAP_ALLOW_VALIDATION_MISMATCH=1: continuing despite '
                  'validation failures (debug only)')
        else:
            raise SystemExit(
                'validation failed: formula features do not reproduce the '
                'research frame. The Data-tab demo must carry RECONSTRUCTED '
                '(pre-QC-review) values, never QC-corrected ones — see the '
                'columns flagged above. Set SNAP_ALLOW_VALIDATION_MISMATCH=1 '
                'only to debug.')

    # 1. the raw contract values go into the LEFT block (headers written by
    #    build_workbook_v2 from the shared layout); the helper columns are
    #    appended AFTER the feature + hit columns so every positional
    #    reference stays valid
    for j, name in enumerate(RAW_COLS, 1):
        assert dat.cell(row=1, column=j).value == name, (
            f'Data column {j} is {dat.cell(row=1, column=j).value!r}, expected '
            f'{name!r}: layout drift against workbook_layout.py')
        vals = raw[name].tolist()
        for i, v in enumerate(vals):
            dat.cell(row=2 + i, column=j,
                     value=None if (isinstance(v, float) and np.isnan(v)) else v)
    c = ncol0
    helper_idx = []
    for name, formula in helpers:
        c += 1
        helper_idx.append(c)
        dat.cell(row=1, column=c, value=name)
        for rr in range(2, NROW + 1):
            dat.cell(row=rr, column=c, value=formula)
    LAST = CL(c)

    # 2. the feature columns become formulas (values overwritten in place)
    n_swapped = 0
    for ci, name in enumerate(hdr, 1):
        if name in feats:
            for rr in range(2, NROW + 1):
                dat.cell(row=rr, column=ci,
                         value=feats[name])
            n_swapped += 1
    print(f'features -> formulas: {n_swapped} columns | helpers: {len(helpers)} | '
          f'raw: {len(RAW_COLS)} -> Data!A1:{LAST}{NROW}')

    # 3. rebind the table over the widened range (with calculated-column
    #    declarations so pasted rows fill the hidden formula columns)
    for t in list(dat.tables):
        del dat.tables[t]
    make_table(dat, TABLE, f'A1:{LAST}{NROW}')

    # 4. presentation: inputs (left block) light yellow — the workbook-wide
    #    "yellow means interactive" convention (revision 2026-08-18); computed
    #    features gray; helpers hidden
    feat_fill = PatternFill('solid', fgColor='D9D9D9')
    raw_fill = PatternFill('solid', fgColor='FFFF99')
    for i in range(1, len(RAW_COLS) + 1):
        h = dat.cell(row=1, column=i)
        h.fill = raw_fill
        h.font = Font(bold=True)
    for ci, name in enumerate(hdr, 1):
        if name in feats:
            h = dat.cell(row=1, column=ci)
            h.fill = feat_fill
            h.font = Font(bold=True)
            for rr in range(2, NROW + 1):
                dat.cell(row=rr, column=ci).fill = feat_fill
    for i in helper_idx:
        dat.column_dimensions[CL(i)].hidden = True
    # collapse button sits left of the group (summary-left): the input block
    # and the computed block each collapse independently
    dat.sheet_properties.outlinePr.summaryRight = False
    for i in range(3, len(RAW_COLS) + 1):          # keep CASE_ID + year visible
        dat.column_dimensions[CL(i)].outline_level = 1
    for ci, name in enumerate(hdr, 1):
        if name in feats and name != 'fiscal_year':
            dat.column_dimensions[CL(ci)].outline_level = 1
    note = ('Yellow input columns (this left block) are what a state supplies, '
            'mapping its own reported case fields onto them. The gray columns '
            'to the right are FORMULAS computed from the inputs; do not paste '
            'values over them. A blank cell means MISSING, not zero: cases '
            'missing an input a rule needs are not flagged by that rule, and '
            'a column you do not collect can be left entirely empty. Enter '
            'zeros as zeros. See the Data Dictionary tab for every definition '
            'and the QC technical-manual crosswalk.')
    dat.cell(row=1, column=1).comment = Comment(note, 'snap_dashboard')
    dat.freeze_panes = 'B2'

    step3_rows = data_dictionary(wb, hdr, ft_hidden=not ft_visible)
    # Step 3 column headers hyperlink to their dictionary rows (feedback
    # 2026-08-22); the header row is row 3 on the rules tab since the note
    # row was dropped (Eric's WA edits 2026-08-23)
    rules_ws = wb[BLENDED_SHEET]
    linked = 0
    for ci in range(1, rules_ws.max_column + 1):
        h = rules_ws.cell(row=3, column=ci)
        if h.value in step3_rows:
            h.hyperlink = f"#'{DICT_SHEET}'!A{step3_rows[h.value]}"
            h.font = Font(name='Calibri', bold=True, size=10, color='0563C1',
                          underline='single')
            linked += 1
    print(f'Step 3 headers linked to the dictionary: {linked}')
    note = cfg.get('start_here_note')
    if os.environ.get('SNAP_START_HERE_NOTE'):      # (title, body) as JSON, for a one-off state build
        note = tuple(json.loads(os.environ['SNAP_START_HERE_NOTE']))
    if note:
        title, body = note
        note = (title, body.format(**effective_rule_counts(cfg['abbr'])))
    background_tab(wb, cfg['name'], note=note)
    fy = pd.to_numeric(raw['REVIEW_FISCAL_YEAR'], errors='coerce')
    pool = raw[fy == SCREEN_SAMPLE_FY]
    sample = (pool.sample(min(SCREEN_SAMPLE_N, len(pool)), random_state=SCREEN_SAMPLE_SEED)
              .sort_values('CASE_ID').reset_index(drop=True)[SCREEN_COLS]) if SCREEN_SAMPLE_N else None
    print(f'Step 5.1 sample: {0 if sample is None else len(sample)} of {len(pool)} FY{SCREEN_SAMPLE_FY} cases')
    n51 = screening_tabs(wb, R, hdr, prior_year, sample)
    n6 = share_tab(wb, cfg['name'])
    print(f'screening tabs: {n51} rule columns | share-back rows: {n6}')

    # (the viewer's CASE_ID and grid formulas are written by the build stage
    # since 2026-08-18: they read the Data sheet's _view_cum column, which
    # lives inside the CaseData table and auto-extends over pasted rows)

    # tab colors (Eric's WA scheme, 2026-08-19): orange = the core path
    # (Steps 1-3), pale orange = the optional post-Step-3 tabs, dark blue =
    # Start Here and the viewer (set where those sheets are created)
    for name in (DICT_SHEET, DATA_SHEET, BLENDED_SHEET):
        if name in wb.sheetnames:
            wb[name].sheet_properties.tabColor = 'C55A11'
    for name in (EXPORT_SHEET, SCREEN_SHEET, FLAGGED_SHEET, SHARE_SHEET):
        if name in wb.sheetnames:
            wb[name].sheet_properties.tabColor = 'FDE9D9'

    # sheet order: Start Here, then the step tabs in order, then everything else
    head_names = ['Start Here', DICT_SHEET, DATA_SHEET, BLENDED_SHEET,
                  EXPORT_SHEET, SCREEN_SHEET, FLAGGED_SHEET, SHARE_SHEET]
    head = [wb[n] for n in head_names if n in wb.sheetnames]
    wb._sheets = head + [s for s in wb._sheets if s.title not in head_names]
    wb.active = 0

    wb.save(a.out)
    print('saved', a.out)


if __name__ == '__main__':
    main()
