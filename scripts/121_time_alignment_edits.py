#!/usr/bin/env python3
"""121_time_alignment_edits.py -- ethane and methane time-aligned in every analysis (S. Brown), in red.

The ethane record is shifted 1 s later (config.R ETHANE_LAG_S = -1) before transect selection,
background, gating and every fit. This script updates every number of the main text and the SI
that the aligned run changed, rewrites the alignment text (sections 2.1, 3.3 and S4.1), refills
the affected tables and swaps the regenerated figures. Only the changed characters are marked
red. Each new number is read from the pipeline's outputs and checked here before it is written.

HRRR-STILT (scripts 64 and 113) was rerun with a fixed random seed, so its numbers are updated too.

Run: python3 scripts/121_time_alignment_edits.py MAIN_IN SI_IN MAIN_OUT SI_OUT --outputs OUT_DIR
"""
import sys, csv, re, copy, zipfile, argparse, difflib, statistics as st
from pathlib import Path
sys.path.insert(0, str(Path(__file__).parent))
import docx
import docx_edit_lib as L, docx_ops as O
from docx_tc import tc_text, _replace_once
from docx.oxml.ns import qn
from docx.text.paragraph import Paragraph

ap = argparse.ArgumentParser()
for k in ("main_in", "si_in", "main_out", "si_out"): ap.add_argument(k)
ap.add_argument("--outputs", required=True)
a = ap.parse_args(); OUT = Path(a.outputs)
rd = lambda f: list(csv.DictReader(open(OUT / f)))
num = lambda x: None if x in ("", "NA", "Inf", "-Inf") else float(x)
def check(label, got, exp):
    if got != exp: sys.exit(f"value check failed, {label}: got {got!r}, expected {exp!r}")

# ======================================================================================
# numbers from the aligned run
# ======================================================================================
FL = ["20240703_R0_L1", "20240703_R0_L2", "20240705_R0_L1", "20240708_R0_L1", "20240709_R0",
      "20240710_R0_L1", "20240712_R0_L1", "20240713_R0_L1", "20240713_R0_L2"]
LAB = ["2024-07-03 (L1)", "2024-07-03 (L2)", "2024-07-05 (L1)", "2024-07-08 (L1)", "2024-07-09",
       "2024-07-10 (L1)", "2024-07-12 (L1)", "2024-07-13 (L1)", "2024-07-13 (L2)"]
T1 = {r["Flight"]: r for r in rd("table1.csv")}
T1F = {r["flight"]: r for r in rd("table1_full.csv")}
ff = [int(T1F[f]["fossil_pct"]) for f in FL]
check("Table 1 fossil %", ff, [24, 0, 8, 13, 35, 9, 22, 36, 32])
check("median", st.median(ff), 22)
check("Table 1 intervals", [T1[f]["Fossil_pct_CI"] for f in FL],
      ["24 [21-25]", "0 [0-15]", "8 [5-100]", "13 [0-100]", "35 [25-40]", "9 [4-61]", "22 [21-31]", "36 [12-42]", "32 [0-41]"])
sl = [float(T1F[f]["ethane_slope"]) for f in FL]
check("flight slopes median/min/max", (round(st.median(sl), 3), round(min(sl), 3), round(max(sl), 3)), (0.022, -0.002, 0.037))
check("Fig 3 slopes", (round(float(T1F["20240710_R0_L1"]["ethane_slope"]), 3), round(float(T1F["20240713_R0_L1"]["ethane_slope"]), 3)), (0.009, 0.037))

BS = {round(float(r["beta_source"]), 4): r for r in rd("beta_sensitivity.csv")}
BE = rd("beta_breakeven.csv")[0]; check("break-even", round(float(BE["beta_breakeven"]), 3), 0.045)
TE = {r["case"]: r for r in rd("two_endmember_flights.csv")}
g = lambda k: [r for c, r in TE.items() if c.startswith(k)][0]
check("two-endmember medians", (g("DJB only, assumed lean")["median_fossil_pct"], g("DJB only, 2024 ARC")["median_fossil_pct"],
      g("lowest published")["median_fossil_pct"], g("distribution only, DENVER")["median_fossil_pct"],
      g("inventory-weighted, DENVER delivered gas, DJB 0.0813")["median_fossil_pct"],
      g("inventory-weighted, DENVER delivered gas (PSCo Jun-Jul 2024), DJB assumed lean")["median_fossil_pct"]),
      ("37", "28", "22", "20", "22", "24"))
check("lean 0.061 majority flights", g("DJB only, assumed lean")["n_majority"], "3")
check("0.0813 most fossil flight", g("DJB only, 2024 ARC")["20240713_R0_L1"], "45")
check("East Coast at inventory weighting, 0.061", (g("inventory-weighted, other-cities delivered gas (high)")["median_fossil_pct"],
      g("inventory-weighted, other-cities delivered gas (low)")["median_fossil_pct"]), ("50", "69"))
EC = {(r["beta_dist"], r["beta_djb"]): round(float(r["p_dist_breakeven"]), 2) for r in rd("two_endmember_breakeven_eastcoast.csv")}
check("East Coast break-even shares", [EC[(d, b)] for b in ("0.061", "0.0813", "0.102") for d in ("0.0187", "0.0367")],
      [0.38, 0.66, 0.58, 0.82, 0.69, 0.87])
FLR = {r["flight"]: r for r in rd("two_endmember_floor_flights.csv")}
check("transect floors", [round(float(FLR[f]["beta_eff_floor"]), 3) for f in ("20240703_R0_L1", "20240709_R0", "20240713_R0_L1", "20240713_R0_L2")],
      [0.024, 0.040, 0.044, 0.041])
check("floor shares 13 Jul L1", [round(100 * float(FLR["20240713_R0_L1"][k])) for k in ("p_dist_max_0.061_ec_lo", "p_dist_max_0.061_ec_hi",
      "p_dist_max_0.0813_ec_lo", "p_dist_max_0.0813_ec_hi")], [40, 70, 60, 84])
BSM = rd("basin_summary.csv")[0]; check("basin screened median", round(float(BSM["screened_median"]), 3), 0.032)
check("implied og share", round(100 * float(BSM["implied_og_share_using_ARC"])), 39)
BIR = {r["og_share"]: float(r["implied_beta_source"]) for r in rd("basin_implied_source_ratio.csv")}
check("implied source ratio at 0.5", round(BIR["0.5"], 3), 0.064)
check("conditional median at 0.064", round(100 * st.median(sl) / BIR["0.5"]), 35)
QC = {r["flight"]: r for r in rd("qc_robustness.csv")}
check("QC column", [QC[f]["fossil_QC"] for f in FL], ["24", "11", "8", "0", "35", "8", "22", "36", "33"])
check("QC ground column", [QC[f]["fossil_QC_ground"] for f in FL], ["24", "0", "8", "0", "35", "9", "22", "29", "41"])
check("QC medians", (st.median(int(QC[f]["fossil_QC"]) for f in FL), st.median(int(QC[f]["fossil_QC_ground"]) for f in FL)), (22, 22))
AL = {r["flight"]: r for r in rd("background_aloft_sensitivity.csv")}
al = [AL[f]["fossil_pct_aloft"] for f in FL if AL[f]["fossil_pct_aloft"] != "NA"]
check("aloft fractions", al, ["22", "0", "15", "28", "36", "12", "42", "46"])
check("aloft medians", (st.median(int(x) for x in al), st.median(int(AL[f]["fossil_pct_aloft_p05"]) for f in FL if AL[f]["fossil_pct_aloft_p05"] != "NA")), (25, 29))
T1F = {r["flight"]: r for r in rd("table1_full.csv")}
check("same eight flights, paper background", round(st.median(100 * max(0.0, float(T1F[f]["ethane_slope_within"])) / 0.102 for f in FL if AL[f]["fossil_pct_aloft"] != "NA")), 18)
BM = {r["flight"]: r for r in rd("background_mode_sensitivity.csv")}
check("track background", [BM[f]["fossil_pct_track"] for f in FL], ["29", "0", "8", "0", "33", "17", "23", "42", "41"])
GS = rd("background_grid_summary.csv"); gm = [float(r["median_fossil_pct"]) for r in GS]
check("grid range", (min(gm), max(gm), sum(v <= 26 for v in gm)), (19.0, 36.0, 23))
WF = [r for r in rd("wind_fossil.csv") if r["fossil_pct"] != "NA"]
xs = [float(r["pct_from_NE"]) for r in WF]; ys = [float(r["fossil_pct"]) for r in WF]
mx, my = st.mean(xs), st.mean(ys)
rw = sum((x - mx) * (y - my) for x, y in zip(xs, ys)) / (sum((x - mx) ** 2 for x in xs) * sum((y - my) ** 2 for y in ys)) ** 0.5
check("wind r", round(rw, 2), 0.45)
SA = rd("source_attribution.csv")
fo = st.median(float(r["E_fossil_t_hr"]) for r in SA); bi = st.median(float(r["E_biogenic_t_hr"]) for r in SA)
check("attribution", (round(fo, 1), round(bi, 1), round(100 * fo / (fo + bi))), (2.0, 4.7, 30))
NEI = rd("source_attribution_nei.csv")[0]; check("NEI bar", (NEI["E_total_t_hr"], NEI["fossil_pct"]), ("12.6", "30"))
V2 = {r["hotspot_id"]: r for r in rd("v2_pointsource_summary.csv")}
check("Metro crossings", (V2["3"]["Q_bio_median"], V2["3"]["ratio_bio_over_v2waste_median"], V2["1"]["Q_bio_median"]), ("0.54", "1.39", "0.06"))
DW = {(r["level"], r["band"].split(" ")[0]): r for r in rd("downwind_leg_0709_fits.csv")}
check("9 July transect", (DW[("low", "box")]["fossil_pct_slope"], DW[("low", "south")]["fossil_pct_slope"], DW[("low", "north")]["fossil_pct_slope"],
      round(float(DW[("low", "south")]["slope_york"]), 3), round(float(DW[("low", "north")]["slope_york"]), 3),
      round(float(DW[("high", "box")]["slope_york"]), 3), DW[("high", "box")]["r"]), ("37", "31", "32", 0.032, 0.033, 0.044, "0.9"))
ES = {r["flight"]: r for r in rd("ethane_precision_sensitivity.csv")}
check("precision medians", (round(st.median(float(ES[f]["fossil_pct_sy_empirical"]) for f in FL)), round(st.median(float(ES[f]["fossil_pct_sy0.5"]) for f in FL))), (22, 22))
SM = rd("spatial_match_summary.csv")
check("spatial match", (SM[0]["aircraft_median_ff"], SM[0]["aircraft_median_ff_lo_hi"], SM[1]["spearman_rho_per_inventory_cell"]), ("0.365", "0.34 to 0.46", "0.48"))

main = docx.Document(a.main_in); si = docx.Document(a.si_in)

# ======================================================================================
# edit helpers: only the characters that change are replaced (and coloured red)
# ======================================================================================
TOK = re.compile(r"-?\d+(?:[.,]\d+)*|[A-Za-z]+|\s+|.", re.S)
def ED(d, old, new, label, count=1):
    paras = [p for p in L.all_paragraphs(d) if old in tc_text(p)]
    n = sum(tc_text(p).count(old) for p in paras)
    if n != count: sys.exit(f"{label}: anchor found {n}x, expected {count}x: {old[:100]!r}")
    to, tn = TOK.findall(old), TOK.findall(new)
    po = [0]; [po.append(po[-1] + len(t)) for t in to]
    pn = [0]; [pn.append(pn[-1] + len(t)) for t in tn]
    ops = [op for op in difflib.SequenceMatcher(None, to, tn, autojunk=False).get_opcodes() if op[0] != "equal"]
    for p in paras:
        start = 0
        for _ in range(tc_text(p).count(old)):
            base = tc_text(p).find(old, start)
            for tag, i1, i2, j1, j2 in reversed(ops):
                o, nw = old[po[i1]:po[i2]], new[pn[j1]:pn[j2]]
                _replace_once(p, o, nw, label, at=base + po[i1])
            if tc_text(p)[base:base + len(new)] != new: sys.exit(f"{label}: edit did not produce the new text")
            start = base + len(new)
M = lambda old, new, label, count=1: ED(main, old, new, "main " + label, count)
S = lambda old, new, label, count=1: ED(si, old, new, "SI " + label, count)

# ======================================================================================
# MAIN TEXT
# ======================================================================================
M("over nine flights was 21% (0 to 35%), or 19 to 26% across reference endmembers",
  "over nine flights was 22% (0 to 36%), or 20 to 28% across reference endmembers", "abstract")
M("The Picarro record has a native resolution of about 2.5 s on a 1-s grid while the Aeris has a time resolution of 1 s.",
  "The Picarro record has a native resolution of about 2.5 s on a 1-s grid while the Aeris has a time resolution of 1 s. "
  "Because the two analyzers sample through separate lines, the ethane record was shifted 1 s later to align it with methane (section 3.3).", "2.1 alignment")
M("28 urban transects on 7 flights", "28 urban transects on seven flights", "3.4 STILT count style")
S("on 7 of the nine analysis flights", "on seven of the nine analysis flights", "S9 STILT count style")
M("This increases the campaign-median fossil fraction from 21% to 25%, or to 29%",
  "On the eight flights with such air, this raises the median fossil fraction from 18% to 25%, or to 29%", "3.2 aloft")
M("yields a campaign median of 22%. Varying", "yields a campaign median of 23%. Varying", "3.2 track")
M("yields campaign medians of 18-33% (section S4, Figure S8)", "yields campaign medians of 19-36% (section S4, Figure S8)", "3.2 sweep")
M("the campaign median stays between 18 and 33% over", "the campaign median stays between 19 and 36% over", "3.3 threshold")
M("Methane and ethane are measured by separate analyzers, so we also tested the time alignment of the two records. Specifically, ethane leads methane by about 1 s; "
  "correcting for this changes the campaign median fossil fraction from 21 to 22%, and no flight becomes majority fossil for any shift between -5 and +5 s (section S4.1, Figure S9).",
  "Methane and ethane are measured by separate analyzers, so we aligned the two records in time. Cross-correlation shows that the ethane record leads methane by about 1 s, "
  "so the ethane record was shifted 1 s later before every analysis. Without this alignment the campaign median fossil fraction would be 21% rather than 22%, "
  "and no flight becomes majority fossil for any shift between -5 and +5 s (section S4.1, Figure S9).", "3.3 alignment")
M("falls below 0.042 mol mol−1. All published", "falls below 0.045 mol mol−1. All published", "3.3 break-even")
M("ranged from 19 to 26% fossil for the regional basin values and reached at most 35% under",
  "ranged from 20 to 28% fossil for the regional basin values and reached at most 37% under", "3.3 two-endmember")
M("ranging from approximately 62% to 91% for basin ratios of 0.0813 and 0.102 (44% to 77% under the assumed 0.061)",
  "ranging from approximately 58% to 87% for basin ratios of 0.0813 and 0.102 (38% to 66% under the assumed 0.061)", "3.3 East Coast")
M("(0.043-0.044 mol mol−1 on both 13 July flights)", "(0.041-0.044 mol mol−1 on both 13 July flights)", "3.3 floors")
M("ratios of 0.020 to 0.035 mol mol−1 (the four flights", "ratios of 0.019 to 0.035 mol mol−1 (the four flights", "3.3 basin range")
M("source ratio of approximately 0.063 mol mol−1 (section S5)", "source ratio of approximately 0.064 mol mol−1 (section S5)", "3.3 implied ratio")
M("it remains above the 0.042 threshold", "it remains above the 0.045 threshold", "3.3 threshold 2")
M("approximately 34% without changing", "approximately 35% without changing", "3.3 conditional")
M("leaves the campaign median unchanged at 21% and changes two flights", "leaves the campaign median unchanged at 22% and changes two flights", "3.3 QC")
M("the campaign median is unchanged (21%) and only 3 July L2 (0 to 9%) and 8 July L1 (17 to 0%)",
  "the campaign median is unchanged (22%) and only 3 July L2 (0 to 11%) and 8 July L1 (13 to 0%)", "3.4 QC")
M("inferred fossil fractions range from 0 to 35%, with a median of 21% (Figure 2", "inferred fossil fractions range from 0 to 36%, with a median of 22% (Figure 2", "4.1 range")
M("ranges from 19 to 26%; an assumed lean basin ratio of 0.061 mol mol−1 would give 35%",
  "ranges from 20 to 28%; an assumed lean basin ratio of 0.061 mol mol−1 would give 37%", "4.1 endmembers")
M("compared with 0.021 mol mol−1 (-0.002 to 0.036) for the flights", "compared with 0.022 mol mol−1 (-0.002 to 0.037) for the flights", "4.1 car")
M("its northern and southern halves each yielded 32%. These values closely match the 34% (25% to 39%)",
  "its southern and northern halves yielded 31% and 32%. These values closely match the 35% (25% to 40%)", "4.1 9 July transect")
M("13 July L1 (35%; 95% interval 12-42%), 9 July (34%; 25-39%) and 13 July L2 (34%; 0-42%)",
  "13 July L1 (36%; 95% interval 12-42%), 9 July (35%; 25-40%) and 13 July L2 (32%; 0-41%)", "4.1 most fossil")
M("campaign-median fossil fraction of 21% falls", "campaign-median fossil fraction of 22% falls", "4.1 median")
M("and on 5 and 10 July L1 (8% each), when", "and on 5 and 10 July L1 (8% and 9%), when", "4.1 lowest")
M("shows essentially no ethane relationship (slope = 0.003, r = 0.05)", "shows essentially no ethane relationship (slope = 0.004, r = 0.05)", "4.1 long transect")
M("show no ethane relationship (slope = -0.0008, r = -0.04; section S8", "show no ethane relationship (slope = 0.0003, r = 0.01; section S8", "4.1 DADS")
M("which alone would correspond to about 60% fossil", "which alone would correspond to about 61% fossil", "4.1 southbound")
M("interval of 3-60% captures", "interval of 4-61% captures", "4.1 interval")
M("on all four contributing transects (r = -0.35 to 0.23), so the flight’s 17% estimate",
  "on all four contributing transects (r = -0.27 to 0.21), so the flight’s 13% estimate", "4.1 8 July")
M("The median across the campaign is 21%; no flight-level point estimate reaches an even split at this calibration, and the highest, the first 13 July flight, is 35%.",
  "The median across the campaign is 22%; no flight-level point estimate reaches an even split at this calibration, and the highest, the first 13 July flight, is 36%.", "Figure 2 caption")
M("the 3 July L1 interval (23 to 26%)", "the 3 July L1 interval (21 to 25%)", "Figure 2 interval")
M("(10 July L1, within-transect slope 0.008)", "(10 July L1, within-transect slope 0.009)", "Figure 3 slope 1")
M("(13 July L1, slope 0.036)", "(13 July L1, slope 0.037)", "Figure 3 slope 2")
M("varies substantially across the campaign (0 to 35%)", "varies substantially across the campaign (0 to 36%)", "4.2 range")
M("(Pearson r = 0.46, p = 0.22, n = 9)", "(Pearson r = 0.45, p = 0.23, n = 9)", "4.2 wind r")
M("among the three most fossil-influenced (35% and 34%)", "among the three most fossil-influenced (36% and 32%)", "4.2 13 July")
M("and 9 July (34%) occurred", "and 9 July (35%) occurred", "4.2 9 July")
M("yet fossil fractions were 8%.", "yet fossil fractions were 8% and 9%.", "4.2 5/10 July")
M("(Spearman ρ = -0.23, p = 0.17, n = 36 transects)", "(Spearman ρ = -0.08, p = 0.62, n = 36 transects)", "4.2 cone rho")
M("cluster around 0.011 to 0.046 mol mol−1 (interquartile range)", "cluster around 0.013 to 0.048 mol mol−1 (interquartile range)", "4.2 IQR")
M("a combined 6.7 t/h, of which about 29% is fossil", "a combined 6.7 t/h, of which about 30% is fossil", "4.3 share")
M("approximately 2.0 t CH4/h to municipal solid-waste landfills, 1.7 t CH4/h to domestic wastewater",
  "approximately 1.9 t CH4/h to municipal solid-waste landfills, 1.6 t CH4/h to domestic wastewater", "4.3 subsectors")
M("give a median biogenic rate of 0.50 t CH4/h, a median 1.3 times", "give a median biogenic rate of 0.54 t CH4/h, a median 1.4 times", "4.3 Metro")
M("It assigns approximately 1.7 t CH4/h to metropolitan domestic wastewater", "It assigns approximately 1.6 t CH4/h to metropolitan domestic wastewater", "4.3 wastewater")
M("the allocated top-down fossil share is approximately 29%", "the allocated top-down fossil share is approximately 30%", "4.3 fossil share")
M("with the same 29% fossil share", "with the same 30% fossil share", "Figure 4 caption")
M("ranges from 19 to 26%. At the adopted calibration of 0.102 mol mol-1, the median is 21%, with individual flights ranging from 0 to 35%. "
  "At 0.0813 mol mol-1 the most fossil-influenced flight, 13 July L1, reaches 44%",
  "ranges from 20 to 28%. At the adopted calibration of 0.102 mol mol-1, the median is 22%, with individual flights ranging from 0 to 36%. "
  "At 0.0813 mol mol-1 the most fossil-influenced flight, 13 July L1, reaches 45%", "5 first paragraph")
M("only for an effective endmember below 0.042 mol mol-1 (Figures S4-S5); an assumed lean basin ratio of 0.061 mol mol-1 gives 35%",
  "only for an effective endmember below 0.045 mol mol-1 (Figures S4-S5); an assumed lean basin ratio of 0.061 mol mol-1 gives 37%", "5 break-even")
M("(21% at the adopted 0.102 mol mol−1 calibration, 19 to 26% across", "(22% at the adopted 0.102 mol mol−1 calibration, 20 to 28% across", "5 comparison")
M("(33 to 44% across these endmembers)", "(33 to 45% across these endmembers)", "5 most fossil")
M("compared with 74-81% inferred from", "compared with 72-80% inferred from", "5 biogenic share")
M("above the 19-26% campaign median", "above the 20-28% campaign median", "5 EPA")
M("approximately three times the 21% median", "nearly three times the 22% median", "5 EPA 2")
M("The campaign median is 19 to 26% fossil across", "The campaign median is 20 to 28% fossil across", "limitations 1")
M("only for an effective endmember below 0.042 mol mol−1 (i.e.", "only for an effective endmember below 0.045 mol mol−1 (i.e.", "limitations 2")

# Table 1, fossil column
t1 = main.tables[0]
for i, f in enumerate(FL, start=1):
    check(f"Table 1 row {i}", t1.rows[i].cells[0].text.strip(), LAB[i - 1])
    m_ = re.match(r"(\d+) \[(\d+)-(\d+)\]", T1[f]["Fossil_pct_CI"])
    O.set_cell(t1.rows[i].cells[2], f"{m_.group(1)} [{m_.group(2)} to {m_.group(3)}]")

# ======================================================================================
# SI
# ======================================================================================
S("compared with 0.021 mol mol-1 (-0.002 to 0.036) for the aircraft", "compared with 0.022 mol mol-1 (-0.002 to 0.037) for the aircraft", "S2.2 car")
S("but above the 0.042 mol mol-1 break-even of section S3", "but above the 0.045 mol mol-1 break-even of section S3", "S2.2 break-even")
check("car-plume endmember median", round(100 * st.median(sl) / float({r["quantity"]: r["value"] for r in rd("arc_ground_summary.csv")}["fossil_type_ratio_median_window_urban"])), 40)
S("the campaign median would be about 38%", "the campaign median would be about 40%", "S2.2 38%")
S("3 July L2 rises from 0 to 9% because", "3 July L2 rises from 0 to 11% because", "S3 QC 1")
S("8 July L1 falls from 17 to 0% under either mixing height, because its four weakly correlated transects (r = -0.35 to 0.23)",
  "8 July L1 falls from 13 to 0% under either mixing height, because its four weakly correlated transects (r = -0.27 to 0.21)", "S3 QC 2")
S("The campaign median is unchanged at 21% and no flight", "The campaign median is unchanged at 22% and no flight", "S3 QC 3")
S("but the two 13 July flights move to 27 and 43%", "but the two 13 July flights move to 29 and 41%", "S3 QC 4")
S("The campaign median is 21% in all three columns.", "The campaign median is 22% in all three columns.", "Table S3 caption")
S("everywhere above βsource = 0.042 mol mol-1", "everywhere above βsource = 0.045 mol mol-1", "Figure S4 caption 1")
S("for βsource above about 0.072 mol mol-1", "for βsource above about 0.073 mol mol-1", "Figure S4 caption 2")
S("only when βsource falls to 0.042 mol mol-1", "only when βsource falls to 0.045 mol mol-1", "S3 break-even")
S("lies above the 0.042 mol mol-1 break-even", "lies above the 0.045 mol mol-1 break-even", "S3 break-even 2")
S("(the highest, 13 July L1, reaches 44% at 0.0813)", "(the highest, 13 July L1, reaches 45% at 0.0813)", "S3 0.0813")
S("(median 35%, with three flights above 50%)", "(median 37%, with three flights above 50%)", "S3 0.061")
S("the campaign median stays between 19 and 26% for every mixture with the basin ratios of 0.0813 and 0.102 (inventory-weighted mixture, p = 0.67, basin ratio 0.0813: 21%, "
  "no flight above the halfway line; distribution gas alone: 19%) and between 19 and 35% with the assumed 0.061 (22% at the inventory weighting",
  "the campaign median stays between 20 and 28% for every mixture with the basin ratios of 0.0813 and 0.102 (inventory-weighted mixture, p = 0.67, basin ratio 0.0813: 22%, "
  "no flight above the halfway line; distribution gas alone: 20%) and between 20 and 37% with the assumed 0.061 (24% at the inventory weighting", "S3 Denver gas")
S("once p exceeded 0.44 to 0.77 (assumed basin ratio 0.061), 0.62 to 0.88 (0.0813) or 0.72 to 0.91 (0.102), reaching 47 to 65% at the inventory weighting",
  "once p exceeded 0.38 to 0.66 (assumed basin ratio 0.061), 0.58 to 0.82 (0.0813) or 0.69 to 0.87 (0.102), reaching 50 to 69% at the inventory weighting", "S3 East Coast")
S("gives 0.024 (3 July L1), 0.039 (9 July), 0.044 (13 July L1) and 0.043 (13 July L2)", "gives 0.024 (3 July L1), 0.040 (9 July), 0.044 (13 July L1) and 0.041 (13 July L2)", "S3 floors")
S("0.61 mol mol−1 on a 28-sample transect at 2.35 km on 13 July L2 (r = 0.29) and 1.17 on a 25-sample transect on 5 July L1 (r = 0.24)",
  "3.6 mol mol−1 on a 19-sample transect on 8 July L1 (r = 0.12) and 1.12 on a 25-sample transect on 5 July L1 (r = 0.25)", "S3 steepest")
S("(0.044 on 13 July L1 and 0.043 on 13 July L2)", "(0.044 on 13 July L1 and 0.041 on 13 July L2)", "S3 strongest floors")
S("allow 41 to 72% of the fossil methane", "allow 40 to 70% of the fossil methane", "S3 floor shares 1")
S("and 60 to 85% for a basin ratio", "and 60 to 84% for a basin ratio", "S3 floor shares 2")
S("(slope = 0.003, r = 0.05). A second", "(slope = 0.004, r = 0.05). A second", "S3 10 July 1")
S("gives 0.016 (r = 0.20)", "gives 0.020 (r = 0.25)", "S3 10 July 2")
S("corresponding to fossil fractions of 3%, 16% and 60%", "corresponding to fossil fractions of 4%, 20% and 61%", "S3 10 July 3")
S("(slope = -0.0008, r = -0.04; section S8), consistent", "(slope = 0.0003, r = 0.01; section S8), consistent", "S3 DADS")
S("interval of 3 to 60% captures", "interval of 4 to 61% captures", "S3 interval")
S("(r = -0.35 to 0.23), and on 5 July L1", "(r = -0.27 to 0.21), and on 5 July L1", "S3 8 July r")
S("such as 13 July L1 (43 to 35%) and 8 July L1 (80 to 17%)", "such as 13 July L1 (43 to 36%) and 8 July L1 (80 to 13%)", "S3 estimators 1")
S("such as 10 July L1 (0 to 8%)", "such as 10 July L1 (0 to 9%)", "S3 estimators 2")
S("to 8% under the within-transect fit", "to 9% under the within-transect fit", "S3 Simpson 1")
S("(pooled r = 0.49), falls to 17%.", "(pooled r = 0.49), falls to 13%.", "S3 Simpson 2")
S("the median fossil fraction ranges from 22 to 31%, including 22% at the adopted 20 ppb threshold; it stays at 22 to 24% from 5 to 20 ppb and at 28 to 31% from 25 to 50 ppb",
  "the median fossil fraction ranges from 23 to 32%, including 23% at the adopted 20 ppb threshold; it stays at 23 to 24% from 5 to 20 ppb and at 25 to 32% from 25 to 50 ppb", "S4 panel")
S("its fossil fraction remains within 32-36% from 5 to 50 ppb", "its fossil fraction remains within 33-37% from 5 to 50 ppb", "S4 13 July")
S("the estimate for 10 July L1 falls from about 21% to 0% as", "the estimate for 10 July L1 falls from about 22% to 0-2% as", "S4 10 July")
S("rises from about 21% to 30-33% as its contributing transects drop from five to two or three above 20 ppb",
  "rises from about 21% with five such transects (5 to 15 ppb) to 24% with three at 20 ppb and 31 to 33% with two or three from 25 to 50 ppb", "S4 3 July")
S("remains between 0.011 and 0.022 mol mol-1 across thresholds of 5-75 ppb", "remains between 0.011 and 0.023 mol mol-1 across thresholds of 5-75 ppb", "S4 basin")
S("The median falls to 0.006 mol mol−1 only at the highest threshold, 100 ppb, when just four flights remain.",
  "The median falls to 0.002 mol mol−1 only at the highest threshold, 100 ppb, when just six flights remain.", "S4 basin 100")
S("The 21% campaign median reported", "The 22% campaign median reported", "S4 limits 1")
S("the fixed panel gives 22 to 24% at thresholds up to 20 ppb and 28 to 31% above", "the fixed panel gives 23 to 24% at thresholds up to 20 ppb and 25 to 32% above", "S4 limits 2")
S("rather than establishing 21% as a precise", "rather than establishing 22% as a precise", "S4 limits 3")
S("The resulting fossil fractions are 29, 0, 8, 0, 32, 16, 22, 41 and 43%", "The resulting fossil fractions are 29, 0, 8, 0, 33, 17, 23, 42 and 41%", "S4 track 1")
S("The campaign median changes from 21% to 22%, and no flight", "The campaign median changes from 22% to 23%, and no flight", "S4 track 2")
S("on 8 July L1 (17 to 0%) and the two 13 July flights (35 to 41% and 34 to 43%)", "on 8 July L1 (13 to 0%) and the two 13 July flights (36 to 42% and 32 to 41%)", "S4 track 3")
S("The fossil fractions become 22, 0, 15, 28, 35, 12, 42 and 46%", "The fossil fractions become 22, 0, 15, 28, 36, 12, 42 and 46%", "S4 aloft 1")
S("the median of these eight flights rises from 21% to 25% (29%",
  "the median of these eight flights rises from 18% with the paper's background (22% over all nine flights) to 25% (29%", "S4 aloft 2")
S("10 July L1 moves from 8 to 12%", "10 July L1 moves from 9 to 12%", "S4 aloft 3")
S("bracketing the campaign median (21 to 29%; the sweep below widens this to 18 to 33%)", "bracketing the median fossil fraction (18 to 29% on these eight flights; over all nine flights the sweep below gives 19 to 36%)", "S4 aloft 4")
S("The campaign median stays between 18 and 33% over the 45 settings (22 to 26% with a constant background) and is at or below 26% in 27 of them; "
  "windows wider than the paper's with percentiles up to 10% give 18 to 29%, whereas windows of 120 to 180 samples with the same percentiles give 27 to 33%",
  "The campaign median stays between 19 and 36% over the 45 settings (22 to 26% with a constant background) and is at or below 26% in 23 of them; "
  "windows wider than the paper's with percentiles up to 10% give 19 to 30%, whereas windows of 120 to 180 samples with the same percentiles give 25 to 36%", "S4 grid")
S("9 July (29-38%)", "9 July (28-39%)", "S4 grid flights 1")
S("8 July L1 spans 0-100%, 5 July L1 spans 0-26%", "8 July L1 spans 13-100%, 5 July L1 spans 0-27%", "S4 grid flights 2")
S("and 10 July L1 spans 0-25%", "and 10 July L1 spans 0-26%", "S4 grid flights 3")
S("span 10-35% and 21-46%", "span 11-37% and 24-46%", "S4 grid flights 4")
S("retain just 50-186 samples above", "retain just 22-186 samples above", "S4 grid 8 July 1")
S("distributed across three or four transects", "distributed across two to four transects", "S4 grid 8 July 2")
S("(r = -0.35 to 0.23; section S3)", "(r = -0.27 to 0.21; section S3)", "S4 grid 8 July 3")
# S4.1: the alignment is now applied
S("on separate sample lines, and our processing applies no relative lag correction between them.",
  "on separate sample lines, so we estimated their relative offset and corrected for it.", "S4.1 1")
S("at zero shift the procedure reproduces Table 1 on all nine flights.", "at the adopted -1 s shift the procedure reproduces Table 1 on all nine flights.", "S4.1 2")
S("is 0.032 at zero shift)", "is 0.032 at the adopted -1 s shift)", "S4.1 3")
S("The uncorrected alignment therefore lies within 2 percentage points of the best-aligned result (21 against 22%), and the adopted analysis is left uncorrected (Figure S9).",
  "We therefore shift the ethane record 1 s later in every analysis of this study; without the shift the campaign median would be 21% rather than 22% (Figure S9).", "S4.1 4")
S("gives a campaign median of 24% (largest per-flight change 7 points, on 8 July L1", "gives a campaign median of 22% (largest per-flight change 5 points, on 8 July L1", "S4.1 precision 1")
S("and a stress value of 0.5 ppb gives 20%.", "and a stress value of 0.5 ppb gives 22%.", "S4.1 precision 2")
S("the shaded band marks the estimated -1 s offset", "the shaded band marks the estimated and adopted -1 s offset", "Figure S9 caption 1")
S("and the blue line marks the estimated -1 s offset", "and the blue line marks the estimated and adopted -1 s offset", "Figure S9 caption 2")
S("with individual flight values ranging from 0.020 to 0.035", "with individual flight values ranging from 0.019 to 0.035", "S5 range")
S("12 July L1 (0.112, r = 0.88) and 28 June (0.044, r = 0.82)", "12 July L1 (0.110, r = 0.86) and 28 June (0.045, r = 0.86)", "S5 single transects")
S("implied fossil-source ratio of approximately 0.063 mol mol-1.", "implied fossil-source ratio of approximately 0.064 mol mol-1.", "S5 implied")
S("remain above 0.042 mol mol-1, the endmember at which", "remain above 0.045 mol mol-1, the endmember at which", "S5 break-even")
S("Using 0.063 mol mol-1 would raise that median to approximately 34%.", "Using 0.064 mol mol-1 would raise that median to approximately 35%.", "S5 conditional")
S("the median aircraft fossil fraction is 34% (31-42% across the regional reference endmembers)", "the median aircraft fossil fraction is 37% (34-46% across the regional reference endmembers)", "S7.1 median")
S("and 0.44 (p = 0.10) for v2.0beta", "and 0.48 (p = 0.07) for v2.0beta", "S7.1 rho")
S("the slope is -0.0008 (r = -0.04), a campaign-specific", "the slope is 0.0003 (r = 0.01), a campaign-specific", "S8 DADS 1")
S("gives -0.003 (r = -0.18; 16 samples)", "gives -0.005 (r = -0.32; 16 samples)", "S8 DADS 2")
S("10 to 24 samples, slopes 0.025 to 0.050)", "10 to 24 samples, slopes 0.029 to 0.058)", "S8 oil and gas")
S("(slopes of 0.024 to 0.066 where r is at least 0.7)", "(slopes of 0.024 to 0.086 where r is at least 0.7)", "S8 relaxed")
S("give per-flight slopes of 0.006 to 0.081 (median 0.027)", "give per-flight slopes of 0.006 to 0.083 (median 0.027)", "S8 control")
S("(Pearson r = 0.46, n = 9, not significant, p = 0.22)", "(Pearson r = 0.45, n = 9, not significant, p = 0.23)", "Figure S14 caption")
S("(Spearman ⍴ = -0.23, p = 0.17) and with the basin exposure fraction (⍴ = 0.00); DJB-facing transects (angle at most 45°, n = 22) have a median slope of 0.028 mol mol−1 "
  "against 0.022 for the rest (Wilcoxon p = 0.37). The six transects above 1 km above ground have the same median slope (0.025) as the 30 below. "
  "The steepest transect slopes (0.61 on the second 13 July flight at 2.35 km and 1.17 on 5 July L1) come from weakly correlated transects (r = 0.29 and 0.24) "
  "with fewer than 30 gated samples and are not evidence of ethane-rich air aloft.",
  "(Spearman ⍴ = -0.08, p = 0.62) and with the basin exposure fraction (⍴ = 0.12); DJB-facing transects (angle at most 45°, n = 22) have a median slope of 0.028 mol mol−1 "
  "against 0.024 for the rest (Wilcoxon p = 0.88). The six transects above 1 km above ground have a median slope of 0.023, against 0.028 for the 30 below. "
  "The steepest transect slopes (3.6 on 8 July L1 and 1.12 on 5 July L1, both about 270 m above ground) come from weakly correlated transects (r = 0.12 and 0.25) "
  "with fewer than 30 gated samples and are not evidence of ethane-rich air.", "S9 cone")
S("the highest fossil fraction (35%)", "the highest fossil fraction (36%)", "Figure S17 caption")
S("and their biogenic parts 0 to 2.63 t/h. Relative to the v2.0beta waste emissions in the fetch, the aircraft biogenic rate is 1.19 in the median",
  "and their biogenic parts 0 to 2.64 t/h. Relative to the v2.0beta waste emissions in the fetch, the aircraft biogenic rate is 1.15 in the median", "S11 pooled")
S("carries an ethane signal (slope 0.13)", "carries an ethane signal (slope 0.12)", "S11 8 July")
S("give a median biogenic rate of 0.50 t/h (total 0.39 to 3.68 t/h), 1.30 times", "give a median biogenic rate of 0.54 t/h (total 0.39 to 3.68 t/h), 1.39 times", "S11 Metro")
S("gives 0.50 t/h and 1.30 times.", "gives the same 0.54 t/h and 1.39 times.", "S11 Metro wind")
S("0.85 t/h (2.14 times) at the wastewater complex", "0.85 t/h (2.1 times) at the wastewater complex", "S11 ground lidar")
S("gave a slope of 0.032 (r = 0.88), or 32% fossil. That is indistinguishable from the 34% for", "gave a slope of 0.037 (r = 0.91), or 37% fossil. That is indistinguishable from the 35% for", "S12 sector")
S("27, 27 and 21.5% for the three backgrounds, against 21% for the within-transect fit",
  "27, 27 and 21.5% for the three backgrounds (the last over the eight flights with air above the boundary layer), against 22% for the within-transect fit", "S13.1 1")
S("The zero-intercept ratio gives 44, 39 and 39.5%", "The zero-intercept ratio gives 44, 39 and 40%", "S13.1 2")
S("on 10 July L1 it moved from 39 to 55%", "on 10 July L1 it moved from 40 to 55%", "S13.1 3")
S("the southern and northern halves of that stretch each give 0.033 (32%). That agrees with the 34% (25 to 39%)",
  "the southern and northern halves of that stretch give 0.032 (31%) and 0.033 (32%). That agrees with the 35% (25 to 40%)", "S13.2 halves")
S("(0.052; fitted slope 0.043, r = 0.89)", "(0.052; fitted slope 0.044, r = 0.90)", "S13.2 high pass")

# ---- HRRR-STILT (script 64): same 112 receptors, rerun with a fixed HYSPLIT seed (KRAND = 2) --------------
SQ = {r["quantity"]: float(r["value"]) for r in rd("stilt_exposure_quantities.csv")}
ST = {r["test"].strip(): r for r in rd("stilt_exposure_summary.csv")}
SL = rd("stilt_exposure_legs.csv"); check("STILT transects", len(SL), 28)
check("STILT receptors", len(rd("stilt_exposure_receptors.csv")), 112)
fog = [float(r["og_basin"]) / float(r["total"]) for r in SL]
sh = lambda k: round(100 * st.median(float(r[k]) / float(r["total"]) for r in SL))
v2sh = lambda k: round(100 * st.median(float(r[k]) / float(r["v2_total"]) for r in SL))
def q7(v, q):
    v = sorted(v); h = (len(v) - 1) * q; lo = int(h); return v[lo] + (h - lo) * (v[min(lo + 1, len(v) - 1)] - v[lo])
oe = [float(r["obs_over_pred"]) for r in SL]; ov = [float(r["obs_over_pred_v2"]) for r in SL]
check("STILT basin shares", (round(100 * SQ["median f_og_stilt (all legs)"]), round(100 * min(fog)), round(100 * max(fog)), round(100 * SQ["median f_djbcore_stilt"]),
      round(100 * SQ["median f_og_stilt with basin O&G x2"])), (27, 11, 74, 15, 43))
check("STILT class shares", (sh("waste"), sh("ng_dist"), sh("livestock"), v2sh("v2_og"), v2sh("v2_waste"), v2sh("v2_ag")), (46, 12, 10, 46, 34, 14))
t_ = lambda k: (ST[k]["rho"], ST[k]["p"])
check("STILT rho", (t_("slope vs f_og_stilt (basin O&G share of predicted dCH4)"),
      t_("slope vs DJB-core share (basin O&G north of 40.05 N)"), t_("slope vs inventory-predicted slope")[0], t_("slope vs GRA2PES v2.0beta-predicted slope")[0],
      t_("observed vs predicted dCH4 (transport check)")), (("-0.21", "0.28"), ("0.2", "0.31"), "-0.03", "-0.17", ("0.33", "0.085")))
low = [r for r in rd("stilt_exposure_summary.csv") if r["test"].strip() == "same, legs < 1 km AGL"][0]; check("STILT rho < 1 km", low["rho"], "-0.09")
check("STILT slopes", (round(SQ["median predicted slope"], 3), round(SQ["v2: median predicted slope"], 3), round(SQ["median observed slope"], 3)), (0.041, 0.048, 0.025))
check("STILT ratios", (round(st.median(oe), 1), round(q7(oe, .25), 1), round(q7(oe, .75), 1), round(st.median(ov), 1), round(q7(ov, .25), 1), round(q7(ov, .75), 1),
      round(SQ["v2: median predicted/EPA-predicted dCH4"], 1), round(SQ["median |aircraft - HRRR| wind direction (deg)"] + 1e-9)), (3.8, 2.0, 5.3, 1.9, 1.0, 2.9, 1.8, 27))
M("(ρ = -0.04 between the transect slope and the modeled basin share", "(ρ = -0.21 between the transect slope and the modeled basin share", "4.2 STILT rho")
M("median transect ethane-to-methane slopes of 0.045 (EPA)", "median transect ethane-to-methane slopes of 0.041 (EPA)", "4.3 STILT slope")
M("but only a median 32% of the footprint-weighted enhancement, with oil and gas at 46%", "but only a median 34% of the footprint-weighted enhancement, with oil and gas at 46%", "4.3 STILT shares")
M("(Spearman ρ = -0.05 and -0.23 between observed and predicted slopes)", "(Spearman ρ = -0.03 and -0.17 between observed and predicted slopes)", "4.3 STILT rho")
M("attribute roughly 26 to 42% of the predicted urban enhancement to basin oil and gas",
  "attribute a median 27% of the predicted urban enhancement to basin oil and gas, or 43% if basin oil-and-gas emissions are doubled", "limitations STILT")
S("basin oil and gas accounts for a median 26% of the predicted urban enhancement (range 15 to 72%; 17% from the basin north of 40.05°N), or 42% if basin oil-and-gas emissions are doubled. "
  "Waste accounts for 42%, distribution and post-meter gas for 12% and livestock for 10%. As with the cone, the observed transect slope is uncorrelated with fOG (Spearman ρ = -0.04, p = 0.86, n = 28; "
  "ρ = 0.11 for the 22 transects below 1 km) and with the share from the basin north of 40.05°N (ρ = 0.32, p = 0.09). The median inventory-predicted slope is 0.045 mol mol−1",
  "basin oil and gas accounts for a median 27% of the predicted urban enhancement (range 11 to 74%; 15% from the basin north of 40.05°N), or 43% if basin oil-and-gas emissions are doubled. "
  "Waste accounts for 46%, distribution and post-meter gas for 12% and livestock for 10%. As with the cone, the observed transect slope is uncorrelated with fOG (Spearman ρ = -0.21, p = 0.28, n = 28; "
  "ρ = -0.09 for the 22 transects below 1 km) and with the share from the basin north of 40.05°N (ρ = 0.20, p = 0.31). The median inventory-predicted slope is 0.041 mol mol−1", "S9 STILT 1")
S("neither prediction tracks the observed transect-to-transect variation (ρ = -0.05 and -0.23). In the footprint-weighted v2.0beta, oil and gas is a median 46% of the predicted enhancement, waste 32% and agriculture 14%.",
  "neither prediction tracks the observed transect-to-transect variation (ρ = -0.03 and -0.17). In the footprint-weighted v2.0beta, oil and gas is a median 46% of the predicted enhancement, waste 34% and agriculture 14%.", "S9 STILT 2")
S("The observed and EPA-predicted enhancements are weakly related across transects (ρ = 0.32, p = 0.10).",
  "The observed and EPA-predicted enhancements are weakly related across transects (ρ = 0.33, p = 0.09).", "S9 STILT 3")
S("The observed enhancement is a median 3.3 times the EPA-predicted enhancement (interquartile range 2.0 to 4.8) and 1.9 times the v2.0beta-predicted enhancement (1.0 to 2.7); v2.0beta predicts a median 1.7 times",
  "The observed enhancement is a median 3.8 times the EPA-predicted enhancement (interquartile range 2.0 to 5.3) and 1.9 times the v2.0beta-predicted enhancement (1.0 to 2.9); v2.0beta predicts a median 1.8 times", "S9 STILT 4")
S("at roughly 26 to 42% of the urban enhancement in the EPA inventory", "at roughly 27 to 43% of the urban enhancement in the EPA inventory", "S9 STILT 5")

# ---- HRRR-STILT for the 9 July transect east of the city (script 113, same fixed seed) ----------------------
DS = rd("downwind_leg_0709_stilt.csv"); check("9 July receptors", len(DS), 16)
gv = lambda g, k: [float(r[k]) for r in DS if r["group"] == g]
pc = lambda v: round(100 * v)
check("9 July STILT", (pc(st.median(gv("low_box", "foot_share_box"))), pc(min(gv("low_box", "foot_share_box"))), pc(max(gv("low_box", "foot_share_box"))),
      pc(st.median(gv("low_box", "share_box"))), pc(min(gv("low_box", "share_box"))), pc(max(gv("low_box", "share_box"))),
      pc(st.median(gv("low_box", "share_north"))), pc(st.median(gv("low_box", "share_og_basin"))), pc(st.median(gv("high_box", "foot_share_box")))),
      (19, 4, 42, 9, 4, 22, 34, 34, 12))
south = sorted((float(r["lati"]), float(r["foot_share_box"])) for r in DS if r["group"] == "low_box")[:4]
check("9 July southern half footprint in box", [pc(x[1]) for x in south], [42, 34, 34, 20])
M("only about a quarter (median 27%) of the transect’s footprint", "only about a fifth (median 19%) of the transect’s footprint", "4.1 9 July footprint")
S("cells inside the box hold a median of 27% of the footprint itself, which involves no inventory (3% at the northern end to 52% at the southern end), and contribute 12% of the enhancement "
  "predicted from the EPA gridded inventory (1 to 42%); cells north of 40.05°N contribute 43% of that enhancement, and basin-type oil and gas accounts for 41% of it. "
  "For the four receptors on the high pass the box holds 13% of the footprint.",
  "cells inside the box hold a median of 19% of the footprint itself, which involves no inventory (4% at the northern end to 42% at the southern end), and contribute 9% of the enhancement "
  "predicted from the EPA gridded inventory (4 to 22%); cells north of 40.05°N contribute 34% of that enhancement, and basin-type oil and gas accounts for 34% of it. "
  "For the four receptors on the high pass the box holds 12% of the footprint.", "S13.2 STILT")
S("where the box holds a third to a half of the footprint", "where the box holds a fifth to two-fifths of the footprint", "S13.2 southern half")

# ---- wording made exact in the final review (4 Dec 2026) ------------------------------------------------------
GQ = {}
for r in rd("background_grid_sensitivity.csv"):
    v = num(r["fossil_pct"])
    if v is not None: GQ.setdefault(r["flight"], []).append(v)
span = {f: max(v) - min(v) for f, v in GQ.items()}
check("grid spans", [round(span[f]) for f in ("20240708_R0_L1", "20240705_R0_L1", "20240710_R0_L1", "20240712_R0_L1", "20240713_R0_L2")], [87, 27, 26, 26, 22])
M("The largest changes occur on the three flights with the widest uncertainty intervals in Table 1.",
  "Some of the largest changes occur on the three flights with the widest uncertainty intervals in Table 1.", "3.2 grid wording")
S("The three flights most sensitive to background choice also have the widest uncertainty intervals in Table 1:",
  "The three flights with the widest uncertainty intervals in Table 1 are among the most sensitive to background choice:", "S4 grid wording")
M("(i.e., as ethane-poor as the gas delivered to East Coast cities)", "(approaching the ethane-poor gas delivered to East Coast cities)", "limitations East Coast")

# ---- SI title as in the main text ---------------------------------------------------------------------------
S("Airborne ethane reveals biogenic-dominated urban methane in Denver", "Airborne ethane reveals biogenic-dominated methane in Denver", "SI title")
# ---- third review, 4 Dec: wording and accuracy of methods and results ----
M("all 38 urban transects flown below 1 km above ground lay inside the boundary layer measured along the track",
  "all 38 urban transects flown below 1 km above ground that had a retrieval along the track lay inside the boundary layer measured there", "2.4 transects with a retrieval")
M("urban transects on the 7 flights with archived HRRR meteorology", "urban transects on the seven flights with archived HRRR meteorology", "4.2 STILT count style")
M("it comes from a single ground lidar about 40 km from the urban core",
  "it comes from a ground-based lidar (for 12 July L1, a single lidar about 40 km from the urban core)", "limitations ground lidar")
M("that share is slightly above the 39%", "that share is above the 39%", "3.3 implied share")
M("This allocation is intended as a qualitative check, alone. It does not rely on a transport model or combination of estimators and leverages only on the primary",
  "This allocation is intended only as a qualitative check. It does not rely on a transport model or a combination of estimators and uses only the primary", "3.5 wording")
M("the relationship is exploratory, only", "the relationship is only exploratory", "4.2 wording")
M("The three flights that reach 50%, 5, 8, and 10 July L1, belong to low-correlation flights",
  "The three flights whose intervals reach 50%, 5, 8 and 10 July L1, are low-correlation flights", "4.1 wording")
S("The flight-coincident Doppler-lidar mixing heights are listed, but are not used in the analysis.",
  "The flight-coincident Doppler-lidar mixing heights are listed for reference. They enter only the sensitivity tests and the single-transect rates of section S11, not the enhancement-ratio results.", "S1.1.2 mixing height use")
S("11 placed the entire city upwind, 9 spanned at least 80% of its width, five provided adequate vertical coverage",
  "Of these, 11 placed the entire city upwind, 9 spanned at least 80% of its width, 5 provided adequate vertical coverage", "S1.2 numerals")
S("so that repeats are not counted as independent measurements",
  "so that each second carries the block mean rather than a reading carried forward", "S2.1 averaging")
S("and the York slope is 15% lower", "and the York slope is 15% lower in the basin and 20% lower inside the box", "S2.2 analyzer")
S("96% of those lie inside the boundary layer (section S1.1)", "96% of those lie inside the boundary layer (main text, section 2.4)", "S3 reference")
S("Four flights yield consistently low fossil fractions across all background settings:", "Four flights vary least across the background settings:", "S4 sweep wording")
# ---- fourth review, 4 Dec: tables, definitions and method statements checked against outputs and code ----
M("we compared each flight’s airborne mixing height (the median of the retrievals inside the analysis box)",
  "we compared each flight’s airborne mixing height (defined as above)", "2.4 BLH definition")
M("median 3.0 ppb across the 19 flights with urban transects", "median 3.0 ppb across the 19 flights with at least 50 urban-transect samples", "3.3 scatter flights")
S("BLH gives the mixing height from the airborne Doppler lidar (median of the in-box retrievals)",
  "BLH gives the mixing height from the airborne Doppler lidar (median of the in-box retrievals, or of all retrievals along the track for 5 July L2 and 8 July L2, which had fewer than three in the box)", "Table S1 BLH")
S("Conversely, screens located fully beyond the city, 24 to 42 km away, failed on vertical coverage (one or two levels, or a stack below the mixing height) and often also on width or transport.",
  "Conversely, every screen located beyond the city (26 to 43 km from the box center) spanned less than 80% of the city width, and all but one also failed on vertical coverage (one or two levels, a lowest transect too high, or a stack below the mixing height). The exception, a four-level stack 32 km west of the box center on 5 July L1, had unsteady wind (constancy 0.34).", "S1.2 beyond-city screens")
S("local sampling windows within 09:36 to 18:00", "flight times within 09:36 to 18:00 local time", "S3 flight times")
S("the ground value of 3.35 km removes none of its transects", "the ground value over its urban-transect sampling window, 3.25 km, removes none of its transects", "S3 ground BLH 3 July L2")
S("its 1.75 km on 13 July L2", "its 1.83 km on 13 July L2", "S3 ground BLH 13 July L2")
S("The within-transect estimator removes this between-transect term and therefore requires no post hoc truncation at zero.",
  "The within-transect estimator removes this between-transect term. Its slope is negative only on 3 July L2 (-0.002, set to 0% by Equation 3), where the pooled slope is also negative.", "S3 truncation")
S("Across the 19 flights with urban transects", "Across the 19 flights with at least 50 urban-transect samples", "S4 scatter flights")
S("often coincide with the loss of contributing transects as the threshold rises.",
  "often coincide with the loss of transects as the threshold rises (counted here as transects with at least one sample above the threshold; a transect needs ten to enter the fit).", "S4 transect count definition")
S("the median number of contributing transects falls from 5.5 to 2", "the median number of such transects falls from 5.5 to 2", "S4 such 1")
S("retains seven contributing transects from 5 to 20 ppb", "retains seven such transects from 5 to 20 ppb (six of them enter the fit at 20 ppb)", "S4 such 2")
S("as the number of contributing transects drops from six to three", "as the number of such transects drops from six to three", "S4 such 3")
S("retains three or fewer contributing transects at that threshold", "has samples above that threshold on three or fewer transects", "S4 such 4")
# ---- Figure S2 map relabeled (4 Dec): enhancement along the drives from every sample (scripts 03 and 26) ----
M("we map the spatial pattern of the detected plumes over the co-located",
  "we map the methane enhancement along the survey drives around the co-located", "2.2 Figure S2 map")
S("The size and spatial pattern of these plumes are shown in Figure S2.",
  "Figure S2 shows the per-survey enhancements at each facility and the methane enhancement along the drives around the refinery.", "S2.1 Figure S2 call-out")
S("Figure S2: CDPHE mobile-survey plumes.", "Figure S2: CDPHE mobile surveys.", "Figure S2 title")
S("The strongest enhancements cluster around the refinery and along the roads bordering the complex.",
  "Enhancements within 1 km of the refinery or the plant are about twice those more than 3 km away (median bin 95th percentile 0.063 against 0.028 ppmv), although most of the strongest bins (the top 2%) lie 2 km or more from them.", "Figure S2 clustering")
S("Right: every plume detection from the Suncor surveys, mapped and colored by enhancement, over a Denver basemap (Vulcan fossil-CO2, the same offline layer used in Figures 1 and S16)",
  "Right: methane enhancement along every Suncor survey drive. All samples are grouped into bins of about 50 m, and each bin is colored by the 95th percentile of its enhancement above the 2-min rolling background. The basemap is Vulcan fossil-CO2, the same offline layer used in Figures 1 and S17", "Figure S2 right panel")

# ---- claims review, 5 Dec: statements in methods, results and discussion made exact ----
CMP = [r for r in rd("carbonmapper_denver_plumes.csv") if r["gas"] == "CH4" and r["kg_hr"] not in ("", "NA")]
cmin = lambda pf: round(min(float(r["kg_hr"]) for r in CMP if r["platform"] == pf) / 1000, 2)
check("Carbon Mapper smallest quantified plumes", (cmin("Tanager"), cmin("ISS"), cmin("Global Airborne Observatory")), (0.14, 0.30, 0.02))
CD = rd("co_diurnal_sensitivity.csv"); f3 = [float(r["factor_window3h"]) for r in CD]
check("CO 3-h factors", (round(min(f3), 1), round(max(f3), 1)), (0.9, 1.7))
M("against a co-emitted combustion tracer, CO or CO2,", "against a combustion tracer emitted across the same area, CO or CO2,", "1 tracer wording")
M("plume thresholds, roughly 0.1 t CH4/h for the satellite observations and lower for the airborne platform.",
  "plume thresholds: the smallest quantified plumes in this catalogue are 0.14 (Tanager-1), 0.30 (EMIT) and 0.02 t CH4/h (airborne observatory).", "2.5 detection thresholds")
M("using criteria fixed before examining any trace-gas measurements.",
  "using criteria that involve no trace-gas measurement and were fixed before any fit was run on the resulting transects.", "3.1 transect criteria")
M("Plumes were flagged where the enhancement exceeded three times a robust noise scale, σ,",
  "Where plumes were flagged (the ARL car, section S2.2), the criterion was an enhancement exceeding three times a robust noise scale, σ,", "3.2 plume flag scope")
M("We applied this background-and-enhancement procedure identically", "We applied the background-and-enhancement calculation identically", "3.2 procedure scope")
M("With the ground-based measurements collected by the CDPHE facility surveys and the ARL car, the procedure was used to isolate plumes (sections S2.1-S2.2).",
  "With the ground-based measurements, the procedure gave the methane enhancements along the CDPHE survey drives and isolated the plumes crossed by the ARL car (sections S2.1-S2.2).", "3.2 ground use")
M("lies below every endmember considered, including the assumed lean basin ratio", "lies below the regional reference values and the assumed lean basin ratio", "3.3 floors 1")
M("do not exclude an ethane-poor fossil source (section S3)", "do not exclude a large ethane-poor component in the fossil mixture (section S3)", "3.3 floors 2")
M("Using this lower, conditional range would", "Using this lower, conditional value would", "3.3 conditional value")
M("so the regression is driven by co-emitted plume air and not background variability", "so the regression is driven by plume air and not background variability", "3.4 plume air")
M(", or to 7.3 to 9.3 t", "; including the 3 h before sampling gives factors of 0.9 to 1.7 and 7.3 to 9.3 t", "3.4 diurnal 1")
M("/h if the 3 h before sampling are included (section S6)", "/h (section S6)", "3.4 diurnal 2")
M("also includes summertime biogenic respiration.", "also includes summertime biospheric exchange, daytime uptake by vegetation as well as respiration.", "3.4 biosphere 1")
M("this criterion also reduces biogenic influence by excluding flights in which respiration weakens the",
  "this criterion also reduces biospheric influence by excluding flights in which that exchange weakens the", "3.4 biosphere 2")
M("cannot eliminate the respiration contribution entirely", "cannot eliminate the biospheric contribution entirely", "3.4 biosphere 3")
M("falls within the range of previous airborne urban estimates.", "falls within the range of previous urban estimates.", "4.1 previous estimates")
M("Ordinary least squares and York agree closely across the campaign,", "Ordinary least squares and pooled York agree within 2 percentage points on eight of the nine flights,", "4.1 estimators")
M("consistent with summertime biogenic", "consistent with summertime biospheric exchange of", "4.2 biosphere")
M("against 0.025 observed. Thus, even after accounting for transport, both inventories imply",
  "against 0.025 observed (the predictions assume source ratios of 0.102 for oil and gas and 0.110 for distribution and post-meter gas). Thus, even after accounting for transport and at these source ratios, both inventories imply", "4.3 STILT source ratios")
M("contrast with previous urban airborne methane studies.", "contrast with previous urban methane studies, most of them airborne.", "5 previous studies")
M("are 58 to 65% for Los Angeles,", "are 58 to 65% for Los Angeles from on-road surveys in June 2013,", "5 LA on-road")
M("because the underlying campaigns were also conducted during the warm season, in May-June 2010,",
  "because its measurements were also made during the warm season: the on-road surveys in June 2013, and the airborne campaigns that attributed 52 to 57% of the basin's methane to natural gas in May-June 2010,", "5 LA campaigns")
M("in this campaign, because summertime biogenic", "in this campaign, which is consistent with summertime biospheric exchange of", "5 biosphere 1")
M("CO2 weakens the CH4:CO2 correlation", "CO2 weakening the CH4:CO2 correlation", "5 biosphere 2")
M("was disproportionately biogenic,", "was predominantly biogenic,", "5 summary wording")
S("lies below every endmember considered.", "lies below the regional reference values and the assumed lean basin ratio; it exceeds only the East Coast distribution-gas ratios (0.019 to 0.037).", "S3 floors 1")
S("The transect-level floors therefore do not exclude an ethane-poor fossil source,", "The transect-level floors therefore do not exclude a large ethane-poor component in the fossil mixture,", "S3 floors 2")

# ---- 5 Dec: CDPHE survey sites described as CDPHE and EPA describe them; Schafer campaigns as its abstract does ----
SITES = ("the Suncor refinery and the Phillips 66 terminal, both in Commerce City and surveyed together (the Suncor site below), "
         "the Holly Energy Partners petroleum products terminal in Henderson (HEP), and the Collins Aerospace site in Pueblo")
M("of three Front Range industrial facilities: a refinery (Suncor P66), a gas terminal (HEP), and a Collins Aerospace site.",
  "of industrial facilities at three Front Range sites: " + SITES + ".", "2.2 sites")
M("repeatedly circle the same three facilities over 2023 to 2025", "repeatedly circle the same three sites over 2023 to 2025", "2.2 sites 2")
M("The refinery and the terminal lie within the metropolitan area", "The Commerce City and Henderson sites lie within the metropolitan area", "2.2 sites 3")
M("95th-percentile methane enhancement by facility,", "95th-percentile methane enhancement by site,", "2.2 sites 4")
M("the airborne campaigns that attributed 52 to 57% of the basin's methane to natural gas in May-June 2010, July-August 2019, and June-August 2023,",
  "the airborne campaigns of May-June 2010, July-September 2019 and June-August 2023 that attributed 52 to 57% of the basin's methane to natural gas,", "5 LA campaigns, months from Schafer section 2.1")
S("at three Front Range industrial facilities: a refinery (Suncor P66), a terminal (HEP), and a Collins Aerospace site.",
  "around industrial facilities at three Front Range sites: " + SITES + ".", "S2.1 sites")
S("The refinery and the terminal are within the metropolitan area", "The Commerce City and Henderson sites are within the metropolitan area", "S2.1 sites 2")
S("the per-survey enhancements at each facility and", "the per-survey enhancements at each site and", "S2.1 sites 3")
S("methane enhancement at each facility across all 2023 to 2025 surveys", "methane enhancement at each site across all 2023 to 2025 surveys", "Figure S2 sites")
S("showing that the Suncor refinery has the highest median per-survey enhancement", "showing that the Suncor site has the highest median per-survey enhancement", "Figure S2 sites 2")

# ---- final pass, 5 Dec: one unit spelling (t/h), "transects" for the last two "legs", US spelling ----
M("(t/hr)", "(t/h)", "Table 1 units", count=2)
M("(~5 to 10 t/hr)", "(~5 to 10 t/h)", "5 units 1"); M("(~31 t/hr)", "(~31 t/h)", "5 units 2"); M("(~38 t/hr)", "(~38 t/h)", "5 units 3")
M("The urban legs were planned to sample", "The urban transects were planned to sample", "5 transects")
S("(t/hr)", "(t/h)", "SI table units", count=3); S("(kg/hr)", "(kg/h)", "Table S9 units")
S("rarely suited urban legs planned upwind", "rarely suited urban transects planned upwind", "S1.2 transects")
S("flight plans centred on the basin", "flight plans centered on the basin", "S13.1 spelling")

# ---- 6 Dec: section 2.3 sentence on the car's analyzers made clear; alignment stated as script 71 does it ----
M("We derived ethane-to-methane ratios here from the G2401 CH4, which has the best CH4 precision of the three, with the Aeris C2H6 aligned to it in time (section S2.2).",
  "We derived ethane-to-methane ratios from the methane measured by the G2401, the most precise of the three methane analyzers, and the ethane measured by the Aeris. "
  "Because the two analyzers sample through separate lines, we shifted each day's G2401 record by the lag (-1 to +2 s) that maximized the correlation between the two analyzers' methane records (section S2.2).", "2.3 car analyzers")
M("Its coverage of the city is limited:", "The car's coverage of the city is limited:", "2.3 antecedent")

# ---- 6 Dec: section 3.1 transect rule in plain words (same rule, R/transects.R) ----
M('Successive measurements are added to each candidate transect as long as two criteria are met: the next 1-s measurement lies within ±50 m of the transect’s running median GPS altitude, and the 20-s running circular mean ground track remains within 30° of its initial heading, defined as the circular mean over the first 10 s. Interruptions of up to 20 consecutive samples that fail either criterion are bridged only if the sample that follows the interruption meets both, ensuring that candidates begin and end with samples that meet both criteria.',
  'A candidate transect grows one second at a time for as long as two criteria are met. First, the next 1-s measurement lies within ±50 m of the median GPS altitude of the transect so far. Second, the aircraft’s direction of travel over the ground, smoothed over 20 s, stays within 30° of its starting direction, defined as the mean direction over the transect’s first 10 s (directions are averaged as angles on a circle, so that 359° and 1° average to 0°). A run of up to 20 consecutive samples that fail either criterion does not end the transect, provided that the sample after the run meets both. Every transect therefore begins and ends with a sample that meets both criteria.', "3.1 transect rule wording")

# ---- 7 Dec: section 3.2 reorganized under four subheadings (P. deSouza's draft). Every statement was checked against
# R/enhancements.R, scripts 03 and 71, and SI sections S2, S4 and S13. Changes to the draft: the car's plume flag also
# requires 50 ppb; the aloft background is the median of that air and exists on eight flights; the pooled fit and the summed
# ratio use the samples that pass the inclusion threshold; "analysis box" as elsewhere. Equations (1) and (2) are kept as they are.
# ---- 7 Dec (later): how far the 300-sample background window reaches across urban transects (section 3.2, SI S4.2). The window is the
# 150 samples either side of a sample in the flight's urban-transect samples joined in time order (R/enhancements.R, scripts 15 and 21).
def _window_reach():
    tr = [r for r in rd("transects.csv") if r["flight"] in FL and int(r["n_urban"]) > 0]
    tot = cross = n_short = cross_short = 0                  # *_short: samples on the transects shorter than the window
    for f_ in FL:
        n = [int(r["n_urban"]) for r in sorted((r for r in tr if r["flight"] == f_), key=lambda r: r["t_start"])]
        lab = [k for k, m_ in enumerate(n) for _ in range(m_)]; N = len(lab)
        for i in range(N):
            c = lab[max(0, i - 150)] != lab[i] or lab[min(N - 1, i + 150)] != lab[i]
            cross += c; tot += 1
            if n[lab[i]] < 300: n_short += 1; cross_short += c
    check("samples on the short transects; of these, window reaches another transect; same for the longer transects",
          [n_short, cross_short, cross - cross_short], [2254, 2074, 9150])
    return len(tr), sum(int(r["n_urban"]) < 300 for r in tr), tot, round(100 * cross / tot), round(100 * n_short / tot)
WIN_NTR, WIN_SHORT, WIN_N, WIN_PCT, WIN_SHORT_PCT = _window_reach()
check("% of urban-transect samples on the short transects", WIN_SHORT_PCT, 9)
check("urban transects and in-box samples on the nine flights", [WIN_NTR, WIN_N], [58, 24158])
check("urban transects shorter than the window; % of samples whose window reaches another transect", [WIN_SHORT, WIN_PCT], [23, 46])
_bm = {r["flight"]: r for r in rd("background_mode_sensitivity.csv")}
BM_DOWN = sum(int(_bm[f_]["n_gated_track"]) < int(_bm[f_]["n_gated_joined"]) for f_ in FL)
BM_UP = sum(int(_bm[f_]["n_gated_track"]) > int(_bm[f_]["n_gated_joined"]) for f_ in FL)
check("flights with fewer / more samples above the threshold along the continuous record", [BM_DOWN, BM_UP], [7, 2])
check("13 July L2 samples above the threshold, joined and continuous", [int(_bm["20240713_R0_L2"]["n_gated_joined"]), int(_bm["20240713_R0_L2"]["n_gated_track"])], [505, 551])
_gc = rd("fossil_signature_grid.csv")
check("map cells: all, least samples in a cell, with a slope, with a 50 ppb span",
      [len(_gc), min(int(r["n"]) for r in _gc), sum(r["slope"] not in ("", "NA") for r in _gc), sum(float(r["dch4_range_ppb"]) >= 50 for r in _gc)], [106, 12, 26, 26])
SEC32 = [
 ("H3", "Background estimation and plume detection"),
 ("P", "We estimated a background and an enhancement for CH4, C2H6, CO, and CO2 from the aircraft, CH4 and C2H6 from the NOAA ARL mobile laboratory, "
       "and CH4 from the CDPHE facility surveys. For each 1-Hz concentration series X(t), we estimated the background as the rolling 5th percentile within "
       "a moving window of width w and defined the enhancement, ΔX, as the departure from that background:"),
 ("EQ", 1), ("EQ", 2),
 ("P", "For the ARL mobile laboratory, we flagged plumes where the methane enhancement exceeded both 50 ppb and three times a robust empirical noise "
       "scale, σ (section S2.2). We estimated this scale for each day's drive from the below-median enhancements, ΔX_{quiet}, which we treated as "
       "representative of relatively quiet periods: σ = 1.4826 × median(|ΔX_{quiet} − median(ΔX_{quiet})|). The factor 1.4826 makes the median "
       "absolute deviation consistent with the standard deviation for an untruncated Gaussian distribution.{{cite}} Because we used only below-median "
       "enhancements, we interpret σ as an empirical noise scale rather than a direct estimate of the instrument standard deviation. This approach "
       "reduces the influence of large plume spikes on the detection threshold."),
 ("H3", "Implementation across measurement platforms"),
 ("P", "We selected w to exceed the typical plume-crossing time while remaining short enough to track changes in the background. For the aircraft, "
       "which traveled at approximately 70 m/s and sampled broad urban-scale enhancements, we used a 300-sample window (5 minutes, or approximately "
       "20 km). For the CDPHE survey vehicle, which repeatedly sampled narrow plumes near individual facilities, we used a window of approximately "
       "2 minutes. At street level, the local baseline can vary over a few hundred meters as the vehicle turns corners, encounters diffuse emissions "
       "from nearby sources, or experiences shifts in wind direction. For the ARL mobile laboratory, whose drives consisted mainly of long transits "
       "through the basin rather than circuits of individual facilities, we used a 5-minute window (sections S2.1–S2.2)."),
 # 7 Dec (later): this paragraph checked against scripts 15, 21, 24, 25 and 31. Three statements are corrected: the window reaches another
 # transect for about half of the samples, not only near transect boundaries (WIN_* below, from transects.csv); the background is the
 # lowest concentrations within the window wherever they lie, with no stated aim; and the map pools the in-box samples below 1.5 km above
 # ground (config BL_AGL_MAX_M), which is a fixed height and not a measured boundary layer. SI numbers here are the old ones.
 ("P", "For the aircraft source-apportionment and emission-rate analyses, we applied the rolling window to the urban transects of each flight joined "
       "end to end in the order flown (or to the basin transects for the basin ratio, section S5). The window therefore often extends onto a neighboring "
       f"transect, which can differ in time, position, and altitude. On the nine flights with estimable urban slopes, the window reaches another transect "
       f"for {WIN_PCT}% of the urban-transect samples: nearly all of the samples on the {WIN_SHORT} of {WIN_NTR} urban transects that are shorter than the "
       f"window ({WIN_SHORT_PCT}% of the samples), and those within 150 samples of the point where a longer transect joins its neighbor. The background of a "
       "sample is thus set by the lowest concentrations within the window, whether these lie on its own transect or on a neighboring one. Section 3.3.4 "
       "compares this choice with a window applied along the continuous flight record (section S4.2). For the grid-cell map of airborne ethane-to-methane "
       "ratios (Figure S12), which pools all samples inside the analysis box below 1.5 km above ground rather than only those on identified transects, we "
       "applied the same 300-sample window along the continuous flight record (section S7.1). The facility-separation analysis in section S12, which "
       "locates plumes near a single complex, instead uses a flight-wide 5th percentile."),
 ("H3", "Sensitivity to background definition"),
 ("P", "A moving-window background can remove part of a broad, sustained methane enhancement. If the removed signal is disproportionately "
       "fossil-derived, the inferred fossil fraction could be biased downward. We therefore tested a single background per flight, the median of the "
       "air sampled above the boundary layer. For the eight flights with such measurements, the median fossil fraction increased from 18% under the "
       "primary approach to 25% with this background and to 29% with the 5th percentile of that air in place of its median. No flight reached 50% "
       "under either alternative (section S4)."),
 ("P", "Because the primary regression includes a separate intercept for each transect (section 3.3), subtracting a constant background does not "
       "change the fitted slope for a fixed set of samples. Background choice can nevertheless affect the slope by changing which samples satisfy "
       "the inclusion threshold (ΔCH4 > 20 ppb) and, when a moving window is used, by altering the longer-scale variation within each transect."),
 ("P", "Applying the moving window along the continuous flight record rather than the concatenated urban transects yielded a campaign-median fossil "
       "fraction of 23%. Varying the window length from 60 to 1,800 samples and the background percentile from the 1st to the 25th, or using a "
       "single percentile of all urban-transect samples within each flight, yielded campaign medians of 19–36% (section S4, Figure S8). Some of the "
       "largest changes occurred on the three flights with the widest uncertainty intervals (Table 1)."),
 ("H3", "Sensitivity to transect-specific intercepts and regional transport"),
 ("P", "Because the aircraft sampled within the urban area rather than downwind of it, methane and ethane enhancements that are uniform across a "
       "transect are absorbed into its intercept and do not contribute to the fitted slope. The primary estimator is therefore most sensitive to "
       "sources that produce spatial variability within each urban pass. To assess the effect of excluding uniform enhancements, we tested three "
       "fixed backgrounds per flight: the 1st percentile of the full flight record, the 5th percentile of the urban-transect samples, and the median "
       "of the air sampled above the boundary layer (available for eight flights). Fitting a single York regression through the urban-transect "
       "samples that passed the inclusion threshold, with one intercept per flight rather than one per transect, yielded campaign-median fossil "
       "fractions of 22–27%."),
 ("P", "We also calculated the ratio of summed ethane to summed methane enhancements above each fixed background over the same samples, without "
       "fitting an intercept. This approach retains enhancements that are uniform across transects and yielded campaign medians of 39–44%, with at "
       "most two of the nine flights reaching or exceeding 50%. These higher estimates include methane and ethane transported into the city as well "
       "as those emitted within it. They could therefore overestimate Denver’s fossil fraction if the imported methane is more fossil-rich than the "
       "methane emitted locally, but they do not constitute a formal upper bound."),
 ("P", "Two observations suggest that regional transport contributes to the enhancements above the fixed backgrounds. First, applying the "
       "summed-enhancement calculation to basin transects from the same flights yielded campaign medians of 32–42%, similar to those over Denver. "
       "Second, on seven of the nine flights, methane concentrations at the upwind edge of the analysis box exceeded those in its downwind half, "
       "indicating that the incoming air was already enriched. Together, these observations are consistent with a substantial regional contribution, "
       "including methane advected from the Denver-Julesburg basin, although they do not quantify the imported fraction (section S13)."),
 ("P", "Across the background definitions and alternative estimators tested here, non-fossil methane remained predominant in the campaign-median "
       "estimate. The magnitude of the inferred fossil fraction nevertheless depends on whether the estimator captures within-transect variability "
       "or the total enhancement above a fixed background, which includes regional contributions."),
]

# the numbers the section states that no earlier block checks (the aloft, track and grid values are checked above)
F32 = rd("fixed_background_estimators_table.csv"); tri = lambda k: [[None if v.strip() == "-" else int(v) for v in r[k].split("/")] for r in F32]
med3 = lambda k: [st.median(x[j] for x in tri(k) if x[j] is not None) for j in range(3)]
check("3.2 pooled medians", med3("pooled"), [27, 27, 21.5]); check("3.2 summed-ratio medians", med3("ratio"), [44, 39, 40])
check("3.2 basin summed-ratio medians", med3("ratio_basin"), [42, 35, 31.5])
check("3.2 flights at or above 50%", [sum(x[j] is not None and x[j] >= 50 for x in tri("ratio")) for j in range(3)], [2, 0, 0])
check("3.2 aloft background on eight flights", sum(x[2] is not None for x in tri("ratio")), 8)
check("3.2 upwind edge above downwind half", sum(float(r["dch4"]) < 0 for r in F32), 7)

def reorganize_32(d):
    from docx.text.paragraph import Paragraph
    from docx.oxml.ns import qn
    ps = d.paragraphs
    i0 = [i for i, p in enumerate(ps) if p.text.strip() == "3.2. Background and enhancement"]
    i1 = [i for i, p in enumerate(ps) if p.text.strip().startswith("3.3. ")]
    if len(i0) != 1 or len(i1) != 1 or i1[0] <= i0[0]: sys.exit("section 3.2: headings not found once each")
    head, old = ps[i0[0]], ps[i0[0] + 1:i1[0]]
    for p in old:
        if p._p.find(".//" + qn("w:commentRangeStart")) is not None or p._p.find(".//" + qn("w:commentReference")) is not None:
            sys.exit("section 3.2: a paragraph to replace carries a comment")
    eq = {}
    for p in old:
        m_ = re.search(r"\((1|2)\)\s*$", p.text)
        if m_ and p._p.find(".//" + qn("m:oMath")) is not None: eq[int(m_.group(1))] = p
    if sorted(eq) != [1, 2]: sys.exit(f"section 3.2: equations found {sorted(eq)}")
    cp = [p for p in old if "1.4826" in p.text]
    hl = cp[0]._p.findall(qn("w:hyperlink")) if len(cp) == 1 else []
    if len(hl) != 1 or "".join(t.text or "" for t in hl[0].iter(qn("w:t"))) != "18": sys.exit("section 3.2: citation 18 not found once")
    cite = hl[0]
    body = next(p for p in old if len(p.text) > 80)           # a body paragraph: its paragraph properties are the template
    blank = next(p for p in old if not p.text.strip() and p._p.find(".//" + qn("m:oMath")) is None)
    for p in old:
        if p._p is not eq[1]._p and p._p is not eq[2]._p: p._p.getparent().remove(p._p)
    def new_para(after, tmpl):
        e = copy.deepcopy(tmpl._p)
        for ch in list(e):
            if ch.tag != qn("w:pPr"): e.remove(ch)
        after._p.addnext(e); return Paragraph(e, head._parent)
    def fill(p, text):
        for tok in re.split(r"(_\{[^}]*\}|\{\{cite\}\})", text):
            if not tok: continue
            if tok == "{{cite}}": p._p.append(cite); continue
            sub = tok.startswith("_{")
            r = p.add_run(tok[2:-1] if sub else tok); r.font.color.rgb = L.RED
            if sub: r.font.subscript = True
    last, prev_kind = head, "H2"
    for kind, val in SEC32:
        if kind == "EQ":
            last = new_para(last, blank); eq[val]._p.getparent().remove(eq[val]._p); last._p.addnext(eq[val]._p); last = eq[val]
        elif kind == "H3":
            last = new_para(last, body); last.style = d.styles["Heading 3"]; fill(last, val)
        else:
            if prev_kind in ("P", "EQ"): last = new_para(last, blank)
            last = new_para(last, body); fill(last, val)
        prev_kind = kind
    new = d.paragraphs
    j0 = next(i for i, p in enumerate(new) if p.text.strip() == "3.2. Background and enhancement")
    j1 = next(i for i, p in enumerate(new) if p.text.strip().startswith("3.3. "))
    got = [p.text for p in new[j0 + 1:j1] if p.text.strip()]
    want = [re.sub(r"_\{([^}]*)\}", r"\1", v).replace("{{cite}}", "18") for k, v in SEC32 if k != "EQ"]
    if [g for g in got if not re.search(r"\((1|2)\)\s*$", g)] != want: sys.exit("section 3.2: rebuilt text differs from the intended text")
    if [int(re.search(r"\((\d)\)\s*$", g).group(1)) for g in got if re.search(r"\((1|2)\)\s*$", g)] != [1, 2]: sys.exit("section 3.2: equations out of place")
reorganize_32(main)

# the summed-enhancement ratio is described as section 3.2 now describes it: not a formal bound
M("including air carried in from the basin, gives at most 39 to 44%.", "including air carried in from the basin, gives 39 to 44%.", "abstract summed ratio")
M("would raise the campaign median to 39 to 44%, an upper bound that includes methane advected from the basin, because the same calculation gives 32 to 42% over the basin itself",
  "would raise the campaign median to 39 to 44%, a value that includes methane advected from the basin: the same calculation gives 32 to 42% over the basin itself", "5 summed ratio")
S("and report the zero-intercept ratio as an upper bound: if the whole enhancement", "and report the zero-intercept ratio as a sensitivity case, not as a formal bound: if the whole enhancement", "S13.1 summed ratio")

# ---- 7 Dec: Section 3 reorganized (P. deSouza's second draft): sensitivity tests moved from 3.2 into numbered subsections of 3.3,
# the data-selection test moved from 3.4 to 3.3.4, repeated statements removed. Changes to her draft, for accuracy: the transect
# criteria were fixed before any fit was run on the resulting transects (not before any trace-gas fit); three contributing transects
# per flight is a property of the Table 1 flights, not a rule of the fit; the mixing height on 12 July L1 is from a ground-based lidar.
def _etext(e): return "".join(t.text or "" for t in e.iter(qn("w:t")))
def _has_math(e): return e.find(".//" + qn("m:oMath")) is not None
def rebuild_range(d, first, last, spec, drop, label):
    """Rebuild the body paragraphs between the headings `first` and `last` from `spec`:
    ("K", anchor) keeps an existing paragraph, ("EQ", n) keeps equation n, ("H3", text) and ("N", text[, {cite: anchor}]) are new (red).
    Every existing paragraph must be kept or named in `drop`; a dropped paragraph may not take a citation with it unless the citation is reused."""
    body = d.element.body; kids = list(body)
    P = [k for k in kids if k.tag == qn("w:p")]
    a = [k for k in P if _etext(k).strip() == first]; b = [k for k in P if _etext(k).strip() == last]
    if len(a) != 1 or len(b) != 1: sys.exit(f"{label}: range headings not found once")
    ia, ib = kids.index(a[0]), kids.index(b[0]); old = kids[ia + 1:ib]
    if any(k.tag != qn("w:p") for k in old): sys.exit(f"{label}: range holds a table or other non-paragraph element")
    if any(k.find(".//" + qn("w:drawing")) is not None for k in old): sys.exit(f"{label}: range holds a figure")
    text = [k for k in old if _etext(k).strip() and not (_has_math(k) and re.search(r"\(\d\)\s*$", _etext(k)))]
    eqs = {int(re.search(r"\((\d)\)\s*$", _etext(k)).group(1)): k for k in old if _has_math(k) and re.search(r"\(\d\)\s*$", _etext(k))}
    blanks = [k for k in old if not _etext(k).strip() and not _has_math(k)]
    def find(anchor):
        h = [k for k in text if anchor in _etext(k)]
        if len(h) != 1: sys.exit(f"{label}: anchor in {len(h)} paragraphs, expected 1: {anchor[:70]!r}")
        return h[0]
    body_tmpl = next(k for k in text if k.find(qn("w:pPr")) is not None and k.find(qn("w:pPr")).find(qn("w:pStyle")) is None and len(_etext(k)) > 200)
    blank_tmpl = copy.deepcopy(blanks[0])
    def shell(tmpl):
        e = copy.deepcopy(tmpl)
        for ch in list(e):
            if ch.tag != qn("w:pPr"): e.remove(ch)
        return e
    used, cites_used, out, prev = set(), set(), [], "H"
    for item in spec:
        kind = item[0]
        if kind == "K":
            e = find(item[1]); used.add(id(e)); st_ = e.find(qn("w:pPr")).find(qn("w:pStyle")) if e.find(qn("w:pPr")) is not None else None
            k2 = "H" if st_ is not None and st_.get(qn("w:val")).startswith("Heading") else "P"
        elif kind == "EQ": e = eqs[item[1]]; used.add(id(e)); k2 = "P"
        else:
            e = shell(body_tmpl); p = Paragraph(e, d._body); k2 = "P"
            if kind == "H3": p.style = d.styles["Heading 3"]; k2 = "H"
            cites = item[2] if len(item) > 2 else {}
            for tok in re.split(r"(_\{[^}]*\}|\{\{\d+\}\})", item[1]):
                if not tok: continue
                m_ = re.fullmatch(r"\{\{(\d+)\}\}", tok)
                if m_:
                    src = find(cites[m_.group(1)]); hl = [h for h in src.findall(qn("w:hyperlink")) if _etext(h) == m_.group(1)]
                    if not hl: sys.exit(f"{label}: citation {m_.group(1)} not in its source paragraph")
                    e.append(hl[0]); cites_used.add(id(hl[0])); continue
                r = p.add_run(tok[2:-1] if tok.startswith("_{") else tok); r.font.color.rgb = L.RED
                if tok.startswith("_{"): r.font.subscript = True
        if prev == "P" and k2 == "P": out.append(copy.deepcopy(blank_tmpl))
        out.append(e); prev = k2
    for k in text:
        if id(k) in used: continue
        hit = [x for x in drop if x in _etext(k)]
        if not hit: sys.exit(f"{label}: paragraph neither kept nor dropped: {_etext(k)[:80]!r}")
        if k.find(".//" + qn("w:commentRangeStart")) is not None or k.find(".//" + qn("w:commentReference")) is not None:
            sys.exit(f"{label}: dropped paragraph {_etext(k)[:50]!r} carries a comment")
        lost = [_etext(h) for h in k.findall(qn("w:hyperlink")) if id(h) not in cites_used and _etext(h) not in DROPPED_CITES_OK]
        if lost: sys.exit(f"{label}: dropped paragraph {_etext(k)[:50]!r} would lose citations {lost}")
    if set(eqs) != {i[1] for i in spec if i[0] == "EQ"}: sys.exit(f"{label}: equations {sorted(eqs)} not all placed")
    for k in old:
        if k.getparent() is body: body.remove(k)
    at = a[0]
    for e in out:
        if e.getparent() is not None: e.getparent().remove(e)
        at.addnext(e); at = e

DROPPED_CITES_OK = {"24"}      # Schafer et al. is cited again where the data-selection test now sits (3.3.4) and in 3.4
SEC3 = [
 ("K", "3.1. Constant-altitude flight transects"),
 ("N", "We identified constant-altitude transects from the navigation record alone, using criteria that were fixed before any regression was run on the "
       "resulting transects. These are continuous flight segments with approximately level altitude and a straight ground track (compass bearing). "
       "Excluding sustained turns, climbs, and descents helps preserve a consistent sampling height and resolve plume structure. Each transect is a "
       "sampling unit for the regression and uncertainty analyses described below. Section S1 explains why the campaign’s flight geometry does not "
       "support a Denver-specific mass balance."),
 ("K", "A candidate transect grows one second at a time"),
 ("K", "We then trim measurements at either end"),
 ("K", "identified 398 transects"),
 ("K", "We interpret the air sampled at each transect altitude"),
 ("K", "3.2. Background and enhancement"),
 ("K", "We estimated a background and an enhancement for"), ("EQ", 1), ("EQ", 2),
 ("K", "We selected w to exceed the typical plume-crossing time"),
 ("K", "For the aircraft source-apportionment and emission-rate analyses"),
 ("K", "For the ARL mobile laboratory, we flagged plumes"),
 ("N", "Section 3.3.4 evaluates the sensitivity of the fossil-fraction estimates to alternative background definitions."),
 ("K", "3.3. Source apportionment from the ethane-to-methane ratio"),
 ("H3", "3.3.1. Flight-level regression and uncertainty"),
 ("K", "We estimated the fossil-versus-biogenic methane split separately for each flight"),
 ("K", "Methane and ethane are measured by separate analyzers"),
 ("N", "We restricted the fit to observations with ΔCH4 > 20 ppb, well above both the 1 ppb instrument precision (the 1σ repeatability of a 1-s "
       "methane reading, not a detection limit) and the typical scatter of the rolling background (median 3.0 ppb across the 19 flights with at least "
       "50 urban-transect samples; section S4.1). This restriction emphasizes plume enhancements rather than background variability. Transects with "
       "fewer than ten qualifying observations were excluded. Every flight in Table 1 has at least three contributing transects."),
 ("N", "Individual urban transects can sample air masses with different baseline methane and ethane concentrations. We therefore estimated a common "
       "ethane-to-methane slope for each flight while allowing each transect its own intercept (a fixed-effects York regression). We centered both "
       "enhancements on their respective transect means, pooled the centered observations, and fitted one York regression. Each transect thus "
       "influences the slope according to its sample count and the spread of its methane enhancements. A single intercept for the entire flight "
       "would combine within-transect covariation with differences among transect means and could even reverse the slope when transects sample "
       "different source mixtures (section S3.6). The primary estimator instead reflects spatial variation within each urban pass. It does not "
       "capture enhancements that are uniform across a transect, whether they arise from local emissions or regional transport; section 3.3.5 "
       "evaluates the implications."),
 ("K", "The slope, β, is the dimensionless molar ratio"), ("EQ", 3),
 ("H3", "3.3.2. Choice of fossil endmember"),
 ("K", "The endmember βsource represents the effective"),
 ("K", "Two fossil signatures were particularly relevant"),
 ("K", "Gas delivered to Denver is also well constrained"),
 ("K", "We thus adopted 0.102"),
 ("H3", "3.3.3. Sensitivity to fossil endmember"),
 ("K", "Our central result is that across the sensitivity range"),
 ("K", "Urban fossil methane may, however, combine advected DJB emissions"),
 ("K", "The campaign observations provided two further checks"),
 ("K", "consistent with the decrease reported since 2015"),
 ("H3", "3.3.4. Sensitivity to sample selection and background definition"),
 ("N", "Although the enhancement-ratio method does not require a boundary-layer-height term, sampling altitude can affect whether the sampled air "
       "represents the broader urban source mixture. The primary analysis retains urban transects at all altitudes. We therefore repeated the "
       "fossil-fraction analysis with the stricter data-selection filters of Schafer et al. (2025),{{24}} using the boundary-layer height measured "
       "along the aircraft track by the airborne lidar (by a ground-based lidar on 12 July L1; section S3.1). The campaign median is unchanged "
       "(22%), and only 3 July L2 (0 to 11%) and 8 July L1 (13 to 0%) change by more than 1 percentage point (Table S3). This test concerns the "
       "fossil fraction only and does not validate the emission estimates.", {"24": "We adopt the enhancement ratio method but not the data-selection filters"}),
 ("N", "We also varied the methane inclusion threshold from 5 to 50 ppb. The inferred fossil fractions changed, but the campaign-median estimate "
       "remained biogenic-dominated among the flights evaluable at each threshold (section S4.1, Figure S7)."),
 ("N", "For a fixed set of observations, subtracting a constant background does not change the within-transect slope because the regression includes "
       "a separate intercept for each transect. Background choice can nevertheless change which observations meet the ΔCH4 > 20 ppb threshold, and "
       "a moving background can also alter the longer-scale concentration variation within a transect."),
 ("K", "A moving-window background can remove part of a broad"),
 ("K", "Applying the moving window along the continuous flight record rather than"),
 ("H3", "3.3.5. Sensitivity to regression estimator and regional transport"),
 ("N", "The within-transect York fit is the primary estimator. To assess sensitivity to estimator choice, we also fitted the pooled transect data, "
       "with a single intercept per flight, using York regression, OLS, and reduced major axis (RMA) regression, and compared the estimators for "
       "each flight (section S3.6, Figure S6). RMA is shown for comparison only, because it produces increasingly steep slopes as correlation weakens."),
 ("N", "To assess the effect of retaining enhancements that are uniform across transects, we applied two alternative estimators with three fixed "
       "backgrounds per flight: the 1st percentile of the full flight record, the 5th percentile of the urban-transect samples, and the median of "
       "the air sampled above the boundary layer (available for eight flights). A single York regression through all qualifying urban-transect "
       "samples, with one intercept per flight rather than one per transect, yielded campaign-median fossil fractions of 22–27%."),
 ("K", "We also calculated the ratio of summed ethane to summed methane enhancements"),
 ("K", "Two observations suggest that regional transport contributes"),
 ("N", "At the adopted fossil endmember, non-fossil methane remained predominant in the campaign-median estimate across the background definitions "
       "and the alternative estimators considered here. The magnitude of the inferred fossil fraction depends on whether the estimator captures "
       "within-transect variability or the total enhancement above a fixed background, which includes regional contributions. Neither quantity "
       "directly isolates methane emitted within the analysis box."),
 ("K", "3.4. Emission estimate from the CH4:CO and CH4:CO2 ratios"),
 ("K", "The absolute emission rate is a secondary and more assumption-dependent result"), ("EQ", 4),
 ("K", "is the enhancement-ratio slope, M are the molar masses"),
 ("N", "We estimated the CH4:CO and CH4:CO2 slopes using OLS rather than the instrument-weighted York estimator used for ethane (section 3.3.1). "
       "For these tracer pairs, plume-to-plume variability greatly exceeds the 1σ instrument precisions used in the York fit (CO ±5 ppb, "
       "CO2 ±0.1 ppm, CH4 ±1 ppb). York slopes become unstable and overly steep on low-correlation flights, whereas OLS provides more stable "
       "estimates. We report the corresponding York slopes for comparison (section S3.6, Figure S6)."),
 ("K", "Each fit uses the urban-transect samples in which the anchor is clearly enhanced"),
 ("N", "We estimated emissions separately for each usable flight and report the range of flight-level rates rather than a campaign-mean flux. Unlike "
       "the fossil-fraction analysis, which retains weak ethane-methane correlations because they can indicate biogenic-dominated methane, the "
       "emission analysis requires reliable covariation between methane and the combustion tracer. We therefore applied a reliability screen to "
       "each slope."),
 ("K", "The screen combines criteria drawn from standard enhancement-ratio"),
 ("K", "anchor has an additional limitation: Vulcan represents fossil-fuel"),
 ("K", "We anchored the enhancement ratio to two gridded inventories"),
 ("K", "Three of the four flights passing the reliability screen were on weekdays"),
 ("K", "The resulting CO-anchored methane estimates are therefore insensitive"),
 ("K", "3.5. Inventory-proportional source allocation"),
 ("N", "As a qualitative check on the methane source allocation, we combined the primary, box-consistent emission estimate (the CH4:CO enhancement "
       "ratio scaled by GRA2PES) with the ethane-derived fossil fraction. For each usable flight, we multiplied the total methane emission rate by "
       "its fossil fraction and by one minus that fraction to obtain fossil and biogenic rates, respectively. We then calculated the medians of "
       "these flight-level rates separately, rather than multiplying the median total rate by the median source fraction, because the median of a "
       "product is not generally the product of the medians."),
 ("K", "We then allocate each median to sub-sectors"),
]
DROP3 = ["The sampling units are constant-altitude transects", "Background estimation and plume detection", "Implementation across measurement platforms",
         "Sensitivity to background definition", "Sensitivity to transect-specific intercepts and regional transport",
         "Because the primary regression includes a separate intercept for each transect (section 3.3), subtracting",
         "Because the aircraft sampled within the urban area rather than downwind of it, methane and ethane enhancements",
         "Across the background definitions and alternative estimators tested here",
         "Individual urban transects sample distinct air masses", "We used the within-transect York fit as the primary estimator",
         "The fit only included points with", "The ratio method does not require a boundary-layer-height term",
         "We adopt the enhancement ratio method but not the data-selection filters", "slope using OLS, instead of the instrument-weighted York estimator",
         "As with the fossil fraction (section 3.3), we estimate emissions separately", "This allocation is intended only as a qualitative check"]
ET = rd("enh_threshold_summary.csv")
check("3.3.4 threshold medians below 50% from 5 to 50 ppb", max(float(r["median_fossil_pct"]) for r in ET if 5 <= float(r["gate_ppb"]) <= 50) < 50, True)
check("3.3.4 QC column changes over 1 point", [f for f in FL if abs(int(QC[f]["fossil_QC"]) - int(T1F[f]["fossil_pct"])) > 1], ["20240703_R0_L2", "20240708_R0_L1"])
rebuild_range(main, "3. Statistical Analysis", "4. Results", SEC3, DROP3, "Section 3")

# small edits inside the kept paragraphs of Section 3
M("These criteria, applied to the 22 flights, identified 398 transects", "Applying these criteria to the 22 flights identified 398 transects", "3.1 count")
M("The primary analysis includes transects at all altitudes, both within and above the mixed layer. In sensitivity analyses, we only retained transects within the boundary layer (section S3). "
  "Regional classification is assigned sample by sample. Samples within the box form the urban portion of a transect, whereas samples north of 40.05°N, over the adjacent gas field, form its basin portion. "
  "Samples in the gap between these regions are excluded. A flight is eligible for the per-flight source-mix and emission analyses if it contains at least three urban transects and at least 50 urban-transect samples.",
  "We classified samples geographically: those inside the box form the urban portion of a transect, and those north of 40.05°N form its basin portion. "
  "Samples between the two regions were excluded. A flight was eligible for the source-mix and emission analyses if it contained at least three urban transects and at least 50 urban-transect samples. "
  "The primary analyses include transects at all altitudes; section 3.3.4 evaluates the effect of restricting the source-mix analysis to the boundary layer.", "3.1 regions")
M("unlike ordinary least squares, is not biased", "unlike ordinary least squares (OLS), is not biased", "3.3.1 OLS")
M("(section S4.1, Figure S9)", "(section S4.3, Figure S9)", "3.3.1 S4.3")
M("Two fossil signatures were particularly relevant in the choice of the appropriate fossil endmember: 1) methane advected from the DJB and 2) leakage of processed gas delivered to the city.",
  "The choice of endmember was informed by the two fossil signatures most relevant to Denver: methane advected from the DJB and leakage of the processed gas delivered to the city.", "3.3.2 signatures")
M("We thus adopted 0.102", "The adopted value of 0.102", "3.3.2 adopted 1")
M(" because it lies within the range of these regional reference values", " lies within the range of these regional reference values", "3.3.2 adopted 2")
M("Our central result is that across the sensitivity range, the campaign median exceeds", "Across the sensitivity range, the campaign median exceeds", "3.3.3 opening")
M("so leaner values are evaluated as assumed scenarios (section S3).", "so leaner values are evaluated as assumed scenarios (section S3.3).", "3.3.3 S3.3")
M("across the full range of mixture proportions (section S3, Figure S5)", "across the full range of mixture proportions (section S3.3, Figure S5)", "3.3.3 S3.3 b")
def MRE(pattern, new, label, d=None):
    d = d or main; hits = [(p, m_) for p in L.all_paragraphs(d) for m_ in re.finditer(pattern, tc_text(p))]
    if len(hits) != 1: sys.exit(f"{label}: pattern found {len(hits)}x, expected 1")
    ED(d, hits[0][1].group(0), new, label)
MRE(r"only the much more ethane-poor gas measured in East Coast cities \(0\.019.0\.037 mol mol.1\) could have raised",
    "only the much more ethane-poor gas measured in East Coast cities could have raised", "main 3.3.3 East Coast values once")
M("The campaign observations provided two further checks on the effective endmember. First, under the two-component",
  "The campaign observations also constrain the effective endmember. Under the two-component", "3.3.3 checks 1")
M("in the fossil mixture (section S3). Second, the DJB basin transects yielded", "in the fossil mixture (section S3.4). In addition, the DJB basin transects yielded", "3.3.3 checks 2")
M("instead of per-flight majority classifications as key results.",
  "instead of per-flight majority classifications as key results. Table 1 and Figure 2 report estimates at the adopted endmember of 0.102 mol mol−1; the abstract, section 4.1, and the Discussion "
  "also report the campaign median across the regional reference endmembers (0.081–0.110 mol mol−1).", "3.3.3 where reported")
M("No flight reached 50% under either alternative (section S4).", "No flight reached 50% under either alternative (section S4.2).", "3.3.4 S4.2")
M("yielded campaign medians of 19–36% (section S4, Figure S8)", "yielded campaign medians of 19–36% (section S4.2, Figure S8)", "3.3.4 S4.2 b")
M("Two observations suggest that regional transport contributes to the enhancements above the fixed backgrounds. First, applying the",
  "Regional transport probably contributes to the enhancements above the fixed backgrounds. Applying the", "3.3.5 transport 1")
M("similar to those over Denver. Second, on seven", "similar to those over Denver. In addition, on seven", "3.3.5 transport 2")
M("Together, these observations are consistent with a substantial regional contribution, including methane advected from the Denver-Julesburg basin,",
  "Together, these results are consistent with a substantial regional contribution, including methane advected from the DJB,", "3.3.5 transport 3")
M("This approach retains enhancements that are uniform across transects and yielded campaign medians of 39–44%",
  "This ratio attributes the entire enhancement above the background to the sampled sources and yielded campaign medians of 39–44%", "3.3.5 summed ratio")
M("Specifically, a slope is considered usable: 1) A Pearson correlation", "A slope is considered usable when it has 1) a Pearson correlation", "3.4 screen list")
MRE(r"summertime biospheric exchange, daytime uptake by vegetation as well as respiration\. We therefore require a CH4-to-anchor correlation of at least 0\.7 for both tracers\. For CO2, this criterion also reduces",
    "summertime biospheric exchange (daytime uptake by vegetation as well as respiration). For CO2, the correlation criterion therefore also reduces", "main 3.4 CO2 criterion once")
M("The resulting CO-anchored methane estimates are therefore insensitive to the inventory version. The EPA 2020 NEI gives", "The EPA 2020 NEI gives", "3.4 sentence moved 1")
M("leaving the methods for combustion CO largely unchanged.",
  "leaving the methods for combustion CO largely unchanged, so the CO-anchored methane estimates are insensitive to the inventory version.", "3.4 sentence moved 2")
M("We then allocate each median to sub-sectors", "Each median is then allocated to sub-sectors", "3.5 allocate")
M("Thus, for example, the biogenic median", "For example, the biogenic median", "3.5 example")

# the rest of the main text: references to the moved material, plain punctuation in place of dashes, sentences that only announce a list
M("to align it with methane (section 3.3)", "to align it with methane (section 3.3.1)", "2.1 ref")
M("comprised 22 flights- morning and afternoon flights", "comprised 22 flights: morning and afternoon flights", "2.1 dash")
M("would give 37% (sections 3.3, S3). Attributing the whole enhancement above a fixed clean-air background to the city, an upper bound that includes regional air advected into it, gives 39 to 44% (section 3.2).",
  "would give 37% (sections 3.3.3, S3.3). Attributing the whole enhancement above a fixed clean-air background to the city, including regional air advected into it, gives 39 to 44% (section 3.3.5).", "4.1 summed ratio")
M("not to the city, for the following reasons: The same ratio appears farther north on the transect, over the basin. It appears again near the top of the boundary layer. And HRRR-STILT indicates",
  "not to the city. The same ratio appears farther north on the transect, over the basin, and again near the top of the boundary layer. In addition, HRRR-STILT indicates", "4.1 9 July transect")
M("whose individual slopes are examined in section S3. We note that both slopes are", "whose individual slopes are examined in section S3.5. Both slopes are", "Figure 3 caption")
M("median biogenic methane rate of 0.06 t CH4/h- about 1%", "median biogenic methane rate of 0.06 t CH4/h, about 1%", "4.3 dash")
M("Note that given the current parameterization of landfill gas emissions calculations (section 2.6),", "Given the current parameterization of the landfill gas emission calculations (section 2.6),", "4.3 note")
M("; importantly, the map depicts measured", "; the map depicts measured", "5 importantly")
M("This study is subject to several limitations:", "The main limitations of this study are:", "5 limitations lead-in")
M("(sections 3.2, S13)", "(sections 3.3.5, S13)", "5 limitations ref")

# ---- SI: subsections in S3 and S4 that follow the order of main-text section 3.3, Table S4 and Figure S7 moved next to the text
# that cites them, the paragraph on the largest observed slope moved to the endmember limits; then the same wording clean-up as the main text
def si_structure(d):
    body = d.element.body
    def para(anchor, exact=False):
        h = [k for k in body if k.tag == qn("w:p") and (_etext(k).strip() == anchor if exact else _etext(k).strip().startswith(anchor))]
        if len(h) != 1: sys.exit(f"SI structure: anchor found {len(h)}x: {anchor[:70]!r}")
        return h[0]
    is_blank = lambda e: e is not None and e.tag == qn("w:p") and not _etext(e).strip() and e.find(".//" + qn("w:drawing")) is None and not _has_math(e)
    is_text = lambda e: e is not None and e.tag == qn("w:p") and bool(_etext(e).strip())
    h2 = para("S1.1 Closed-loop geometry", exact=True)
    def heading(text):
        e = copy.deepcopy(h2)
        for ch in list(e):
            if ch.tag != qn("w:pPr"): e.remove(ch)
        r = Paragraph(e, d._body).add_run(text); r.font.color.rgb = L.RED; return e
    def heading_before(anchor, text):
        e = para(anchor); b = e.getprevious()
        if is_blank(b) and is_text(b.getprevious()): body.remove(b)      # text runs straight into a heading elsewhere in the SI
        e.addprevious(heading(text))
    para("S3. Robustness of the fossil fraction", exact=True).addnext(heading("S3.1 Data-selection filters"))
    heading_before("The absolute fossil fractions also depend on the assumed ethane endmember", "S3.2 Fossil endmember")
    heading_before("A single endmember is, however, a simplification", "S3.3 Mixtures of basin and distribution gas")
    cap = para("Table S4: Composition of the gas delivered"); tbl = cap.getnext(); after = tbl.getnext()
    if tbl.tag != qn("w:tbl") or not is_blank(after): sys.exit("SI structure: Table S4 block not as expected")
    f5 = para("Figure S5: Two-endmember sensitivity"); gap = f5.getnext()
    if not is_blank(gap): sys.exit("SI structure: no blank after Figure S5")
    for e in (cap, tbl, after): body.remove(e)
    gap.addnext(cap); cap.addnext(tbl); tbl.addnext(after)
    heading_before("Under the two-component, fixed-composition mixing model used in", "S3.4 Limits on the endmember from individual transects")
    big = para("Finally, we do not use the largest observed"); bb = big.getprevious(); floors = para("Even the strongest of these floors")
    if not is_blank(bb): sys.exit("SI structure: no blank before the largest-slope paragraph")
    body.remove(bb); body.remove(big); floors.addnext(bb); bb.addnext(big)
    heading_before("As a separate check, we examined the individual transects", "S3.5 Transect-level slopes on 10 July L1")
    heading_before("Finally, regression choice affects", "S3.6 Regression estimator")
    para("S4. Robustness of the fossil fraction to the plume threshold/gate", exact=True).addnext(heading("S4.1 Methane threshold"))
    cap = para("Figure S7: Sensitivity of the urban fossil fraction to the methane plume"); img = cap.getprevious(); after = cap.getnext()
    if img.find(".//" + qn("w:drawing")) is None or not is_blank(after): sys.exit("SI structure: Figure S7 block not as expected")
    lim = para("The threshold sensitivity analysis has several limitations"); gap = lim.getnext()
    if not is_blank(gap): sys.exit("SI structure: no blank after the threshold limitations")
    for e in (img, cap, after, gap): body.remove(e)
    lim.addnext(img); img.addnext(cap)
    cap.addnext(heading("S4.2 Background definition"))
    if not _etext(cap.getnext().getnext()).startswith("The background calculation introduces"): sys.exit("SI structure: S4.2 heading misplaced")
    f14 = para("Figure S14: (a) Fossil fraction versus the fraction of in-box"); img = f14.getprevious(); gap = f14.getnext(); txt = para("Across flights the association is weak")
    if img.find(".//" + qn("w:drawing")) is None or not is_blank(gap) or gap.getnext() is not txt: sys.exit("SI structure: Figure S14 block not as expected")
    for e in (img, f14, gap): body.remove(e)
    txt.addnext(img); img.addnext(f14)                        # section S9 opened with a figure; it now opens with the text that cites it
si_structure(si)
S("S4. Robustness of the fossil fraction to the plume threshold/gate", "S4. Robustness of the fossil fraction to the threshold, the background and instrument timing", "S4 title")
S("S4.1 Instrument timing and ethane precision", "S4.3 Instrument timing and ethane precision", "S4.3 number")
SRE = lambda pattern, new, label: MRE(pattern, new, "SI " + label, si)
S("both 13 July flights- for example, 0.35 km compared with 0.63 km on 13 July L1.", "both 13 July flights (for example, 0.35 km compared with 0.63 km on 13 July L1).", "S1 dash")
S("We note that this is time-trend in a route-specific enhancement percentile, and does not represent", "This is a time trend in a route-specific enhancement percentile and does not represent", "S2.1 note")
S("As a separate check, we examined the individual transects of the 10 July L1 flight.", "We examined the individual transects of the 10 July L1 flight.", "S3.5 opening")
S("Finally, regression choice affects", "Regression choice affects", "S3.6 opening")
S("instrument-weighted York fits- both pooled across transects and with the per-transect intercepts used in the main analysis- are compared",
  "instrument-weighted York fits (the last both pooled across transects and with the per-transect intercepts used in the main analysis) are compared", "S3.6 dashes")
S("Two points from this comparison warrant emphasis. First, the per-transect-intercept", "The per-transect-intercept", "S3.6 signpost")
SRE(r"reverse the sign of the pooled slope- a form of Simpson.s paradox", "reverse the sign of the pooled slope, a form of Simpson’s paradox", "S3.6 dash 2")
S("Second, we do not adopt reduced major axis (RMA) regression because", "We do not adopt reduced major axis (RMA) regression because", "S3.6 RMA")
S("Finally, we do not use the largest observed atmospheric ethane-to-methane slope as an estimate of the endmember, because",
  "We also do not use the largest observed atmospheric ethane-to-methane slope as an estimate of the endmember itself, because", "S3.4 largest slope")
S("We compare the threshold with two measures of variability. First, the methane instrument precision is 1 ppb- the value used in the York regression- so the threshold is twenty times larger. Second, we estimate background variability using",
  "The methane instrument precision, the value used in the York regression, is 1 ppb, so the threshold is twenty times larger. We estimate background variability using", "S4.1 variability")
S("The threshold sensitivity analysis has several limitations. Only six flights", "Only six flights", "S4.1 limitations")
S("The background calculation introduces another source of sensitivity. In the primary analysis", "In the primary analysis", "S4.2 opening")
S("on most flights- for example, from 273 to 109 on 8 July L1 and from 564 to 423 on 10 July L1- while increasing",
  "on most flights (for example, from 273 to 109 on 8 July L1 and from 564 to 423 on 10 July L1), while increasing", "S4.2 dashes")
S("between the aircraft analyses- our screened basin ratio", "between the aircraft analyses: our screened basin ratio", "S5 dash")
S("The four criteria, with their rationale, are as follows:", "The screen has four criteria, each given here with its rationale:", "S6 list")
S("passes the screen- the highest", "passes the screen: the highest", "S6 dash")
S("relies on source geography- specifically, where major", "relies on source geography, specifically where major", "S7 dash")
S("We note two limitations with this approach. The gridded inventory", "The gridded inventory", "S7 signpost")
SRE(r"contributes 2\.08 t CH4/h- more than twice", "contributes 2.08 t CH4/h, more than twice", "S7 dash 2")
S("Our primary fossil-fraction and CH4:CO and CH4:CO2 emission estimates use the urban-transect measurements without these additional filters. Although the enhancement-ratio calculation does not explicitly require boundary-layer height, "
  "sampling altitude still matters: individual source plumes or air above the mixed layer may not represent the broader urban source mixture. We therefore repeated the fossil-fraction analysis with the filters applied; "
  "the campaign median did not change, and only two flights changed by more than 1 percentage point (Table S3). We did not impose the filters in the primary analysis, so that the fits keep every urban transect, including those flown above the mixed layer.",
  "Our primary fossil-fraction and CH4:CO and CH4:CO2 emission estimates use the urban-transect measurements without these additional filters, so that the fits keep every urban transect, including those flown above the mixed layer. "
  "Although the enhancement-ratio calculation does not explicitly require a boundary-layer height, sampling altitude still matters, because individual source plumes or air above the mixed layer may not represent the broader urban source mixture.", "S3.1 repeat removed")
S("We report the following statistics for each inventory: the Spearman rank correlation", "For each inventory we report the Spearman rank correlation", "S7.1 list")
S("Across flights the association is weak and not significant (Figure S14). At transect level it is absent (Figure S15).",
  "We tested whether the fossil fraction increases with flow from the direction of the DJB gas field. Across flights the association is weak and not significant (Figure S14), and at transect level it is absent (Figure S15).", "S9 opening")
S("We therefore keep the within-transect estimate as the measure of the urban source mix and report",
  "We therefore keep the within-transect estimate as the primary estimate of the urban source mix and report", "S13.1 primary estimate (main 3.3.5 says neither estimator isolates the city's emissions)")
S("emissions, for two reasons. One, the same ratio computed", "emissions. The same ratio computed", "S13.1 signpost")
S("And two, on most flights the city", "Moreover, on most flights the city", "S13.1 signpost 2")

# ---- 7 Dec (later): line-by-line reread of SI sections S1, S2.1 and (old numbering) S5 to S12
def SREG(pattern, repl, label):
    hits = [m_ for p in L.all_paragraphs(si) for m_ in re.finditer(pattern, tc_text(p))]
    if len(hits) != 1: sys.exit(f"SI {label}: pattern found {len(hits)}x, expected 1")
    ED(si, hits[0].group(0), hits[0].expand(repl), "SI " + label)
def si_split_before(d, start, label):
    """Start a new body paragraph at the sentence beginning `start` (the text before it stays where it is)."""
    from docx_tc import _atoms
    ps = [p for p in d.paragraphs if start in tc_text(p)]
    if len(ps) != 1 or tc_text(ps[0]).count(start) != 1: sys.exit(f"SI {label}: split anchor not unique")
    p = ps[0]; i = tc_text(p).find(start); pos = 0; cut = None
    for t, r in _atoms(p):
        s = t.text or ""
        if pos <= i < pos + len(s):
            if r.getparent() is not p._p: sys.exit(f"SI {label}: split point is inside a citation")
            k = i - pos
            if k > 0:
                r2 = copy.deepcopy(r); r.addnext(r2)
                for el, txt in ((t, s[:k]), (r2.find(qn("w:t")), s[k:])):
                    el.text = txt; el.set("{http://www.w3.org/XML/1998/namespace}space", "preserve")
                cut = r2
            else: cut = r
            break
        pos += len(s)
    if cut is None: sys.exit(f"SI {label}: split point not found")
    tail = [cut] + list(cut.itersiblings())
    body_tmpl = next(q for q in d.paragraphs if q.text.startswith("Table S6 lists, for every flight"))._p
    blank_tmpl = next(q for q in d.paragraphs if not q.text.strip() and q._p.find(".//" + qn("w:drawing")) is None and not _has_math(q._p))._p
    newp = copy.deepcopy(body_tmpl)
    for ch in list(newp):
        if ch.tag != qn("w:pPr"): newp.remove(ch)
    blank = copy.deepcopy(blank_tmpl)
    p._p.addnext(blank); blank.addnext(newp)
    for e in tail: newp.append(e)
    prev = [x for x in p._p.iter(qn("w:t"))]
    if prev and prev[-1].text: prev[-1].text = prev[-1].text.rstrip()
    first = next(newp.iter(qn("w:t"))); first.text = (first.text or "").lstrip()
S(" The typeset equations for the density, the loop integral, and the mixing height are in the accompanying equations reference.", "", "S1.1.1 no such reference exists")
S("More information is provided in deSouza et al., (2026).", "More information is provided in deSouza et al. (2026).", "S2.1 comma")
SREG(r"Note also that one of the region(.)s largest", r"One of the region\1s largest", "S2.1 note")
S("Instead, we use them to simply document persistent", "Instead, we use them simply to document persistent", "S2.1 word order")
BE = rd("basin_ethane_methane.csv")
check("S5 basin screen outcomes (pass, negative, one transect, low r)",
      (sum(r["usable"] == "TRUE" for r in BE), sum(float(r["basin_ratio"]) < 0 for r in BE),
       sum(r["usable"] != "TRUE" and float(r["basin_ratio"]) > 0 and float(r["r"]) >= 0.5 and int(r["n_legs_used"]) < 2 for r in BE),
       sum(float(r["basin_ratio"]) > 0 and float(r["r"]) < 0.5 for r in BE)), (4, 4, 2, 12))
S(" Four of the 22 flights yield negative slopes and are excluded on that basis.", "", "S5 screen outcomes 1")
S("fail the transect-count criterion.", "fail the transect-count criterion; four flights yield negative slopes, and the other twelve fall below the correlation criterion.", "S5 screen outcomes 2")
SREG(r"The cone uses the aircraft(.)s own wind and a fixed geometry\.", r"The upwind-exposure score is a wind cone: it uses the aircraft\1s own wind and a fixed geometry.", "S9 cone")
S("We read the transport analysis as bounding the basin contribution in aggregate, at roughly 27 to 43% of the urban enhancement in the EPA inventory,",
  "We read the transport analysis as placing the basin contribution in aggregate at roughly 27 to 43% of the urban enhancement predicted with the EPA inventory,", "S9 not a bound")
S("Two cautions apply. The rate scales with the mixing height", "The rate scales with the mixing height", "S11 signpost")
S(" The third cell contains the Metro Water Recovery plant and so represents it.", "", "S11 repeat")
SREG(r"places in its cell: the v2\.0beta waste total is high, and its split between the landfills and the wastewater plant appears to be the reverse of what the aircraft, and Carbon Mapper(.)s persistence-weighted landfill rates \(Table S9\), indicate\.",
     r"places in its cell. Together with Carbon Mapper\1s persistence-weighted landfill rates (Table S9), this suggests that v2.0beta may overestimate total waste emissions and assign too large a share of them to the landfills relative to the wastewater plant.",
     "S11 claim as strong as main 4.3, no stronger")
si_split_before(si, "Flights that fail any criterion are marked as not usable in Table 1;", "S6 list item 4 ends with its rationale")
si_split_before(si, "The CO anchor of each emission is the GRA2PES v1.1 box CO", "S6 CO anchor paragraph")

# references to SI sections S3 and S4 now name the subsection
M("applies an in-boundary-layer filter (section S3)", "applies an in-boundary-layer filter (section S3.1)", "2.4 S3.1")
M("yield widely differing slopes (section S3).", "yield widely differing slopes (section S3.5).", "4.1 S3.5 a")
M("about 61% fossil (section S3).", "about 61% fossil (section S3.5).", "4.1 S3.5 b")
M("because their transects disagree (section S3);", "because their transects disagree (section S3.5);", "Figure 2 caption S3.5")
S("The in-boundary-layer filter in section S3 instead uses", "The in-boundary-layer filter in section S3.1 instead uses", "S1 S3.1")
S("raises three flights above 50% fossil (section S3).", "raises three flights above 50% fossil (section S3.3).", "S4.1 S3.3")
S("rather than a measured regional value (section S3).", "rather than a measured regional value (section S3.3).", "S5 S3.3")
S("10 July L1 transect discussed in section S3 passed", "10 July L1 transect discussed in section S3.5 passed", "S8 S3.5")
S("the 5.9 km of sections S3 and S8 differ", "the 5.9 km of sections S3.5 and S8 differ", "S11 S3.5")
S("choice of background examined in section S4:", "choice of background examined in section S4.2:", "S13 S4.2")
S("above the boundary layer (section S4; not available", "above the boundary layer (section S4.2; not available", "S13.1 S4.2")

# ---- 7 Dec (later): SI S4.2 and (old numbering) S7.1 brought in line with the corrected background paragraph of main section 3.2
S("Near a transect boundary, the window therefore includes samples from neighboring transects, even if those transects were separated in time or space.",
  f"The window therefore often includes samples from neighboring transects: on the nine flights of Table 1, the window reaches another transect for {WIN_PCT}% "
  f"of the urban-transect samples, namely nearly all of the samples on the {WIN_SHORT} of {WIN_NTR} urban transects that are shorter than the window "
  f"({WIN_SHORT_PCT}% of the samples) and those within 150 samples of the point where a longer transect joins its neighbor. The background of a sample is thus set by "
  "the lowest concentrations within the window, whether on its own transect or on a neighboring one, even if those transects were separated in time, "
  "position or altitude.", "S4.2 window reach")
S("This approach removes more of the broad urban enhancement and reduces the number of samples exceeding the 20 ppb threshold on most flights "
  "(for example, from 273 to 109 on 8 July L1 and from 564 to 423 on 10 July L1), while increasing it on a few (539 to 592 on 9 July).",
  "This approach reduces the number of samples exceeding the 20 ppb threshold on seven of the nine flights "
  "(for example, from 273 to 109 on 8 July L1 and from 564 to 423 on 10 July L1) and increases it on two (539 to 592 on 9 July and 505 to 551 on 13 July L2), "
  "which suggests that on most flights it removes more of the broad urban enhancement.", "S4.2 counts")
S("We retain the joined-transect background to preserve broader urban enhancements, while recognizing",
  "We retain the joined-transect background, which keeps more samples above the threshold on seven of the nine flights, while recognizing", "S4.2 reason")
S("For each of the 26 aircraft cells (0.02 degree) with a local York ethane:methane slope, the fossil fraction",
  "The aircraft cells pool, across flights, the samples inside the analysis box below 1.5 km above ground whose methane enhancement exceeds 20 ppb. "
  "Because these samples are not limited to transects, the 300-sample rolling background for this map is calculated along the continuous flight record "
  "(the calculation examined as an alternative in section S4.2). Of the 106 cells that hold at least 12 such samples, 26 have methane enhancements "
  "spanning at least 50 ppb, the minimum we required for a local slope. "
  "For each of the 26 aircraft cells (0.02 degree) with a local York ethane:methane slope, the fossil fraction", "S7.1 aircraft cells")

# ---- 7 Dec (later): the comparison with the car in section 4.1 and SI S2.2, checked against script 71 and arc_ground_ambient.csv.
# The numbers stand. Three statements are corrected: the car's fit is not "the same analysis" (one York slope per day with a single
# intercept and the background along the day's record, against one intercept per transect for the flights); "a median over 9 days" is
# the median of nine daily slopes, with the range across days; and the two ranges overlap but are not of similar width (the car's
# largest daily slope is 61% fossil at the adopted endmember, against at most 36% for a flight).
_am = [r for r in rd("arc_ground_ambient.csv") if r["region"] == "urban" and "20240628" <= r["date"] <= "20240713"]
_as = sorted(float(r["slope"]) for r in _am)
check("car, in-box daily slopes in the flight window: days, median, lowest, highest",
      [len(_as), round(st.median(_as), 3), round(_as[0], 3), round(_as[-1], 3)], [9, 0.020, -0.002, 0.062])
check("car, day of the largest in-box slope and its fossil % at 0.102; least samples in a daily fit",
      [max(_am, key=lambda r: float(r["slope"]))["date"], round(100 * _as[-1] / 0.102), min(int(r["n"]) for r in _am) >= 30], ["20240713", 61, True])
check("car, driving days in the flight window", sum("20240628" <= r["date"] <= "20240713" for r in rd("arc_ground_coverage.csv")), 11)
check("largest flight fossil %", max(ff), 36)
M("A ground check supports the airborne slopes. Specifically, applying the same analysis to the NOAA ARL car's 1 Hz record inside the box yields an ambient ratio of 0.020",
  "A ground comparison is consistent with the airborne slopes. For each day's drive of the NOAA ARL car, we fitted one York slope to the 1 Hz samples inside the box above the "
  "same 20 ppb threshold, with the same 300-sample background window applied along the day's record and a single intercept per day, because a drive has no transects. "
  "The median of the nine daily slopes is 0.020", "4.1 car comparison 1")
M(" as a median over 9 days (-0.002 to 0.062), compared with 0.022", " (range -0.002 to 0.062), compared with a median of 0.022", "4.1 car comparison 2")
M(" (-0.002 to 0.037) for the flights. Thus both the street-level platform and the aircraft report urban enhancement ratios of similar central value and spread, "
  "although the car sampled mainly the northern edge of the box (section S2.2).",
  " across the nine flights (range -0.002 to 0.037). The two platforms thus give similar medians and overlapping ranges. The car's range extends higher: its largest daily "
  "slope, on 13 July, corresponds to a fossil fraction of 61% at the adopted endmember, whereas no flight exceeds 36%. The car sampled mainly the industrial northern edge "
  "of the box (section S2.2).", "4.1 car comparison 3")
S("(range: -0.002 to 0.062 across nine days)", "(range: -0.002 to 0.062 across the nine days with at least 30 measurements above 20 ppb inside the box; the two other drives in the flight window had fewer)", "S2.2 nine days")
S("the two platforms produced similar medians and ranges.",
  "the two platforms produced similar medians and overlapping ranges, although the car's fit has one intercept per day and the aircraft's one per transect. "
  "The car's range extends higher: its largest daily ratio, on 13 July, corresponds to a fossil fraction of 61% at the adopted endmember, against at most 36% for a flight.", "S2.2 ranges")

# ---- 7 Dec (later): the 9 July transect east of the city (section 4.1, old SI S13.2). The main text said the summed-enhancement ratio
# was attributed "to regional air arriving from the north, not to the city" without giving the grounds, and more firmly than the SI
# ("largely", "only partly downwind of the city"). The grounds are now stated with their numbers, and the limits with them: methane and
# CO are correlated on the southern half of the stretch, where the box holds up to 42% of the footprint. SI: the one stretch with a
# different ratio is named, and the same-flight in-box and basin ratios (Table S12, old numbering) are quoted. Old SI numbers here.
_f = lambda lev, band, k: float(DW[(lev, band)][k])
check("9 July low pass at box latitudes: ratio, ethane intercept, wind, r(CH4, CO); r on the southern and northern halves",
      [round(_f("low", "box", "ratio_zero_intercept"), 3), round(_f("low", "box", "intercept_ppb"), 1), DW[("low", "box")]["wind_from_deg"], DW[("low", "box")]["wind_vector_ms"],
       DW[("low", "box")]["r_ch4_co"], DW[("low", "south")]["r_ch4_co"], DW[("low", "north")]["r_ch4_co"]], [0.052, 0.7, "357", "3.6", "-0.2", "0.65", "-0.29"])
check("9 July ratios: low pass over the basin, high pass at box latitudes, low pass at 39.95-40.05 N (with n and median dCH4)",
      [round(_f("low", "basin", "ratio_zero_intercept"), 3), round(_f("high", "box", "ratio_zero_intercept"), 3), round(_f("low", "39.95-40.05", "ratio_zero_intercept"), 3),
       DW[("low", "39.95-40.05")]["n"], round(_f("low", "39.95-40.05", "dch4_median_ppb"))], [0.055, 0.052, 0.032, "177", 93])
check("9 July footprint in the box, low pass north of 40.05 N (median, max %)", [pc(st.median(gv("low_north", "foot_share_box"))), pc(max(gv("low_north", "foot_share_box")))], [2, 6])
_fb = {r["flight"]: r for r in rd("fixed_background_estimators.csv")}["20240709_R0"]
check("9 July, 1st-percentile background: in-box and basin ratios and fossil %",
      [round(float(_fb["ratio_p01flight"]), 3), round(float(_fb["ratio_basin_p01flight"]), 3), _fb["fossil_ratio_p01flight"], _fb["fossil_ratio_basin_p01flight"]], [0.054, 0.050, "53", "49"])
check("9 July in-box r(CH4, CO)", {r["flight"]: r for r in rd("background_mode_sensitivity.csv")}["20240709_R0"]["r_co_joined"], "0.85")
M("with no intercept, unsurprisingly yields a higher ratio on this transect", "with no intercept, yields a higher ratio on this transect", "4.1 9 July ratio 1")
M(", 51%). We attribute that ratio to regional air arriving from the north, not to the city. The same ratio appears farther north on the transect, over the basin, and again near the top "
  "of the boundary layer. In addition, HRRR-STILT indicates that only about a fifth (median 19%) of the transect’s footprint, the area whose surface emissions it was sensitive to, "
  "lay inside the box (section S13.2, Figure S19).",
  ", 51%), because the fitted line has a positive ethane intercept (0.7 ppb). We attribute this ratio largely to regional air arriving from the north rather than to the city. "
  "The wind on the transect was from the north (357°, 3.6 m/s), and HRRR-STILT indicates that only about a fifth (median 19%) of the footprint of this part of the transect, "
  "the area whose surface emissions it was sensitive to, lay inside the box. The same ratio appears where the influence of the city is smaller still: farther north on the transect, "
  "over the basin (0.055), and near the top of the boundary layer (0.052). Methane and CO, which were correlated inside the box on this flight (r = 0.85), were correlated only on the "
  "southern half of this stretch (r = 0.65) and not on its northern half (r = -0.29). A contribution from the city therefore cannot be excluded at the southern end, where the box "
  "holds up to 42% of the footprint (section S13.2, Figure S19).", "4.1 9 July ratio 2")
S("so it is a property of the air mass over the whole transect and not of the part of it east of the city.",
  "so it is a property of the air mass along the transect: with the same background, the ratio is 0.054 over this flight's in-box "
  "transects and 0.050 over its basin transects (53 and 49%; Table S12). One stretch departs from it, the 177 methane-rich samples at 39.95 to 40.05°N (median enhancement 93 ppb), "
  "which give 0.032. The ratio is therefore not specific to the part of the transect east of the city.", "S13.2 same ratio")
S("is largely the signature of regional air arriving from the basin under northerly flow (S13.1).",
  "is largely the signature of regional air arriving from the north, across the basin (S13.1).", "S13.2 from the north")

# ---- 7 Dec (later): why three flights have intervals reaching 50% (section 4.1, SI S3.5), and the median without them.
# 5 and 8 July L1: methane enhancements barely above the threshold, so little range for a fit. 10 July L1: transects that sampled
# different sources (already described in 4.1). Every number below is read from the pipeline outputs.
def append_sentences(d, end_anchor, new, label):
    """Add sentences at the end of the one body paragraph that ends with `end_anchor` (the final period is re-set with them)."""
    ps = [p for p in d.paragraphs if tc_text(p).rstrip().endswith(end_anchor)]
    if len(ps) != 1 or not end_anchor.endswith("."): sys.exit(f"{label}: end anchor found {len(ps)}x")
    _replace_once(ps[0], ".", ". " + new, label, at=len(tc_text(ps[0]).rstrip()) - 1)
WIDE = ["20240705_R0_L1", "20240708_R0_L1", "20240710_R0_L1"]
_th = {(r["flight"], r["gate_ppb"]): int(r["n_points"]) for r in rd("enh_threshold_sensitivity.csv") if r["region"] == "urban"}
check("5 and 8 July L1: samples above 20 and above 30 ppb", [_th[(f_, g_)] for g_ in ("20", "30") for f_ in WIDE[:2]], [102, 273, 7, 8])
_pl = rd("perleg_fossil_fraction.csv")
_tr = lambda f_: sorted((round(float(r["leg_slope"]), 3), int(r["n_gated"])) for r in _pl if r["flight"] == f_)
check("5 July L1 transect slopes and samples", _tr("20240705_R0_L1"), [(0.005, 58), (0.115, 19), (1.117, 25)])
check("8 July L1 transect slopes and samples", _tr("20240708_R0_L1"), [(-0.04, 66), (0.047, 89), (0.146, 99), (3.645, 19)])
check("3 July L2: largest transect slope, r, interval", [max(s for s, _ in _tr("20240703_R0_L2")), round(float(T1F["20240703_R0_L2"]["ethane_r"]), 2), T1["20240703_R0_L2"]["Fossil_pct_CI"]],
      [0.015, -0.09, "0 [0-15]"])
_rc = {r["flight"]: r for r in rd("regression_comparison.csv")}["20240708_R0_L1"]
_bg8 = [float(r["fossil_pct"]) for r in rd("background_grid_sensitivity.csv") if r["flight"] == "20240708_R0_L1" and r["fossil_pct"] not in ("", "NA")]
_th8 = [float(r["fossil_pct"]) for r in rd("enh_threshold_sensitivity.csv") if r["flight"] == "20240708_R0_L1" and r["region"] == "urban" and r["fossil_pct"] not in ("", "NA")]
check("8 July L1: pooled York, within-transect, filter, largest value over the background grid and over the thresholds",
      [float(_rc["ff_york"]), float(_rc["ff_york_within"]), float({r["flight"]: r for r in rd("qc_robustness.csv")}["20240708_R0_L1"]["fossil_QC"]), max(_bg8), max(_th8)],
      [80.0, 13.0, 0.0, 100.0, 100.0])
_six = [float(T1F[f_]["ethane_slope"]) / 0.102 * 100 for f_ in FL if f_ not in WIDE]
check("median and range of the six other flights (%)", [round(st.median(_six)), round(max(0, min(_six))), round(max(_six))], [28, 0, 36])
append_sentences(main, "whose individual transects yield widely differing slopes (section S3.5).",
  "On 5 and 8 July the methane enhancements barely exceeded the threshold (of the 102 and 273 samples above 20 ppb, only 7 and 8 exceeded 30 ppb), which limits how well a slope "
  "can be determined, whereas on 10 July the transects sampled different sources, as described below. Without these three flights, the median of the remaining six is 28%.", "4.1 three flights")
append_sentences(si, "show positive relationships (r = 0.37 and 0.80).",
  "On 5 and 8 July the methane enhancements barely exceeded the threshold: of the 102 and 273 gated samples on these two flights, only 7 and 8 exceed 30 ppb, which leaves little range "
  "in methane for a fit. Fitted separately, the transects of 5 July L1 give slopes of 0.005 (58 samples), 0.11 (19) and 1.1 (25), and those of 8 July L1 give -0.04 (66), 0.05 (89), "
  "0.15 (99) and 3.6 (19); slopes of 1.1 and 3.6 exceed any fossil endmember and reflect the absence of a relationship. The transects of 8 July L1 also differ in their ethane level, so a "
  "single line through all of them gives 80% where the within-transect fit gives 13% (section S3.6), and the estimate for this flight moves between 0 and 100% across the filter, threshold "
  "and background tests (sections S3.1, S4.1 and S4.2). Low correlation alone does not produce a wide interval: on 3 July L2 (r = -0.09) the three transects all give slopes of 0.015 or "
  "less, and the interval is 0 to 15%. Without 5, 8 and 10 July L1, the median of the other six flights is 28% (range 0 to 36%).", "S3.5 three flights")
si_split_before(si, "On 5 and 8 July the methane enhancements barely exceeded the threshold: of the 102", "S3.5 three flights in their own paragraph")

# ---- 7 Dec (later): section 4.2, the source of the winds named at the point of use. They are the aircraft's in situ winds (WS and WD of
# the flight files, measured by the AIMMS probe), averaged in script 19 over every in-box sample below 1.5 km above ground.
_wf = {r["flight"]: r for r in WF}
check("3 July L2 wind (m/s, deg) and NE share on 5, 10, 9 and both 13 July flights",
      [_wf["20240703_R0_L2"]["mean_WS"], _wf["20240703_R0_L2"]["wd_from"]] + [_wf[f_]["pct_from_NE"] for f_ in ("20240705_R0_L1", "20240710_R0_L1", "20240709_R0", "20240713_R0_L1", "20240713_R0_L2")],
      ["10.4", "299", "70", "50", "39", "77", "68"])
M("computed from the aircraft winds, is weakly", "computed from the in situ winds measured by the aircraft's AIMMS probe (section 2.4), is weakly", "4.2 wind source 1")
M("(10.4 m/s from about 300°)", "(10.4 m/s from about 300°; the aircraft wind averaged over in-box samples below 1.5 km above ground)", "4.2 wind source 2")

# ---- 7 Dec (later): section 4.3 and (old numbering) SI S11, a caveat on the excess near the wastewater cell. The Tower Road landfill
# cell lies 16 km from the wastewater cell on a bearing of 85 deg, outside the 12 km fetch; on six of the 12 crossings the wind along
# the crossed segment was within 25 deg of that bearing (the paper's downwind criterion), and those crossings give the larger excesses.
import math
_hs = {r["hotspot_id"]: r for r in rd("v2_pointsource_hotspots.csv")}
_dy = (float(_hs["2"]["lat"]) - float(_hs["3"]["lat"])) * 111.0
_dx = (float(_hs["2"]["lon"]) - float(_hs["3"]["lon"])) * 111.0 * math.cos(math.radians(float(_hs["3"]["lat"])))
TR_BRG, TR_KM = math.degrees(math.atan2(_dx, _dy)) % 360, math.hypot(_dx, _dy)
check("Tower Road cell from the wastewater cell: bearing (deg), distance (km)", [round(TR_BRG), round(TR_KM)], [85, 16])
_en = [r for r in rd("v2_pointsource_encounters.csv") if r["hotspot_id"] == "3" and r["hotspot_in_fetch"] in ("True", "TRUE")]
_east = [r for r in _en if abs((float(r["wd_deg"]) - TR_BRG + 180) % 360 - 180) <= 25]
_rest = [r for r in _en if r not in _east]
_rat = lambda rows: sorted(float(r["ratio_bio_over_v2waste"]) for r in rows if r["ratio_bio_over_v2waste"] not in ("", "NA", "NaN"))
check("wastewater-cell crossings: all, with wind within 25 deg of Tower Road, of those with an ethane split", [len(_en), len(_east), len(_rat(_east))], [12, 6, 5])
check("ratio to v2.0beta waste in the fetch, wind from Tower Road: median, lowest, highest", [round(st.median(_rat(_east)), 1), round(_rat(_east)[0], 1), round(_rat(_east)[-1], 1)], [2.1, 1.1, 6.1])
check("ratio to v2.0beta waste in the fetch, other crossings: n, median, lowest, highest", [len(_rat(_rest)), round(st.median(_rat(_rest)), 1), round(_rat(_rest)[0], 1), round(_rat(_rest)[-1], 1)], [6, 1.2, 0.2, 3.2])
check("wind direction of the other crossings (deg)", [min(int(float(r["wd_deg"])) for r in _rest), max(int(float(r["wd_deg"])) for r in _rest)], [19, 54])
check("largest v2.0beta waste in the fetch of a wastewater-cell crossing (t/h): Tower Road's 5.51 is not in it", max(float(r["v2_fetch_waste_t_hr"]) for r in _en) < 0.5, True)
M("than the inventory assigns to it. Together with",
  "than the inventory assigns to it. The excess near the plant is the less certain of the two results. A factor of 1.4 lies within the uncertainty of single-transect rates, and on "
  "six of the 12 crossings the wind came from within 25° of the direction of the Tower Road landfill, about 16 km east of the plant's cell and outside the upwind area compared, so "
  "ethane-free methane from that landfill may contribute to it (section S11). Together with", "4.3 Tower Road caveat")
S("and more biogenic methane around the wastewater plant than v2.0beta places in its cell. Together with",
  "and more biogenic methane around the wastewater plant than v2.0beta places in its cell. The second of these results is the weaker. A factor of 1.4 is within the uncertainty of "
  "single-transect rates, the plant cannot be separated from the adjacent refinery (section S12), and the Tower Road landfill cell lies 16 km from the plant's cell on a bearing of 85°, "
  "outside the 12 km fetch. On six of the 12 crossings the wind along the crossed segment was within 25° of that bearing, so that the landfill was roughly upwind of both the cell and the "
  "crossing. The five of these with an ethane split give a median of 2.1 times the v2.0beta waste emissions in the fetch (1.1 to 6.1), against 1.2 times (0.2 to 3.2) for the six crossings "
  "with wind from 19 to 54°. The two groups overlap, and the comparison cannot show that landfill methane reached the crossings, but ethane-free methane from Tower Road may contribute "
  "to the excess attributed here to the wastewater cell. Together with", "S11 Tower Road caveat")

# ---- references to sections, Figures and Tables in bold throughout (formatting only; the colour of the text is not changed)
REFNUM = r"S?\d+(?:\.\d+)*[a-z]?"
REFPAT = re.compile(r"\b(?P<w>[Ss]ections?|Figures?|Tables?)\s+(?P<first>%s(?:\s*[-–]\s*%s)?)(?P<rest>(?:(?:,\s*(?:and\s+)?|\s+and\s+)%s(?:\s*[-–]\s*%s)?)*)" % ((REFNUM,) * 4))
def _runs(p):
    out = []
    for r in p._p.iter(qn("w:r")):
        if any(a.tag in (qn("w:hyperlink"), qn("w:del"), qn("w:moveFrom")) for a in r.iterancestors()): out.append((r, None)); continue
        kids = [c for c in r if c.tag != qn("w:rPr")]
        out.append((r, kids[0].text or "") if len(kids) == 1 and kids[0].tag == qn("w:t") else (r, None))
    return out
def _is_bold(r):
    rp = r.find(qn("w:rPr")); b = rp.find(qn("w:b")) if rp is not None else None
    return b is not None and b.get(qn("w:val")) not in ("0", "false")
def _split(r, k):
    t = r.find(qn("w:t")); s = t.text; r2 = copy.deepcopy(r); r.addnext(r2)
    for el, txt in ((t, s[:k]), (r2.find(qn("w:t")), s[k:])):
        el.text = txt; el.set("{http://www.w3.org/XML/1998/namespace}space", "preserve")
    return r2
def bold_refs(d, label):
    n = 0; in_refs = False
    for p in L.all_paragraphs(d):
        sn = str(p.style.name) if p.style is not None else ""
        if sn.startswith("Heading") or sn == "Title":
            in_refs = p.text.strip() == "References"; continue
        if in_refs: continue
        while True:
            rs = _runs(p); text = "".join(s if s is not None else "\x00" * max(1, len(_etext(r))) for r, s in rs)
            spans = []
            for m_ in REFPAT.finditer(text):
                if re.match(r"\s+of\s+[A-Z]", text[m_.end():]): continue          # a table or section of another paper
                spans.append((m_.start("w"), m_.end("first")))
                if m_.group("w").endswith("s"):
                    for x in re.finditer(r"%s(?:\s*[-–]\s*%s)?" % (REFNUM, REFNUM), m_.group("rest")): spans.append((m_.start("rest") + x.start(), m_.start("rest") + x.end()))
            todo = None; pos = 0
            for r, s in rs:
                ln = len(s) if s is not None else max(1, len(_etext(r)))
                for a_, b_ in spans:
                    lo, hi = max(a_, pos), min(b_, pos + ln)
                    if lo < hi and s is not None and not _is_bold(r): todo = (r, lo - pos, hi - pos, ln); break
                if todo: break
                pos += ln
            if not todo: break
            r, lo, hi, ln = todo
            if hi < ln: _split(r, hi)
            if lo > 0: r = _split(r, lo)
            rp = r.find(qn("w:rPr"))
            if rp is None: rp = r.makeelement(qn("w:rPr"), {}); r.insert(0, rp)
            for tag in ("w:b", "w:bCs"):
                old = rp.find(qn(tag))
                if old is not None: rp.remove(old)
            rp.insert(0, rp.makeelement(qn("w:bCs"), {})); rp.insert(0, rp.makeelement(qn("w:b"), {})); n += 1
    print(f"  {label}: {n} reference spans set in bold")

# ---- SI tables ----------------------------------------------------------------------------------------------
t3 = si.tables[2]
for i, f in enumerate(FL, start=1):
    check(f"Table S3 row {i}", t3.rows[i].cells[0].text.strip(), LAB[i - 1]); q = QC[f]
    for j, v in ((1, q["fossil_full"]), (2, q["fossil_QC"]), (3, str(abs(int(q["delta"])))), (4, q["fossil_QC_ground"])): O.set_cell(t3.rows[i].cells[j], v)

def flab(fl):
    d = f"{fl[:4]}-{fl[4:6]}-{fl[6:8]}"; m_ = re.search(r"_(L\d)$", fl)
    return f"{d} ({m_.group(1)})" if m_ else d
B = sorted(rd("basin_ethane_methane.csv"), key=lambda r: -float(r["basin_ratio"]))
rows = []
for r in B:
    ci = "n/a (one transect)" if r["ci_lo"] == "NA" else f"{float(r['ci_lo']):.4f} to {float(r['ci_hi']):.4f}"
    rows.append([flab(r["flight"]), r["n_basin_legs"], r["n_legs_used"], r["n_points"], f"{float(r['basin_ratio']):.4f}", ci, f"{float(r['r']):.3f}",
                 "yes" if r["usable"] == "TRUE" else "no"])
assert len(rows) == 22 and sum(r[-1] == "yes" for r in rows) == 4
O.do_table(si, 4, rows, None, "SI Table S5")

t6 = si.tables[5]
for i in range(1, len(t6.rows)):
    lab = t6.rows[i].cells[0].text.strip()
    if lab in LAB: O.set_cell(t6.rows[i].cells[6], T1F[FL[LAB.index(lab)]]["fossil_pct"])

t8 = si.tables[7]
for i, r in enumerate(SM, start=1):
    check(f"Table S8 row {i}", t8.rows[i].cells[0].text.strip(), r["inventory"])
    O.set_cell(t8.rows[i].cells[2], r["aircraft_median_ff"]); O.set_cell(t8.rows[i].cells[7], r["spearman_rho"])
    O.set_cell(t8.rows[i].cells[8], f"{float(r['p_value']):.2f}")

V = [r for r in rd("v2_pointsource_encounters.csv") if r["hotspot_in_fetch"] == "TRUE"]
t10 = si.tables[9]; assert len(t10.rows) == len(V) + 1, (len(t10.rows), len(V))
f2 = lambda x: "" if x in ("", "NA") else f"{float(x):.2f}"
for i, r in enumerate(V, start=1):
    check(f"Table S10 row {i}", (t10.rows[i].cells[0].text.strip(), t10.rows[i].cells[1].text.strip(), t10.rows[i].cells[2].text.strip()),
          (flab(r["flight"]), r["leg_id"], r["hotspot_id"]))
    O.set_cell(t10.rows[i].cells[8], f2(r["fossil_frac"])); O.set_cell(t10.rows[i].cells[9], f2(r["Q_bio_t_hr"]))

FBT = rd("fixed_background_estimators_table.csv"); t12 = si.tables[11]
for i, r in enumerate(FBT, start=1):
    vals = list(r.values())
    check(f"Table S12 row {i}", t12.rows[i].cells[0].text.strip(), vals[0])
    for j in range(1, 5): O.set_cell(t12.rows[i].cells[j], vals[j])

# ---- 7 Dec (later): SI section S13 (estimators with one fixed background; the 9 July transect) moved to follow S4, because main-text
# section 3.3.5 cites it straight after S3 and S4. It becomes S5; the old S5 to S12 become S6 to S13. Its Figure S19 becomes Figure S10
# (old S10 to S18 become S11 to S19) and its Table S12 becomes Table S5 (old S5 to S11 become S6 to S12). Every reference in the main
# text and the SI is renumbered here in one pass, after all other edits, so the text above keeps the numbers it was written with.
SECMAP = {13: 5, **{k: k + 1 for k in range(5, 13)}}
FIGMAP = {19: 10, **{k: k + 1 for k in range(10, 19)}}
TABMAP = {12: 5, **{k: k + 1 for k in range(5, 12)}}
def si_move_s13(d):
    body = d.element.body; kids = list(body)
    def at(text, exact=True):
        h = [k for k in kids if k.tag == qn("w:p") and (_etext(k).strip() == text if exact else _etext(k).strip().startswith(text))]
        if len(h) != 1: sys.exit(f"SI move: heading found {len(h)}x: {text!r}")
        return h[0]
    a = at("S13. Sampling inside the city: what the per-transect intercepts leave out"); b = at("References"); dest = at("S5. DJB basin ethane-to-methane ratio in 2024")
    block = kids[kids.index(a):kids.index(b)]
    if not _etext(block[-1]).startswith("Figure S19:") or not _etext(dest.getprevious()).startswith("Figure S9:"): sys.exit("SI move: block boundaries not as expected")
    for e in block: body.remove(e)
    for e in block: dest.addprevious(e)
RN_NUM = r"S?\d+(?:\.\d+)*[A-Za-z]?"
RN_REF = re.compile(r"\b(?P<w>[Ss]ections?|Figures?|Tables?)\s+(?P<body>%s(?:\s*[-–]\s*%s)?(?:(?:,\s*(?:and\s+)?|\s+and\s+)%s(?:\s*[-–]\s*%s)?)*)" % ((RN_NUM,) * 4))
def renumber(d, label):
    n = {"section": 0, "Figure": 0, "Table": 0}; maps = {"section": SECMAP, "Figure": FIGMAP, "Table": TABMAP}
    for p in L.all_paragraphs(d):
        text = tc_text(p); sn = str(p.style.name) if p.style is not None else ""
        if sn.startswith("Heading") and text.strip() == "References": break
        jobs = {}                                             # position of the digits -> (old digits, new digits, kind)
        def want(pos, digits, kind):
            new = maps[kind].get(int(digits))
            if new is not None: jobs[pos] = (digits, str(new), kind)
        if sn.startswith("Heading"):
            m_ = re.match(r"\s*S(\d+)", text)
            if m_: want(m_.start(1), m_.group(1), "section")
        for m_ in RN_REF.finditer(text):
            if re.match(r"\s+of\s+[A-Z]", text[m_.end():]): continue
            kind = "section" if m_.group("w").lower().startswith("section") else m_.group("w")[:6].rstrip("s") if m_.group("w").startswith("Figure") else "Table"
            for x in re.finditer(r"\bS(\d+)", m_.group("body")): want(m_.start("body") + x.start(1), x.group(1), kind)
        covered = [False] * len(text)
        for m_ in RN_REF.finditer(text):
            for k in range(m_.start(), m_.end()): covered[k] = True
        for x in re.finditer(r"\bS(\d+)((?:\.\d+)*)", text):
            if covered[x.start()] or (sn.startswith("Heading") and not text[:x.start()].strip()): continue
            if x.group(2): want(x.start(1), x.group(1), "section")          # a bare S5.1 is a section
            else: sys.exit(f"{label}: a bare SI number that is not a section, Figure or Table reference: {text[max(0, x.start() - 40):x.end() + 20]!r}")
        for pos in sorted(jobs, reverse=True):
            old, new, kind = jobs[pos]
            if text[pos:pos + len(old)] != old: sys.exit(f"{label}: renumbering lost its place")
            _replace_once(p, old, new, label + " renumber", at=pos); n[kind] += 1
    print(f"  {label}: renumbered {n['section']} section, {n['Figure']} Figure and {n['Table']} Table numbers")
si_move_s13(si)
renumber(main, "main"); renumber(si, "SI")
def _order(d, pat):
    return [int(m_.group(1)) for p in d.paragraphs for m_ in [re.match(pat, p.text.strip())] if m_]
check("SI sections in order", _order(si, r"S(\d+)\. "), list(range(1, 14)))
check("SI figures in order", _order(si, r"Figure S(\d+):"), list(range(1, 20)))
check("SI tables in order", _order(si, r"Table S(\d+):"), list(range(1, 13)))

# ---- finish: chemistry subscripts, figures ----------------------------------------------------------------
for d in (main, si):
    ps = L.all_paragraphs(d); L.subscript_chem(ps); L.exponent_fix(ps)
bold_refs(main, "main"); bold_refs(si, "SI")
for p in main.paragraphs:                                 # Table 2 of Kille et al. is another paper's table
    if "Table 2 of Kille" in p.text:
        for r in p.runs:
            if r.text.strip() == "Table 2": r.bold = None
# ---- reference numbers follow the order of first citation. Section 3.4 now gives the reliability screen before the inventory
# anchors, so McDonald et al. (cited with the NEI anchor) is first cited after the five references of the screen; the citations
# and the reference list are renumbered here to match. A document whose citations are already in order is left as it is.
def renumber_citations(d, label):
    body = d.element.body; kids = list(body)
    is_cite = lambda h: re.fullmatch(r"[\d,–\-\s]+", _etext(h).strip() or "x") is not None
    def expand(t):
        out = []
        for part in t.replace(" ", "").split(","):
            m_ = re.fullmatch(r"(\d+)[–-](\d+)", part)
            out.extend(range(int(m_.group(1)), int(m_.group(2)) + 1) if m_ else [int(part)])
        return out
    refhead = [k for k in kids if k.tag == qn("w:p") and _etext(k).strip() == "References"]
    if len(refhead) != 1: sys.exit(f"{label}: References heading not found once")
    cut = kids.index(refhead[0])
    links = [h for k in kids[:cut] for h in k.iter(qn("w:hyperlink")) if is_cite(h)]
    seq = []
    for h in links:
        for n_ in expand(_etext(h).strip()):
            if n_ not in seq: seq.append(n_)
    refs = [k for k in kids[cut + 1:] if k.tag == qn("w:p") and re.match(r"\s*\(\d+\)", _etext(k))]
    if sorted(seq) != list(range(1, len(refs) + 1)): sys.exit(f"{label}: cited numbers {sorted(seq)[:3]}..{sorted(seq)[-1]} do not match the {len(refs)} references")
    if seq == sorted(seq): print(f"  {label}: citations already in order of first appearance"); return
    new = {old: i + 1 for i, old in enumerate(seq)}
    def collapse(nums):
        parts, i = [], 0
        while i < len(nums):
            j = i
            while j + 1 < len(nums) and nums[j + 1] == nums[j] + 1: j += 1
            parts.append(str(nums[i]) if j == i else (f"{nums[i]},{nums[j]}" if j == i + 1 else f"{nums[i]}–{nums[j]}")); i = j + 1
        return ",".join(parts)
    def set_text(el, text):
        ts = list(el.iter(qn("w:t"))); ts[0].text = text
        for t in ts[1:]: t.text = ""
        for r in el.iter(qn("w:r")): Run(r, None).font.color.rgb = L.RED
    n = 0
    for h in links:
        old = _etext(h).strip(); nums = [new[x] for x in expand(old)]
        txt = collapse(nums)
        if txt != old.replace(" ", ""): set_text(h, txt); n += 1
    if refs != kids[kids.index(refs[0]):kids.index(refs[0]) + len(refs)]: sys.exit(f"{label}: reference list is not one block")
    before = refs[0].getprevious(); moved = 0
    for r in refs:
        t = next(x for x in r.iter(qn("w:t")) if re.search(r"\(\d+\)", x.text or ""))
        old = int(re.search(r"\((\d+)\)", t.text).group(1))
        if new[old] != old:
            t.text = re.sub(r"\(\d+\)", f"({new[old]})", t.text, count=1); moved += 1
            Run(t.getparent(), None).font.color.rgb = L.RED
        r.set("sortkey", str(new[old]))
    for r in refs: body.remove(r)
    at = before
    for r in sorted(refs, key=lambda e: int(e.get("sortkey"))):
        del r.attrib["sortkey"]; at.addnext(r); at = r
    print(f"  {label}: {n} citations and {moved} reference entries renumbered to the order of first citation")
from docx.text.run import Run
renumber_citations(main, "main"); renumber_citations(si, "SI")
main.save(a.main_out); si.save(a.si_out)

def media_in_order(path):
    z = zipfile.ZipFile(path); x = z.read("word/document.xml").decode(); rels = z.read("word/_rels/document.xml.rels").decode(); out = []
    for m_ in re.finditer(r'r:embed="(rId\d+)"', x):
        t = re.search(r'Id="%s"[^>]*Target="([^"]+)"' % m_.group(1), rels) or re.search(r'Target="([^"]+)"[^>]*Id="%s"' % m_.group(1), rels)
        out.append(t.group(1).split("/")[-1])
    return out
F = OUT / "figures"
mm = media_in_order(a.main_out); assert len(mm) == 4, mm
O.swap_figures(a.main_out, {mm[1]: F / "Fig2_source_mix.png", mm[2]: F / "Fig3_ethane_contrast.png", mm[3]: F / "Fig5_attribution.png"}, set(), "main Figures 2-4")
sm = media_in_order(a.si_out); assert len(sm) == 19, sm
SIF = {2: "FigS4_mobile_plumes", 4: "FigS5_beta_sensitivity", 5: "FigS3b_two_endmember", 6: "FigS7_regression_comparison", 7: "FigS10_enh_threshold",
       8: "FigS_background_grid", 9: "FigS_lag_sensitivity", 10: "FigS8_basin_ethane_trend", 12: "FigS13_spatial_match",
       13: "FigS12_carbonmapper_encounters", 14: "FigS13_wind_fossil_rose", 15: "FigS11_wind_exposure", 16: "FigS_stilt_exposure",
       17: "SI_perflight_maps", 18: "FigS14_v2_pointsource", 19: "FigS_downwind_leg_0709"}
SIF = {FIGMAP.get(k, k): v for k, v in SIF.items()}      # the keys above are the figure numbers before section S13 moved
O.swap_figures(a.si_out, {sm[k - 1]: F / f"{v}.png" for k, v in SIF.items()}, set(), "SI Figures")
print("wrote", a.main_out, "and", a.si_out)
