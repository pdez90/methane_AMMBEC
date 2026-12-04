#!/usr/bin/env python3
"""120_dec_comment_edits.py -- co-author comments of 19-23 November 2026, in red.

  S. Brown: the aircraft's local wind need not represent transport (sentence pointing to the
            HRRR-STILT test); were the winds consistent with the planned upwind / across /
            downwind urban legs? (main limitation paragraph and SI S1.2, from script 119).
  B. McDonald: show the NEI-scaled sensitivity case in Figure 4 (script 23; caption and two
            pointers in the text).
  Slips: author superscripts of J. de Gouw and R. Volkamer (Chemistry 7, CIRES 8), a missing
         full stop, "upper threshold", "1.4826  median", "sections 3.3, section S5", double
         spaces, "provided below", "12 crossings ... yields".

Numbers are read from upwind_downwind_transects.csv (script 119) and source_attribution_nei.csv
(script 23) and checked against the text.

Run: python3 scripts/120_dec_comment_edits.py MAIN_IN SI_IN MAIN_OUT SI_OUT --outputs OUT_DIR
"""
import sys, csv, re, zipfile, argparse
from pathlib import Path
sys.path.insert(0, str(Path(__file__).parent))
import docx
import docx_edit_lib as L, docx_ops as O
from docx_tc import tc_replace, tc_find, tc_text
RED = L.RED

ap = argparse.ArgumentParser()
for k in ("main_in", "si_in", "main_out", "si_out"): ap.add_argument(k)
ap.add_argument("--outputs", required=True)
a = ap.parse_args(); OUT = Path(a.outputs)
rd = lambda f: list(csv.DictReader(open(OUT / f)))

# ---- numbers ---------------------------------------------------------------------------------------
UD = rd("upwind_downwind_transects.csv"); assert len(UD) == 9
wd = [float(r["bl_wind_from_deg"]) for r in UD]; ws = [float(r["bl_wind_ms"]) for r in UD]
n_ne = sum(10 <= w <= 70 for w in wd); n_slow = sum(v < 4 for v in ws)
n_up = sum(int(r["n_upwind"]) > 0 for r in UD); dn = [r for r in UD if int(r["n_downwind"]) > 0]
assert (n_ne, n_slow, n_up, len(dn)) == (7, 6, 8, 1), (n_ne, n_slow, n_up, len(dn))
assert dn[0]["flight"] == "20240709_R0" and dn[0]["n_downwind"] == "2"
km = [float(x) for x in dn[0]["downwind_km_beyond_edge"].split(";")]; agl = sorted(int(x) for x in dn[0]["downwind_agl_m"].split(";"))
assert max(km) < 3 and agl == [272, 314], (km, agl)
NEI = rd("source_attribution_nei.csv")[0]
assert (NEI["E_total_t_hr"], NEI["fossil_pct"], NEI["flight_min_t_hr"], NEI["flight_max_t_hr"]) == ("12.6", "29", "8.7", "18.1"), NEI

main = docx.Document(a.main_in); si = docx.Document(a.si_in)
M = lambda old, new, label, count=1: tc_replace(main, old, new, "main " + label, count)
S = lambda old, new, label, count=1: tc_replace(si, old, new, "SI " + label, count)

# ---- author superscripts (7 = Chemistry, 8 = CIRES) ------------------------------------------------------
p = tc_find(main, "Priyanka deSouza", "authors"); runs = p.runs; nfix = 0
for i, r in enumerate(runs[:-1]):
    for nm in ("Joost de Gouw", "Rainer Volkamer"):
        if r.text.strip(" ,").endswith(nm) and runs[i + 1].font.superscript and runs[i + 1].text == "6,7":
            runs[i + 1].text = "7,8"; runs[i + 1].font.color.rgb = RED; nfix += 1
assert nfix == 2, f"authors: {nfix} superscripts corrected, expected 2"

# ---- slips --------------------------------------------------------------------------------------------------
M("σ = 1.4826  median(", "σ = 1.4826 × median(", "multiplication sign")
M("an upper threshold on Denver’s fossil fraction", "an upper bound on Denver’s fossil fraction", "upper bound")
M("The rationale for the window lengths provided below.", "The rationale for the window lengths is given below.", "rationale")
M("with no intercept unsurprisingly yields", "with no intercept, unsurprisingly yields", "comma")
M("; sections 3.3, section S5)", "; sections 3.3 and S5)", "sections")
M("contributes to their fossil signal.  Source proximity", "contributes to their fossil signal. Source proximity", "double space 1")
M("landfill gas emissions calculations  (section 2.6)", "landfill gas emissions calculations (section 2.6)", "double space 2")
M("does not enter the fit Attributing the entire enhancement", "does not enter the fit. Attributing the entire enhancement", "full stop")
S("seven flights) yields a median biogenic rate", "seven flights) give a median biogenic rate", "give")
S("during subsurface transport.  The measured", "during subsurface transport. The measured", "double space 3")
S("  Dividing the ethane emissions", " Dividing the ethane emissions", "double space 4")

# ---- S. Brown: local winds and transport ---------------------------------------------------------------------
M("Wind direction may therefore contribute to day-to-day variability but is clearly not the sole control.",
  "Wind direction may therefore contribute to day-to-day variability but is clearly not the sole control. The aircraft's local wind need not represent "
  "the transport over the hours before sampling, however, so the transport-model test below, which follows the air back 10 h, is the more robust one.", "local wind")

# ---- S. Brown: planned upwind / downwind legs ----------------------------------------------------------------
M("Transects upwind and downwind of the city on the same flight would be needed to separate the city's increment from the inflow directly.",
  "The urban legs were planned to sample upwind of, across and downwind of the city, but the winds met during the flights did not suit that design. "
  "On seven of the nine flights in Table 1 the boundary-layer wind came from the north to east-north-east, and on six it was below 4 m/s. "
  "Under these winds, boundary-layer transects lay upwind of the analysis box on eight flights but beyond its downwind edge only on 9 July, "
  "where two low passes lay within 3 km of the box (section S1.2). Transects upwind and downwind of the city on the same flight, under steady winds, "
  "would be needed to separate the city's increment from the inflow directly.", "flight design")
S("Thus, Denver was sampled densely in the vertical where a screen could not close the urban budget and sparsely where it potentially could.",
  "Thus, Denver was sampled densely in the vertical where a screen could not close the urban budget and sparsely where it potentially could. "
  "The winds met during the flights also rarely suited urban legs planned upwind and downwind of the city. For the nine flights of Table 1, "
  "we placed every transect segment flown below the mixing height on the axis of the flight's boundary-layer wind (the vector mean of the in-box "
  "samples below 1.5 km above ground). Segments lay upwind of the analysis box, within its cross-wind width plus 10 km, on eight flights, "
  "but beyond its downwind edge only on 9 July: two passes at 272 to 314 m above ground, within 3 km of the box. On seven of the nine flights "
  "the wind came from the north to east-north-east, which placed the downwind side of the city to its south-west, and on six it was below 4 m/s.", "S1.2 design")

# ---- B. McDonald: NEI-scaled case in Figure 4 -----------------------------------------------------------------
M("(left bar);  its error bar spans the four flight-level estimates (4.6 to 9.6 t CH4/h).",
  "(left bar); its error bar spans the four flight-level estimates (4.6 to 9.6 t CH4/h). The hatched bar is the sensitivity case in which the GRA2PES CO "
  "anchor is scaled by 1.88, the ratio of NEI to GRA2PES CO over the seven metropolitan counties (section 3.4): 12.6 t CH4/h (8.7 to 18.1 across the "
  "four flights), with the same 29% fossil share, because the scaling changes the magnitude of the estimate but not the split.", "Figure 4 caption")
M("increases the CH4:CO-based estimates to 8.7 to 18.1 t CH4/h.", "increases the CH4:CO-based estimates to 8.7 to 18.1 t CH4/h (hatched bar in Figure 4).", "4.2 pointer")
M("raises the estimates to 8.7-18.1 t CH4/h.", "raises the estimates to 8.7-18.1 t CH4/h (hatched bar in Figure 4).", "5 pointer")

for d in (main, si):
    ps = L.all_paragraphs(d); L.subscript_chem(ps); L.exponent_fix(ps)
main.save(a.main_out); si.save(a.si_out)

def media_in_order(path):
    z = zipfile.ZipFile(path); x = z.read("word/document.xml").decode(); rels = z.read("word/_rels/document.xml.rels").decode(); out = []
    for m in re.finditer(r'r:embed="(rId\d+)"', x):
        t = re.search(r'Id="%s"[^>]*Target="([^"]+)"' % m.group(1), rels) or re.search(r'Target="([^"]+)"[^>]*Id="%s"' % m.group(1), rels)
        out.append(t.group(1).split("/")[-1])
    return out
mm = media_in_order(a.main_out); assert len(mm) == 4, mm
O.swap_figures(a.main_out, {mm[3]: OUT / "figures" / "Fig5_attribution.png"}, {mm[3]}, "main Figure 4")
print("wrote", a.main_out, "and", a.si_out)
