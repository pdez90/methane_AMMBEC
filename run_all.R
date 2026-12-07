# run_all.R ------------------------------------------------------------------
# Reproducible end-to-end run. From the project root:
#   Rscript run_all.R
# Set METHANE_DATA_DIR / METHANE_OUT_DIR env vars, or edit config.R, first.
#
# Required stages STOP the run on failure (so the pipeline never claims success
# when a core analysis errored). Optional stages (ancillary datasets, figures)
# only warn and continue. A final summary lists any stages that failed.
# -----------------------------------------------------------------------------
if (!file.exists("config.R"))
  stop("run_all.R must be run from the project root (where config.R lives).")
source("config.R")                       # make config constants available up front

.fail <- character(0)
.early <- character(0)

# Several stage scripts end early with quit(save = "no") when an optional input is
# absent (e.g. 26 without the CDPHE surveys). base::quit() kills the WHOLE Rscript
# process, so run_all.R used to stop silently at that stage with exit status 0 and
# every later stage was skipped without a word. Shadowing quit() here turns that
# into a caught condition: the stage stops, the run continues, and the summary
# lists it. Scripts are sourced into an env whose parent is globalenv(), so this
# definition is what they find, and they keep working unchanged when run alone.
quit <- function(save = "default", status = 0, runLast = TRUE)
  stop(structure(class = c("stageEarlyExit", "error", "condition"),
                 list(message = "stage exited early", call = NULL)))
q <- quit

run_step <- function(label, script, required = TRUE) {
  message("== ", label, " ==")
  tryCatch(
    source(script, local = new.env(parent = globalenv())),
    stageEarlyExit = function(e) {
      .early[[length(.early) + 1L]] <<- label
      message("   (", label, " exited early: its optional input is missing; continuing)")
    },
    error = function(e) {
      msg <- sprintf("%s FAILED: %s", label, conditionMessage(e))
      .fail[[length(.fail) + 1L]] <<- label
      if (required) stop(msg, call. = FALSE) else warning(msg, call. = FALSE)
    })
}

run_step("01 inventory",                 "scripts/01_inventory.R")
run_step("02 flight ethane:methane",     "scripts/02_flight_ethane_methane.R")
run_step("03 mobile hotspots",           "scripts/03_mobile_hotspots.R", required = FALSE)
run_step("04 aircraft/mobile overlap",   "scripts/04_aircraft_mobile_overlap.R", required = FALSE)
# Scripts 05 (curtain "mass-balance" flux) and 09 (campaign summary that merges
# those fluxes) are NOT part of the manuscript pipeline. No flight supports a valid
# closed-loop/curtain flux (script 13), so their numerical fluxes are not reported
# and nothing downstream reads them. They are retained under scripts/ for reference
# but excluded from the reproducible run to avoid regenerating rejected results.
message("== 05 mass-balance flux == SKIPPED (curtain flux not used in the manuscript; see scripts/05 header)")
run_step("06 mobile trends",             "scripts/06_mobile_trends.R", required = FALSE)
# Script 07 (NOAA CSL Mobile Laboratory, 9 July 2024) is not run: that drive was an instrument test
# with preliminary (RA) files and no ethane, and the data are not used in the paper (REPRODUCIBILITY.md).
message("== 07 CSL mobile lab == SKIPPED (test-drive data, not used in the manuscript)")
# Script 08 discovers every campaign month from the manifest; VELSTATS_FILE is only a
# fallback. Gating on that ONE file meant a user with just the July Dalek file (13 of 15
# flight days are in July) was told "skipped (no velStats file)" while having everything
# the stage needs -- and run.sh and run_local.sh disagreed on which month to name.
.have_velstats <- file.exists(VELSTATS_FILE) ||
  length(list.files(dirname(VELSTATS_FILE), pattern = "^velStats_[0-9]{6}\\.nc$")) > 0
if (.have_velstats) run_step("08 lidar BLH", "scripts/08_lidar_blh.R", required = FALSE) else message("== 08 lidar BLH == skipped (no velStats_YYYYMM.nc found in ", dirname(VELSTATS_FILE), ")")
message("== 09 combined summary == SKIPPED (merges curtain fluxes not used in the manuscript)")
run_step("88 constant-altitude transects (navigation only) and maps", "scripts/88_transect_maps.R", required = FALSE)
run_step("11 aircraft urban flux",       "scripts/11_urban_flux.R")
run_step("12 urban figures",             "scripts/12_urban_figures.R", required = FALSE)
run_step("13 closed-loop diagnostic",    "scripts/13_closeloop_diagnostic.R")
if (file.exists(GHGI_FILE)) run_step("14 inventory comparison", "scripts/14_inventory_comparison.R", required = FALSE) else message("== 14 inventory comparison == skipped (no GHGI file)")
# Inventory anchors for script 15 come from prep scripts 16/17/18/36. Scripts 17,
# 18 and 36 need the multi-GB NEI and GRA2PES archives, so they stay manual and
# their results are baked into config.R. Script 16 needs only the 33 MB Vulcan
# GeoTIFF, so it RUNS HERE: it writes vulcan_co2_boxsum.csv, which script 21 reads
# for the Vulcan box cell count. 16 must therefore precede 21, or script 21 falls
# back to a hardcoded area (see the loud warning it now emits).
if (requireNamespace("terra", quietly = TRUE) && file.exists(VULCAN_FILE))
  run_step("16 Vulcan CO2 box sum", "scripts/16_vulcan_co2_boxsum.R", required = FALSE) else
  message("== 16 Vulcan CO2 box sum == skipped (needs terra + Vulcan tif); script 21 will warn")
run_step("15 CH4:CO/CO2 ratio-to-inventory", "scripts/15_ratio_method.R")
run_step("19 wind vs fossil fraction",   "scripts/19_wind_fossil.R", required = FALSE)
# 22 must precede 21: script 21 folds qc_robustness.csv into paper_values.json,
# so running 21 first publishes the PREVIOUS run's QC number.
run_step("22 QC robustness",             "scripts/22_qc_robustness.R", required = FALSE)
run_step("21 manuscript Table 1 + emission-estimate table", "scripts/21_tables.R")
# 20 must follow 21: the SI per-flight map titles read the York fossil fraction
# out of table1.csv, so running 20 first labels the panels with the PREVIOUS
# run's fossil fractions.
if (requireNamespace("terra", quietly = TRUE) && file.exists(VULCAN_FILE)) run_step("20 basemap figures", "scripts/20_basemap_figures.R", required = FALSE) else message("== 20 basemap figures == skipped (needs terra + Vulcan tif)")
run_step("23 source attribution",        "scripts/23_source_attribution.R", required = FALSE)
run_step("24 Suncor/Robert Hite facility-separation scan", "scripts/24_facility_separation_scan.R", required = FALSE)
Sys.setenv(METHANE_FACSCAN_BG = "rolling")
run_step("24 facility-separation scan, rolling background (SI S12 sensitivity)", "scripts/24_facility_separation_scan.R", required = FALSE)
Sys.unsetenv("METHANE_FACSCAN_BG")
run_step("25 fossil-signature map",      "scripts/25_fossil_signature_map.R", required = FALSE)
run_step("26 CDPHE survey figure (S2)",  "scripts/26_mobile_plume_figure.R", required = FALSE)
run_step("28 loop-closure diagnostic figure", "scripts/28_loop_closure_figure.R", required = FALSE)
run_step("29 regression-estimator comparison", "scripts/29_regression_comparison.R", required = FALSE)
if (requireNamespace("png", quietly = TRUE)) run_step("30 Figure 4 (source attribution bars)", "scripts/30_combined_source_figure.R", required = FALSE) else message("== 30 combined source figure == skipped (needs png)")
run_step("31 DJB basin ethane:methane (2024 basin ratio)", "scripts/31_basin_ethane_trend.R", required = FALSE)
# 27 must follow 31: the beta sweep pulls the 2024 implied-endmember endpoints
# out of basin_summary.csv, so running 27 first would use the fallback values.
run_step("27 beta_source sensitivity",   "scripts/27_beta_sensitivity.R", required = FALSE)
# 42 must follow 27 and 21: the TOC graphic draws the per-flight fractions at the
# ARC endmember (beta_endmember_ARC.csv) and the headline range from the noted
# rows of beta_sensitivity.csv and paper_values.json.
run_step("42 ES&T TOC graphic",         "scripts/42_toc_graphic.R", required = FALSE)
if (requireNamespace("ncdf4", quietly = TRUE) && file.exists(GHGI_FILE)) run_step("32 biogenic source map (gridded GHGI)", "scripts/32_biogenic_source_map.R", required = FALSE) else message("== 32 biogenic source map == skipped (needs ncdf4 + gridded GHGI)")
run_step("33 Denver curtain-mass-balance feasibility screen", "scripts/33_denver_curtain_screen.R", required = FALSE)
run_step("34 plume-gate (dCH4) sensitivity", "scripts/34_enh_threshold_sensitivity.R", required = FALSE)
run_step("85 background-mode sensitivity (joined legs vs along-track; SI S4)", "scripts/85_background_mode_sensitivity.R", required = FALSE)
run_step("35 Figure 3 per-leg structure (two-population check)", "scripts/35_fig3_leg_structure.R", required = FALSE)
run_step("48 per-leg fossil-fraction estimators", "scripts/48_perleg_fossil_fraction.R", required = FALSE)
run_step("49 pooled-slope decomposition and per-leg plume locations", "scripts/49_pooled_slope_decomposition.R", required = FALSE)
run_step("51 footprint areas and track extents", "scripts/51_footprint_extents.R", required = FALSE)
run_step("52 two-endmember (distribution + DJB gas) sensitivity", "scripts/52_two_endmember_sensitivity.R", required = FALSE)
run_step("53 per-leg wind and upwind-source exposure", "scripts/53_wind_source_exposure.R", required = FALSE)
run_step("54 aircraft encounters downwind of Carbon Mapper sources", "scripts/54_carbonmapper_encounters.R", required = FALSE)
run_step("58 spatial match (aircraft cells vs EPA GHGI and GRA2PES cells from script 57)", "scripts/58_spatial_match.R", required = FALSE)
run_step("59 aircraft transects vs GRA2PES v2.0beta waste point sources (needs script 57 v2 cells)", "scripts/59_v2_pointsource_constraint.R", required = FALSE)
run_step("71 NOAA ARL Air Resources Car ground ethane ratios", "scripts/71_arc_ground_ethane.R", required = FALSE)
run_step("102 ARL car methane-analyzer comparison (G2401 vs Aeris; SI S2.2)", "scripts/102_arc_analyzer_comparison.R", required = FALSE)
run_step("90 per-flight sampling summary (Table S1) and wind roses (Figure S13)", "scripts/90_flight_summary_windrose.R", required = FALSE)
run_step("91 urban transects vs the airborne-lidar boundary layer", "scripts/91_transects_vs_blh.R", required = FALSE)
run_step("94 time-of-day sensitivity of the GRA2PES CO anchor (SI S6)", "scripts/94_co_diurnal_sensitivity.R", required = FALSE)
run_step("100 aloft background sensitivity (air above the boundary layer; SI S4)", "scripts/100_background_aloft_sensitivity.R", required = FALSE)
run_step("104 background window x percentile sweep (SI S4, Figure S8; Shiny Background tab)", "scripts/104_background_grid_sensitivity.R", required = FALSE)
run_step("112 fixed-background estimators: what the per-transect intercepts leave out (SI S13.1, Table S12)", "scripts/112_fixed_background_estimators.R", required = FALSE)
Sys.setenv(METHANE_DOWNWIND_NO_STILT = "1")   # the STILT part of script 113 is run by hand, like script 64; its stored results are reused here
run_step("113 the 9 July transect east of the city (SI S13.2, Figure S19; fits only)", "scripts/113_downwind_leg_0709.R", required = FALSE)
run_step("119 boundary-layer transects upwind and downwind of the box (main limitations, SI S1.2)", "scripts/119_upwind_downwind_transects.R", required = FALSE)
run_step("69 ethane time alignment: lag estimate, sweep and precision (SI S4.3, Figure S9)", "scripts/69_ethane_lag_sensitivity.R", required = FALSE)
Sys.unsetenv("METHANE_DOWNWIND_NO_STILT")
if (file.exists(file.path("shiny", "data", "basemap_metro.png")) || (requireNamespace("terra", quietly = TRUE) && file.exists(VULCAN_FILE))) run_step("114 Figure 1 panel (b): main sources in the analysis box", "scripts/114_fig1_sources_panel.R", required = FALSE)

# Record the exact environment for reproducibility.
writeLines(capture.output(sessionInfo()), file.path(OUT_DIR, "sessionInfo.txt"))
if (length(.early))
  message("\nStages that exited early (optional input absent): ", paste(.early, collapse = ", "))
if (length(.fail)) {
  message("\nDone WITH WARNINGS. Optional stages that failed: ", paste(.fail, collapse = ", "),
          "\nOutputs in: ", OUT_DIR)
} else {
  message("\nAll done (all required stages succeeded). Outputs in: ", OUT_DIR)
}
