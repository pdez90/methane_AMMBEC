# AMMBEC Denver methane explorer ------------------------------------------------
# Interactive companion to "Airborne ethane reveals biogenic-dominated urban methane
# in Denver". Reads the pipeline outputs in data/ (written by scripts/86_shiny_export.R)
# and lets the reader choose the ethane endmember, look at the aircraft and ground
# data, the inventories and the STILT transport results.
#
# Run locally:   shiny::runApp("shiny")
# Deploy:        rsconnect::writeManifest("shiny"); then publish from GitHub on
#                Posit Connect Cloud (entrypoint shiny/app.R).
# -------------------------------------------------------------------------------
suppressPackageStartupMessages({ library(shiny); library(bslib); library(ggplot2); library(DT) })

## ---- data ------------------------------------------------------------------------
T1   <- rd("table1_full.csv");        T1 <- T1[is.finite(T1$ethane_slope_within), ]
EM   <- rd("emission_estimates.csv"); SA <- rd("source_attribution.csv")
BETA <- rd("beta_sensitivity.csv");   BRK <- rd("beta_breakeven.csv")
TWO  <- rd("two_endmember_sensitivity.csv")
PL   <- rd("perleg_fossil_fraction.csv")
LEGS <- rd("legs.csv"); TR <- rd("tracks.csv"); US <- rd("urban_samples.csv"); BSM <- rd("basin_samples.csv")
WF   <- rd("wind_fossil.csv"); ST <- rd("stilt_exposure_legs.csv"); STS <- rd("stilt_exposure_summary.csv")
ARC  <- rd("arc_ground_plumes.csv"); ARCR <- rd("arc_ground_ratios.csv"); ARCA <- rd("arc_ground_ambient.csv"); ARCS <- rd("arc_ground_summary.csv")
CDH  <- rd("cdphe_hotspots.csv"); CDT <- rd("mobile_trends.csv"); CDF <- rd("mobile_trend_fits.csv")
FSG  <- rd("fossil_signature_grid.csv"); SMC <- rd("spatial_match_cells.csv")
EPA  <- rd("epa_cells.csv"); G20 <- rd("gra2pes_cells_v2.0beta.csv"); G20S <- rd("gra2pes_cells_v2.0beta_summary.csv")   # GRA2PES v1.1 methane is not used
HOT  <- rd("v2_pointsource_hotspots.csv"); CM <- rd("carbonmapper_denver_sources.csv")
BAS  <- rd("basin_ethane_methane.csv"); BASS <- rd("basin_summary.csv")
MED <- function(b) round(stats::median(ff_pct(T1$ethane_slope_within, b)))
N_CO <- if (!is.null(EM)) sum(is.finite(EM$CH4CO_GRA2PES_t_hr)) else NA
PV   <- if (have("paper_values.json")) jsonlite::fromJSON(file.path(DATA, "paper_values.json")) else list()
LIT  <- rd("literature_basin_ratios.csv")
DIU  <- rd("co_diurnal_sensitivity.csv")   # time-of-day CO anchor sensitivity (script 94)
BGG  <- rd("background_grid_sensitivity.csv"); BGS <- rd("background_grid_summary.csv")   # script 104
BGA  <- rd("background_aloft_sensitivity.csv"); BGM <- rd("background_mode_sensitivity.csv") # scripts 100, 85
HAVE_BG <- !is.null(BGG) && all(c("ch4_ppb", "c2h6_ppb") %in% names(US))
ICI  <- rd("icartt_index.csv"); ICV <- rd("icartt_variables.csv"); IC10 <- rd("icartt_10s.csv.gz")   # script 110
HAVE_IC <- !is.null(ICI) && !is.null(IC10)
BLA  <- rd("blh_airborne_track.csv"); BLG <- rd("blh_ground_days.csv"); ABF <- rd("airborne_blh_flights.csv")   # script 111
TVB  <- rd("transects_vs_blh.csv"); QC <- rd("qc_robustness.csv"); FSUM <- rd("flight_summary.csv")
LAG  <- rd("lag_sensitivity_summary.csv"); ETH <- rd("enh_threshold_sensitivity.csv"); FBE <- rd("fixed_background_estimators.csv")   # scripts 69, 34, 112 (Sensitivity page)
HAVE_BLH <- !is.null(ABF) && !is.null(QC) && !is.null(IC10)
STP  <- rd("stilt_particles.csv.gz"); STC <- rd("stilt_centroids.csv"); STR <- rd("stilt_exposure_receptors.csv")   # script 107 / 64
HAVE_STP <- !is.null(STP) && !is.null(STC) && !is.null(STR) && !is.null(ST)
if (HAVE_STP) {
  ST_LEGS <- ST[order(ST$flight, ST$leg_id), ]
  ST_LEGS$key <- paste(ST_LEGS$flight, ST_LEGS$leg_id, sep = "|")
  ST_LEGS$label <- sprintf("%s, transect %d (basin O&G share %.0f%%)", FLIGHT_LABEL(ST_LEGS$flight), ST_LEGS$leg_id, 100 * ST_LEGS$f_og_stilt)
  ST_CHOICES <- setNames(ST_LEGS$key, ST_LEGS$label)
  STR$run_time <- as.POSIXct(STR$run_time, tz = "UTC")
}

T1$label <- FLIGHT_LABEL(T1$flight)
FLIGHTS <- T1$flight; names(FLIGHTS) <- T1$label
ALL_FLIGHTS <- sort(unique(TR$flight)); names(ALL_FLIGHTS) <- FLIGHT_LABEL(ALL_FLIGHTS)
LEGS$label <- FLIGHT_LABEL(LEGS$flight)
SA <- SA[SA$method == "CH4:CO x GRA2PES", ]

## ---- UI --------------------------------------------------------------------------
theme <- bs_theme(version = 5, preset = "shiny", primary = "#2a78d6", base_font = "system-ui, -apple-system, \"Segoe UI\", Roboto, sans-serif",
                  font_scale = 0.95)

# a short summary at the top of each page
intro <- function(...) div(class = "tab-intro", p(...))

endmember_sidebar <- function(id = "beta") sidebar(
  width = 330,
  h6("Ethane endmember β", class = "mb-1"),
  sliderInput(id, NULL, min = 0.03, max = 0.20, value = 0.102, step = 0.0001, width = "100%"),
  radioButtons(paste0(id, "_ref"), "Reference values", width = "100%",
               choiceNames = lapply(seq_len(nrow(REFS)), function(i) tags$span(REFS$label[i], style = "font-size:0.85em")),
               choiceValues = REFS$key, selected = "adopted"),
  tags$small(class = "text-muted",
             "The paper adopts 0.102 and treats 0.081-0.110 as the regional reference range. The value 0.061 is an assumed ",
             "scenario, not a literature value. Daley et al. report about 0.10 for ethane against oil-and-gas methane. ",
             "Each flight's fossil fraction is its within-transect York slope divided by β, so changing β rescales every flight by the same factor.")
)

ui <- page_navbar(
  title = "AMMBEC Denver methane explorer", theme = theme, fillable = FALSE,
  header = tags$style(HTML(".card-header{font-weight:600} .stat{font-size:1.9rem;font-weight:700;line-height:1.1}
                            .stat-label{color:#52514e;font-size:0.85rem} .small-note{font-size:0.85rem;color:#52514e}
                            .tab-intro{font-size:1rem;line-height:1.5;color:#3d3c3a;max-width:72rem;margin:0.4rem 0 1rem 0}")),

  nav_panel("Overview",
    intro("Explore the data and analyses behind the paper on Denver's methane. Aircraft measurements of ethane show that most of the methane over Denver ",
          "in summer 2024 came from biogenic sources such as landfills and wastewater, not from the natural-gas system. Start here for the headline numbers, the main caveats ",
          "and the terms used throughout, then use the pages along the top to test how each choice in the analysis affects the result."),
    layout_columns(col_widths = c(8, 4),
      card(card_header("About this app"),
        p("This app accompanies the paper ", em("Airborne ethane reveals biogenic-dominated methane in Denver"),
          " (2024 AMMBEC campaign). All results are drawn from the published analysis pipeline (", a("GitHub repository", href = "https://github.com/pdez90/methane_AMMBEC", target = "_blank", .noWS = "outside"),
          "). No models are refitted in the browser. The only calculation performed interactively is division by the selected endmember value. ",
          "The Background tab displays precomputed fits for each setting."),
        p("Fossil (thermogenic) methane is emitted together with ethane, and biogenic methane is not. For each flight, the paper fits the ",
          "ethane-to-methane slope of the urban enhancements and divides it by an ethane endmember, β, to obtain the fossil fraction. ",
          "Because β is the largest source of systematic uncertainty, the ", strong("Endmember"),
          " tab lets you set it, offers the literature and campaign values as presets, and shows how every flight responds."),
        tags$ul(
          tags$li(strong("Sensitivity", .noWS = "after"), ": Every sensitivity test of the paper on one chart, with a short explanation of what each test changes and what it did to the result. Start here if the terms background, threshold, intercept or endmember are new."),
          tags$li(strong("Background", .noWS = "after"), ": How different background definitions affect the estimated fossil fraction for each flight and the campaign median. Options include varying the rolling window and percentile, using a constant background per flight, using air above the boundary layer, and applying the rolling window to the entire flight record. Each setting uses the paper's filtering and regression procedures."),
          tags$li(strong("Data", .noWS = "after"), ": Explore the structure of an archived ICARTT flight file, including its header, variables, a sample of 1 Hz measurements, and the full flight record at 10-second resolution. Links to the original data files are provided."),
          tags$li(strong("Mixing height", .noWS = "after"), ": Compare boundary-layer heights measured by airborne and ground-based lidar, examine the altitude of each urban transect relative to the boundary layer, and explore the sensitivity of results to boundary-layer filtering."),
          tags$li(strong("Aircraft", .noWS = "after"), ": Explore flight tracks, constant-altitude transects, and the transect-level ethane–methane relationships used to estimate each flight's regression slope."),
          tags$li(strong("Ground plumes", .noWS = "after"), ": Examine plume measurements from NOAA ARL's mobile laboratory, distinguish between ethane-bearing and ethane-free plumes, and explore CDPHE's facility surveys."),
          tags$li(strong("Inventories", .noWS = "after"), ": Compare emissions from the EPA gridded GHGI and GRA2PES v2.0beta inventories across the grid cells sampled by the aircraft. This comparison is descriptive and does not account for atmospheric transport."),
          tags$li(strong("STILT", .noWS = "after"), ": Explore how HRRR-STILT footprints are combined with the EPA gridded GHGI and GRA2PES v2.0beta inventories to predict concentration enhancements by source class and compare predicted and observed ethane–methane slopes. Visualize backward particle trajectories for individual urban transects and learn how the STILT simulations were conducted."))),
      card(card_header("Headline numbers (paper, β = 0.102)"),
        layout_columns(col_widths = c(6, 6),
          div(div(class = "stat", paste0(PV$fossil_median, "%")), div(class = "stat-label", "campaign-median fossil fraction")),
          div(div(class = "stat", paste0(PV$fossil_min, "-", PV$fossil_max, "%")), div(class = "stat-label", paste0("range across ", nrow(T1), " flights"))),
          div(div(class = "stat", paste0(fmt(PV$gra_lo, 1), "-", fmt(PV$gra_hi, 1))), div(class = "stat-label", paste0("t CH4/h, CH4:CO x GRA2PES CO for the flight's day of the week (", N_CO, " flights)"))),
          div(div(class = "stat", if (!is.null(BRK)) sprintf("%.3f", BRK$beta_breakeven[1]) else "NA"), div(class = "stat-label", "β below which the median would exceed 50%"))),
        tags$small(class = "text-muted", sprintf("The median is %d-%d%% across the regional reference endmembers (0.081-0.110) and %d%% under an assumed 0.061.", MED(0.110), MED(0.0813), MED(0.061))))),
    card(card_header("Caveats"),
      tags$ul(class = "small-note",
        tags$li("The flights were designed for a mass balance over the oil-and-gas basin, not over the city. The emission rates therefore come from enhancement ratios scaled by inventory CO and are less certain than the source mix."),
        tags$li(if (!is.null(DIU)) sprintf("The CO anchor is the 24-hour mean GRA2PES CO for the flight's day type (weekday or Saturday). Because GRA2PES CO peaks in the afternoon, matching the hours of the flights instead would raise the emissions to %.1f-%.1f t/h. Including the 3 h before sampling gives %.1f-%.1f t/h.",
                                           min(DIU$E_window_t_hr), max(DIU$E_window_t_hr), min(DIU$E_window3h_t_hr), max(DIU$E_window3h_t_hr)) else "The CO anchor is the 24-hour mean GRA2PES CO for the flight's day type."),
        tags$li("GRA2PES v2.0beta is a beta product (NOAA CSL, June 2026) whose methods are still being documented. The app shows only its 4-km cells over the box."),
        tags$li("The CDPHE surveys (2023-2025) did not coincide with the flights. The ARL car drove during the campaign, but mostly along the northern edge of the box."),
        tags$li("All measurements are from summer (28 June to 13 July 2024)."))),
    card(card_header("Terms used across the tabs"),
      tags$dl(class = "small-note row",
        tags$dt(class = "col-sm-3", "Transect"), tags$dd(class = "col-sm-9", "A straight, constant-altitude segment of a flight, identified from GPS altitude and ground track alone (section 3.1). An urban transect is the part inside the Denver-metro box, and a basin transect is the part north of 40.05°N."),
        tags$dt(class = "col-sm-3", "Background and enhancement"), tags$dd(class = "col-sm-9", "For each species, the background is the rolling 5th percentile within 300 samples (about 5 min) over the flight's urban transects joined end to end. The enhancement ΔX is the measurement minus that background (section 3.2). The Background tab explores alternatives."),
        tags$dt(class = "col-sm-3", "Gate, gated samples"), tags$dd(class = "col-sm-9", "A sample enters the ethane:methane fit only if its methane enhancement ΔCH4 exceeds 20 ppb. This gate lets plumes, rather than background noise, set the slope. It is 20 times the 1 ppb methane precision and about seven times the typical background scatter along the urban transects (median 3 ppb). ",
                                                                      "'Gated samples' are the samples that pass. Most tables report their counts, because these show how much signal a transect or flight contributes. The CH4:CO emission fits use a 5 ppb gate on ΔCO instead. SI section S4 (Figure S7) raises the gate from 5 to 100 ppb. The campaign stays biogenic-dominated at every gate, and flights with few gated samples move the most."),
        tags$dt(class = "col-sm-3", "Time alignment"), tags$dd(class = "col-sm-9", "The methane and ethane analyzers sample through separate lines. Before any other step, the pipeline shifts the ethane record 1 s later to align it with methane (SI section S4.3)."),
        tags$dt(class = "col-sm-3", "Within-transect fit"), tags$dd(class = "col-sm-9", "One York slope of ΔC2H6 on ΔCH4 over all gated samples of a flight, with a separate intercept for each transect. The enhancements are centered on each transect's mean, and transects with fewer than ten gated samples are dropped. This keeps differences between the transects' air masses from appearing as a slope (section 3.3)."),
        tags$dt(class = "col-sm-3", "Endmember β and fossil fraction"), tags$dd(class = "col-sm-9", "β is the ethane:methane ratio assumed for the fossil methane that reaches the aircraft. The fossil fraction is the fitted slope divided by β, limited to 0-100%. The paper adopts β = 0.102, and the Endmember tab varies it."),
        tags$dt(class = "col-sm-3", "Boundary layer, mixing height"), tags$dd(class = "col-sm-9", "The height of the daytime mixed layer, measured by the airborne lidar along the track, or by the ground lidar where no airborne retrieval exists. It enters only the sensitivity tests and the single-transect rates, not the enhancement-ratio results (Mixing height tab).")))),

  sensitivity_panel(),      # R/sensitivity.R

  nav_panel("Endmember",
    intro("This page shows how the choice of ethane endmember, β, changes the fossil fraction. Move the slider or pick a reference value, and every flight, ",
          "the campaign median and the emission split update together. The campaign median stays below 50% for every regional reference value. ",
          "It would pass 50% only if β fell below ", if (!is.null(BRK)) sprintf("%.3f", BRK$beta_breakeven[1]) else "the break-even value", " mol/mol."),
    layout_sidebar(sidebar = endmember_sidebar("beta"),
      layout_columns(col_widths = c(4, 4, 4),
        value_box("Campaign median", textOutput("vb_median"), showcase = NULL, theme = "primary"),
        value_box("Flights at or above 50%", textOutput("vb_majority")),
        value_box("Range across flights", textOutput("vb_range"))),
      layout_columns(col_widths = c(7, 5),
        card(card_header("Fossil fraction by flight at the chosen β"), plotOutput("p_flights", height = 380)),
        card(card_header("Median across the sensitivity range"), plotOutput("p_sweep", height = 380))),
      layout_columns(col_widths = c(7, 5),
        card(card_header("Two-endmember mixture: distribution gas + basin gas"),
          layout_columns(col_widths = c(4, 4, 4),
            selectInput("bdist", "Distribution-gas ratio", choices = c("0.110 Denver delivered gas (PSCo 2024)" = 0.1101,
                        "0.037 East Coast high" = 0.0367, "0.027 East Coast mean" = 0.027, "0.019 East Coast low" = 0.0187)),
            selectInput("bdjb", "Basin ratio", choices = c("0.0813 production-area" = 0.0813, "0.102 adopted" = 0.102, "0.061 assumed lean" = 0.061)),
            sliderInput("pdist", "Share p of urban fossil methane that is distribution gas", 0, 1, 0.67, 0.01)),
          plotOutput("p_two", height = 300),
          tags$small(class = "text-muted", "β_eff = p β_dist + (1 - p) β_basin. The vertical line marks the gridded inventory's share of distribution and post-meter gas in the box's fossil methane (0.67).")),
        card(card_header("Emission split at the chosen β"),
          radioButtons("co_anchor", "CO anchor for the top-down bar", inline = TRUE,
                       choices = c("GRA2PES v1.1 box CO, flight's day type (paper)" = "gra", "NEI-scaled: GRA2PES box CO × 1.88 (sensitivity)" = "nei")),
          plotOutput("p_split", height = 300),
          tags$small(class = "text-muted", "Top-down bar: each screen-passing flight's CH4:CO emission is split by its fossil fraction at β. The bar shows the paired median across those flights, and the error bar spans their totals (Figure 4, section 3.5). The inventories are shown for comparison. ",
                     "The EPA 2020 NEI is a county-level CO inventory, not a methane inventory, so the Inventories tab does not map it. It gives 1.88 times the GRA2PES CO over the seven metropolitan counties. The sensitivity case multiplies the GRA2PES box CO by that ratio, so the anchor keeps the box's spatial extent (section 3.4)."))),
      card(card_header("Per-flight table"), DTOutput("t_flights")),
      accordion(open = FALSE, id = "beta_help",
        accordion_panel("Why these reference endmembers, and why 0.102 is the adopted one",
          tags$div(class = "small-note", style = "font-size:0.9rem; line-height:1.45",
            p("The endmember β is the effective ethane:methane ratio of the fossil methane that reaches the aircraft. The urban aircraft data alone cannot determine it, because the observed slope reflects both the composition of the fossil source and its dilution by ethane-free biogenic methane. ",
              "β must therefore come from independent knowledge of the two fossil signatures that can reach Denver's air: methane carried from the Denver-Julesburg Basin and leakage of the processed gas delivered to the city (section 3.3 of the paper)."),
            h6("The regional reference values, 0.081 to 0.110 (the presets marked 'regional reference')"),
            tags$ul(
              tags$li(strong("0.0813, production-area ground ratio (AMMBEC 2024).")," The NOAA ARL car measured this ratio at ground level in DJB production areas during the campaign. It is an ambient enhancement ratio, and biogenic methane mixed into that air can only lower it, so it is a lower bound on the basin source composition."),
              tags$li(strong("about 0.10, 2021 basin mass balance (Daley et al.)."), " The 2021 aircraft mass balance over the basin found this ratio of ethane to oil-and-gas methane emissions. A basin-wide emission ratio built independently from operator inventories and engine-stack measurements gives the same value (SI section S6)."),
              tags$li(strong("0.102, adopted."), " Kille et al. compiled four published Colorado Front Range atmospheric values (0.102 to 0.187), and 0.102 is the lowest. The other three appear as the 'historical / published' presets. The paper adopts 0.102 because it lies inside the regional range above. Because β is a divisor, a low β gives a high fossil fraction, so choosing the low end of the published values errs toward fossil methane."),
              tags$li(strong("0.110, gas delivered to Denver (PSCo, June-July 2024)."), " The utility's monthly gas-quality reports for its Denver zone give 9.1-9.2 mol% ethane against about 83 mol% methane (0.095-0.141 over 2023-2025, and 0.147 in 2018, the 'historical' preset). Denver's delivered gas is much richer in ethane than the pipeline gas of East Coast cities.")),
            h6("Why the result is read across the range rather than at one value"),
            p("Because β rescales every flight by the same factor, the campaign median is 20-28% fossil across the regional reference values and 22% at 0.102. It would pass 50% only for β below 0.045, which is lower than every regional value and every published Front Range value. ",
              "Keep that break-even value in mind when you move the slider. The reference values do not strictly bound Denver's effective endmember, so the app offers leaner cases as assumed scenarios rather than literature values. ",
              "The 'assumed lean basin' value of 0.061 takes the campaign median to 37%, still below 50%. The East Coast delivered-gas ratios of 0.019-0.037 (Plant et al.) are inconsistent with Denver's measured gas, and the app includes them only to show what it would take to reach a majority-fossil median."),
            h6("A blended endmember"),
            p("Urban fossil methane can mix basin gas with distribution leakage. The two-endmember card below the sweep therefore combines a basin ratio with a distribution-gas ratio across every mixture share p (SI section S3, Figure S5). With Denver's delivered gas, the median stays at 20-28% for the regional basin values. Only the ethane-poor East Coast gas, at a distribution share of 58-87%, would push it past 50%."),
            h6("Two checks from the campaign itself"),
            p("Under the two-component model, an atmospheric slope cannot exceed the effective endmember. The steepest well-correlated transect slopes (0.024-0.044) are therefore lower limits on β. All of them lie below the regional reference values and the assumed 0.061, so they neither exclude a large ethane-poor component in the fossil mixture nor tighten the bound. ",
              "The basin transects give ambient ratios of 0.019-0.035. If oil and gas supply about half of the basin enhancement, these imply a source ratio near 0.064. That value is above the 0.045 break-even and consistent with the reported decline in basin ethane since 2015, but it depends on the assumed share. Using it would raise the campaign median to about 35% without changing the conclusion.")))))),

  nav_panel("Background",
    intro("This page shows how the definition of the background, the clean air subtracted before fitting, affects each flight's fossil fraction and the campaign median. ",
          "Choose a definition in the sidebar: a rolling window and percentile, a constant background per flight, the air above the boundary layer, or a rolling window applied to the whole flight record. ",
          "Each setting uses the paper's 20 ppb filter and within-transect regression. The methane panel shows which samples pass the filter on any flight."),
    layout_sidebar(sidebar = sidebar(width = 340,
        h6("Background definition", class = "mb-1"),
        selectInput("bg_kind", NULL, width = "100%",
                    choices = c("Rolling percentile over the joined urban transects (paper)" = "rolling",
                                "Constant: percentile of all the flight's urban-transect samples" = "constant",
                                "Constant: median of the air above the boundary layer" = "aloft",
                                "Constant: 5th percentile of the air above the boundary layer" = "aloft_p05",
                                "Rolling 5th percentile along the continuous flight record" = "track")),
        conditionalPanel("input.bg_kind == 'rolling' || input.bg_kind == 'constant'",
          selectInput("bg_window", "Window (samples, one per second of flight)", choices = c(60, 120, 180, 300, 450, 600, 900, 1800), selected = 300),
          selectInput("bg_q", "Percentile treated as background (%)", choices = c(1, 2, 5, 10, 25), selected = 5)),
        sliderInput("beta_bg", "Ethane endmember β", 0.03, 0.20, 0.102, 0.0001, width = "100%"),
        selectInput("bg_flight", "Flight for the methane panel", choices = FLIGHTS, selected = "20240708_R0_L1"),
        tags$small(class = "text-muted",
          "The paper subtracts, from each species, the rolling 5th percentile within 300 samples (about 5 min, or 20 km of flight) over the flight's urban constant-altitude transects joined end to end. ",
          "It then keeps samples with ΔCH4 above 20 ppb and fits one York slope with a separate intercept for each transect. ",
          "Because of those intercepts, a background that only shifts a whole transect up or down cannot change the slope. The background acts only through which samples pass the gate and through structure along a transect that is longer than the window. ",
          "Every setting here reruns that gate and fit (scripts 85, 100 and 104). The constant background uses the chosen percentile of all of the flight's urban-transect samples.")),
      layout_columns(col_widths = c(3, 3, 3, 3),
        value_box("Campaign median at this background", textOutput("bg_median"), theme = "primary"),
        value_box("Paper's setting (300 samples, 5th percentile)", textOutput("bg_paper")),
        value_box("Flights at or above 50%", textOutput("bg_majority")),
        value_box("Flights with a fit", textOutput("bg_n"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Campaign median over the window × percentile grid (at the chosen β)"), plotOutput("p_bg_grid", height = 380)),
        card(card_header("Each flight: paper's background → chosen background"), plotOutput("p_bg_flights", height = 380))),
      card(card_header("Methane along the joined urban transects, with the chosen background"), plotOutput("p_bg_series", height = 330),
           tags$small(class = "text-muted", "Grey: 1 Hz methane on the flight's urban transects in time order, with vertical lines between transects. Blue: the background. Orange: samples above the 20 ppb gate, which enter the fit. The along-track option runs the same window over the whole flight record, so its background can fall below the cleanest air on the transect itself.")),
      card(card_header("Per-flight table at the chosen background"), DTOutput("t_bg")),
      accordion(open = FALSE, id = "bg_help",
        accordion_panel("How the background is computed, and what this tab recomputes",
          tags$div(class = "small-note", style = "font-size:0.9rem; line-height:1.45",
            h6("1. The paper's construction (scripts 15 and 21, section 3.2)"),
            p("For each flight, the pipeline joins the 1 Hz samples of the urban constant-altitude transects end to end in time order. The basin ratio uses the basin transects in the same way. ",
              "For each species X (CH4, C2H6, CO), the background at sample i is the 5th percentile of X over the 300 samples centered on i (about 5 min, or 20 km of flight), ",
              "and the enhancement is ΔX = X − background. Near the end of a transect, the window reaches into the neighboring transect, so the background is the cleanest air sampled on nearby urban transects. ",
              "This keeps enhancements that extend over a whole transect (an urban-scale plume), which a window run along the whole flight would partly remove."),
            h6("2. The gate and the fit (section 3.3)"),
            p("The pipeline first shifts the ethane record 1 s later to align it with methane, because the two analyzers sample through separate lines (SI section S4.3). Samples with ΔCH4 > 20 ppb enter the fit. ",
              "The fit is one York slope of ΔC2H6 on ΔCH4 with a separate intercept for each transect. The enhancements are centered on each transect's mean, and transects with fewer than ten gated samples are dropped. ",
              "The fit uses instrument precisions of 1 ppb (CH4) and 0.2 ppb (C2H6). The fossil fraction is the slope divided by the endmember β, limited to 0–100%. ",
              "Because each transect has its own intercept, a background that only shifts a whole transect up or down cannot change the slope. The background acts through which samples pass the gate and through structure along a transect on scales longer than the window."),
            h6("3. The five constructions offered here"),
            tags$ul(
              tags$li(strong("Rolling percentile over the joined urban transects", .noWS = "after"), ": the paper's construction with your choice of window (60 to 1,800 samples) and percentile (1 to 25%), applied to CH4, C2H6 and CO alike (script 104)."),
              tags$li(strong("Constant: percentile of all the flight's urban-transect samples", .noWS = "after"), ": one value per species and flight, the chosen percentile of all urban-transect samples. This removes no structure along the transects (script 104, window = Inf)."),
              tags$li(strong("Constant: median of the air above the boundary layer", .noWS = "after"), ": one value per species and flight, the median of the constant-altitude samples at least 100 m above the airborne-lidar boundary-layer height and at least 1 km above ground. The samples come from transects over the analysis box when these give at least 60 samples, and from anywhere on the flight otherwise. 12 July L1 has no such samples (script 100, SI section S4)."),
              tags$li(strong("Constant: 5th percentile of the air above the boundary layer", .noWS = "after"), ": the same, with the 5th percentile instead of the median (script 100)."),
              tags$li(strong("Rolling 5th percentile along the continuous flight record", .noWS = "after"), ": the paper's window and percentile run over the whole 1 Hz record of the flight (all transects, climbs and turns) before the urban-transect samples are selected. This keeps the background within about 20 km of flight of every sample and removes more of the broad urban enhancement (script 85, SI section S4).")),
            h6("4. What is precomputed and what is live"),
            p("The pipeline scripts above computed every slope, gated count and fossil fraction shown here, using the paper's gate and fit. The browser only divides each slope by β and summarizes the results. ",
              "The methane panel is the one live calculation. It redraws the chosen background from the exported 1 Hz methane of the selected flight (rounded to 0.1 ppb) with the same centered-window percentile as the pipeline and marks the samples above the gate. ",
              "Its count matches the table's gated count for every flight and setting. The along-track background is read from the export, because it needs the full flight record. ",
              "Scripts 85, 100 and 104 also recompute the paper's CH4:CO emission slopes under each setting, but this page does not show them."),
            p("Outputs: background_grid_sensitivity.csv and background_grid_summary.csv (script 104), background_aloft_sensitivity.csv (script 100) and background_mode_sensitivity.csv (script 85). ",
              "The paper reports the sweep in SI section S4 and Figure S8.")))))),

  nav_panel("Aircraft",
    intro("This page shows where the aircraft flew and the measurements behind each flight's ethane–methane slope. Pick a flight to see its track, its constant-altitude transects and, ",
          "for each urban transect, the ethane and methane enhancements that enter the fit. A steep slope points to fossil methane, and a flat one to biogenic methane. ",
          "Move the β slider to convert each transect's slope into a fossil fraction."),
    layout_sidebar(sidebar = sidebar(width = 300,
        selectInput("flight", "Flight", choices = ALL_FLIGHTS, selected = "20240710_R0_L1"),
        checkboxInput("show_track", "Show the full 10-s track", TRUE),
        checkboxInput("show_basin", "Show basin transects too", FALSE),
        sliderInput("beta_air", "β for the per-transect fossil fractions", 0.03, 0.20, 0.102, 0.0001),
        tags$small(class = "text-muted", "The pipeline finds transects, straight constant-altitude segments, from GPS altitude and ground track alone. It clips each transect by region: an urban transect is the part inside the box (39.50-39.95°N, 105.20-104.55°W), and a basin transect is the part north of 40.05°N. ",
                   "Enhancements use the paper's rolling 5th-percentile background over the flight's urban transects joined end to end. Samples above the 20 ppb gate (methane enhancement over 20 ppb, see Terms on the Overview tab) enter the fits.")),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Track and constant-altitude transects"), plotOutput("p_map", height = 520)),
        card(card_header("Urban transects: ethane vs methane enhancement (gated samples)"), plotOutput("p_scatter", height = 520))),
      card(card_header("Transects on this flight"), DTOutput("t_legs")))),

  nav_panel("Data",
    intro("This page shows what an archived aircraft data file contains. Pick a flight to see the file's header, its variables with units and stated uncertainties, ",
          "the first five minutes of 1 Hz records inside the Denver-metro box, and the whole flight at 10-second resolution. Links lead to the original files on the NOAA archive."),
    layout_sidebar(sidebar = sidebar(width = 330,
        selectInput("ic_flight", "Flight", choices = ALL_FLIGHTS, selected = "20240710_R0_L1"),
        tags$small(class = "text-muted",
          "The aircraft data are public ICARTT files on the ",
          a("NOAA CSL AMMBEC archive", href = "https://csl.noaa.gov/groups/csl7/measurements/2024ammbec/TwinOtter/DataDownload/", target = "_blank", .noWS = "after"),
          ". Each one is a text file with a header that documents the variables, units, uncertainties and calibration, followed by one record per second. ",
          "The file header asks users to clear use of the data with the principal investigator, so please download the full 1 Hz records from the archive itself. You can download the excerpt and the 10-second series here."),
        downloadButton("dl_excerpt", "Excerpt (first 5 min in the box, 1 Hz)", class = "btn-sm"),
        downloadButton("dl_10s", "This flight at 10 s (CSV)", class = "btn-sm"),
        uiOutput("dl_full_ui")),
      layout_columns(col_widths = c(5, 7),
        card(card_header("This file"), uiOutput("ic_file_info")),
        card(card_header("The flight at 10 s"), plotOutput("p_ic_series", height = 420))),
      card(card_header("Variables, units and stated uncertainties (from the header)"), DTOutput("t_ic_vars")),
      card(card_header("Records: the first five minutes inside the Denver-metro box (1 Hz, as archived, scroll sideways)"), DTOutput("t_ic_excerpt")),
      card(card_header("Header as archived"), verbatimTextOutput("ic_header")))),

  nav_panel("Mixing height",
    intro("This page compares the boundary-layer heights measured by the airborne and ground-based lidars, shows where each urban transect sat relative to the boundary layer, ",
          "and tests how much the fossil fraction changes when only samples inside the boundary layer are kept. The mixing height does not enter the paper's enhancement-ratio results, ",
          "so this page checks the sampling rather than the method."),
    layout_sidebar(sidebar = sidebar(width = 330,
        selectInput("blh_flight", "Flight", choices = ALL_FLIGHTS, selected = "20240713_R0_L1"),
        sliderInput("beta_blh", "β for the fossil fractions", 0.03, 0.20, 0.102, 0.0001, width = "100%"),
        tags$small(class = "text-muted",
          "The airborne Doppler lidar on the Twin Otter retrieves the boundary-layer height below the aircraft about every 30 s along the track (18 of the 22 flights). The 3 July L2 file is not in the public archive, so this page does not draw it. ",
          "The ground-based Doppler lidar at the Boulder DSRC (PUMAS on 28 and 29 June, when the DSRC lidar had no data) gives one value per flight. The paper uses the airborne retrieval where it exists and the ground value otherwise. ",
          "The mixing height enters only three analyses: the sensitivity test that keeps in-box samples below the boundary layer, above 200 m and between 10:00 and 17:00 local time (Table S3), the vertical-coverage test of the curtain screens (SI section S1.2), and the single-transect rates of section 4.3. It also documents each flight's boundary layer in Table S1.")),
      card(card_header("Aircraft height and the two mixing heights along the flight"), plotOutput("p_blh_series", height = 420),
        tags$small(class = "text-muted", "Grey: aircraft height above ground (10 s). Blue: airborne-lidar boundary-layer height with the retrieval's bounds, filled where the aircraft is inside the box. Green steps: ground lidar at Boulder. Orange bands: urban transects. Dashed lines: the flight values the paper uses (the median of the airborne retrievals in the box, or along the whole track when fewer than three fall in the box, and the ground-lidar value over the flight window).")),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Each urban transect: height above ground against the airborne mixing height at that transect"), plotOutput("p_blh_transects", height = 400)),
        card(card_header("Sensitivity: fossil fraction with all samples, and with the boundary-layer, height and daytime filters"), plotOutput("p_blh_qc", height = 400))),
      card(card_header("Per flight"), DTOutput("t_blh")))),

  nav_panel("Ground plumes",
    intro("This page shows plumes measured from vehicles at street level. The NOAA ARL mobile laboratory drove during the campaign and measured both methane and ethane, ",
          "so it can separate ethane-bearing (fossil) plumes from ethane-free (biogenic) ones. CDPHE's facility surveys measured methane only, around three industrial sites, from 2023 to 2025. ",
          "Neither platform enters the paper's fossil fraction. Both show which kinds of sources the aircraft could have sampled."),
    navset_card_tab(
      nav_panel("NOAA ARL car (24 Jun - 15 Jul 2024)",
        layout_columns(col_widths = c(6, 6),
          card(card_header("Plumes crossed, by class"), plotOutput("p_arc_map", height = 600)),
          card(card_header("Ethane:methane ratio of ethane-bearing plumes"), plotOutput("p_arc_hist", height = 600),
            tags$small(class = "text-muted", "Each plume slope is a York fit to the plume's samples. An 'ethane-bearing' plume needs r ≥ 0.7 and a slope ≥ 0.01. An 'ethane-free' plume needs |r| < 0.3 and a slope < 0.01."))),
        card(card_header("Per-day ambient fits (all samples with ΔCH4 above 20 ppb, as for the aircraft)"), DTOutput("t_arc"),
          tags$small(class = "text-muted", "One York slope per day and region over every sample whose methane enhancement exceeds 20 ppb. The paper quotes the medians of the daily slopes within the flight window (28 June to 13 July): 0.020 inside the box (9 days) and 0.059 in the basin (10 days).")),
        tags$small(class = "text-muted", uiOutput("arc_instruments", inline = TRUE))),
      nav_panel("CDPHE facility surveys (2023-2025)",
        layout_sidebar(sidebar = sidebar(width = 260,
            selectInput("site", "Site", choices = c("Suncor refinery and Phillips 66 terminal (Commerce City)" = "SuncorP66", "HEP petroleum products terminal (Henderson)" = "HEPTerminal", "Collins Aerospace (Pueblo)" = "CollinsAerospace")),
            tags$small(class = "text-muted", "CDPHE repeated vehicle-based CH4 surveys from 2023 to 2025. Every survey sample is grouped into a bin of about 50 m. Each bin is colored by the 95th percentile of its enhancement above a 2-min rolling background, so the map shows the enhancement along the drives.")),
          layout_columns(col_widths = c(6, 6),
            card(card_header("Enhancement along the drives"), plotOutput("p_cd_map", height = 460)),
            card(card_header("Survey-to-survey trend of the 95th-percentile enhancement"), plotOutput("p_cd_trend", height = 460))))))),

  nav_panel("Inventories",
    intro("This page compares emissions from the EPA gridded GHGI and GRA2PES v2.0beta inventories across the grid cells sampled by the aircraft. ",
          "The aircraft cells are colored by their own fossil fraction at the chosen β. This comparison is descriptive and does not account for atmospheric transport. ",
          "The STILT page makes the transport-aware comparison."),
    layout_sidebar(sidebar = sidebar(width = 300,
        selectInput("inv", "Inventory", choices = c("EPA gridded GHGI 2020 (0.1°)" = "epa", "GRA2PES v2.0beta (4 km, Jul 2023)" = "g20")),
        radioButtons("inv_metric", "Show", choices = c("fossil fraction" = "ff", "total CH4 (t/h per cell)" = "tot", "total CH4 (kg/h per km²)" = "dens")),
        sliderInput("beta_inv", "β for the aircraft cells", 0.03, 0.20, 0.102, 0.0001),
        tags$small(class = "text-muted", "Aircraft cells are the 0.02° cells with at least 12 in-plume boundary-layer samples spanning 50 ppb, colored by their local slope divided by β (Figure S13). Each aircraft sample integrates emissions carried from upwind, so a cell-by-cell match describes the data but does not test the inventory. ",
                   "Fossil fraction is fossil / (fossil + biogenic). For GRA2PES, fossil is oil and gas plus post-meter, and biogenic is waste plus agriculture. ",
                   "Both inventories appear as gridded and unscaled. An EPA cell (0.1°, about 8.5 × 11 km) covers roughly six times the area of a GRA2PES cell (4 × 4 km), so compare them per km² rather than per cell. ",
                   "The EPA 2020 NEI is a county-level CO inventory, not a methane inventory. It appears only as the CO-anchor sensitivity on the Endmember tab.")),
      layout_columns(col_widths = c(7, 5),
        card(card_header("Inventory cells with the aircraft cells overlaid"), plotOutput("p_inv_map", height = 600)),
        card(card_header("Cell by cell: aircraft vs inventory"), plotOutput("p_inv_scatter", height = 380), uiOutput("inv_stats"))),
      card(card_header("Box totals"), DTOutput("t_inv")),
      accordion(open = FALSE, id = "inv_help",
        accordion_panel("How the two inventories estimate methane, and how they are shown here",
          tags$div(class = "small-note", style = "font-size:0.9rem; line-height:1.45",
            h6("GRA2PES v2.0beta (NOAA CSL with NIST, 4 km, hourly, July 2023 weekday shown)"),
            p("GRA2PES (the GReenhouse gas And Air Pollutants Emissions System) is a bottom-up, fuel-based inventory. It builds emissions sector by sector from activity data ",
              "(fuel sales and consumption, vehicle activity, point-source reports and facility locations) multiplied by emission factors, and places them on a 4-km grid with hourly and weekday/weekend profiles. ",
              "The paper uses its version 1.1 CO as the CO anchor. Version 1.1 listed methane as 'under development', and the v2.0beta release of June 2026 adds and revises the methane sectors. ",
              "According to its readme and the paper, these are oil and gas (production methane revised downward, with new pipeline distribution and transmission leak terms), waste (new facility-level landfill and wastewater point sources), ",
              "a residential sector that includes post-meter leakage downstream of the customer's meter (a new building inventory), agriculture (enteric fermentation, manure and cropland methane, moved from a mislabeled sector in v1.1), ",
              "and the combustion and industrial sectors carried over from v1.1. The GRA2PES group is still documenting the methane methods, and the release is explicitly a beta, which is how the paper treats it. ",
              "Over the Denver-metro box, the waste sector makes up three quarters of v2.0beta's 16.5 t/h, which exceeds the whole airborne enhancement-ratio range (section 5 of the paper)."),
            h6("EPA gridded GHGI (2020 Express Extension, 0.1°)"),
            p("The gridded GHGI takes the national totals of EPA's Inventory of U.S. Greenhouse Gas Emissions and Sinks for each source category and distributes them on a 0.1° grid using spatial proxies: ",
              "facility locations and reported emissions for landfills, wastewater plants and gas processing, well and pipeline locations for oil and gas, livestock counts for enteric and manure methane, and population and housing for distribution and post-meter gas. ",
              "The 'Express Extension' carries the 2012 spatial pattern forward with each year's national totals, so the 2020 fields hold EPA's 2020 totals on the earlier pattern. The paper uses it for the bottom-up source split and for the STILT convolution."),
            h6("What this tab does and does not do"),
            p("This page shows both inventories as gridded and unscaled, with their sector classes grouped into fossil (oil and gas, natural-gas distribution, post-meter) and biogenic (landfills, wastewater, livestock, agriculture). ",
              "The cell-by-cell comparison with the aircraft cells is descriptive only. An aircraft sample integrates emissions carried from upwind, so the STILT page makes the transport-aware comparison. ",
              "The EPA 2020 NEI is a county-level CO inventory and enters only as the CO-anchor sensitivity on the Endmember tab.")))))),

  nav_panel("STILT",
    intro("Explore how HRRR-STILT footprints are combined with the EPA gridded GHGI and GRA2PES v2.0beta inventories to predict concentration enhancements by source class, ",
          "and compare predicted and observed ethane–methane slopes. A footprint shows which upwind areas influenced the air the aircraft sampled over the previous 10 hours. ",
          "Visualize backward particle trajectories for individual urban transects and learn how the STILT simulations were conducted."),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Predicted enhancement by source class, per urban transect"),
        radioButtons("st_inv", NULL, inline = TRUE, choices = c("EPA gridded GHGI" = "epa", "GRA2PES v2.0beta" = "v2")),
        plotOutput("p_st_bars", height = 440),
        tags$small(class = "text-muted", "Bars show HRRR-STILT footprints (10 h back, 500 particles from each of four receptors per transect) convolved with each inventory, by source class. The page omits transects without archived HRRR meteorology for the full 10 h (5 July L1, 12 July L1 and one transect on each 13 July flight).")),
      card(card_header("Observed vs inventory-predicted ethane:methane slope"), plotOutput("p_st_scatter", height = 440),
        uiOutput("st_stats"))),
    card(card_header("Transect table"), DTOutput("t_st")),
    card(card_header("Where the sampled air came from: the STILT particles, played backward in time"),
      layout_sidebar(sidebar = sidebar(width = 320,
          uiOutput("st_leg_ui"),
          sliderInput("st_hours", "Hours before the aircraft sampled the air", min = 0, max = 10, value = 0, step = 0.25, width = "100%",
                      animate = animationOptions(interval = 400, loop = FALSE)),
          checkboxInput("st_trail", "Draw the centroid trail of each receptor's particle cloud", TRUE),
          radioButtons("st_zoom", "Map extent", choices = c("Denver and the basin" = "region", "Wherever the particles went" = "auto"), selected = "auto"),
          tags$small(class = "text-muted",
            "Press the play button under the slider to run the 10 h backward. Each receptor (black cross) released 500 particles, and the map draws 25 of them per receptor. ",
            "Orange particles are in the lower half of the mixed layer at that moment and add to the surface footprint. Grey particles are above it. ",
            "The trail follows the mean position of all 500 particles. The air the aircraft sampled came from where the orange particles have been.")),
        plotOutput("p_st_particles", height = 600), uiOutput("st_movies"))),
    accordion(open = FALSE, id = "st_help",
      accordion_panel("How STILT was run (script 64 in the code repository)",
        tags$div(class = "small-note", style = "font-size:0.9rem; line-height:1.45",
          tags$ol(
            tags$li(strong("Receptors."), " The flights are the nine of Table 1 (those with an estimable urban ethane:methane slope), and the transects are the urban constant-altitude transects that enter each flight's fit (at least ten samples above the 20 ppb methane gate). ",
                    "Four gated samples per transect, at evenly spaced positions through the gated sequence (first, one third, two thirds, last), become receptors. Each receptor is released at the aircraft's own position and height above ground at that sample, with the release time rounded to the minute. ",
                    "The receptors therefore sit where the aircraft actually saw enhanced methane, spread along the enhanced part of the transect rather than at its geometric ends. A fixed four per transect gives every transect the same weight, whatever its length, and keeps the total near a hundred 500-particle runs. ",
                    "The script averages the four receptors' predicted enhancements and shares to the transect, and takes the HRRR transport direction as their speed-weighted vector mean. ",
                    "The result is 112 receptors on 28 of the 36 fitted transects, on seven flights. 5 July L1, 12 July L1 and one transect on each 13 July flight are left out, because the NOAA ARL archive has no HRRR files covering the full 10 h before their sampling."),
            tags$li(strong("Meteorology."), " The script downloads NOAA ARL's archive of HRRR analyses (3 km, hourly, in 6-h files) for each flight and cuts it to 37.5-42.5°N, 108.5-101.5°W with HYSPLIT's xtrct_grid."),
            tags$li(strong("Model."), " HYSPLIT in STILT mode (the static Linux build distributed with STILT v2) with the STILT v2 defaults: 500 particles per receptor followed 10 h backward at a 1-min time step, Hanna turbulence, the mixed-layer depth from a modified Richardson-number profile with a 150 m minimum, and the surface sensitivity (footprint, ppm per μmol m⁻² s⁻¹) accumulated while a particle is in the lower half of the mixed layer. ",
                    "One setting departs from the defaults: the random numbers start from a fixed seed, so a rerun reproduces every particle exactly. The script writes the CONTROL and SETUP.CFG files for every receptor."),
            tags$li(strong("Post-processing."), " The script applies STILT v2's near-field plume-dilution correction to the particle output and sums the footprints over the 10 h."),
            tags$li(strong("Convolution."), " The script multiplies the footprint of each particle step by the inventory flux of the cell it is in: the 0.1° EPA gridded GHGI (2020 Express Extension) by source class (basin-type oil and gas, distribution and post-meter, waste, livestock, other) and the GRA2PES v2.0beta July 2023 weekday methane (4-km cells on a 0.02° grid). ",
                    "Summing over particles and steps gives the inventory-predicted enhancement of each class at the receptor, the basin oil-and-gas share, and a predicted ethane:methane slope (0.102 for oil and gas, 0.110 for distribution and post-meter gas). The script then averages the receptors to the transect."),
            tags$li(strong("What is compared."), " The upper cards compare the observed transect slope with the predicted basin share and the predicted slope (Spearman), and the observed with the predicted enhancement as a transport check. The predicted enhancement has no background of its own, whereas the observed one is relative to the rolling background, so the observed-to-predicted ratios are not emission scalings.")),
          p("Outputs: stilt_exposure_receptors.csv, stilt_exposure_legs.csv and stilt_exposure_summary.csv (script 64), stilt_particles.csv.gz and stilt_centroids.csv for this animation (script 107), and figures/stilt_particles_*.gif (script 108). Paper: SI section S10 and Figure S17."))))),

  nav_spacer(),
  nav_item(a("Code and data", href = "https://github.com/pdez90/methane_AMMBEC", target = "_blank"))
)

## ---- server ----------------------------------------------------------------------
server <- function(input, output, session) {

  sensitivity_server(input, output, session,   # R/sensitivity.R
                     list(T1 = T1, LAG = LAG, ETH = ETH, QC = QC, BGM = BGM, BGS = BGS, BGA = BGA, FBE = FBE, BRK = BRK))

  ## endmember presets drive the slider
  observeEvent(input$beta_ref, {
    v <- REFS$value[REFS$key == input$beta_ref]
    updateSliderInput(session, "beta", value = v)
  }, ignoreInit = TRUE)

  flights_at <- reactive({
    b <- input$beta
    data.frame(flight = T1$flight, label = T1$label, legs = T1$urban_legs, slope = T1$ethane_slope_within, r = T1$ethane_r,
               ff = ff_pct(T1$ethane_slope_within, b),
               lo = scale_ci(T1$fossil_lo, b), hi = scale_ci(T1$fossil_hi, b), stringsAsFactors = FALSE)
  })
  output$vb_median <- renderText(sprintf("%.0f%%", median(flights_at()$ff)))
  output$vb_majority <- renderText({ f <- flights_at(); sprintf("%d of %d", sum(f$ff >= 50), nrow(f)) })
  output$vb_range <- renderText({ f <- flights_at(); sprintf("%.0f to %.0f%%", min(f$ff), max(f$ff)) })

  output$p_flights <- renderPlot({
    f <- flights_at(); f <- f[order(f$ff), ]; f$label <- factor(f$label, levels = f$label)
    ggplot(f, aes(label, ff)) +
      geom_hline(yintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_hline(yintercept = median(f$ff), colour = COL$accent, linewidth = 0.8) +
      geom_linerange(aes(ymin = lo, ymax = hi), colour = COL$ink2, linewidth = 0.6, na.rm = TRUE) +
      geom_point(aes(colour = ff), size = 4) + ff_colour_scale(limits = c(0, 100), guide = "none") +
      geom_text(aes(label = sprintf("%.0f", ff)), vjust = -1.1, size = 3.3, colour = COL$ink) +
      annotate("text", x = 0.6, y = median(f$ff), label = sprintf("median %.0f%%", median(f$ff)), hjust = 0, vjust = -0.5, colour = COL$accent, size = 3.5) +
      scale_y_continuous(limits = c(0, 105), expand = c(0, 0)) +
      labs(x = NULL, y = "fossil fraction (%)", subtitle = sprintf("β = %.4g. Lines: 95%% transect-block bootstrap intervals", input$beta)) +
      theme_app() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
  }, res = 96)

  output$p_sweep <- renderPlot({
    bg <- seq(0.03, 0.20, by = 0.001)
    med <- sapply(bg, function(b) median(ff_pct(T1$ethane_slope_within, b)))
    lo  <- sapply(bg, function(b) min(ff_pct(T1$ethane_slope_within, b))); hi <- sapply(bg, function(b) max(ff_pct(T1$ethane_slope_within, b)))
    d <- data.frame(bg, med, lo, hi); be <- if (!is.null(BRK)) BRK$beta_breakeven[1] else NA
    refs <- REFS[REFS$group == "regional reference", ]
    ggplot(d, aes(bg, med)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = COL$accent, alpha = 0.12) +
      geom_hline(yintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_line(colour = COL$accent, linewidth = 1) +
      geom_vline(xintercept = refs$value, colour = COL$ink2, linewidth = 0.3, linetype = "13") +
      geom_vline(xintercept = input$beta, colour = COL$fossil, linewidth = 0.9) +
      annotate("point", x = input$beta, y = median(ff_pct(T1$ethane_slope_within, input$beta)), colour = COL$fossil, size = 3.5) +
      annotate("text", x = be, y = 97, label = sprintf("break-even %.3f", be), hjust = -0.05, size = 3.2, colour = COL$ink2) +
      geom_vline(xintercept = be, colour = COL$ink2, linewidth = 0.4) +
      scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
      labs(x = "ethane endmember β (mol/mol)", y = "campaign median (%), band: flight range",
           subtitle = "dotted: reference values") + theme_app()
  }, res = 96)

  output$p_two <- renderPlot({
    bd <- as.numeric(input$bdist); bj <- as.numeric(input$bdjb); p <- seq(0, 1, 0.01)
    beff <- p * bd + (1 - p) * bj
    med <- sapply(beff, function(b) median(ff_pct(T1$ethane_slope_within, b)))
    nmaj <- sapply(beff, function(b) sum(ff_pct(T1$ethane_slope_within, b) >= 50))
    d <- data.frame(p, beff, med, nmaj); here <- d[which.min(abs(d$p - input$pdist)), ]
    ggplot(d, aes(p, med)) + geom_hline(yintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_vline(xintercept = 0.67, colour = COL$ink2, linewidth = 0.4) +
      geom_line(colour = COL$violet, linewidth = 1) +
      geom_point(data = here, colour = COL$fossil, size = 3.5) +
      annotate("label", x = here$p, y = here$med, label = sprintf("β_eff = %.3f\nmedian %.0f%%, %d flight(s) ≥ 50%%", here$beff, here$med, here$nmaj),
               hjust = if (here$p > 0.5) 1.1 else -0.1, vjust = -0.3, size = 3.2, fill = "white", label.size = 0) +
      scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
      labs(x = "share p of urban fossil methane that is distribution gas", y = "campaign median fossil fraction (%)") + theme_app()
  }, res = 96)

  output$p_split <- renderPlot({
    b <- input$beta
    sa <- merge(SA, T1[, c("flight", "ethane_slope_within")], by = "flight")
    ffb <- ff_pct(sa$ethane_slope_within, b) / 100
    # campaign-representative split: paired medians across the screen-passing flights (script 23)
    k_co <- if (identical(input$co_anchor, "nei")) PV$nei_over_gra2pes_co else 1          # NEI/GRA2PES CO over the seven counties (1.88)
    E <- sa$E_total_t_hr * k_co
    td <- data.frame(src = if (k_co == 1) "Top-down\n(CH4:CO x GRA2PES CO)" else "Top-down\n(CH4:CO x NEI-scaled CO)", cls = c("fossil", "biogenic"),
                     val = c(median(E * ffb), median(E * (1 - ffb))))
    inv <- rbind(
      data.frame(src = "EPA GHGI\n2020", cls = c("fossil", "biogenic", "other"), val = c(PV$epa_fossil, PV$epa_biogenic, PV$epa_combustion + PV$epa_other)),
      if (!is.null(G20S)) data.frame(src = "GRA2PES\nv2.0beta", cls = c("fossil", "biogenic", "other"),
                                     val = c(G20S$og_t_hr + G20S$postmeter_t_hr, G20S$waste_t_hr + G20S$ag_t_hr, G20S$other_t_hr)))
    d <- rbind(td, inv); d$cls <- factor(d$cls, c("other", "biogenic", "fossil")); d$src <- factor(d$src, unique(d$src))
    tot <- aggregate(val ~ src, d, sum); fos <- aggregate(val ~ src, d[d$cls == "fossil", ], sum); fb <- aggregate(val ~ src, d[d$cls != "other", ], sum)
    lab <- merge(merge(tot, fos, by = "src", suffixes = c("", "_f")), fb, by = "src", suffixes = c("", "_fb"))
    lab$txt <- sprintf("%.1f t/h\n%.0f%% fossil", lab$val, 100 * lab$val_f / lab$val_fb)
    rng <- range(E); lab$val[lab$src == td$src[1]] <- max(lab$val[lab$src == td$src[1]], rng[2])
    ggplot(d, aes(src, val, fill = cls)) + geom_col(width = 0.7, colour = "white", linewidth = 0.6) +
      annotate("errorbar", x = 1, ymin = rng[1], ymax = rng[2], width = 0.15, colour = COL$ink) +
      geom_text(data = lab, aes(src, val, label = txt), inherit.aes = FALSE, vjust = -0.3, size = 3.2, colour = COL$ink) +
      scale_fill_manual(NULL, values = c(fossil = COL$fossil, biogenic = COL$biogenic, other = COL$other),
                        labels = c(fossil = "fossil (gas system)", biogenic = "biogenic (waste, agriculture)", other = "combustion / other"), breaks = c("fossil", "biogenic", "other")) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.3))) + guides(fill = guide_legend(nrow = 3)) +
      labs(x = NULL, y = "urban CH4 emission (t/h)") + theme_app()
  }, res = 96)

  output$t_flights <- renderDT({
    f <- flights_at(); e <- EM[match(f$flight, EM$flight), ]
    out <- data.frame(Flight = f$label, `Urban transects` = f$legs, `Within-transect slope` = signif(f$slope, 3), r = round(f$r, 2),
                      `Fossil % at β` = round(f$ff), `95% interval` = ifelse(is.finite(f$lo), sprintf("%.0f-%.0f", f$lo, f$hi), "one qualifying transect"),
                      `CH4:CO x GRA2PES (t/h)` = e$CH4CO_GRA2PES_t_hr, `CH4:CO x NEI-scaled CO (t/h)` = if ("CH4CO_NEIbox_t_hr" %in% names(e)) e$CH4CO_NEIbox_t_hr else NA,
                      `CH4:CO2 x Vulcan (t/h)` = e$CH4CO2_Vulcan_t_hr, check.names = FALSE)
    datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 10), class = "compact stripe")
  })

  ## ---- data (ICARTT) ----------------------------------------------------------------
  ic_row <- reactive({ req(HAVE_IC); ICI[ICI$flight == input$ic_flight, ] })
  output$ic_file_info <- renderUI({
    r <- ic_row(); validate(need(nrow(r) == 1, "Run script 110 to add the ICARTT summaries."))
    tags$dl(class = "row small",
      tags$dt(class = "col-sm-4", "File"), tags$dd(class = "col-sm-8", tags$code(r$file)),
      tags$dt(class = "col-sm-4", "Records"), tags$dd(class = "col-sm-8", sprintf("%s at 1 s, %s to %s UTC", fmt(r$n_records), substr(r$start_utc, 12, 16), substr(r$end_utc, 12, 16))),
      tags$dt(class = "col-sm-4", "Variables"), tags$dd(class = "col-sm-8", sprintf("%d (header of %d lines)", r$n_variables, r$header_lines)),
      tags$dt(class = "col-sm-4", "Revision"), tags$dd(class = "col-sm-8", r$revision),
      tags$dt(class = "col-sm-4", "Calibration note"), tags$dd(class = "col-sm-8", r$other_comments),
      tags$dt(class = "col-sm-4", "Data interval"), tags$dd(class = "col-sm-8", r$data_info),
      tags$dt(class = "col-sm-4", "Stipulations"), tags$dd(class = "col-sm-8", r$stipulations),
      tags$dt(class = "col-sm-4", "PI"), tags$dd(class = "col-sm-8", r$pi))
  })
  output$t_ic_vars <- renderDT({
    req(HAVE_IC); v <- ICV[ICV$flight == input$ic_flight, c("variable", "units", "description", "uncertainty")]
    names(v) <- c("Variable", "Units", "Description", "Uncertainty (header)")
    datatable(v, rownames = FALSE, options = list(dom = "t", pageLength = 40), class = "compact stripe")
  })
  ic_excerpt <- reactive({ f <- file.path(DATA, "icartt_excerpt", paste0(input$ic_flight, ".csv")); validate(need(file.exists(f), "no excerpt for this flight")); read.csv(f, check.names = FALSE) })
  output$t_ic_excerpt <- renderDT({
    datatable(ic_excerpt(), rownames = FALSE, options = list(dom = "tp", pageLength = 15, scrollX = TRUE), class = "compact stripe nowrap")
  })
  output$ic_header <- renderText({ f <- file.path(DATA, "icartt_headers", paste0(input$ic_flight, ".txt")); if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "\n") else "no header exported" })
  output$p_ic_series <- renderPlot({
    req(HAVE_IC); d <- IC10[IC10$flight == input$ic_flight, ]; validate(need(nrow(d) > 0, "no 10-s series"))
    d$t <- as.POSIXct(d$time_utc, tz = "UTC")
    long <- rbind(data.frame(t = d$t, var = "CH4 (ppb)", v = d$CH4_ppb), data.frame(t = d$t, var = "C2H6 (ppb)", v = d$C2H6_ppb),
                  data.frame(t = d$t, var = "CO (ppb)", v = d$CO_ppb), data.frame(t = d$t, var = "height above ground (m)", v = d$ALTAGL))
    long$var <- factor(long$var, unique(long$var))
    ggplot(long, aes(t, v)) + geom_line(colour = COL$accent, linewidth = 0.4, na.rm = TRUE) +
      facet_wrap(~ var, ncol = 1, scales = "free_y", strip.position = "left") +
      scale_x_datetime(date_labels = "%H:%M") + labs(x = "UTC", y = NULL, subtitle = sprintf("%s: %s records at 10-s spacing", FLIGHT_LABEL(input$ic_flight), fmt(nrow(d)))) +
      theme_app(11) + theme(strip.placement = "outside", strip.text = element_text(size = 9))
  }, res = 96)
  output$dl_excerpt <- downloadHandler(filename = function() sprintf("AMMBEC_%s_first5min_inbox_1Hz.csv", input$ic_flight),
                                       content = function(file) write.csv(ic_excerpt(), file, row.names = FALSE))
  output$dl_10s <- downloadHandler(filename = function() sprintf("AMMBEC_%s_10s.csv", input$ic_flight),
                                   content = function(file) write.csv(IC10[IC10$flight == input$ic_flight, ], file, row.names = FALSE))
  output$dl_full_ui <- renderUI({
    f <- file.path(DATA, "icartt_full", paste0(input$ic_flight, ".csv.gz"))
    if (file.exists(f)) downloadButton("dl_full", "Whole file as CSV (1 Hz, gzipped)", class = "btn-sm") else
      tags$small(class = "text-muted", "Whole file: ", a(ic_row()$file, href = "https://csl.noaa.gov/groups/csl7/measurements/2024ammbec/TwinOtter/DataDownload/", target = "_blank"), " on the archive.")
  })
  output$dl_full <- downloadHandler(filename = function() sprintf("AMMBEC_%s_1Hz.csv.gz", input$ic_flight),
                                    content = function(file) file.copy(file.path(DATA, "icartt_full", paste0(input$ic_flight, ".csv.gz")), file))

  ## ---- mixing height ------------------------------------------------------------------
  output$p_blh_series <- renderPlot({
    req(HAVE_BLH); fl <- input$blh_flight; d <- IC10[IC10$flight == fl, ]; validate(need(nrow(d) > 0, "no 10-s series"))
    d$t <- as.POSIXct(d$time_utc, tz = "UTC"); day <- substr(fl, 1, 8)
    a <- if (!is.null(BLA)) BLA[BLA$flight == fl, ] else BLA[0, ]; if (nrow(a)) a$t <- as.POSIXct(a$time_utc, tz = "UTC")
    g <- if (!is.null(BLG)) BLG[BLG$day == day, ] else NULL; if (!is.null(g) && nrow(g)) { g$t <- as.POSIXct(g$time_utc, tz = "UTC"); g <- g[g$t >= min(d$t) - 3600 & g$t <= max(d$t) + 3600, ] }
    u <- US[US$flight == fl, ]; bands <- NULL
    if (nrow(u)) { u$t <- as.POSIXct(paste(substr(d$time_utc[1], 1, 10), u$time_utc), tz = "UTC")
      bands <- aggregate(t ~ leg_id, u, function(x) c(min(x), max(x))); bands <- data.frame(leg_id = bands$leg_id, t0 = as.POSIXct(bands$t[, 1], origin = "1970-01-01", tz = "UTC"), t1 = as.POSIXct(bands$t[, 2], origin = "1970-01-01", tz = "UTC")) }
    af <- ABF[ABF$flight == fl, ]
    p <- ggplot()
    if (!is.null(bands) && nrow(bands)) p <- p + geom_rect(data = bands, aes(xmin = t0, xmax = t1, ymin = -Inf, ymax = Inf), fill = COL$fossil, alpha = 0.12)
    p <- p + geom_line(data = d, aes(t, ALTAGL), colour = COL$other, linewidth = 0.5, na.rm = TRUE)
    if (nrow(a)) p <- p + geom_linerange(data = a, aes(t, ymin = blh_lo_m, ymax = blh_hi_m), colour = COL$accent, alpha = 0.25, na.rm = TRUE) +
      geom_point(data = a, aes(t, blh_agl_m, fill = in_box), shape = 21, size = 1.7, colour = COL$accent, na.rm = TRUE) +
      scale_fill_manual(NULL, values = c(`TRUE` = COL$accent, `FALSE` = "white"), labels = c(`TRUE` = "airborne lidar, inside the box", `FALSE` = "airborne lidar, outside"), breaks = c(TRUE, FALSE))
    if (!is.null(g) && nrow(g)) p <- p + geom_step(data = g, aes(t, blh_m), colour = COL$biogenic, linewidth = 0.8, na.rm = TRUE)
    if (nrow(af)) { if (is.finite(af$blh_airborne_inbox_m)) p <- p + geom_hline(yintercept = af$blh_airborne_inbox_m, colour = COL$accent, linetype = "22")
      if (is.finite(af$blh_ground_m)) p <- p + geom_hline(yintercept = af$blh_ground_m, colour = COL$biogenic, linetype = "22") }
    sub <- if (nrow(af)) sprintf("%s: airborne in-box median %s m (%d retrievals in the box), %s %s m", FLIGHT_LABEL(fl), if (is.finite(af$blh_airborne_inbox_m)) fmt(af$blh_airborne_inbox_m) else "none", af$n_airborne_inbox, af$ground_src, fmt(af$blh_ground_m)) else FLIGHT_LABEL(fl)
    p + scale_x_datetime(date_labels = "%H:%M") + labs(x = "UTC", y = "m above ground", subtitle = sub) + theme_app(12) + theme(legend.position = "bottom")
  }, res = 96)
  output$p_blh_transects <- renderPlot({
    req(!is.null(TVB)); v <- TVB[is.finite(TVB$blh_airborne_m) & TVB$n_gated > 0, ]; v$label <- FLIGHT_LABEL(v$flight)
    v$where <- ifelse(v$inside_bl, "inside the boundary layer", "above it"); v$sel <- v$flight == input$blh_flight
    ggplot(v, aes(blh_airborne_m, agl_m)) + geom_abline(slope = 1, intercept = 0, linetype = "22", colour = COL$ink2) +
      geom_point(aes(colour = where, size = n_gated, alpha = sel)) + scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.35), guide = "none") +
      scale_colour_manual(NULL, values = c(`inside the boundary layer` = COL$accent, `above it` = COL$fossil)) + scale_size_area("gated samples", max_size = 8) +
      labs(x = "airborne mixing height at the transect (m AGL)", y = "transect height (m AGL)",
           subtitle = sprintf("%d urban transects with a retrieval. %d%% of their gated samples lie inside the boundary layer (chosen flight in full color)", nrow(v), round(100 * sum(v$gated_inside_bl) / sum(v$gated_with_blh)))) +
      theme_app(12) + theme(legend.position = "bottom", legend.box = "vertical")
  }, res = 96)
  blh_qc <- reactive({
    req(HAVE_BLH); q <- QC[is.finite(QC$fossil_full), ]; k <- 0.102 / input$beta_blh
    data.frame(flight = q$flight, label = FLIGHT_LABEL(q$flight), full = pmin(100, q$fossil_full * k), qc_air = pmin(100, q$fossil_QC * k), qc_ground = pmin(100, q$fossil_QC_ground * k),
               src = q$blh_src, share_above = q$share_above_blh, n_full = q$n_full, n_qc = q$n_qc, n_qc_ground = q$n_qc_ground, blh_inbox = q$blh_inbox_m, blh_ground = q$blh_ground_m)
  })
  output$p_blh_qc <- renderPlot({
    q <- blh_qc(); q <- q[order(q$full), ]; q$label <- factor(q$label, levels = q$label)
    long <- rbind(data.frame(label = q$label, case = "all samples", v = q$full), data.frame(label = q$label, case = "filtered, airborne BLH", v = q$qc_air), data.frame(label = q$label, case = "filtered, ground BLH", v = q$qc_ground))
    long$case <- factor(long$case, unique(long$case)); med <- aggregate(v ~ case, long, median)
    ggplot(long, aes(label, v, colour = case, shape = case)) + geom_hline(yintercept = 50, linetype = "33", colour = COL$ink2) +
      geom_line(aes(group = label), colour = COL$grid, linewidth = 1) + geom_point(size = 3, na.rm = TRUE) +
      scale_colour_manual(NULL, values = c(COL$ink2, COL$accent, COL$biogenic)) + scale_shape_manual(NULL, values = c(16, 17, 15)) +
      labs(x = NULL, y = "fossil fraction (%)", subtitle = sprintf("medians: %s", paste(sprintf("%s %.0f%%", sub("filtered, ", "filtered/", med$case), med$v), collapse = ", "))) +
      theme_app(12) + theme(axis.text.x = element_text(angle = 30, hjust = 1), legend.position = "bottom")
  }, res = 96)
  output$t_blh <- renderDT({
    q <- blh_qc(); a <- ABF[match(q$flight, ABF$flight), ]
    out <- data.frame(Flight = q$label, `Airborne BLH in box (m)` = a$blh_airborne_inbox_m, `Retrievals in box` = a$n_airborne_inbox, `Ground lidar BLH (m)` = a$blh_ground_m,
                      `Used in the test` = q$src, `Urban samples above BLH` = sprintf("%.0f%%", 100 * q$share_above), `Samples (all / filtered)` = sprintf("%d / %d", q$n_full, q$n_qc),
                      `Fossil % (all)` = round(q$full), `Fossil % (filtered, airborne)` = round(q$qc_air), `Fossil % (filtered, ground)` = round(q$qc_ground), check.names = FALSE)
    datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 12), class = "compact stripe")
  })

  ## ---- background -----------------------------------------------------------------
  bg_paper_rows <- function() { if (is.null(BGG)) return(NULL)
    g <- BGG[BGG$window_samples == 300 & BGG$percentile == 5, ]; g[g$flight %in% FLIGHTS, c("flight", "slope", "n_gated", "n_legs")] }
  bg_rows <- reactive({
    validate(need(HAVE_BG, "Run scripts 85, 100, 104 and 86 to add the background sensitivity data."))
    k <- input$bg_kind
    r <- switch(k,
      rolling  = { g <- BGG[BGG$window_samples == as.numeric(input$bg_window) & BGG$percentile == as.numeric(input$bg_q), ]
                   data.frame(flight = g$flight, slope = g$slope, n_gated = g$n_gated, n_legs = g$n_legs) },
      constant = { g <- BGG[!is.finite(BGG$window_samples) & BGG$percentile == as.numeric(input$bg_q), ]
                   data.frame(flight = g$flight, slope = g$slope, n_gated = g$n_gated, n_legs = g$n_legs) },
      aloft    = { validate(need(!is.null(BGA), "background_aloft_sensitivity.csv is missing"))
                   data.frame(flight = BGA$flight, slope = BGA$slope_aloft, n_gated = BGA$n_gated_aloft, n_legs = BGA$n_legs_aloft) },
      aloft_p05 = { validate(need(!is.null(BGA) && "slope_aloft_p05" %in% names(BGA), "re-run script 100 for the 5th-percentile aloft slopes"))
                   data.frame(flight = BGA$flight, slope = BGA$slope_aloft_p05, n_gated = BGA$n_gated_aloft_p05, n_legs = NA) },
      track    = { validate(need(!is.null(BGM) && "slope_track" %in% names(BGM), "re-run script 85 for the along-track slopes"))
                   g <- BGM[BGM$flight %in% FLIGHTS, ]; data.frame(flight = g$flight, slope = g$slope_track, n_gated = g$n_gated_track, n_legs = NA) })
    r <- r[r$flight %in% FLIGHTS, ]; r <- r[match(FLIGHTS, r$flight), ]; r$flight <- FLIGHTS
    r$ff <- ff_pct(r$slope, input$beta_bg)
    p <- bg_paper_rows(); r$ff_paper <- ff_pct(p$slope[match(r$flight, p$flight)], input$beta_bg)
    r$n_gated_paper <- p$n_gated[match(r$flight, p$flight)]; r$label <- FLIGHT_LABEL(r$flight); r
  })
  output$bg_median <- renderText({ r <- bg_rows(); sprintf("%.0f%%", median(r$ff, na.rm = TRUE)) })
  output$bg_paper <- renderText({ r <- bg_rows(); sprintf("%.0f%%", median(r$ff_paper, na.rm = TRUE)) })
  output$bg_majority <- renderText({ r <- bg_rows(); sprintf("%d of %d", sum(r$ff >= 50, na.rm = TRUE), sum(is.finite(r$ff))) })
  output$bg_n <- renderText({ r <- bg_rows(); sprintf("%d of %d", sum(is.finite(r$ff)), nrow(r)) })

  output$p_bg_grid <- renderPlot({
    validate(need(HAVE_BG, ""))
    g <- BGG[BGG$flight %in% FLIGHTS, ]; g$ff <- ff_pct(g$slope, input$beta_bg)
    m <- aggregate(ff ~ window_samples + percentile, g, function(v) median(v, na.rm = TRUE), na.action = na.pass)
    m$w <- factor(ifelse(is.finite(m$window_samples), m$window_samples, "const"), levels = c(60, 120, 180, 300, 450, 600, 900, 1800, "const"))
    m$q <- factor(m$percentile, levels = c(1, 2, 5, 10, 25))
    sel <- if (input$bg_kind == "rolling") data.frame(w = factor(input$bg_window, levels = levels(m$w)), q = factor(input$bg_q, levels = levels(m$q)))
           else if (input$bg_kind == "constant") data.frame(w = factor("const", levels = levels(m$w)), q = factor(input$bg_q, levels = levels(m$q))) else NULL
    pp <- ggplot(m, aes(w, q, fill = ff)) + geom_tile(colour = "white") +
      geom_text(aes(label = round(ff)), size = 3.6, colour = COL$ink) +
      geom_tile(data = data.frame(w = factor(300, levels = levels(m$w)), q = factor(5, levels = levels(m$q))), aes(w, q), fill = NA, colour = COL$ink, linewidth = 1.1, inherit.aes = FALSE) +
      scale_fill_gradient(low = "#fff3e0", high = COL$fossil, limits = c(0, 50), oob = scales::squish, name = "median fossil %") +
      labs(x = "window (samples, const = whole flight)", y = "percentile (%)", subtitle = "black box: the paper's setting, blue box: the chosen one") + theme_app(12)
    if (!is.null(sel)) pp <- pp + geom_tile(data = sel, aes(w, q), fill = NA, colour = COL$accent, linewidth = 1.1, inherit.aes = FALSE)
    pp
  }, res = 96)

  output$p_bg_flights <- renderPlot({
    r <- bg_rows(); r <- r[order(r$ff_paper), ]; r$label <- factor(r$label, levels = r$label)
    ggplot(r) + geom_hline(yintercept = 50, linetype = "33", colour = COL$ink2) +
      geom_segment(aes(x = label, xend = label, y = ff_paper, yend = ff), colour = COL$ink2, linewidth = 0.6,
                   arrow = arrow(length = unit(0.12, "cm"), type = "closed")) +
      geom_point(aes(label, ff_paper), colour = COL$ink2, size = 2.6) +
      geom_point(aes(label, ff), colour = COL$accent, size = 3) +
      geom_text(aes(label, pmax(ff, ff_paper, na.rm = TRUE), label = ifelse(is.finite(ff), sprintf("n %d", n_gated), "no fit")), vjust = -0.8, size = 2.9, colour = COL$ink2) +
      scale_y_continuous(limits = c(0, 105)) +
      labs(x = NULL, y = "fossil fraction (%)", subtitle = "grey: paper's background, blue: chosen, n = samples above the 20 ppb gate") + theme_app(12) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
  }, res = 96)

  output$p_bg_series <- renderPlot({
    validate(need(HAVE_BG, ""))
    fl <- input$bg_flight; u <- US[US$flight == fl, ]; u$i <- seq_len(nrow(u))
    k <- input$bg_kind
    bg <- switch(k,
      rolling  = rolling_baseline(u$ch4_ppb, as.numeric(input$bg_window), as.numeric(input$bg_q) / 100),
      constant = rolling_baseline(u$ch4_ppb, Inf, as.numeric(input$bg_q) / 100),
      aloft    = rep(BGA$bg_ch4_aloft[BGA$flight == fl], nrow(u)),
      aloft_p05 = rep(if ("bg_ch4_aloft_p05" %in% names(BGA)) BGA$bg_ch4_aloft_p05[BGA$flight == fl] else NA, nrow(u)),
      track    = if ("bg_ch4_track" %in% names(u)) u$bg_ch4_track else rep(NA_real_, nrow(u)))
    if (!length(bg) || all(!is.finite(bg))) bg <- rep(NA_real_, nrow(u))
    u$bg <- bg; u$gated_now <- is.finite(bg) & (u$ch4_ppb - bg) > 20
    cuts <- u$i[c(FALSE, diff(u$leg_id) != 0)] - 0.5
    pp <- ggplot(u, aes(i, ch4_ppb)) + geom_vline(xintercept = cuts, colour = COL$grid, linewidth = 0.5) +
      geom_line(colour = COL$other, linewidth = 0.4) +
      geom_point(data = u[u$gated_now, ], colour = COL$fossil, size = 0.9, alpha = 0.7) +
      geom_line(aes(y = bg), colour = COL$accent, linewidth = 0.9, na.rm = TRUE) +
      labs(x = "sample along the joined urban transects", y = "CH4 (ppb)",
           subtitle = sprintf("%s: %d samples above the gate with this background (paper: %d)", FLIGHT_LABEL(fl), sum(u$gated_now, na.rm = TRUE), sum(u$gated, na.rm = TRUE))) + theme_app(12)
    if (k == "track" && all(!is.finite(bg))) pp <- pp + annotate("text", x = Inf, y = Inf, hjust = 1.05, vjust = 1.5, label = "re-run script 86 for the along-track background", colour = COL$ink2)
    pp
  }, res = 96)

  output$t_bg <- renderDT({
    r <- bg_rows()
    out <- data.frame(Flight = r$label, `Within-transect slope` = signif(r$slope, 3), `Fossil % at β` = round(r$ff),
                      `Fossil %, paper's background` = round(r$ff_paper), `Gated samples` = r$n_gated, `Gated samples, paper` = r$n_gated_paper,
                      `Transects with gated samples` = r$n_legs, check.names = FALSE)
    datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 12), class = "compact stripe")
  })

  ## ---- aircraft -------------------------------------------------------------------
  output$p_map <- renderPlot({
    fl <- input$flight; tr <- TR[TR$flight == fl, ]; lg <- LEGS[LEGS$flight == fl, ]
    us <- US[US$flight == fl, ]; bs <- if (input$show_basin) BSM[BSM$flight == fl, ] else US[0, ]
    g <- ggplot() + basemap_layer("region") + geo_layers()
    if (input$show_track) g <- g + geom_path(data = tr, aes(lon, lat), colour = "#8a8985", linewidth = 0.5)
    tag <- function(d, r) { d$region <- rep(r, nrow(d)); d }   # works for zero-row frames (flights with no urban transect)
    pts <- rbind(tag(us, "urban"), tag(bs, "basin"))
    if (nrow(pts)) g <- g + geom_point(data = pts[order(pts$dch4_ppb), ], aes(lon, lat, colour = pmin(dch4_ppb, 150)), size = 1.1) +
      scale_colour_gradient("ΔCH4 (ppb, transect samples)", low = "#dbe9f8", high = "#0b3d7a", limits = c(0, 150))
    if (nrow(lg)) g <- g + geom_text(data = lg[lg$region %in% c("urban", if (input$show_basin) "basin"), ], aes(lon, lat, label = leg_id),
                                     size = 3, fontface = "bold", colour = COL$ink)
    xl <- range(c(tr$lon, BOX$lon_w, BOX$lon_e), na.rm = TRUE) + c(-0.05, 0.05); yl <- range(c(tr$lat, BOX$lat_s, BOX$lat_n), na.rm = TRUE) + c(-0.03, 0.03)
    g + coord_denver(xl, yl) + labs(x = NULL, y = NULL, subtitle = sprintf("%s: %d urban and %d basin transect segments (numbers: ids)", FLIGHT_LABEL(fl), sum(lg$region == "urban"), sum(lg$region == "basin")), caption = basemap_credit("region")) +
      theme_app() + theme(panel.grid = element_blank(), axis.text = element_text(size = 9))
  }, res = 96)

  output$p_scatter <- renderPlot({
    fl <- input$flight; us <- US[US$flight == fl & US$gated, ]
    validate(need(nrow(us) >= 10, "This flight has fewer than ten gated urban samples (no urban fit in the paper)."))
    pl <- PL[PL$flight == fl, ]; b <- input$beta_air
    us$leg <- factor(us$leg_id); n_leg <- table(us$leg); keep <- names(n_leg)[n_leg >= 10]
    us <- us[us$leg %in% keep, ]
    lab <- data.frame(leg = factor(pl$leg_id, levels = levels(us$leg)),
                      txt = sprintf("slope %.3f, r %.2f\n%.0f%% at β", pl$leg_slope, pl$leg_r, ff_pct(pl$leg_slope, b)))
    lab <- lab[!is.na(lab$leg) & lab$leg %in% keep, ]
    sl <- T1$ethane_slope_within[T1$flight == fl]
    ggplot(us, aes(dch4_ppb, dc2h6_ppb)) +
      geom_point(colour = COL$accent, alpha = 0.55, size = 1.3) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = COL$ink, linewidth = 0.7) +
      geom_abline(slope = b, intercept = 0, colour = COL$fossil, linetype = "22", linewidth = 0.5) +
      geom_text(data = lab, aes(x = -Inf, y = Inf, label = txt), hjust = -0.05, vjust = 1.2, size = 2.9, colour = COL$ink2) +
      facet_wrap(~ leg, labeller = labeller(leg = function(x) paste("transect", x))) +
      labs(x = "ΔCH4 (ppb)", y = "ΔC2H6 (ppb)",
           subtitle = sprintf("black: OLS per transect, dashed: pure fossil at β = %.4g, flight York slope %s", b, if (length(sl)) sprintf("%.4f", sl) else "n/a")) +
      theme_app(12)
  }, res = 96)

  output$t_legs <- renderDT({
    lg <- LEGS[LEGS$flight == input$flight & LEGS$region %in% c("urban", "basin"), ]
    out <- data.frame(Transect = lg$leg_id, Region = lg$region, Samples = lg$n, `Length (km)` = lg$length_km, `AGL (m)` = lg$agl_m,
                      `Track (°)` = lg$track_deg, `Mean ΔCH4 (ppb)` = lg$ch4_enh_mean_ppb, `Gated samples` = lg$n_gated,
                      `Transect slope` = lg$leg_slope, r = lg$leg_r, `Fossil % at β` = round(ff_pct(lg$leg_slope, input$beta_air)), check.names = FALSE)
    datatable(out[order(out$Region != "urban", out$Transect), ], rownames = FALSE, options = list(dom = "tp", pageLength = 12), class = "compact stripe")
  })

  ## ---- ground ---------------------------------------------------------------------
  output$p_arc_map <- renderPlot({
    a <- ARC[is.finite(ARC$lat) & ARC$lat > 39.3 & ARC$lat < 40.8, ]
    a$class <- factor(a$class, c("fossil-type", "ethane-free", "unclassified"))
    ggplot() + basemap_layer("region") + geo_layers() + geom_hline(yintercept = BASIN_LAT, linetype = "22", colour = COL$ink2, linewidth = 0.4) +
      geom_point(data = a[order(a$class, decreasing = TRUE), ], aes(lon, lat, colour = class, size = ch4_enh_max_ppb), alpha = 0.8) +
      scale_colour_manual("plume class", values = c(`fossil-type` = COL$fossil, `ethane-free` = COL$biogenic, unclassified = COL$other),
                          labels = c("ethane-bearing (fossil-type)", "ethane-free", "unclassified")) +
      scale_size_area(max_size = 7, guide = "none") + coord_denver(c(-105.35, -104.3), c(39.45, 40.75)) +
      guides(colour = guide_legend(nrow = 3, override.aes = list(size = 4))) +
      labs(x = NULL, y = NULL, subtitle = "symbol size: peak ΔCH4, dashed: 40.05°N", caption = basemap_credit("region")) + theme_app() + theme(panel.grid = element_blank())
  }, res = 96)
  output$p_arc_hist <- renderPlot({
    a <- ARC[ARC$class == "fossil-type" & ARC$region %in% c("urban", "basin"), ]
    a$region <- factor(a$region, c("basin", "urban"), c("basin (DJB)", "urban (inside the box)"))
    med <- aggregate(slope ~ region, a, median)
    ggplot(a, aes(slope)) + geom_histogram(binwidth = 0.01, boundary = 0, fill = COL$fossil, colour = "white") +
      geom_vline(data = med, aes(xintercept = slope), colour = COL$ink, linewidth = 0.7) +
      geom_text(data = med, aes(x = slope, y = Inf, label = sprintf("median %.3f", slope)), hjust = -0.1, vjust = 1.5, size = 3.3) +
      geom_vline(xintercept = 0.0813, linetype = "22", colour = COL$ink2) +
      facet_wrap(~ region, ncol = 1, scales = "free_y") +
      labs(x = "plume ΔC2H6 / ΔCH4 (mol/mol)", y = "plumes", subtitle = "dashed: 0.0813 production-area ambient ratio") + theme_app()
  }, res = 96)
  output$arc_instruments <- renderUI({
    v <- function(k) if (!is.null(ARCS) && k %in% ARCS$quantity) ARCS$value[ARCS$quantity == k] else NA
    an <- v("ch4_analyzer"); lags <- v("g2401_lag_s_by_day")
    if (is.na(an)) return(NULL)
    if (an == "g2401") HTML(sprintf(paste0("Methane comes from the Picarro G2401-m (the best CH4 precision of the car's three CH4 analyzers) and ethane from the Aeris MIRA Ultra, as in the paper (SI section S2.2). ",
      "The two instruments sample through separate lines, so each day's G2401 methane is shifted onto the Aeris time base by the lag that maximizes the correlation of their 61-s high-passed methane (%s). The Aeris methane identifies the calibration cycles, which are removed."),
      paste(vapply(strsplit(strsplit(lags, " ")[[1]], ":"), function(p) { d <- as.Date(p[1], "%Y%m%d")
        sprintf("%d %s: %s s", as.integer(format(d, "%d")), month.abb[as.integer(format(d, "%m"))], p[2]) }, ""), collapse = ", ")))
    else HTML("Methane and ethane both come from the Aeris MIRA Ultra (scripts run with METHANE_ARC_CH4=aeris). The paper uses the Picarro G2401-m methane.")
  })
  output$t_arc <- renderDT({
    r <- if (!is.null(ARCA)) ARCA else ARCR; validate(need(!is.null(r), "no data")); r$date <- as.Date(as.character(r$date), "%Y%m%d")
    r$region <- ifelse(r$region == "urban", "inside the box", r$region)
    out <- if (!is.null(ARCA)) data.frame(Date = r$date, Region = r$region, `Samples (gated)` = r$n, `Ambient slope (mol/mol)` = r$slope, r = r$r,
                                          `Median ΔCH4 (ppb)` = r$ch4_enh_median_ppb,
                                          `In flight window` = ifelse(r$date >= as.Date("2024-06-28") & r$date <= as.Date("2024-07-13"), "yes", "no"), check.names = FALSE)
           else data.frame(Date = r$date, Region = r$region, `Samples (gated)` = r$n, Plumes = r$n_plumes, `Plumes fitted` = r$n_plumes_fit,
                           `Pooled plume slope` = r$slope, `95% CI` = ifelse(is.finite(r$lo), sprintf("%s to %s", r$lo, r$hi), ""), check.names = FALSE)
    datatable(out, rownames = FALSE, options = list(dom = "tp", pageLength = 12), class = "compact stripe")
  })
  output$p_cd_map <- renderPlot({
    h <- CDH[CDH$site == input$site, ]; validate(need(nrow(h) > 0, "no data"))
    h <- h[order(h$enh_p95_ppmv), ]
    ctr <- c(median(h$lon), median(h$lat)); h <- h[abs(h$lon - ctr[1]) < 0.06 & abs(h$lat - ctr[2]) < 0.05, ]
    ggplot(h, aes(lon, lat, colour = pmin(enh_p95_ppmv, 1))) + basemap_layer(paste0("site_", input$site)) + geom_point(alpha = 0.8, size = 1.6) +
      scale_colour_gradient("95th-pct ΔCH4 (ppmv, ≤1)", low = "#dbe9f8", high = "#0b3d7a") +
      geom_point(data = FACL, aes(lon, lat), shape = 3, size = 3, stroke = 1.1, colour = COL$ink, inherit.aes = FALSE) +
      geom_text(data = FACL, aes(lon, lat, label = short), size = 3, colour = COL$ink, hjust = -0.15, vjust = -0.4, fontface = "bold", inherit.aes = FALSE) +
      coord_quickmap(xlim = range(h$lon) + c(-0.005, 0.005), ylim = range(h$lat) + c(-0.004, 0.004)) +
      labs(x = NULL, y = NULL, subtitle = sprintf("%s survey samples in %s bins, + = facility", fmt(sum(h$n)), fmt(nrow(h))), caption = basemap_credit(paste0("site_", input$site))) +
      theme_app() + theme(panel.grid = element_blank(), legend.key.width = unit(1.6, "cm"))
  }, res = 96)
  output$p_cd_trend <- renderPlot({
    t <- CDT[CDT$site == input$site, ]; t$date <- as.Date(t$date); f <- CDF[CDF$site == input$site, ]
    ggplot(t, aes(date, enh_p95)) + geom_point(colour = COL$accent, size = 2) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = COL$ink, fill = COL$grid, linewidth = 0.7) +
      labs(x = NULL, y = "95th-percentile ΔCH4 per survey (ppmv)",
           subtitle = if (nrow(f)) sprintf("%d surveys over %d days\ntrend %+.3f ppmv/yr, p = %.2f", f$n_surveys, f$span_days, f$slope_ppmv_per_yr, f$p_value) else NULL) + theme_app()
  }, res = 96)

  ## ---- inventories ----------------------------------------------------------------
  inv_cells <- reactive({
    switch(input$inv,
      epa = if (!is.null(EPA)) data.frame(lon = EPA$lon, lat = EPA$lat, w = 0.1, h = 0.1, ff = EPA$fossil_frac, tot = EPA$fossil_t_hr + EPA$biogenic_t_hr,
                                          area_km2 = 111.32 * 0.1 * 111.32 * 0.1 * cos(EPA$lat * pi / 180)),
      g20 = if (!is.null(G20)) data.frame(lon = G20$lon, lat = G20$lat, w = 0.047, h = 0.036, ff = G20$fossil_frac, tot = G20$ch4_total_t_hr, area_km2 = 16))
  })
  air_cells <- reactive({
    a <- FSG[is.finite(FSG$slope), ]
    sl <- ifelse(is.finite(a$slope_york) & a$estimator == "york", a$slope_york, a$slope)   # unrounded York slope where available
    a$ff <- round(pmin(1, pmax(0, sl / input$beta_inv)), 2); a })   # 2 decimals, as the pipeline's fossil_frac
  output$p_inv_map <- renderPlot({
    ic <- inv_cells(); validate(need(!is.null(ic), "This inventory's cells are not in the exported data.")); a <- air_cells()
    g <- ggplot()
    if (input$inv_metric == "ff") g <- g + geom_tile(data = ic, aes(lon, lat, width = w, height = h, fill = ff), colour = "white", linewidth = 0.3) + ff_scale("inventory fossil fraction")
    else if (input$inv_metric == "tot") g <- g + geom_tile(data = ic, aes(lon, lat, width = w, height = h, fill = pmax(tot, 1e-4)), colour = "white", linewidth = 0.3) +
      scale_fill_gradient("CH4 (t/h per cell, log)", low = "#eef3fa", high = "#0b3d7a", trans = "log10")
    else g <- g + geom_tile(data = ic, aes(lon, lat, width = w, height = h, fill = pmax(1000 * tot / area_km2, 0.1)), colour = "white", linewidth = 0.3) +
      scale_fill_gradient("CH4 (kg/h per km², log)", low = "#eef3fa", high = "#0b3d7a", trans = "log10", limits = c(0.1, 1000), oob = scales::squish)
    g + geo_layers() +
      geom_point(data = a, aes(lon, lat), shape = 21, size = 5.2, fill = "white", colour = "white") +
      geom_point(data = a, aes(lon, lat, colour = ff), size = 4) +
      ff_colour_scale("aircraft cell at β") +
      coord_denver(c(-105.3, -104.45), c(39.42, 40.0)) +
      labs(x = NULL, y = NULL, subtitle = sprintf("dots: %d aircraft cells with a local slope, at β = %.4g", nrow(a), input$beta_inv)) +
      theme_app() + theme(panel.grid = element_blank(), legend.box = "vertical", legend.key.width = unit(1.2, "cm"),
                          legend.key.height = unit(0.35, "cm"), legend.spacing.y = unit(0, "cm"))
  }, res = 96)
  matched <- reactive({
    a <- air_cells(); s <- SMC[match(paste(a$lon, a$lat), paste(SMC$lon, SMC$lat)), ]
    inv <- switch(input$inv, epa = s$epa_ff, g20 = s$gra_v20beta_ff)
    d <- data.frame(air = a$ff, inv = inv); d[is.finite(d$air) & is.finite(d$inv), ]
  })
  output$p_inv_scatter <- renderPlot({
    d <- matched(); validate(need(nrow(d) >= 4, "no matched cells"))
    ggplot(d, aes(air, inv)) + geom_abline(linetype = "22", colour = COL$ink2) +
      geom_hline(yintercept = 0.5, colour = COL$grid) + geom_vline(xintercept = 0.5, colour = COL$grid) +
      geom_point(colour = COL$accent, size = 2.6, alpha = 0.8) + coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
      labs(x = sprintf("aircraft cell at β = %.4g", input$beta_inv), y = "inventory cell at the same place") + theme_app()
  }, res = 96)
  output$inv_stats <- renderUI({
    d <- matched(); if (nrow(d) < 4) return(NULL)
    cls <- function(x) ifelse(x < 1/3, "biogenic", ifelse(x > 2/3, "fossil", "mixed"))
    ct <- suppressWarnings(cor.test(d$air, d$inv, method = "spearman"))
    tags$small(class = "text-muted", sprintf("%d cells. Aircraft median %.3f, inventory median %.2f. Spearman ρ = %.2f (p = %.2f). Class agreement %.0f%%. The inventory is more fossil in %d of %d cells.",
      nrow(d), median(d$air), median(d$inv), ct$estimate, ct$p.value, 100 * mean(cls(d$air) == cls(d$inv)), sum(d$inv > d$air), nrow(d)))
  })
  output$t_inv <- renderDT({
    rows <- list(data.frame(Inventory = "EPA gridded GHGI 2020", `Total CH4 (t/h)` = PV$epa_total, `Fossil (t/h)` = PV$epa_fossil, `Biogenic (t/h)` = PV$epa_biogenic,
                            `Fossil fraction` = round(PV$epa_fossil / (PV$epa_fossil + PV$epa_biogenic), 2), check.names = FALSE))
    for (gs in list(G20S)) if (!is.null(gs)) rows[[length(rows) + 1]] <- data.frame(
      Inventory = paste("GRA2PES", gs$inventory_version, "(Jul 2023 weekday)"), `Total CH4 (t/h)` = round(gs$ch4_total_t_hr, 2),
      `Fossil (t/h)` = round(gs$og_t_hr + gs$postmeter_t_hr, 2), `Biogenic (t/h)` = round(gs$waste_t_hr + gs$ag_t_hr, 2),
      `Fossil fraction` = round(gs$fossil_frac_box, 2), check.names = FALSE)
    datatable(do.call(rbind, rows), rownames = FALSE, options = list(dom = "t"), class = "compact stripe")
  })

  ## ---- STILT ----------------------------------------------------------------------
  output$p_st_bars <- renderPlot({
    s <- ST; validate(need(!is.null(s) && nrow(s) > 0, "no STILT results"))
    s$leg <- paste(FLIGHT_LABEL(s$flight), "transect", s$leg_id)
    if (input$st_inv == "v2") {
      validate(need("v2_total" %in% names(s), "GRA2PES v2.0beta convolution not in the exported data"))
      ks <- c(v2_og = "oil & gas", v2_postmeter = "post-meter", v2_waste = "waste", v2_ag = "agriculture", v2_other = "other")
    } else ks <- c(og_basin = "basin oil & gas", ng_dist = "gas distribution + post-meter", waste = "waste", livestock = "livestock", other = "other")
    long <- do.call(rbind, lapply(names(ks), function(k) data.frame(leg = s$leg, cls = ks[[k]], val = s[[k]], slope = s$slope)))
    long$cls <- factor(long$cls, rev(unname(ks)))
    long$leg <- factor(long$leg, levels = s$leg[order(s$slope)])
    pal <- setNames(c(COL$fossil, "#eda100", COL$biogenic, "#1baf7a", COL$other), unname(ks))
    ggplot(long, aes(leg, val, fill = cls)) + geom_col(width = 0.75, colour = "white", linewidth = 0.4) + coord_flip() +
      scale_fill_manual(NULL, values = pal, breaks = unname(ks)) + guides(fill = guide_legend(nrow = 2)) +
      labs(x = NULL, y = "inventory-predicted ΔCH4 at the transect (ppb)", subtitle = "transects ordered by their observed ethane:methane slope (low at the bottom)") + theme_app(11)
  }, res = 96)
  output$p_st_scatter <- renderPlot({
    s <- ST; validate(need(!is.null(s) && nrow(s) > 0, "no STILT results"))
    d <- data.frame(obs = s$slope, pred = s$slope_pred, inv = "EPA gridded GHGI", high = s$high_leg)
    if ("slope_pred_v2" %in% names(s)) d <- rbind(d, data.frame(obs = s$slope, pred = s$slope_pred_v2, inv = "GRA2PES v2.0beta", high = s$high_leg))
    lim <- c(-0.05, 0.15)                     # as in Figure S17d: weakly correlated transects lie far off scale
    d$off <- d$obs < lim[1] | d$obs > lim[2]; d$obs <- pmin(pmax(d$obs, lim[1]), lim[2])
    ggplot(d, aes(pred, obs, colour = inv, shape = high)) + geom_abline(linetype = "22", colour = COL$ink2) +
      geom_hline(yintercept = median(s$slope, na.rm = TRUE), linetype = "13", colour = COL$ink2) +
      geom_point(size = 3, alpha = 0.85) + coord_equal(xlim = lim, ylim = lim, expand = TRUE) +
      labs(subtitle = sprintf("dotted: observed median, %d off-scale slopes at the edge", sum(d$off[d$inv == "EPA gridded GHGI"]))) +
      scale_colour_manual(NULL, values = c(`EPA gridded GHGI` = COL$fossil, `GRA2PES v2.0beta` = "#eda100")) +
      scale_shape_manual("transect above 1 km AGL", values = c(`FALSE` = 16, `TRUE` = 17), labels = c("no", "yes")) +
      labs(x = "inventory-predicted ΔC2H6/ΔCH4 (STILT)", y = "observed transect ΔC2H6/ΔCH4 (mol/mol)") + theme_app()
  }, res = 96)
  output$st_stats <- renderUI({
    if (is.null(STS)) return(NULL)
    tags$small(class = "text-muted", tags$ul(lapply(seq_len(nrow(STS)), function(i) tags$li(sprintf("%s: ρ = %.2f, p = %.2f, n = %d", sub("legs <", "transects <", sub("script-53 cone", "wind-cone", STS$test[i])), STS$rho[i], STS$p[i], STS$n[i])))))
  })
  output$st_leg_ui <- renderUI({
    if (!HAVE_STP) return(tags$small("Run scripts 64, 107 and 86 to add the particle data."))
    selectInput("st_leg", "Transect", choices = ST_CHOICES, selected = ST_CHOICES[which.max(ST_LEGS$dC_djb_core / ST_LEGS$total)], width = "100%")   # default: largest share from the basin north of 40.05°N
  })
  output$st_movies <- renderUI({
    f <- list.files("www", pattern = "^stilt_particles_.*\\.(gif|mp4)$")
    if (!length(f)) return(NULL)
    lab <- sub("^stilt_particles_(\\d{8})_R0_?(L\\d)?_leg(\\d+)\\.(gif|mp4)$", "\\1 \\2 transect \\3 (\\4)", f)
    lab <- sub("^(\\d{4})(\\d{2})(\\d{2}) ", "\\3 Jul ", lab)
    tags$small(class = "text-muted", "Download the same animation as a movie (script 108): ",
               lapply(seq_along(f), function(i) tagList(a(lab[i], href = f[i], target = "_blank"), if (i < length(f)) " · ")))
  })
  st_sel <- reactive({ req(HAVE_STP, input$st_leg); k <- strsplit(input$st_leg, "|", fixed = TRUE)[[1]]; list(flight = k[1], leg = as.integer(k[2])) })
  output$p_st_particles <- renderPlot({
    s <- st_sel(); mb <- if (input$st_hours <= 0) 1 else round(input$st_hours * 60 / 15) * 15
    pp <- STP[STP$flight == s$flight & STP$leg_id == s$leg, ]; cc <- STC[STC$flight == s$flight & STC$leg_id == s$leg, ]
    rr <- STR[STR$flight == s$flight & STR$leg_id == s$leg, ]
    validate(need(nrow(pp) > 0, "no particles for this transect"))
    now <- pp[pp$min_back == mb, ]; trail <- cc[cc$min_back <= mb, ]
    if (input$st_zoom == "auto") { xl <- quantile(pp$lon, c(0.02, 0.98)) + c(-0.1, 0.1); yl <- quantile(pp$lat, c(0.02, 0.98)) + c(-0.08, 0.08)
      xl <- c(min(xl[1], -105.35), max(xl[2], -104.3)); yl <- c(min(yl[1], 39.45), max(yl[2], 40.75)) } else { xl <- c(-105.35, -104.3); yl <- c(39.45, 40.75) }
    t_air <- rr$run_time[1] - mb * 60
    g <- ggplot() + basemap_layer("region") + geo_layers(facilities = FALSE) +
      geom_hline(yintercept = BASIN_LAT, linetype = "22", colour = COL$ink2, linewidth = 0.4)
    if (input$st_trail && mb > 1) g <- g + geom_path(data = trail[order(trail$rec, trail$min_back), ], aes(lon, lat, group = rec), colour = COL$ink2, linewidth = 0.5, alpha = 0.8)
    rlab <- data.frame(lon = mean(rr$long), lat = mean(rr$lati), txt = sprintf("receptors: %d aircraft samples\non transect %d, %s UTC", nrow(rr), s$leg, format(rr$run_time[1], "%H:%M")))
    g <- g + geom_point(data = now[order(now$in_foot), ], aes(lon, lat, colour = in_foot), size = 1.6, alpha = 0.75) +
      geom_point(data = rr, aes(long, lati), shape = 3, size = 3.5, stroke = 1.2, colour = COL$ink) +
      geom_label(data = rlab, aes(lon, lat, label = txt), nudge_x = 0.04 * diff(xl), nudge_y = -0.05 * diff(yl), hjust = 0, size = 3.1,
                 colour = COL$ink, fill = "white", alpha = 0.85, label.size = 0.2, lineheight = 0.9) +
      scale_colour_manual(NULL, values = c(`TRUE` = COL$fossil, `FALSE` = COL$other), breaks = c(TRUE, FALSE),
                          labels = c("in the lower half of the mixed layer (adds to the footprint)", "above it"), drop = FALSE) +
      coord_denver(xl, yl) + guides(colour = guide_legend(override.aes = list(size = 3))) +
      labs(x = NULL, y = NULL, caption = basemap_credit("region"),
           subtitle = sprintf("%s, transect %d: %.2g h back (%s UTC), %d%% of the drawn particles in the footprint layer",
                              FLIGHT_LABEL(s$flight), s$leg, mb / 60, format(t_air, "%d %b %H:%M"), round(100 * mean(now$in_foot)))) +
      theme_app() + theme(panel.grid = element_blank())
    g
  }, res = 96)

  output$t_st <- renderDT({
    s <- ST
    out <- data.frame(Flight = FLIGHT_LABEL(s$flight), Transect = s$leg_id, `AGL (m)` = s$agl_m, `Observed slope` = s$slope, r = s$r,
                      `Observed ΔCH4 (ppb)` = s$dch4_mean_ppb, `Predicted ΔCH4, EPA (ppb)` = round(s$total, 1),
                      `Predicted ΔCH4, v2.0beta (ppb)` = if ("v2_total" %in% names(s)) round(s$v2_total, 1) else NA,
                      `Basin O&G share (EPA)` = round(s$f_og_stilt, 2), `Predicted slope, EPA` = s$slope_pred,
                      `Predicted slope, v2.0beta` = if ("slope_pred_v2" %in% names(s)) s$slope_pred_v2 else NA,
                      `HRRR vs aircraft wind (°)` = s$wd_diff_deg, check.names = FALSE)
    datatable(out, rownames = FALSE, options = list(dom = "tp", pageLength = 25), class = "compact stripe")
  })
}

shinyApp(ui, server)
