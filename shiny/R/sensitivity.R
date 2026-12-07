# sensitivity.R -- the "Sensitivity" page of the explorer.
# One chart puts every sensitivity test of the paper on the same axis, and a set of panels explains
# each test: what is changed, why it could matter, and what it did to the campaign median.
# The drawings marked "illustration" are simulated to show an idea and are not flight data.
# Every number of the paper shown here is computed from the pipeline outputs in data/ when the app
# starts (nothing is typed in), with the same definitions as the manuscript (sections 3.3.3 to 3.3.5,
# SI S3 to S5). Sourced automatically by Shiny from the app's R/ folder, after helpers.R. Shiny loads
# that folder before app.R and in another environment, so the tables app.R reads are passed in as the list D.

SENS_BETA <- 0.102
sens_fmt <- function(lo, hi = lo) if (sprintf("%.0f", lo) == sprintf("%.0f", hi)) sprintf("%.0f%%", lo) else sprintf("%.0f to %.0f%%", lo, hi)

## ---- the paper's numbers, from data/ ----------------------------------------------------
# Returns one row per test: the range of the campaign-median fossil fraction (%) over the settings
# of that test. `base` is the paper's estimate on the same flights where the test covers fewer flights.
sens_rows <- function(D) {
  core <- D$T1$flight; slope <- D$T1$ethane_slope_within
  med <- function(b, s = slope) stats::median(ff_pct(s, b))
  out <- list()
  add <- function(key, label, lo, hi = lo, base = NA_real_, note = "")
    out[[length(out) + 1]] <<- data.frame(key, label, lo, hi, base, note, stringsAsFactors = FALSE)
  add("paper", "Primary analysis", round(med(SENS_BETA)), note = sprintf("%d flights", length(core)))
  add("beta", "Endmember: regional reference\nvalues, 0.081 to 0.110", round(med(0.110)), round(med(0.0813)))
  if (!is.null(D$LAG)) add("lag", "Ethane record shifted\n-5 to +5 s", min(D$LAG$median_fossil_pct), max(D$LAG$median_fossil_pct))
  if (!is.null(D$ETH)) { g <- sens_gate(D); add("gate", "Methane threshold\n5 to 50 ppb", min(g$all), max(g$all), note = "flights with a fit at each threshold") }
  if (!is.null(D$QC)) add("qc", "Boundary-layer, height and\ndaytime filters", stats::median(D$QC$fossil_QC[match(core, D$QC$flight)], na.rm = TRUE))
  if (!is.null(D$BGM)) add("track", "Background along the\ncontinuous flight record", stats::median(D$BGM$fossil_pct_track[match(core, D$BGM$flight)], na.rm = TRUE))
  if (!is.null(D$BGS)) add("grid", sprintf("Background window and\npercentile, %d settings", nrow(D$BGS)), min(D$BGS$median_fossil_pct), max(D$BGS$median_fossil_pct))
  if (!is.null(D$BGA)) {
    a <- D$BGA[match(core, D$BGA$flight), ]; ok <- is.finite(a$fossil_pct_aloft)
    add("aloft", "Background from air above\nthe boundary layer", stats::median(a$fossil_pct_aloft[ok]), stats::median(a$fossil_pct_aloft_p05[ok]),
        base = round(med(SENS_BETA, slope[ok])), note = sprintf("%d flights", sum(ok)))
  }
  if (!is.null(D$FBE)) {
    f <- D$FBE[match(core, D$FBE$flight), ]; k <- c("p01flight", "p05urban", "aloft")
    m <- function(prefix) sapply(k, function(x) stats::median(f[[paste0(prefix, x)]], na.rm = TRUE))
    p <- m("fossil_pooled_"); r <- m("fossil_ratio_")
    add("pooled", "One intercept per flight,\nthree fixed backgrounds", min(p), max(p))
    add("ratio", "Summed ethane over summed\nmethane, three fixed backgrounds", min(r), max(r))
  }
  do.call(rbind, out)
}
# campaign median against the methane threshold: over every flight with a fit at that threshold, and over
# the fixed panel of flights that have a fit at every threshold from 5 to 50 ppb
sens_gate <- function(D) {
  u <- D$ETH[D$ETH$region == "urban" & is.finite(D$ETH$fossil_pct) & D$ETH$gate_ppb >= 5 & D$ETH$gate_ppb <= 50, ]
  gates <- sort(unique(u$gate_ppb)); n_by <- table(u$flight); panel <- names(n_by)[n_by == length(gates)]
  data.frame(gate = gates,
             all = as.numeric(tapply(u$fossil_pct, u$gate_ppb, stats::median)[as.character(gates)]),
             n = as.numeric(table(u$gate_ppb)[as.character(gates)]),
             panel = as.numeric(tapply(u$fossil_pct[u$flight %in% panel], u$gate_ppb[u$flight %in% panel], stats::median)[as.character(gates)]),
             n_panel = length(panel))
}
sens_basin <- function(D) {
  f <- D$FBE[match(D$T1$flight, D$FBE$flight), ]
  range(sapply(c("p01flight", "p05urban", "aloft"), function(x) stats::median(f[[paste0("fossil_ratio_basin_", x)]], na.rm = TRUE)))
}

## ---- illustrations (simulated) ----------------------------------------------------------------
# A methane record along a pass: slowly varying clean air, a broad enhancement and three narrow plumes.
sens_series <- function() {
  set.seed(7); t <- 0:899
  clean <- 1960 + 6 * sin(t / 260)
  broad <- 45 * exp(-((t - 450) / 170)^2)
  narrow <- 60 * exp(-((t - 300) / 9)^2) + 90 * exp(-((t - 520) / 7)^2) + 40 * exp(-((t - 640) / 12)^2)
  data.frame(t = t, x = clean + broad + narrow + stats::rnorm(length(t), 0, 1.5), clean = clean, broad = broad)
}
# Two transects with the same ethane:methane slope inside each pass; the second also carries an
# enhancement shared by the whole pass (dx ppb of methane with ethane:methane ratio `shared`).
sens_transects <- function(dx, shared) {
  set.seed(3); n <- 70; within <- 0.02
  x1 <- stats::runif(n, 25, 125); x2 <- stats::runif(n, 25, 125)
  rbind(data.frame(transect = "Transect 1", ch4 = x1, c2h6 = within * x1 + stats::rnorm(n, 0, 0.22)),
        data.frame(transect = "Transect 2", ch4 = x2 + dx, c2h6 = within * x2 + shared * dx + stats::rnorm(n, 0, 0.22)))
}

## ---- UI ---------------------------------------------------------------------------------------
sens_note <- function(...) tags$div(class = "small-note", style = "font-size:0.92rem; line-height:1.5", ...)
sens_tag <- function(text) tags$span(style = "font-size:0.75rem; color:#52514e; border:1px solid #d7d6d1; border-radius:4px; padding:1px 6px; margin-left:6px", text)

sensitivity_panel <- function() nav_panel("Sensitivity analysis",
  div(class = "tab-intro", p("How sensitive is the estimated fossil methane fraction to the analytical choices? This page examines alternative background definitions, ",
        "sample-selection criteria, the alignment of the two analyzers, regression methods and assumptions about the ethane content of fossil gas. ",
        "Across the settings summarized here, the campaign-median fossil fraction stays below 50%. Each panel below explains one choice, and the other pages let you repeat the analyses flight by flight.")),
  card(card_header("How analytical choices affect the fossil fraction"),
    plotOutput("p_sens_all", height = 470),
    uiOutput("sens_all_note")),
  card(card_header("What does the fossil fraction represent?"),
    tags$table(class = "table table-sm", style = "font-size:0.92rem",
      tags$thead(tags$tr(tags$th("Quantity"), tags$th("Interpretation"), tags$th("Estimation approach"))),
      tags$tbody(
        tags$tr(tags$td("Fossil fraction of the methane that varies within transects"),
                tags$td("The source mixture behind spatial changes in methane during each urban pass"),
                tags$td("Regression with a separate intercept for each transect (the primary estimator)")),
        tags$tr(tags$td("Fossil fraction of the total methane enhancement"),
                tags$td("The source mixture of all methane above a reference background, including methane carried into the city"),
                tags$td("Ratio of summed ethane to summed methane enhancements above a fixed background")),
        tags$tr(tags$td("Fossil fraction of urban emissions"),
                tags$td("The source mixture of the methane emitted within the analysis box"),
                tags$td("Requires separating local emissions from regional transport. Neither estimator isolates this quantity directly.")))),
    uiOutput("sens_three")),
  accordion(open = "Defining background concentrations", id = "sens_acc", multiple = TRUE,
    accordion_panel("Defining background concentrations",
      layout_columns(col_widths = c(7, 5),
        div(layout_columns(col_widths = c(6, 6),
              selectInput("sens_win", "Window (samples, one per second)", choices = c("60" = 60, "120" = 120, "300 (primary analysis)" = 300, "600" = 600, "1800" = 1800, "whole record (constant)" = Inf), selected = 300),
              selectInput("sens_q", "Percentile taken as background", choices = c("1st" = 1, "5th (primary analysis)" = 5, "10th" = 10, "25th" = 25), selected = 5)),
            plotOutput("p_sens_bg", height = 330), sens_tag("illustration, not flight data")),
        div(sens_note(
          p("Methane is everywhere in the atmosphere, so the aircraft measures a large baseline plus whatever nearby sources add. The analysis needs the added part, the ",
            strong("enhancement"), ", so it subtracts a ", strong("background"), ": the rolling 5th percentile of the methane within 300 samples (about 5 minutes, or 20 km of flight)."),
          p("A short window follows the signal closely and can remove part of a broad enhancement. A long window, or one constant value, tends to keep a broad enhancement but may use air that no longer represents where the aircraft is. How much is removed depends on the extent of the plume and on how the background varies. ",
            "Change the window and percentile to see how much of the broad enhancement in the drawing is treated as background."),
          uiOutput("sens_bg_text")),
          uiOutput("sens_bg_paper")))),
    accordion_panel("Using air above the boundary layer as a reference",
      layout_columns(col_widths = c(7, 5),
        div(plotOutput("p_sens_aloft", height = 250)),
        sens_note(
          p("If a rolling background removes part of a broad enhancement, and that part is richer in fossil methane than the narrow plumes, the fossil fraction would come out too low. ",
            "To test this the paper uses one background per flight, taken from the air the aircraft sampled above the boundary layer, which is generally less directly influenced by recent surface emissions."),
          uiOutput("sens_aloft_text")))),
    accordion_panel("Selecting methane enhancements for analysis",
      layout_columns(col_widths = c(7, 5),
        div(plotOutput("p_sens_gate", height = 320)),
        sens_note(
          p("Only samples with a methane enhancement above 20 ppb enter the fit, so that the slope reflects plumes and not small fluctuations near the background. ",
            "The threshold is about twenty times the instrument precision."),
          uiOutput("sens_gate_text")))),
    accordion_panel("Aligning methane and ethane measurements",
      layout_columns(col_widths = c(7, 5),
        div(plotOutput("p_sens_lag", height = 300)),
        sens_note(
          p("Methane and ethane come from two analyzers on separate sample lines. The fit pairs them second by second, so an offset between the records can weaken or distort their measured relationship. ",
            "The paper shifts the ethane record 1 s later, the offset found by cross-correlation, before every other step."),
          uiOutput("sens_lag_text")))),
    accordion_panel("Sensitivity to sampling conditions",
      sens_note(
        p("The paper keeps urban transects at all altitudes. A stricter selection, used in an earlier airborne study of Los Angeles, keeps only samples inside the boundary layer, more than 200 m above ground and between 10:00 and 17:00 local time."),
        uiOutput("sens_qc_text"))),
    accordion_panel("Ethane content of fossil gas",
      layout_columns(col_widths = c(7, 5),
        div(plotOutput("p_sens_beta", height = 280)),
        sens_note(
          p("The fossil fraction is the fitted ethane-to-methane slope divided by the ratio in fossil gas, the endmember β. Biogenic methane from landfills, wastewater and livestock carries essentially no ethane. ",
            "A smaller β turns the same slope into a larger fossil fraction. It rescales every flight by the same factor, within the limits of 0 and 100%."),
          uiOutput("sens_beta_text")))),
    accordion_panel("Accounting for differences between transects",
      layout_columns(col_widths = c(7, 5),
        div(layout_columns(col_widths = c(6, 6),
              sliderInput("sens_dx", "Methane shared by all of transect 2 (ppb)", 0, 150, 90, 10, width = "100%"),
              sliderInput("sens_shared", "Ethane:methane ratio of that shared methane", 0, 0.10, 0.08, 0.01, width = "100%")),
            plotOutput("p_sens_int", height = 330), sens_tag("illustration, not flight data")),
        sens_note(
          p("Individual transects encounter different air masses. To account for this, the paper estimates one ethane-to-methane slope per flight while allowing each transect its own intercept. ",
            "This isolates the relationship between methane and ethane within each transect."),
          p("Methane and ethane enhancements that are nearly uniform along a transect are absorbed into its intercept. The paper therefore compares the primary estimator with two alternatives that keep more of the variation between transects: ",
            "a single intercept per flight, and the ratio of summed enhancements."),
          uiOutput("sens_int_text"),
          plotOutput("p_sens_three", height = 190),
          p("The higher estimates include methane transported into Denver from the surrounding region and do not necessarily represent Denver's own emissions.")))),
    accordion_panel("Distinguishing urban emissions from regional transport",
      layout_columns(col_widths = c(7, 5),
        div(plotOutput("p_sens_est", height = 380)),
        sens_note(
          p("The aircraft sampled inside the city, not downwind of it. To see what the intercepts absorb, the paper refits each flight with one fixed background ",
            "(the 1st percentile of the flight record, the 5th percentile of the urban-transect samples, or the median of the air above the boundary layer) and two estimators that keep the shared methane."),
          uiOutput("sens_est_text"))))))

## ---- server -----------------------------------------------------------------------------------
sensitivity_server <- function(input, output, session, D) {
  rows <- sens_rows(D)
  val <- function(key) rows[rows$key == key, ]
  have_key <- function(key) key %in% rows$key

  output$p_sens_all <- renderPlot({
    d <- rows; d$y <- factor(d$label, levels = rev(d$label)); d$txt <- mapply(sens_fmt, d$lo, d$hi)
    d$txt <- ifelse(nzchar(d$note), paste0(d$txt, "  (", d$note, ")"), d$txt)
    d$kind <- ifelse(d$key == "paper", "paper", ifelse(d$key %in% c("pooled", "ratio"), "other", "same"))
    ggplot(d, aes(y = y)) +
      annotate("rect", xmin = 50, xmax = 100, ymin = -Inf, ymax = Inf, fill = COL$fossil, alpha = 0.06) +
      geom_vline(xintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_vline(xintercept = d$lo[d$key == "paper"], colour = COL$biogenic, linewidth = 0.4) +
      geom_segment(aes(x = lo, xend = hi, yend = y, colour = kind), linewidth = 6, lineend = "round") +
      geom_point(aes(x = base), shape = 21, size = 3.2, stroke = 1, fill = "white", colour = COL$ink2, na.rm = TRUE) +
      geom_text(aes(x = hi + 2.5, label = txt), hjust = 0, size = 3.9, colour = COL$ink) +
      annotate("text", x = 10, y = Inf, label = "non-fossil majority", vjust = 1.4, size = 3.5, colour = COL$biogenic) +
      annotate("text", x = 75, y = Inf, label = "fossil majority", vjust = 1.4, size = 3.5, colour = COL$fossil) +
      scale_colour_manual(values = c(paper = COL$biogenic, same = COL$accent, other = COL$mixed), guide = "none") +
      scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
      scale_y_discrete(expand = expansion(add = c(0.6, 1.1))) +
      labs(x = "campaign-median fossil fraction", y = NULL) + theme_app(13) +
      theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = COL$ink, size = 11, lineheight = 0.95), plot.margin = margin(6, 22, 6, 6))
  }, res = 96)

  output$sens_all_note <- renderUI({
    be <- if (!is.null(D$BRK)) D$BRK$beta_breakeven[1] else NA
    sens_note("Each bar spans the campaign medians obtained over the settings of one analysis. The bars are ranges over analytical choices, not confidence intervals. ",
              "The open circle marks the primary estimate on the same flights where an analysis covers fewer than nine. ",
              "Across these settings, which cover the regional reference endmembers, the median stays below 50%. ",
              if (is.finite(be)) sprintf("It would exceed 50%% only for an endmember below %.3f mol/mol, as in the ethane-poor gas delivered to East Coast cities (see ", be), if (is.finite(be)) em("Ethane content of fossil gas"), if (is.finite(be)) "). ",
              "The two orange bars are different estimators, explained under ", em("Accounting for differences between transects"), ".")
  })
  output$p_sens_three <- renderPlot({
    validate(need(have_key("ratio"), "not available"))
    lv <- c("Transect-specific intercepts\n(primary)", "Single intercept per flight", "Ratio of summed enhancements")
    d <- data.frame(est = factor(lv, levels = rev(lv)), lo = c(val("paper")$lo, val("pooled")$lo, val("ratio")$lo), hi = c(val("paper")$hi, val("pooled")$hi, val("ratio")$hi))
    d$txt <- mapply(sens_fmt, d$lo, d$hi)
    ggplot(d, aes(y = est)) + geom_vline(xintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_segment(aes(x = lo, xend = hi, yend = est), linewidth = 6, lineend = "round", colour = c(COL$biogenic, COL$mixed, COL$mixed)) +
      geom_text(aes(x = hi + 6, label = txt), hjust = 0, size = 3.8) +
      scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100), labels = c("0% fossil", "50%", "100% fossil"), expand = c(0, 0)) +
      labs(x = NULL, y = NULL, subtitle = "Campaign-median fossil fraction by estimator") + theme_app(12) +
      theme(panel.grid.major.y = element_blank(), plot.margin = margin(4, 30, 4, 4), axis.text.y = element_text(colour = COL$ink))
  }, res = 96)

  output$sens_three <- renderUI({
    if (!have_key("ratio")) return(NULL)
    sens_note(sprintf("In this campaign the first quantity has a median of %s and the second %s. The same summed ratio over the gas-field transects of these flights gives %s, close to the value over the city, which is why the second quantity describes the regional air more than Denver's own sources.",
                      sens_fmt(val("paper")$lo), sens_fmt(val("ratio")$lo, val("ratio")$hi), do.call(sens_fmt, as.list(sens_basin(D)))))
  })

  ## background illustration
  bg_sim <- reactive({
    d <- sens_series(); w <- as.numeric(input$sens_win); q <- as.numeric(input$sens_q) / 100
    d$bg <- rolling_baseline(d$x, window = w, q = q); d$enh <- d$x - d$bg; d
  })
  output$p_sens_bg <- renderPlot({
    d <- bg_sim(); mid <- which(d$t == 450)
    ggplot(d, aes(t)) +
      geom_ribbon(aes(ymin = bg, ymax = pmax(x, bg)), fill = COL$accent, alpha = 0.18) +
      geom_line(aes(y = x, colour = "measured methane"), linewidth = 0.5) +
      geom_line(aes(y = clean, colour = "clean air (unknown to the analysis)"), linetype = "13", linewidth = 0.7) +
      geom_line(aes(y = bg, colour = "estimated background"), linewidth = 1) +
      annotate("segment", x = 450, xend = 450, y = d$clean[mid], yend = d$clean[mid] + d$broad[mid], colour = COL$ink2, arrow = grid::arrow(ends = "both", length = grid::unit(0.08, "in"))) +
      annotate("label", x = 462, y = d$clean[mid] + 11, label = "broad\nenhancement", hjust = 0, size = 3.1, colour = COL$ink2, lineheight = 0.9, fill = "white", label.size = 0) +
      scale_colour_manual(NULL, values = c("measured methane" = COL$ink, "estimated background" = COL$accent, "clean air (unknown to the analysis)" = COL$biogenic)) +
      labs(x = "time along a pass (s)", y = "methane (ppb)") + theme_app()
  }, res = 96)
  output$sens_bg_text <- renderUI({
    d <- bg_sim(); mid <- which(d$t == 450); removed <- d$bg[mid] - d$clean[mid]
    p(strong(sprintf("In the drawing, this setting treats %.0f of the %.0f ppb broad enhancement as background", max(0, removed), d$broad[mid])),
      sprintf(" and leaves %d samples more than 20 ppb above the background.", sum(d$enh > 20)))
  })
  output$sens_bg_paper <- renderUI({
    if (!have_key("grid")) return(NULL)
    tagList(tags$hr(),
      sens_note(p(strong("In the paper. "), sprintf("Across %d combinations of window (60 to 1,800 samples, and one constant value per flight) and percentile (1st to 25th), the campaign median is %s. ",
                                                   nrow(D$BGS), sens_fmt(val("grid")$lo, val("grid")$hi)),
                  if (have_key("track")) sprintf("Running the primary window along the whole flight record, instead of the urban transects joined end to end, gives %s. ", sens_fmt(val("track")$lo)),
                  "Because each transect has its own intercept, a background that only raises or lowers a whole transect cannot change the slope. The background matters through which samples pass the 20 ppb threshold and through structure longer than the window. ",
                  "The ", strong("Background"), " page reruns every one of these settings for each flight.")))
  })

  ## aloft
  output$p_sens_aloft <- renderPlot({
    validate(need(have_key("aloft"), "not available"))
    a <- val("aloft")
    d <- data.frame(what = factor(c("Primary rolling background", "Median of the air above\nthe boundary layer", "5th percentile of the air\nabove the boundary layer"),
                                  levels = rev(c("Primary rolling background", "Median of the air above\nthe boundary layer", "5th percentile of the air\nabove the boundary layer"))),
                    v = c(a$base, a$lo, a$hi))
    ggplot(d, aes(v, what)) + geom_col(fill = COL$accent, width = 0.6) + geom_vline(xintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_text(aes(label = sprintf("%.0f%%", v)), hjust = -0.25, size = 4) +
      scale_x_continuous(limits = c(0, 100), labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
      labs(x = sprintf("median fossil fraction, the same %s", a$note), y = NULL) + theme_app() + theme(panel.grid.major.y = element_blank(), plot.margin = margin(6, 22, 6, 6))
  }, res = 96)
  output$sens_aloft_text <- renderUI({
    if (!have_key("aloft")) return(NULL)
    a <- val("aloft"); b <- D$BGA[match(D$T1$flight, D$BGA$flight), ]; ok <- is.finite(b$fossil_pct_aloft)
    p(strong("In the paper. "), sprintf("On the %s that have such air, the median fossil fraction rises from %s with the primary background to %s with the median of the air aloft and %s with its 5th percentile. ",
                                        a$note, sens_fmt(a$base), sens_fmt(a$lo), sens_fmt(a$hi)),
      sprintf("The highest single flight is %.0f%%. ", max(c(b$fossil_pct_aloft[ok], b$fossil_pct_aloft_p05[ok]))),
      "The air aloft is a different air mass, and a constant background taken from it counts methane carried into the boundary layer from the gas field as urban enhancement, so the paper treats the two backgrounds as bracketing the answer.")
  })

  ## threshold
  output$p_sens_gate <- renderPlot({
    validate(need(!is.null(D$ETH), "not available")); g <- sens_gate(D); panel_lab <- sprintf("the same %d flights at every threshold", g$n_panel[1])
    ggplot(g, aes(gate)) + geom_hline(yintercept = 50, linetype = "22", colour = COL$ink2) + geom_vline(xintercept = 20, colour = COL$biogenic, linewidth = 0.5) +
      geom_line(aes(y = all, colour = "every flight with a fit at that threshold"), linewidth = 0.9) + geom_point(aes(y = all, colour = "every flight with a fit at that threshold", size = n)) +
      geom_line(aes(y = panel, colour = panel_lab), linewidth = 0.9) +
      geom_point(aes(y = panel, colour = panel_lab), size = 2.2) +
      scale_colour_manual(NULL, values = stats::setNames(c(COL$other, COL$violet), c("every flight with a fit at that threshold", panel_lab))) +
      scale_size_continuous("flights", range = c(1.5, 5)) + guides(colour = guide_legend(nrow = 2), size = guide_legend(nrow = 1)) +
      scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) + labs(x = "methane threshold (ppb); green line: the adopted 20 ppb", y = "campaign median (%)") + theme_app()
  }, res = 96)
  output$sens_gate_text <- renderUI({
    if (is.null(D$ETH)) return(NULL); g <- sens_gate(D)
    p(strong("In the paper. "), sprintf("From 5 to 50 ppb the median over the flights that still have a fit is %s, and over the %d flights that have a fit at every threshold it is %s. ",
                                        sens_fmt(min(g$all), max(g$all)), g$n_panel[1], sens_fmt(min(g$panel), max(g$panel))),
      sprintf("Raising the threshold leaves fewer samples, so the number of flights with a fit falls from %d at 5 ppb to %d at 50 ppb, and part of the change in the first line comes from which flights remain.", g$n[1], g$n[nrow(g)]))
  })

  ## timing
  output$p_sens_lag <- renderPlot({
    validate(need(!is.null(D$LAG), "not available"))
    ggplot(D$LAG, aes(lag_s)) + geom_ribbon(aes(ymin = min_fossil_pct, ymax = max_fossil_pct), fill = COL$accent, alpha = 0.12) +
      geom_hline(yintercept = 50, linetype = "22", colour = COL$ink2) + geom_vline(xintercept = -1, colour = COL$biogenic, linewidth = 0.5) +
      geom_line(aes(y = median_fossil_pct), colour = COL$accent, linewidth = 1) + geom_point(aes(y = median_fossil_pct), colour = COL$accent, size = 2.2) +
      scale_x_continuous(breaks = D$LAG$lag_s) + scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
      labs(x = "shift applied to the ethane record (s); green line: the adopted shift", y = "fossil fraction (%)",
           subtitle = "line: campaign median; band: range across flights; negative shifts read ethane earlier") + theme_app()
  }, res = 96)
  output$sens_lag_text <- renderUI({
    if (is.null(D$LAG)) return(NULL)
    at <- function(l) D$LAG$median_fossil_pct[D$LAG$lag_s == l]
    p(strong("In the paper. "), sprintf("With the 1 s shift the median is %s, and with no shift %s. Over shifts of -5 to +5 s it stays between %.0f and %.0f%%, and no flight reaches 50%% at any shift (the highest flight value is %.0f%%).",
                                        sens_fmt(at(-1)), sens_fmt(at(0)), min(D$LAG$median_fossil_pct), max(D$LAG$median_fossil_pct), max(D$LAG$max_fossil_pct)),
      sprintf(" The median is highest for shifts within 1 s of zero (%.0f to %.0f%%) and falls away on either side, consistent with misalignment weakening the measured relationship.",
              min(D$LAG$median_fossil_pct[abs(D$LAG$lag_s) <= 1]), max(D$LAG$median_fossil_pct[abs(D$LAG$lag_s) <= 1])))
  })

  ## sample selection
  output$sens_qc_text <- renderUI({
    if (is.null(D$QC)) return(NULL)
    q <- D$QC[match(D$T1$flight, D$QC$flight), ]; big <- which(abs(q$fossil_QC - q$fossil_full) > 1)
    p(strong("In the paper. "), sprintf("With these filters the campaign median is %s, against %s without them. ", sens_fmt(stats::median(q$fossil_QC, na.rm = TRUE)), sens_fmt(val("paper")$lo)),
      sprintf("%d of the %d flights change by more than 1 percentage point: %s. ", length(big), nrow(q),
              paste(sprintf("%s (%.0f to %.0f%%)", FLIGHT_LABEL(q$flight[big]), q$fossil_full[big], q$fossil_QC[big]), collapse = " and ")),
      "The ", strong("Boundary layer"), " page shows each transect against the boundary layer.")
  })

  ## endmember
  output$p_sens_beta <- renderPlot({
    b <- c(0.061, 0.0813, SENS_BETA, 0.110)
    d <- data.frame(lab = factor(c("0.061\nassumed ethane-poor\nbasin gas", "0.0813\nproduction-area\nratio, 2024", "0.102\nadopted", "0.110\ngas delivered\nto Denver, 2024"),
                                 levels = c("0.061\nassumed ethane-poor\nbasin gas", "0.0813\nproduction-area\nratio, 2024", "0.102\nadopted", "0.110\ngas delivered\nto Denver, 2024")),
                    v = sapply(b, function(x) stats::median(ff_pct(D$T1$ethane_slope_within, x))), ref = c("assumed", "ref", "paper", "ref"))
    ggplot(d, aes(lab, v, fill = ref)) + geom_col(width = 0.6) + geom_hline(yintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_text(aes(label = sprintf("%.0f%%", v)), vjust = -0.5, size = 4) +
      scale_fill_manual(values = c(assumed = COL$other, ref = COL$accent, paper = COL$biogenic), guide = "none") +
      scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) + labs(x = "ethane endmember β (mol/mol)", y = "campaign median (%)") + theme_app() +
      theme(panel.grid.major.x = element_blank())
  }, res = 96)
  output$sens_beta_text <- renderUI({
    be <- if (!is.null(D$BRK)) D$BRK$beta_breakeven[1] else NA
    p(strong("In the paper. "), sprintf("Across the regional reference values, from the production-area ratio measured in 2024 (0.0813) to the gas delivered to Denver (0.110), the median is %s. ",
                                        sens_fmt(val("beta")$lo, val("beta")$hi)),
      sprintf("It would reach 50%% only for an endmember below %.3f, leaner than every regional reference value. ", be),
      "These reference values do not rule out a leaner mixture, so the paper shows 0.061 as an assumed ethane-poor scenario. The ", strong("Fossil endmember"), " page lets you set β and see every flight.")
  })

  ## intercepts illustration
  int_sim <- reactive(sens_transects(input$sens_dx, input$sens_shared))
  int_fit <- reactive({
    d <- int_sim()
    list(within = unname(stats::coef(stats::lm(c2h6 ~ ch4 + transect, d))["ch4"]),
         pooled = unname(stats::coef(stats::lm(c2h6 ~ ch4, d))["ch4"]), ratio = sum(d$c2h6) / sum(d$ch4), d = d)
  })
  output$p_sens_int <- renderPlot({
    f <- int_fit(); d <- f$d; ic <- stats::coef(stats::lm(c2h6 ~ ch4, d))
    w <- do.call(rbind, lapply(split(d, d$transect), function(s) { a <- mean(s$c2h6) - f$within * mean(s$ch4)
      data.frame(transect = s$transect[1], x = range(s$ch4), y = a + f$within * range(s$ch4)) }))
    ggplot(d, aes(ch4, c2h6)) + geom_point(aes(colour = transect), alpha = 0.55, size = 1.6) +
      geom_abline(intercept = ic[1], slope = ic[2], colour = COL$fossil, linewidth = 0.9, linetype = "22") +
      geom_line(data = w, aes(x, y, group = transect), colour = COL$ink, linewidth = 1) +
      scale_colour_manual(NULL, values = c("Transect 1" = SERIES[1], "Transect 2" = SERIES[3])) +
      coord_cartesian(xlim = c(0, 290), ylim = c(0, 18)) +
      labs(x = "methane enhancement (ppb)", y = "ethane enhancement (ppb)",
           subtitle = "black: one intercept per transect (primary); dashed red: one intercept for the flight") + theme_app()
  }, res = 96)
  output$sens_int_text <- renderUI({
    f <- int_fit(); pc <- function(s) sprintf("%.0f%%", ff_pct(s, SENS_BETA))
    tagList(
      p(strong("In the drawing"), sprintf(" (β = %.3f): one intercept per transect gives a slope of %.3f, or %s fossil. One intercept for the whole flight gives %.3f, or %s. The ratio of summed enhancements gives %.3f, or %s.",
                                         SENS_BETA, f$within, pc(f$within), f$pooled, pc(f$pooled), f$ratio, pc(f$ratio))),
      p("Set the shared methane to zero and the three agree. Give it an ethane content and they separate, although nothing inside either pass has changed. ",
        "None of the three is wrong. They answer different questions, listed in the table at the top of this page."))
  })

  ## estimators with one fixed background (real)
  output$p_sens_est <- renderPlot({
    validate(need(!is.null(D$FBE), "not available"))
    f <- D$FBE[match(D$T1$flight, D$FBE$flight), ]; k <- c("p01flight", "p05urban", "aloft")
    rng <- function(prefix, name) { m <- as.matrix(f[, paste0(prefix, k)]); data.frame(flight = D$T1$label, est = name, lo = apply(m, 1, min, na.rm = TRUE), hi = apply(m, 1, max, na.rm = TRUE)) }
    lv <- c("one intercept per transect (the paper)", "one intercept per flight, fixed background", "summed ethane over summed methane, over the city", "the same summed ratio over the gas field")
    d <- rbind(data.frame(flight = D$T1$label, est = lv[1], lo = f$fossil_within_rolling, hi = f$fossil_within_rolling),
               rng("fossil_pooled_", lv[2]), rng("fossil_ratio_", lv[3]), rng("fossil_ratio_basin_", lv[4]))
    d$est <- factor(d$est, levels = lv); d$flight <- factor(d$flight, levels = rev(D$T1$label))
    pos <- position_dodge(width = 0.7)
    ggplot(d, aes(y = flight, colour = est)) + geom_vline(xintercept = 50, linetype = "22", colour = COL$ink2) +
      geom_linerange(aes(xmin = lo, xmax = hi), position = pos, linewidth = 2.4, alpha = 0.55) + geom_point(aes(x = (lo + hi) / 2), position = pos, size = 1.8) +
      scale_colour_manual(NULL, values = stats::setNames(c(COL$biogenic, COL$accent, COL$mixed, COL$other), lv)) + guides(colour = guide_legend(ncol = 1)) +
      scale_x_continuous(limits = c(0, 100), labels = function(v) paste0(v, "%"), expand = expansion(mult = c(0.02, 0))) +
      labs(x = "fossil fraction; bars span the three fixed backgrounds", y = NULL) + theme_app() +
      theme(legend.position = "bottom", legend.justification = "left", plot.margin = margin(6, 22, 6, 6))
  }, res = 96)
  output$sens_est_text <- renderUI({
    if (is.null(D$FBE)) return(NULL)
    f <- D$FBE[match(D$T1$flight, D$FBE$flight), ]; k <- c("p01flight", "p05urban", "aloft")
    r <- as.matrix(f[, paste0("fossil_ratio_", k)]); up <- f$dch4_downwind_minus_upwind
    tagList(
      p(strong("In the paper. "), sprintf("One York fit per flight with a single intercept gives campaign medians of %s, close to the primary estimate of %s. ",
                                          sens_fmt(val("pooled")$lo, val("pooled")$hi), sens_fmt(val("paper")$lo)),
        sprintf("Summed ethane over summed methane, with no intercept, gives %s, with at most %d of the %d flights at or above 50%%. ",
                sens_fmt(val("ratio")$lo, val("ratio")$hi), max(colSums(r >= 50, na.rm = TRUE)), nrow(f))),
      p(sprintf("The summed ratio counts methane carried into the city as if the city emitted it. The same calculation over the gas-field transects of these flights gives %s, about the same as over the city. ",
                do.call(sens_fmt, as.list(sens_basin(D)))),
        sprintf("On %d of the %d flights the methane at the upwind edge of the analysis box was higher than in its downwind half, so the air was already enriched when it arrived. ",
                sum(up < 0, na.rm = TRUE), sum(is.finite(up))),
        "These results point to a large regional contribution, but they do not measure how much of the methane was imported, and the summed ratio is not a formal upper limit on Denver's fossil fraction."))
  })
}
