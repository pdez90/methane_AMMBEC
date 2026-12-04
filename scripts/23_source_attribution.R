# 23_source_attribution.R -----------------------------------------------------
# Inventory-proportional allocation of the top-down urban methane budget (NOT an
# inversion). Two quantities are taken from the atmospheric data, per flight:
#   (1) the tracer-scaled total urban CH4 emission E_total, from the PRIMARY box-
#       consistent method only: CH4:CO x GRA2PES (script 15), accepted only where
#       its reliability flag usable_co is TRUE. We deliberately do NOT merge this
#       with the CH4:CO2/Vulcan estimate or with any closed-loop value (no flight
#       passes closure), because averaging heterogeneous estimators is ill-defined.
#   (2) the fossil fraction f from the airborne ethane:methane ratio.
# These split each flight's total: E_fossil = f*E_total, E_biogenic = (1-f)*E_total.
# The campaign-representative fossil and biogenic totals are the PAIRED medians
# median(E_total*f) and median(E_total*(1-f)) -- not median(E)*median(f), which is
# not the median of the product. The fine split WITHIN each class (gas distribution
# vs post-meter; landfills vs wastewater) is the only inventory-borrowed quantity:
# each broad total is allocated across sub-sectors in proportion to the EPA gridded
# GHGI shares within that class. This is an illustrative allocation, not an
# independent, grid-resolved source attribution.
#
# The figure also carries the NEI-scaled sensitivity case (B. McDonald, Nov 2026): the same
# flights and fossil fractions with the GRA2PES CO multiplied by the NEI/GRA2PES ratio over the
# seven metro counties (NEI_OVER_GRA2PES_CO, 1.88; emission_estimates.csv CH4CO_NEIbox_t_hr),
# drawn hatched beside the primary bar, so the CO-inventory part of the uncertainty is visible.
#
# Out: <OUT_DIR>/source_attribution.csv, source_attribution_representative.csv,
#      source_attribution_nei.csv (the NEI-scaled bar),
#      <OUT_DIR>/figures/Fig5_attribution.png   (manuscript Figure 4)
# Run: Rscript scripts/23_source_attribution.R   (after 14, 15, 21)
# -----------------------------------------------------------------------------
proj <- if (file.exists("config.R")) "." else ".."
source(file.path(proj, "config.R"))

em  <- read.csv(file.path(OUT_DIR, "emission_estimates.csv"), stringsAsFactors = FALSE)
rmf <- read.csv(file.path(OUT_DIR, "ratio_method_flux.csv"),  stringsAsFactors = FALSE)
inv <- read.csv(file.path(OUT_DIR, "inventory_comparison.csv"), stringsAsFactors = FALSE)

# observed fossil fraction per flight (from ethane); primary total = CH4:CO/GRA2PES
em$fossil  <- rmf$fossil_frac_york[match(em$flight, rmf$flight)]
em$E_total <- em$CH4CO_GRA2PES_t_hr          # already gated on usable_co in script 21
ok <- is.finite(em$E_total) & is.finite(em$fossil)
a  <- em[ok, ]
a$E_fossil   <- round(a$fossil * a$E_total, 2)
a$E_biogenic <- round((1 - a$fossil) * a$E_total, 2)
att <- data.frame(flight = a$flight, method = "CH4:CO x GRA2PES",
                  E_total_t_hr = round(a$E_total, 2), fossil_pct = round(100 * a$fossil),
                  E_fossil_t_hr = a$E_fossil, E_biogenic_t_hr = a$E_biogenic)
write.csv(att, file.path(OUT_DIR, "source_attribution.csv"), row.names = FALSE)

# within-class inventory shares (the only inventory-borrowed quantity)
fsec <- inv[inv$group == "fossil",   ]; fsec$share <- fsec$t_hr / sum(fsec$t_hr)
bsec <- inv[inv$group == "biogenic", ]; bsec$share <- bsec$t_hr / sum(bsec$t_hr)

# campaign-representative totals: PAIRED medians (median of the product)
Ef <- if (nrow(a)) stats::median(a$E_total * a$fossil) else NA_real_
Eb <- if (nrow(a)) stats::median(a$E_total * (1 - a$fossil)) else NA_real_
E_rep <- Ef + Eb; f_rep <- if (is.finite(E_rep) && E_rep > 0) Ef / E_rep else NA_real_
rep_tbl <- rbind(
  data.frame(class = "fossil",   sector = fsec$sector, top_down_t_hr = round(fsec$share * Ef, 3),
             inventory_t_hr = round(fsec$t_hr, 3)),
  data.frame(class = "biogenic", sector = bsec$sector, top_down_t_hr = round(bsec$share * Eb, 3),
             inventory_t_hr = round(bsec$t_hr, 3)))
rep_tbl <- rep_tbl[order(-rep_tbl$top_down_t_hr), ]
write.csv(rep_tbl, file.path(OUT_DIR, "source_attribution_representative.csv"), row.names = FALSE)

message(sprintf("Representative urban CH4 (CH4:CO x GRA2PES, %d usable flights): total = %.1f t/h, fossil = %.0f%%",
                nrow(a), E_rep, 100*f_rep))
message(sprintf("  fossil    = %.2f t/h  (allocated across gas-system sub-sectors by inventory share)", Ef))
message(sprintf("  biogenic  = %.2f t/h  (dominated by landfills + wastewater)", Eb))
# cross-check with the secondary anchor, reported separately (not merged)
v_ok <- is.finite(em$CH4CO2_Vulcan_t_hr) & is.finite(em$fossil)
if (any(v_ok)) message(sprintf("  [secondary CH4:CO2 x Vulcan, %d flights: total median %.1f t/h]",
                sum(v_ok), stats::median(em$CH4CO2_Vulcan_t_hr[v_ok])))
message("\nPer-flight allocation:"); print(att, row.names = FALSE)
message("\nTop sectors (top-down allocation vs EPA inventory, t/h):"); print(head(rep_tbl, 8), row.names = FALSE)

# NEI-scaled sensitivity case: same flights and fossil fractions, CO anchor x NEI/GRA2PES
a$E_nei <- em$CH4CO_NEIbox_t_hr[match(a$flight, em$flight)]
an <- a[is.finite(a$E_nei), ]
Ef_n <- if (nrow(an)) stats::median(an$E_nei * an$fossil) else NA_real_
Eb_n <- if (nrow(an)) stats::median(an$E_nei * (1 - an$fossil)) else NA_real_
rng_n <- if (nrow(an)) range(an$E_nei) else c(NA, NA)
write.csv(data.frame(case = "CH4:CO x NEI-scaled CO", n_flights = nrow(an), E_fossil_t_hr = round(Ef_n, 2), E_biogenic_t_hr = round(Eb_n, 2),
                     E_total_t_hr = round(Ef_n + Eb_n, 2), fossil_pct = round(100 * Ef_n / (Ef_n + Eb_n)), flight_min_t_hr = rng_n[1], flight_max_t_hr = rng_n[2]),
          file.path(OUT_DIR, "source_attribution_nei.csv"), row.names = FALSE)
message(sprintf("  NEI-scaled sensitivity (x%.2f): %.1f t/h (%.0f%% fossil), flights %.1f-%.1f t/h", NEI_OVER_GRA2PES_CO, Ef_n + Eb_n, 100 * Ef_n / (Ef_n + Eb_n), rng_n[1], rng_n[2]))

# ---- Figure 4 (file Fig5_attribution.png): allocated split vs EPA inventory ----
inv_f <- sum(fsec$t_hr); inv_b <- sum(bsec$t_hr); inv_c <- sum(inv$t_hr[inv$group == "combustion"])
FIG <- file.path(OUT_DIR, "figures"); dir.create(FIG, showWarnings = FALSE, recursive = TRUE)
png(file.path(FIG, "Fig5_attribution.png"), width = 1300, height = 800, res = 150)
par(mar = c(4, 4.5, 3, 1))
M <- cbind(`Top-down\n(CH4:CO x GRA2PES CO)` = c(Ef, Eb, 0),
           `Top-down, sensitivity\n(CH4:CO x NEI-scaled CO)` = c(Ef_n, Eb_n, 0),
           `EPA GHGI\n2020`                  = c(inv_f, inv_b, inv_c))
# GRA2PES v2.0beta bar from the per-cell summary of script 57 (gra2pes_cells_v2.0beta_summary.csv),
# else from the three-way sector table of script 41. Classes: fossil = og + postmeter,
# biogenic = waste + ag, other = rest. GRA2PES v1.1 methane is not used (config GRA2PES_CH4_VERSIONS).
added <- FALSE
for (vv in GRA2PES_CH4_VERSIONS) {
  sf <- file.path(OUT_DIR, paste0("gra2pes_cells_", vv, "_summary.csv"))
  if (!file.exists(sf)) next
  sm <- read.csv(sf, stringsAsFactors = FALSE)
  M <- cbind(M, c(sm$og_t_hr + sm$postmeter_t_hr, sm$waste_t_hr + sm$ag_t_hr, sm$other_t_hr))
  colnames(M)[ncol(M)] <- paste0("GRA2PES\n", vv); added <- TRUE
}
isc <- file.path(OUT_DIR, "inventory_sector_compare.csv")
if (!added && file.exists(isc) && "v2_t_hr" %in% names(read.csv(isc))) {
  cmp <- read.csv(isc, stringsAsFactors = FALSE); g <- function(cl) { v <- cmp$v2_t_hr[cmp$class == cl]; if (length(v)) v else 0 }
  M <- cbind(M, c(g("og") + g("postmeter"), g("waste") + g("ag"), g("other"))); colnames(M)[ncol(M)] <- "GRA2PES\nv2.0beta"
}
message(sprintf("  Fig 4A bars: %s", paste(gsub("\n", " ", colnames(M)), collapse = " | ")))
# error bar on the airborne bar: the range of the flight-level totals (CH4:CO x GRA2PES)
rng <- if (nrow(a)) range(a$E_total) else c(NA, NA)
bp <- barplot(M, beside = FALSE, col = c("#c0392b", "#27ae60", "#7f8c8d"),
              ylab = "Urban CH4 emission (t/h)", ylim = c(0, max(c(colSums(M), rng, rng_n), na.rm = TRUE)*1.42), cex.names = 0.78,
              main = "Airborne-derived source split vs bottom-up inventories")
rect(bp[2] - 0.5, 0, bp[2] + 0.5, sum(M[, 2]), density = 14, angle = 45, col = "white", border = NA)   # hatch the sensitivity bar
rect(bp[2] - 0.5, 0, bp[2] + 0.5, sum(M[, 2]), border = "black")
if (all(is.finite(rng))) arrows(bp[1], rng[1], bp[1], rng[2], angle = 90, code = 3, length = 0.06, lwd = 1.6)
if (all(is.finite(rng_n))) arrows(bp[2], rng_n[1], bp[2], rng_n[2], angle = 90, code = 3, length = 0.06, lwd = 1.6)
legend("topleft", fill = c("#c0392b", "#27ae60", "#7f8c8d"),
       legend = c("fossil (gas system)", "biogenic (landfills, wastewater, agriculture)", "combustion / other"), bty = "n", cex = 0.9)
lab_y <- colSums(M); if (all(is.finite(rng))) lab_y[1] <- max(lab_y[1], rng[2]); if (all(is.finite(rng_n))) lab_y[2] <- max(lab_y[2], rng_n[2])
text(bp, lab_y + max(colSums(M))*0.03, adj = c(0.5, 0),
     labels = sprintf("%.1f t/h\n%.0f%% fossil", colSums(M), 100 * M[1, ] / (M[1, ] + M[2, ])), cex = 0.85)
dev.off()
message(sprintf("  airborne bar error bar: flight range %.1f-%.1f t/h", rng[1], rng[2]))
message("\nWrote source_attribution.csv, source_attribution_representative.csv, source_attribution_nei.csv, figures/Fig5_attribution.png")
