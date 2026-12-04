# 119_upwind_downwind_transects.R ----------------------------------------------
# Were there boundary-layer transects upwind AND downwind of the city under the winds
# actually met? (S. Brown, Nov 2026: the urban legs were planned as upwind, across the
# city and downwind.) For each flight of Table 1, every transect segment (urban_legs.csv:
# the part of one constant-altitude transect inside one region, at its mean position)
# flown below the flight's mixing height is placed on the axis of the flight's boundary-
# layer wind (flight_summary.csv: vector-mean direction of the in-box samples below
# 1.5 km above ground). A segment is upwind when it lies beyond the upwind edge of the
# analysis box and downwind when beyond the downwind edge, in both cases within the box's
# cross-wind half-width plus LAT_MARGIN_KM of the box centre line (so a leg far to the side
# of the city is not counted).
#
# Out: <OUT_DIR>/upwind_downwind_transects.csv  (one row per flight)
# Run: Rscript scripts/119_upwind_downwind_transects.R   (after scripts 11 and 90; base R)
# -----------------------------------------------------------------------------
proj <- if (file.exists("config.R")) "." else ".."
source(file.path(proj, "config.R"))
LAT_MARGIN_KM <- 10
src <- function(f) { p <- file.path(OUT_DIR, f); if (!file.exists(p)) p <- file.path(proj, "results", f); read.csv(p, stringsAsFactors = FALSE) }
FS <- src("flight_summary.csv"); L <- src("urban_legs.csv")
L$fl <- sub("\\.ict$", "", sub("^AMMBEC-ARL-Suite_TwinOtter_", "", L$flight))
b <- URBAN_BOX; lat0 <- (b$lat_s + b$lat_n) / 2; lon0 <- (b$lon_w + b$lon_e) / 2
kx <- 111.32 * cos(lat0 * pi / 180); ky <- 110.57
cx <- (c(b$lon_w, b$lon_e, b$lon_w, b$lon_e) - lon0) * kx; cy <- (c(b$lat_s, b$lat_s, b$lat_n, b$lat_n) - lat0) * ky
FS <- FS[!is.na(FS$fossil_pct_CI) & FS$fossil_pct_CI != "NA", ]
rows <- list()
for (i in seq_len(nrow(FS))) {
  f <- FS$flight[i]; wd <- FS$bl_wd_deg[i]; blh <- FS$blh_m[i]
  th <- (wd + 180) * pi / 180; ue <- sin(th); un <- cos(th)          # direction the air travels
  along_c <- cx * ue + cy * un; cross_c <- -cx * un + cy * ue
  s <- L[L$fl == f & is.finite(L$agl_m) & L$agl_m <= blh, ]
  x <- (s$lon - lon0) * kx; y <- (s$lat - lat0) * ky
  a <- x * ue + y * un; cr <- -x * un + y * ue
  lat_ok <- abs(cr) <= max(abs(cross_c)) + LAT_MARGIN_KM
  up <- s[a < min(along_c) & lat_ok, ]; dn <- s[a > max(along_c) & lat_ok, ]
  dn_dist <- if (nrow(dn)) round(a[a > max(along_c) & lat_ok] - max(along_c), 1) else numeric(0)
  rows[[f]] <- data.frame(flight = f, bl_wind_from_deg = wd, bl_wind_ms = FS$bl_ws_ms[i], blh_m = blh,
    n_bl_segments = nrow(s), n_upwind = nrow(up), n_downwind = nrow(dn),
    downwind_km_beyond_edge = paste(dn_dist, collapse = ";"), downwind_agl_m = paste(round(dn$agl_m), collapse = ";"), stringsAsFactors = FALSE)
}
R <- do.call(rbind, rows); write.csv(R, file.path(OUT_DIR, "upwind_downwind_transects.csv"), row.names = FALSE)
print(R, row.names = FALSE)
message(sprintf("flights with a boundary-layer segment upwind of the box: %d of %d; downwind: %d of %d; boundary-layer wind below 4 m/s on %d",
  sum(R$n_upwind > 0), nrow(R), sum(R$n_downwind > 0), nrow(R), sum(R$bl_wind_ms < 4)))
