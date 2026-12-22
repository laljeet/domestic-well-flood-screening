# Do the flood maps or the radar water find the places that were flooded in 2023? A check against evidence from the
# ground: CAL FIRE's damage inspections after the 2023 Tulare County flood, 2,162 structures with a recorded damage level.
#   Structures: share of flood-damaged and of undamaged structures within near_m of each hazard layer.
#   Sections:   share of domestic-well sections holding a damaged structure that each guide and the testing tiers of 23
#               flag, beside all Tulare sections.
# Limits: one flood and, in practice, one county; the records do not say how inspectors chose sites, so the undamaged
# structures are not a random sample. Structures stand in for wells.
# This is the evidence for putting the flood zones, not radar water, first in the testing list.
#   Order:      whether damage falls off from the top of tier 1 to the bottom (Tulare County, four equal groups in list order).
# Intervals are from a block bootstrap. Writes outputs/ground_check.csv, outputs/ground_check_order.csv and outputs/maps/ground_check.png.
source("R/spatial.R")
options(width = 160)
cfg <- config::get(); g <- cfg$testing$ground_check; near <- cfg$exposure$near_m; min_share <- cfg$exposure$area_min_share; set.seed(1)

p <- flood_inspections(cfg); dam <- p$damaged; heavy <- p$major
cat(sprintf("%d structures with flood damage (%d major or destroyed; %d homes), %d without\n", sum(dam), sum(heavy), sum(dam & p$home), sum(!dam)))

hz <- st_transform(st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE), 3310); box <- st_as_sfc(st_bbox(st_buffer(p, 500)))
N <- vapply(hz$layer_id, function(id) {
  x <- suppressWarnings(st_cast(st_cast(st_crop(st_geometry(hz)[hz$layer_id == id], box), "MULTIPOLYGON"), "POLYGON"))
  lengths(st_is_within_distance(p, x, near)) > 0 }, logical(nrow(p)))
N <- cbind(N, any_map = N[, "fema_0.2pct"] | N[, "dwr_awareness_100yr"])
boot <- function(xy, km, f) { L <- split(seq_len(nrow(xy)), paste(floor(xy[, 1] / (km * 1e3)), floor(xy[, 2] / (km * 1e3))))
  quantile(replicate(2000, f(unlist(L[sample.int(length(L), replace = TRUE)], use.names = FALSE))), c(.025, .975), na.rm = TRUE) }
row <- function(unit, guide, found, reference, low, high, against) data.frame(unit, guide, found_pct = round(100 * found), reference_pct = round(100 * reference),
  difference = round(100 * (found - reference)), low = round(100 * low), high = round(100 * high), reference = against)
xy <- st_coordinates(p)
out <- do.call(rbind, lapply(colnames(N), function(id) { z <- N[, id]
  one <- function(w, lab) { q <- boot(xy, g$block_km, function(i) mean(z[i][w[i]]) - mean(z[i][!dam[i]])); row(lab, id, mean(z[w]), mean(z[!dam]), q[[1]], q[[2]], "undamaged structures inspected") }
  rbind(one(dam, "damaged structures"), one(heavy, "major or destroyed"), one(dam & p$home, "damaged homes")) }))

sec <- st_transform(st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE), 3310)
e <- read.csv("outputs/exposure_domestic_sections.csv", check.names = FALSE); e <- e[match(sec$section_id, e$section_id), ]
near_sec <- function(y) { x <- read.csv(sprintf("data-raw/sentinel1_sections_wy%s.csv", y)); x$near[match(sec$section_id, x$section_id)] }
W <- vapply(as.character(cfg$testing$guide_check$winters), near_sec, numeric(nrow(sec)))
i <- st_within(p, sec); i <- vapply(i, function(v) if (length(v)) v[1] else NA_integer_, 1L); hit <- seq_len(nrow(sec)) %in% i[dam]; tul <- sec$county == "Tulare"
cat(sprintf("%d sections hold a damaged structure (%d in Tulare County), with %d domestic wells\n", sum(hit), sum(hit & tul), sum(sec$domestic_wells[hit])))
S <- cbind(any_map = pmax(e$share_near_fema_0.2pct, e$share_near_dwr_awareness_100yr) >= min_share, fema_1pct = e$share_near_fema_1pct >= min_share,
           observed_2017 = e$share_near_observed_2017 >= min_share, observed_2023 = e$share_near_observed_2023 >= min_share,
           above_normal_2023 = e$share_near_observed_2023 - apply(W, 1, max) >= .10)
ws <- read.csv("outputs/well_testing_sections.csv"); t <- ws$tier[match(sec$section_id, ws$section_id)]
S <- cbind(S, testing_tier_1 = t %in% "1", testing_tier_1_or_2 = t %in% c("1", "2")); S[is.na(S)] <- FALSE; h <- hit & tul; xs <- st_coordinates(suppressWarnings(st_centroid(st_geometry(sec))))
out <- rbind(out, do.call(rbind, lapply(colnames(S), function(id) { z <- S[tul, id]; w <- h[tul]
  q <- boot(xs[tul, ], cfg$testing$guide_check$block_km, function(j) mean(z[j][w[j]]) - mean(z[j]))
  row("sections with damage", id, mean(z[w]), mean(z), q[[1]], q[[2]], "all Tulare County sections") })))
write.csv(out, "outputs/ground_check.csv", row.names = FALSE); print(out, row.names = FALSE)

# Does the order within tier 1 find damage sooner? Inspected, damaged and heavily damaged sections by quarter of the list.
q <- ws[ws$tier == "1" & ws$county == "Tulare", ]; q <- q[order(q$order), ]; q$quarter <- ceiling(4 * seq_len(nrow(q)) / nrow(q)); at <- match(q$section_id, sec$section_id)
in_sec <- function(k) (seq_len(nrow(sec)) %in% i[k])[at]
ord <- aggregate(cbind(sections = 1, inspected = in_sec(TRUE), with_damage = in_sec(dam), with_major_damage = in_sec(heavy)) ~ quarter, data = q, FUN = sum)
write.csv(ord, "outputs/ground_check_order.csv", row.names = FALSE); cat("\nTulare tier 1 in list order, by quarter:\n"); print(ord, row.names = FALSE)

# Figure for the brief: damaged homes in or within near_m of each source.
v <- vapply(c("any_map", "observed_2023", "observed_2017"), function(k) out$found_pct[out$unit == "damaged homes" & out$guide == k], 0)
png("outputs/maps/ground_check.png", width = 7, height = 2.3, units = "in", res = 200)
par(mar = c(0.5, 13.5, 2.6, 2))
b <- barplot(rev(v), horiz = TRUE, names.arg = rep("", 3), xlim = c(0, 100), col = "#2b4a6f", border = NA, axes = FALSE, space = 0.5)
text(-1.5, b, rev(c("Flood maps (FEMA and DWR)", "Radar water, 2023 flood", "Radar water, 2017 flood")), adj = 1, xpd = TRUE, col = "#0b0b0b", cex = 0.95)
text(rev(v) + 1.5, b, paste0(rev(v), "%"), adj = 0, col = "#0b0b0b", font = 2)
title(sprintf("Of %d homes damaged in the 2023 Tulare County flood, share in or within %d m of each source", sum(dam & p$home), near),
      adj = 0, cex.main = 0.88, font.main = 1, col.main = "#0b0b0b", outer = TRUE, line = -1.3)
invisible(dev.off())
cat("\nWrote outputs/ground_check.csv, outputs/ground_check_order.csv and outputs/maps/ground_check.png\n")
