# 2.5 Harmonized hazard set: one row per hazard layer, dissolved, in a common schema: layer_id, layer_type (planning
# map or observed event), source, event_or_return_period. Planning layers are floodplain extents, so FEMA's 0.2% layer
# includes its 1% zone. From BAM only the DWR awareness floodplains enter (its FEMA content repeats 2.1); FEMA zone D
# (not studied) stays in fema_nfhl and is not a hazard layer. 2.3 (CatFIM) was skipped. Writes data/hazards.gpkg
# (layer "hazard_set"), outputs/hazard_overlap.csv (pairwise overlap within the three counties) and
# outputs/maps/hazard_set_panel.png.
source("R/spatial.R")
options(width = 140)

cfg <- config::get()
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
fema <- st_read("data/hazards.gpkg", "fema_nfhl", quiet = TRUE)
bam <- st_read("data/hazards.gpkg", "dwr_bam", quiet = TRUE)
obs <- st_read("data/hazards.gpkg", "observed_floods", quiet = TRUE)

u <- function(g) st_union(st_make_valid(g))
defs <- list(
  list("fema_1pct", "planning", "FEMA NFHL (2.1)", "1% annual chance (100-year)",
       u(st_geometry(fema)[fema$hazard_class == "1pct"])),
  list("fema_0.2pct", "planning", "FEMA NFHL (2.1)", "0.2% annual chance (500-year), including the 1% zone",
       u(st_geometry(fema)[fema$hazard_class %in% c("1pct", "0.2pct")])),
  list("dwr_awareness_100yr", "planning", "DWR Best Available Maps, DWR awareness floodplains (2.2)", "100-year",
       u(st_geometry(bam)[bam$source == "DWR Awareness" & bam$return_period == "100"])),
  list("observed_2023", "observed", "Sentinel-1, Earth Engine (2.4)", "January to May 2023",
       u(st_geometry(obs)[obs$event == "wy2023"])),
  list("observed_2017", "observed", "Sentinel-1, Earth Engine (2.4)", "January to March 2017",
       u(st_geometry(obs)[obs$event == "wy2017"]))
)
hz <- st_sf(layer_id = vapply(defs, `[[`, "", 1), layer_type = vapply(defs, `[[`, "", 2), source = vapply(defs, `[[`, "", 3),
            event_or_return_period = vapply(defs, `[[`, "", 4), geometry = do.call(c, lapply(defs, `[[`, 5)))
hz$area_km2 <- round(as.numeric(st_area(hz)) / 1e6, 1)
write_layer(hz, "hazards.gpkg", "hazard_set")

# Pairwise overlap within the three counties: area of each layer, of their intersection, the share of each layer
# inside the other, and the Jaccard index (intersection over union).
cty <- st_union(st_geometry(counties))
g <- lapply(setNames(seq_len(nrow(hz)), hz$layer_id), function(i) st_intersection(st_geometry(hz)[i], cty))
km2 <- function(x) sum(as.numeric(st_area(x))) / 1e6
a <- vapply(g, km2, 0)
pairs <- t(combn(hz$layer_id, 2))
ov <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(k) {
  i <- pairs[k, 1]; j <- pairs[k, 2]
  x <- km2(st_intersection(g[[i]], g[[j]]))
  data.frame(layer_a = i, layer_b = j, area_a_km2 = round(a[[i]], 1), area_b_km2 = round(a[[j]], 1), overlap_km2 = round(x, 1),
             share_of_a_in_b = round(x / a[[i]], 3), share_of_b_in_a = round(x / a[[j]], 3), jaccard = round(x / (a[[i]] + a[[j]] - x), 3))
}))
write.csv(ov, "outputs/hazard_overlap.csv", row.names = FALSE)

# Map panel: one panel per layer over the counties.
ink <- "#0b0b0b"; ink2 <- "#52514e"
png("outputs/maps/hazard_set_panel.png", width = 12, height = 8.5, units = "in", res = 150)
par(mfrow = c(2, 3), mar = c(0.5, 0.5, 3, 0.5), oma = c(0, 0, 2.5, 0))
for (i in seq_len(nrow(hz))) {
  plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 0.8)
  plot(g[[i]], col = if (hz$layer_type[i] == "planning") "#08519c" else "#eb6834", border = NA, add = TRUE)
  plot(st_geometry(counties), col = NA, border = ink2, lwd = 0.8, add = TRUE)
  title(sprintf("%s\n%s, %.0f km2 in the counties", hz$layer_id[i], hz$layer_type[i], a[[i]]), cex.main = 1, col.main = ink, font.main = 1)
}
plot.new()
legend("center", bty = "n", pch = 15, pt.cex = 2, col = c("#08519c", "#eb6834"), legend = c("Planning map", "Observed event"),
       cex = 1.2, text.col = ink)
mtext("Harmonized hazard set (2.5), Kern, Kings and Tulare counties", outer = TRUE, cex = 1.1, col = ink, adj = 0.02)
invisible(dev.off())

# Checks: one row per layer, valid, in the config CRS; every layer has area in the counties.
check <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)
stopifnot(nrow(check) == length(defs), !anyDuplicated(check$layer_id), all(st_is_valid(check)), st_crs(check)$epsg == cfg$crs,
          all(a > 0), nrow(ov) == choose(length(defs), 2))

# Summary.
cat("\nHazard set (area in the study area and in the three counties, km2):\n")
print(data.frame(st_drop_geometry(hz[, c("layer_id", "layer_type", "event_or_return_period", "area_km2")]), in_counties_km2 = round(a, 1)),
      row.names = FALSE)
cat("\nPairwise overlap within the three counties:\n")
print(ov, row.names = FALSE)
cat("\nWrote data/hazards.gpkg (hazard_set), outputs/hazard_overlap.csv and outputs/maps/hazard_set_panel.png\n")
