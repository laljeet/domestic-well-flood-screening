# 3.2 Service areas: for each water system with a boundary (1.1), the share of its service area inside each hazard
# layer (2.5), and, for every system with wells in use (with or without a boundary), how many of its wells are exposed
# to each layer (within exposure$near_m, from 3.1). Writes outputs/exposure_service_areas.csv (one row per service
# area) and outputs/systems_with_exposed_wells.csv (systems with at least one exposed well).
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
sa <- st_read("data/assets.gpkg", "service_areas", quiet = TRUE)
hz <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)
pts <- read.csv("outputs/exposure_points.csv", check.names = FALSE)
layers <- hz$layer_id

# Share of each service area inside each layer: intersect with the layer's polygon parts (they do not overlap after
# dissolving) and sum by service area.
sa_area <- as.numeric(st_area(sa))
share <- sapply(setNames(seq_len(nrow(hz)), layers), function(i) {
  parts <- st_sf(geometry = st_cast(st_geometry(hz)[i], "POLYGON"))
  x <- suppressWarnings(st_intersection(st_sf(k = seq_len(nrow(sa)), geometry = st_geometry(sa)), parts))
  a <- tapply(as.numeric(st_area(x)), factor(x$k, levels = seq_len(nrow(sa))), sum)
  a[is.na(a)] <- 0
  round(as.numeric(a) / sa_area, 4)
})

# Wells in use and exposed wells per system (3.1), for all systems with wells.
w <- pts[pts$asset_type == "public_well", ]
ex <- sapply(layers, function(l) tapply(w[[paste0("exposed_", l)]], w$pwsid, sum))
wells <- data.frame(pwsid = rownames(ex), wells_in_use = as.vector(table(w$pwsid)[rownames(ex)]),
                    setNames(as.data.frame(ex), paste0("exposed_wells_", layers)), check.names = FALSE)

out <- data.frame(st_drop_geometry(sa[, c("pwsid", "name", "system_type", "population", "county", "area_km2")]),
                  setNames(as.data.frame(share), paste0("share_", layers)), check.names = FALSE)
out <- merge(out, wells, by = "pwsid", all.x = TRUE)
out$wells_in_use[is.na(out$wells_in_use)] <- 0
for (l in layers) out[[paste0("exposed_wells_", l)]][is.na(out[[paste0("exposed_wells_", l)]])] <- 0
write.csv(out[order(out$pwsid), ], "outputs/exposure_service_areas.csv", row.names = FALSE)

info <- unique(w[, c("pwsid", "name", "system_type", "county")])
info <- info[!duplicated(info$pwsid), ]
sys <- merge(wells[rowSums(ex) > 0, ], info, by = "pwsid")
sys$has_service_area <- sys$pwsid %in% sa$pwsid
sys$population <- sa$population[match(sys$pwsid, sa$pwsid)]
sys <- sys[order(-rowSums(sys[paste0("exposed_wells_", grep("^observed", layers, value = TRUE))]), -sys$wells_in_use), ]
write.csv(sys[c("pwsid", "name", "system_type", "county", "has_service_area", "population", "wells_in_use", paste0("exposed_wells_", layers))],
          "outputs/systems_with_exposed_wells.csv", row.names = FALSE)

# Checks: one row per service area, shares between 0 and 1, the 0.2% share at least the 1% share (nested layers).
stopifnot(nrow(out) == nrow(sa), !anyDuplicated(out$pwsid), all(share >= 0 & share <= 1.0001),
          all(share[, "fema_0.2pct"] >= share[, "fema_1pct"] - 1e-4))

# Summary: share distribution per layer, population in systems with at least 5% of their area inside, and systems with
# exposed wells.
cat(sprintf("\n%d service areas against %d hazard layers.\n", nrow(sa), length(layers)))
cat("\nService areas by share inside each layer:\n")
print(t(sapply(layers, function(l) {
  s <- share[, l]
  c(any = sum(s > 0), at_least_1pct = sum(s >= 0.01), at_least_5pct = sum(s >= 0.05), at_least_25pct = sum(s >= 0.25),
    median_share_if_any = round(median(s[s > 0]), 3), population_at_least_5pct = sum(sa$population[s >= 0.05], na.rm = TRUE))
})))
cat("\nCommunity systems with the largest share inside observed 2023 water:\n")
cw <- out[out$system_type == "community", ]
print(head(cw[order(-cw$share_observed_2023), c("pwsid", "name", "county", "population", "share_fema_1pct", "share_observed_2023",
                                               "share_observed_2017")], 10), row.names = FALSE)
cat(sprintf("\nSystems with at least one exposed well (within %g m): %d (%d with a service area, %d without)\n",
            cfg$exposure$near_m, nrow(sys), sum(sys$has_service_area), sum(!sys$has_service_area)))
print(sapply(layers, function(l) sum(sys[[paste0("exposed_wells_", l)]] > 0)))
cat("\nWrote outputs/exposure_service_areas.csv and outputs/systems_with_exposed_wells.csv\n")
