# 3.1 Point assets: distance from every public supply well and state small system (data/assets.gpkg, layer assets) to
# each hazard layer (data/hazards.gpkg, layer hazard_set), 0 inside, and an exposed flag where the distance is within
# exposure$near_m. Location quality travels with each point (coordinate precision for wells, geocode confidence for
# small systems). Writes outputs/exposure_points.csv (one row per point asset: distance and flag by layer).
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
near <- cfg$exposure$near_m
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
pts <- a[a$asset_type %in% c("public_well", "state_small_system"), ]
pw <- st_drop_geometry(st_read("data/assets.gpkg", "public_wells", quiet = TRUE))
ss <- st_drop_geometry(st_read("data/assets.gpkg", "state_small_systems", quiet = TRUE))
hz <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)

# Distance to each layer: nearest polygon part by spatial index, then the exact distance to it (0 inside).
dist <- sapply(setNames(seq_len(nrow(hz)), hz$layer_id), function(i) {
  parts <- st_cast(st_geometry(hz)[i], "POLYGON")
  k <- st_nearest_feature(pts, parts)
  round(as.numeric(st_distance(pts, parts[k], by_element = TRUE)), 1)
})

loc <- ifelse(pts$asset_type == "public_well",
              paste0("precision ", pw$precision_m[match(sub("^PW_", "", pts$asset_id), pw$well_id)], " m"),
              paste0("geocode ", ss$geo_conf[match(pts$pwsid, ss$pwsid)]))
out <- data.frame(st_drop_geometry(pts[, c("asset_id", "asset_type", "pwsid", "name", "system_type", "county", "well_status")]),
                  location = loc, setNames(as.data.frame(dist), paste0("dist_m_", hz$layer_id)),
                  setNames(as.data.frame(dist <= near), paste0("exposed_", hz$layer_id)), check.names = FALSE)
write.csv(out, "outputs/exposure_points.csv", row.names = FALSE)

# Checks: one row per point asset, unique IDs, no missing distances, flags agree with distances.
stopifnot(nrow(out) == nrow(pts), !anyDuplicated(out$asset_id), !anyNA(dist), all(dist >= 0),
          identical(unname(as.matrix(out[paste0("exposed_", hz$layer_id)])), unname(dist <= near)))

# Summary: points per layer inside and within 100, 250 and 500 m, by asset type; then the points near observed water.
cat(sprintf("\n%d point assets (%s) against %d hazard layers; exposed means within %g m.\n", nrow(out),
            paste(names(table(out$asset_type)), table(out$asset_type), collapse = ", "), nrow(hz), near))
for (t in c("public_well", "state_small_system")) {
  d <- dist[out$asset_type == t, , drop = FALSE]
  cat(sprintf("\n%s (%d): points by distance to each layer\n", t, nrow(d)))
  print(sapply(c(inside = 0, within_100m = 100, within_250m = 250, within_500m = 500), function(r) colSums(d <= r)))
}
obs <- grep("^observed_", hz$layer_id, value = TRUE)
idx <- rowSums(dist[, obs, drop = FALSE] <= near) > 0
near_obs <- out[idx, ]
cat(sprintf("\nPoints within %g m of observed water (2017 or 2023): %d; the 20 closest (all in outputs/exposure_points.csv):\n",
            near, nrow(near_obs)))
print(head(near_obs[order(pmin(near_obs$dist_m_observed_2023, near_obs$dist_m_observed_2017)),
                    c("asset_id", "name", "county", "location", "dist_m_observed_2023", "dist_m_observed_2017")], 20), row.names = FALSE)
cat("By system type:\n"); print(table(near_obs$system_type, useNA = "ifany"))
plan <- hz$layer_id[hz$layer_type == "planning"]
cat(sprintf("\nOf these, within %g m of a planning layer too: %d\n", near, sum(rowSums(dist[idx, plan, drop = FALSE] <= near) > 0)))
cat("\nWrote outputs/exposure_points.csv\n")
