# 2.4 Observed flood extents, 2017 and 2023: the maximum extent of each event mapped from Sentinel-1 radar in Earth
# Engine (scripts/12_observed_floods_gee.py, run in the conda environment named in config.yml), downloaded as GeoTIFF
# tiles, mosaicked and vectorized here. Any water beyond the dry-season baseline counts, whatever its cause; see
# config.yml, hazards$observed, for the method, thresholds and this assumption. Writes data/hazards.gpkg (layer
# "observed_floods", one row per flooded patch) and outputs/observed_flood_area.csv (flooded, dry and unassessed area
# per event, county and buffer). Map: outputs/maps/observed_floods.png.
source("R/spatial.R")
library(terra)
options(width = 140)
terraOptions(progress = 0)

cfg <- config::get()
o <- cfg$hazards$observed
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
study <- st_read("data/study_area.gpkg", "study_area", quiet = TRUE)

# Grid: the study area's bounding box in EPSG:3310, snapped outward to the pixel size.
s <- o$scale_m
bb <- st_bbox(study)
bb <- c(floor(bb[["xmin"]] / s) * s, floor(bb[["ymin"]] / s) * s, ceiling(bb[["xmax"]] / s) * s, ceiling(bb[["ymax"]] / s) * s)

regions <- c(split(st_geometry(counties), counties$NAME),
             list(buffer = st_difference(st_geometry(study), st_union(st_geometry(counties)))))
floods <- list(); area <- list(); runs <- list()
for (ev in o$events) {
  # Earth Engine: maximum extent for the event, as GeoTIFF tiles in data-raw/sentinel1_tiles/<event> (a rerun with the
  # same settings resumes there); zipped for provenance. Neither is in git.
  dir <- file.path("data-raw", "sentinel1_tiles", ev$name)
  args <- jsonlite::toJSON(c(list(bbox = bb, flood = ev$flood, baseline = ev$baseline),
                             o[c("scale_m", "tile_px", "workers", "vv_max_db", "change_db", "max_slope_deg", "permanent_water_pct", "min_pixels")]),
                           auto_unbox = TRUE)
  out <- system2(o$python, c("scripts/12_observed_floods_gee.py", shQuote(args), shQuote(dir)), stdout = TRUE)
  if (!is.null(attr(out, "status"))) stop("Earth Engine step failed for ", ev$name, ":\n", paste(out, collapse = "\n"))
  runs[[ev$name]] <- jsonlite::fromJSON(tail(out, 1))
  tiles <- list.files(dir, "\\.tif$", full.names = TRUE)
  raw <- sprintf("sentinel1_flood_%s.zip", ev$name)
  unlink(file.path("data-raw", raw))
  zip(file.path("data-raw", raw), tiles, flags = "-jq")
  log_provenance(sprintf("Sentinel-1 maximum flood extent %s (flood %s to %s, baseline %s to %s), Earth Engine, %d m GeoTIFF tiles, zipped",
                         ev$name, ev$flood[1], ev$flood[2], ev$baseline[1], ev$baseline[2], s),
                 "https://developers.google.com/earth-engine/datasets/catalog/COPERNICUS_S1_GRD (scripts/12_observed_floods_gee.py)",
                 raw, length(tiles))

  # Mosaic. Earth Engine marks 0 as NoData in the GeoTIFFs, but no pixel is masked there (the image is unmasked to
  # 255), so every NA read back is a 0: observed and dry. 255 is not assessed.
  r <- merge(sprc(lapply(tiles, rast)))
  r <- classify(subst(r, NA, 0), cbind(255, NA))

  # Flooded, dry and unassessed area per region (cells whose centres fall in the region; unassessed coded 254).
  r254 <- subst(r, NA, 254)
  for (rn in names(regions)) {
    v <- vect(st_sf(geometry = regions[[rn]]))
    x <- values(mask(crop(r254, v), v), mat = FALSE)
    x <- x[!is.na(x)]
    n_in <- length(x)
    a <- c(flooded = sum(x >= 1 & x < 254), dry = sum(x == 0), not_assessed = sum(x == 254))
    area[[length(area) + 1]] <- data.frame(event = ev$name, region = rn, class = names(a), area_km2 = round(a * s^2 / 1e6, 1),
                                           share_pct = round(100 * a / n_in, 2))
  }

  # Vectorize the flooded cells, clip to the study area, one row per patch.
  p <- st_geometry(st_as_sf(as.polygons(ifel(r >= 1, 1L, NA), dissolve = TRUE)))
  stopifnot(st_crs(p)$epsg == cfg$crs)
  st_crs(p) <- NA; st_crs(p) <- cfg$crs   # same CRS, written as the project defines it
  p <- st_intersection(st_make_valid(p), st_geometry(study))
  if (any(st_geometry_type(p) == "GEOMETRYCOLLECTION")) p <- st_collection_extract(p, "POLYGON")
  p <- st_cast(p, "POLYGON")
  floods[[ev$name]] <- st_sf(event = ev$name, area_km2 = round(as.numeric(st_area(p)) / 1e6, 4), geometry = p)
}
obs <- do.call(rbind, floods)
write_layer(obs, "hazards.gpkg", "observed_floods")
area <- do.call(rbind, area)
write.csv(area, "outputs/observed_flood_area.csv", row.names = FALSE)

# Done-when check: flooded area in 2023 near the Tulare Lake bed, Alpaugh and Allensworth.
chk <- do.call(rbind, lapply(o$checks, function(k) {
  pt <- st_transform(st_sfc(st_point(c(k$lon, k$lat)), crs = 4326), cfg$crs)
  ring <- st_buffer(pt, k$radius_km * 1000)
  f <- sum(as.numeric(st_area(st_intersection(st_geometry(obs)[obs$event == "wy2023"], ring)))) / 1e6
  data.frame(place = k$name, radius_km = k$radius_km, flooded_km2_2023 = round(f, 1), required_km2 = k$min_flooded_km2,
             pass = f >= k$min_flooded_km2)
}))

# Map: 2023 and 2017 extents over the study area, with the check places.
col <- c(wy2023 = "#2a78d6", wy2017 = "#eb6834")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/observed_floods.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(study), col = "#f4f3ef", border = muted, lwd = 0.8)
for (e in names(col)) plot(st_geometry(obs)[obs$event == e], col = col[e], border = NA, add = TRUE)
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
pts <- st_transform(st_as_sf(do.call(rbind, lapply(o$checks, as.data.frame)), coords = c("lon", "lat"), crs = 4326), cfg$crs)
plot(st_geometry(pts), pch = 1, cex = 1.2, col = ink, add = TRUE)
text(st_coordinates(pts), labels = pts$name, pos = 4, cex = 0.7, col = ink)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = col,
       legend = c("2023 (January to May)", "2017 (January to March)"))
title("Observed maximum flood extent, Sentinel-1", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("Change detection against a dry-season baseline, Earth Engine, %d m; run %s", s, Sys.Date()),
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS; provenance rows present; 2023 covers the check places.
check <- st_read("data/hazards.gpkg", "observed_floods", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(obs), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)),
          sprintf("sentinel1_flood_%s.zip", names(floods)) %in% prov$file_name, !anyDuplicated(prov$file_name))

# Summary.
for (e in names(runs)) cat(sprintf("\n%s: %d flood-period images and %d baseline images from %d relative orbits (%s)\n", e,
                                   runs[[e]]$flood_images, runs[[e]]$baseline_images, length(runs[[e]]$orbits),
                                   paste(runs[[e]]$orbits, collapse = ", ")))
cat("\nArea by event, region and class (km2):\n")
print(xtabs(area_km2 ~ region + factor(class, c("flooded", "dry", "not_assessed")) + event, area))
cat("\n2023 check (done when every place passes):\n")
print(chk, row.names = FALSE)
cat(sprintf("\nFlooded patches: %s\n", paste(names(table(obs$event)), table(obs$event), collapse = ", ")))
cat("\nWrote data/hazards.gpkg (observed_floods), outputs/observed_flood_area.csv and outputs/maps/observed_floods.png\n")
if (!all(chk$pass)) stop("2023 extent misses a check place")
