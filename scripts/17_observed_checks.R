# 3.4 check on the observed water: which observed flags rest on radar water that may not be water reaching homes.
# Masks: wet snow (MODIS snow on at least snow_min_days in the event's flood window, at or above snow_min_elev_m,
# scripts/17_observed_checks_gee.py),
# dry lakebeds (NHD playas) and the pools of the flood-control reservoirs (NHD, by name). For each asset an observed
# event flags in 3.4, the flag is recomputed under the same rules with the masked areas removed: a point within
# near_m; a service area with area_min_share inside or a well still flagged; a section with area_min_share within
# near_m. A flag that does not survive is marked, naming the masks under its water; an asset none of whose observed
# flags survive is "confirm first". The 3.4 flags are not changed: any extra water counts. Writes
# outputs/observed_checks.csv, the masks to data/hazards.gpkg (layer observed_check_masks) and
# outputs/maps/observed_checks.png.
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
ck <- cfg$checks; ex <- cfg$exposure
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
study <- st_read("data/study_area.gpkg", "study_area", quiet = TRUE)
agr <- read.csv("outputs/agreement.csv", check.names = FALSE)
obs <- st_read("data/hazards.gpkg", "observed_floods", quiet = TRUE)
ev_names <- vapply(cfg$hazards$observed$events, `[[`, "", "name")
stopifnot(setequal(ev_names, unique(obs$event)), identical(agr$asset_id, a$asset_id))
bb <- as.numeric(st_bbox(st_transform(study, 4326)))

# NHD playas and reservoir pools in the study area's box, kept unedited with provenance.
nhd_file <- "data-raw/nhd_playas_reservoir_pools.geojson"
if (!file.exists(nhd_file)) {
  where <- sprintf("FTYPE = %d OR GNIS_NAME IN (%s)", ck$playa_ftype, paste0("'", ck$reservoir_pools, "'", collapse = ", "))
  q <- list(where = where, geometry = paste(bb, collapse = ","), geometryType = "esriGeometryEnvelope", inSR = 4326,
            spatialRel = "esriSpatialRelIntersects")
  n <- httr::content(httr::RETRY("GET", paste0(ck$nhd_url, "/query"), query = c(q, returnCountOnly = "true", f = "json"),
                                 times = 5, pause_base = 10))$count
  r <- httr::RETRY("GET", paste0(ck$nhd_url, "/query"), times = 5, pause_base = 10,
                   query = c(q, outFields = "GNIS_NAME,FTYPE,FCODE,AREASQKM", outSR = 4326, f = "geojson"))
  httr::stop_for_status(r)
  writeLines(httr::content(r, "text", encoding = "UTF-8"), nhd_file)
  got <- nrow(st_read(nhd_file, quiet = TRUE))
  if (got != n) { unlink(nhd_file); stop(sprintf("NHD returned %d of %d features", got, n)) }
  log_provenance("USGS NHD waterbodies (large scale): playas and flood-control reservoir pools in the study area box",
                 ck$nhd_url, basename(nhd_file), got)
}

# MODIS snow days per event, downloaded once from Earth Engine with provenance.
snow_tif <- setNames(sprintf("data-raw/modis_snow_days_%s.tif", ev_names), ev_names)
if (!all(file.exists(snow_tif))) {
  args <- list(collection = ck$snow_collection, min_ndsi = ck$snow_min_ndsi, scale_m = ck$snow_scale_m, bbox = bb,
               events = lapply(cfg$hazards$observed$events, function(e)
                 list(name = e$name, start = e$flood[[1]], end = e$flood[[2]], out = snow_tif[[e$name]])))
  js <- tempfile(fileext = ".json")
  jsonlite::write_json(args, js, auto_unbox = TRUE, digits = NA)
  st <- system2(cfg$hazards$observed$python, c("-I", "scripts/17_observed_checks_gee.py", js))
  if (st != 0) { unlink(snow_tif); stop("Earth Engine snow download failed") }
  for (e in ev_names)
    log_provenance(sprintf("MODIS Terra daily snow days (%s, NDSI_Snow_Cover %d to 100), %s flood window, %d m; band 2 SRTM elevation",
                           ck$snow_collection, ck$snow_min_ndsi, e, ck$snow_scale_m),
                   "https://developers.google.com/earth-engine/datasets/catalog/MODIS_061_MOD10A1", basename(snow_tif[[e]]),
                   terra::ncell(terra::rast(snow_tif[[e]])[[1]]))
}

# Masks: snow per event, lakebeds and pools for every event.
nhd <- read_layer(nhd_file)
nhd <- st_sf(event = "all", type = ifelse(nhd$FTYPE == ck$playa_ftype, "dry lakebed", "reservoir pool"), name = nhd$GNIS_NAME,
             geometry = st_geometry(nhd))
snow <- do.call(rbind, lapply(ev_names, function(e) {
  r <- terra::rast(snow_tif[[e]])
  v <- terra::as.polygons(terra::ifel(r[[1]] >= ck$snow_min_days & r[[2]] >= ck$snow_min_elev_m, 1, NA), dissolve = TRUE)
  g <- st_make_valid(st_transform(st_geometry(st_as_sf(v)), cfg$crs))
  st_sf(event = e, type = "snow", name = NA_character_, geometry = g)
}))
masks <- rbind(snow, nhd)
write_layer(masks, "hazards.gpkg", "observed_check_masks")
types <- c("snow", "dry lakebed", "reservoir pool")

# Real flood places from the 2.4 checks must not sit under a mask.
chk <- st_transform(st_as_sf(do.call(rbind, lapply(cfg$hazards$observed$checks, as.data.frame)), coords = c("lon", "lat"),
                             crs = 4326), cfg$crs)
under <- sapply(seq_len(nrow(chk)), function(i)
  sum(as.numeric(st_area(st_intersection(st_geometry(masks), st_buffer(st_geometry(chk)[i], chk$radius_km[i] * 1000))))) / 1e6)
stopifnot(all(under < 1))

# Water within reach of a set of zones, as one geometry clipped to them.
clip_water <- function(w, zone) {
  w <- w[lengths(st_intersects(w, zone)) > 0]
  if (!length(w)) return(st_sfc(st_polygon(), crs = st_crs(zone)))
  st_intersection(st_union(w), zone)
}
polys <- function(g) {
  g <- g[!st_is_empty(g)]
  if (!length(g)) return(g)
  if (any(st_geometry_type(g) == "GEOMETRYCOLLECTION")) g <- st_collection_extract(g, "POLYGON")
  st_cast(g, "POLYGON")
}
share_in <- function(units, g, area) {
  p <- polys(g)
  if (!length(p)) return(rep(0, length(units)))
  x <- suppressWarnings(st_intersection(st_sf(k = seq_along(units), geometry = units), st_sf(geometry = p)))
  s <- tapply(as.numeric(st_area(x)), factor(x$k, levels = seq_along(units)), sum)
  s[is.na(s)] <- 0
  pmin(as.numeric(s) / area, 1)
}
near_flag <- function(units, g) {
  p <- polys(g)
  if (!length(p)) return(rep(FALSE, length(units)))
  lengths(st_is_within_distance(units, p, ex$near_m + 0.05)) > 0
}

res <- data.frame(asset_id = agr$asset_id, asset_type = agr$asset_type, pwsid = agr$pwsid, name = agr$name, county = agr$county)
for (e in ev_names) {
  col <- paste0("observed_", sub("^wy", "", e))
  w <- st_geometry(obs[obs$event == e, ])
  m_e <- masks[masks$event %in% c(e, "all"), ]
  raw <- agr[[col]]
  after <- raw
  under_types <- rep("", nrow(agr))

  # Points (wells, small systems) and sections: water within near_m; service areas: water inside.
  is_pt <- raw & agr$asset_type %in% c("public_well", "state_small_system")
  is_sec <- raw & agr$asset_type == "domestic_section"
  is_sa <- raw & agr$asset_type == "service_area"
  zu <- st_union(c(st_buffer(st_geometry(a)[is_pt | is_sec], ex$near_m + 1), st_geometry(a)[is_sa]))
  wz <- clip_water(w, zu)
  mask_u <- st_union(st_intersection(st_geometry(m_e), zu))
  clean <- if (length(mask_u) && !st_is_empty(mask_u)) st_difference(wz, mask_u) else wz

  pts <- st_geometry(a)[is_pt]
  stopifnot(all(near_flag(pts, wz)))
  after[is_pt] <- near_flag(pts, clean)

  secs <- st_geometry(a)[is_sec]
  sec_area <- as.numeric(st_area(secs))
  stopifnot(all(share_in(secs, st_buffer(wz, ex$near_m), sec_area) >= ex$area_min_share - 1e-4))
  after[is_sec] <- share_in(secs, st_buffer(clean, ex$near_m), sec_area) >= ex$area_min_share

  sas <- st_geometry(a)[is_sa]
  well_ok <- tapply(after[agr$asset_type == "public_well"], agr$pwsid[agr$asset_type == "public_well"], any)
  well_raw <- tapply(raw[agr$asset_type == "public_well"], agr$pwsid[agr$asset_type == "public_well"], any)
  sa_pws <- agr$pwsid[is_sa]
  sa_area <- as.numeric(st_area(sas))
  stopifnot(all(share_in(sas, wz, sa_area) >= ex$area_min_share - 1e-4 | well_raw[sa_pws] %in% TRUE))
  after[is_sa] <- share_in(sas, clean, sa_area) >= ex$area_min_share | well_ok[sa_pws] %in% TRUE

  # Which masks lie under the water that flags each asset.
  z <- st_geometry(a)
  z[is_pt | is_sec] <- st_buffer(z[is_pt | is_sec], ex$near_m)
  for (t in types) {
    mt <- m_e[m_e$type == t, ]
    if (!nrow(mt)) next
    wt <- polys(st_intersection(wz, st_union(st_geometry(mt))))
    if (!length(wt)) next
    hit <- which(raw)[lengths(st_intersects(z[raw], wt)) > 0]
    under_types[hit] <- ifelse(under_types[hit] == "", t, paste(under_types[hit], t, sep = ", "))
  }
  # A service area flagged through its wells also carries the masks under those wells' water.
  wl <- agr$asset_type == "public_well" & raw & under_types != ""
  for (k in which(is_sa)) {
    t <- unique(unlist(strsplit(c(under_types[k], under_types[wl & agr$pwsid == agr$pwsid[k]]), ", ")))
    under_types[k] <- paste(types[types %in% t], collapse = ", ")
  }
  # With no mask under its water nothing was removed near the asset, so its flag stands (guards against tiny geometric
  # differences at the area_min_share threshold).
  after[raw & under_types == ""] <- TRUE
  yr <- sub("^wy", "", e)
  res[[col]] <- raw
  res[[paste0(col, "_after_checks")]] <- after
  res[[paste0(col, "_masks")]] <- under_types
  res[[paste0("check_", yr)]] <- ifelse(raw & !after, paste0(yr, ": ", under_types), "")
}
obs_cols <- paste0("observed_", sub("^wy", "", ev_names))
any_raw <- Reduce(`|`, res[obs_cols])
any_after <- Reduce(`|`, res[paste0(obs_cols, "_after_checks")])
res$check_note <- apply(res[paste0("check_", sub("^wy", "", ev_names))], 1, function(r) paste(r[r != ""], collapse = "; "))
res$check <- ifelse(any_raw & !any_after, "confirm first", "")
write.csv(res, "outputs/observed_checks.csv", row.names = FALSE)

# Map: masks and the assets to confirm first.
ink <- "#0b0b0b"; ink2 <- "#52514e"
mcol <- c(snow = "#9ecae1", "dry lakebed" = "#d9c49a", "reservoir pool" = "#3182bd")
cf <- a[res$check == "confirm first", ]
png("outputs/maps/observed_checks.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
for (t in types) { g <- st_geometry(masks[masks$type == t, ]); if (length(g)) plot(g, col = mcol[t], border = NA, add = TRUE) }
plot(st_geometry(cf[st_geometry_type(cf) != "POINT", ]), col = NA, border = "#b2182b", lwd = 0.8, add = TRUE)
p <- cf[st_geometry_type(cf) == "POINT", ]
if (nrow(p)) plot(st_geometry(p), pch = 21, bg = "#b2182b", col = ink, cex = 0.7, lwd = 0.4, add = TRUE)
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = "#9a9893", cex = 0.85, text.col = ink, pch = c(15, 15, 15, 0), pt.cex = 1.8,
       col = c(mcol, "#b2182b"), legend = c(sprintf("Snow on %d+ days above %d m (either event)", ck$snow_min_days, ck$snow_min_elev_m), "Dry lakebed (NHD playa)",
                                            "Flood-control reservoir pool", sprintf("Confirm first (%d assets)", nrow(cf))))
title("Checks on the observed water: snow, dry lakebeds and reservoir pools", adj = 0, cex.main = 1.05, col.main = ink)
mtext("Confirm first: every observed flag of the asset rests on water in these areas. Flags are not removed.",
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

cat("\nMask area in the study area (km2):\n")
ma <- st_intersection(masks, st_union(st_geometry(study)))
print(aggregate(km2 ~ event + type, data.frame(st_drop_geometry(ma), km2 = as.numeric(st_area(ma)) / 1e6), sum), row.names = FALSE)
cat("\nAssets with observed water, and those whose every observed flag rests on masked water:\n")
print(data.frame(asset_type = names(table(res$asset_type)),
                 with_observed = as.vector(tapply(any_raw, res$asset_type, sum)),
                 confirm_first = as.vector(tapply(res$check == "confirm first", res$asset_type, sum))), row.names = FALSE)
for (yr in sub("^wy", "", ev_names)) {
  cat(sprintf("\n%s flags that do not survive, by mask:\n", yr))
  x <- res[[paste0("check_", yr)]]; print(table(sub("^[0-9]+: ", "", x[x != ""])))
}
cat("\nSystems to confirm first:\n")
print(res[res$check == "confirm first" & res$asset_type %in% c("service_area", "state_small_system"), c("asset_id", "name", "county", "check_note")],
      row.names = FALSE)
cat("\nWrote outputs/observed_checks.csv, data/hazards.gpkg (observed_check_masks) and outputs/maps/observed_checks.png\n")
