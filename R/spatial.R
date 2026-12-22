# Spatial helpers: read layers into the project CRS, write cleaned layers to data/, and log raw downloads.
library(sf)

# Read a vector layer, drop any Z or M values, reproject to the config CRS, and repair invalid geometries, reporting
# what was repaired. Extra arguments go to st_read (e.g. query = "SELECT ... WHERE ...").
read_layer <- function(dsn, layer = NULL, ..., crs = config::get("crs")) {
  x <- if (is.null(layer)) st_read(dsn, quiet = TRUE, ...) else st_read(dsn, layer, quiet = TRUE, ...)
  if (is.na(st_crs(x))) stop(dsn, " has no CRS")
  # Layers are 2D; Z/M values mixed across rings (as in the BAM GeoJSON) break rings in reprojection and repair.
  x <- st_transform(st_zm(x, drop = TRUE, what = "ZM"), crs)

  # Validity is checked after reprojection, in the planar CRS the project works in. NA means corrupt geometry.
  valid <- st_is_valid(x)
  bad <- which(is.na(valid) | !valid)
  if (length(bad)) {
    reasons <- st_is_valid(x[bad, ], reason = TRUE)
    st_geometry(x)[bad] <- st_make_valid(st_geometry(x)[bad])
    if (!all(st_is_valid(x))) stop(dsn, ": geometries still invalid after st_make_valid")
    reasons <- table(sub("\\[.*", "", reasons))
    message(basename(dsn), ": repaired ", length(bad), " of ", nrow(x), " geometries (",
            paste(names(reasons), reasons, sep = " x", collapse = "; "), ")")
  } else {
    message(basename(dsn), ": ", nrow(x), " features, all geometries valid")
  }
  x
}

# Write a layer to data/<gpkg>, replacing the layer if it exists. Refuses layers off the config CRS or with invalid geometry.
write_layer <- function(x, gpkg, layer) {
  stopifnot(st_crs(x) == st_crs(config::get("crs")), all(st_is_valid(x)))
  path <- file.path("data", gpkg)
  st_write(x, path, layer, append = FALSE, quiet = TRUE)
  invisible(path)
}

# Add or replace (keyed by file name) the provenance row for a raw file saved in data-raw/.
log_provenance <- function(dataset, source_url, file_name, n_records, prov_path = "data-raw/provenance.csv") {
  prov <- read.csv(prov_path, colClasses = c(rep("character", 5), "integer"))
  row <- data.frame(dataset, source_url, access_date = format(Sys.Date()), file_name,
                    checksum = unname(tools::md5sum(file.path("data-raw", file_name))),
                    n_records = as.integer(n_records))
  write.csv(rbind(prov[prov$file_name != file_name, ], row), prov_path, row.names = FALSE)
  invisible(row)
}

# Share of each section's area within dist metres of the mapped flood zones (hazard_set layers): near_1pct for the 1%
# annual chance zones (FEMA 1% or DWR awareness), near_any with FEMA's 0.2% zone added. Used by the testing list (23, 24).
flood_zone_shares <- function(sections, hazards, dist) {
  s <- st_sf(k = seq_len(nrow(sections)), geometry = st_geometry(sections)); zone <- st_buffer(st_union(st_geometry(s)), dist + 1)
  area <- as.numeric(st_area(s))
  near <- lapply(c("fema_1pct", "fema_0.2pct", "dwr_awareness_100yr"), function(id)
    st_buffer(st_intersection(st_geometry(hazards)[hazards$layer_id == id], zone), dist))
  names(near) <- c("fema1", "fema02", "dwr")
  share <- function(...) {
    g <- st_union(do.call(c, list(...)))
    if (any(st_geometry_type(g) == "GEOMETRYCOLLECTION")) g <- st_collection_extract(g, "POLYGON")
    x <- suppressWarnings(st_intersection(s, st_sf(geometry = st_cast(st_cast(g, "MULTIPOLYGON"), "POLYGON"))))
    a <- tapply(as.numeric(st_area(x)), factor(x$k, levels = s$k), sum); a[is.na(a)] <- 0
    pmin(as.numeric(a) / area, 1)
  }
  data.frame(fema_1pct = share(near$fema1), dwr = share(near$dwr), near_1pct = share(near$fema1, near$dwr), near_any = share(near$fema02, near$dwr))
}

# CAL FIRE damage inspections after the 2023 Tulare County flood (config: testing$ground_check): location, damage level
# and structure type only. Downloaded once with provenance; structures that inspectors could not reach are left out.
flood_inspections <- function(cfg) {
  g <- cfg$testing$ground_check; raw <- "data-raw/calfire_dins_tulare_2023.geojson"
  if (!file.exists(raw)) {
    u <- paste0(g$service_url, "/query?where=1%3D1&outFields=OBJECTID,DAMAGE,STRUCTURETYPE&orderByFields=OBJECTID&outSR=4326&f=geojson")
    download.file(u, raw, quiet = TRUE, mode = "wb")
    log_provenance("CAL FIRE damage inspections, 2023 Tulare flooding incident (location, damage level, structure type)", g$service_url,
                   basename(raw), nrow(st_read(raw, quiet = TRUE)))
  }
  p <- st_transform(st_read(raw, quiet = TRUE), cfg$crs)
  stopifnot(nrow(p) == g$n_expected, !anyDuplicated(p$OBJECTID))
  p <- p[p$DAMAGE != "Inaccessible", ]
  p$damaged <- p$DAMAGE != "No Damage"; p$major <- grepl("^(Major|Destroyed)", p$DAMAGE)
  p$home <- grepl("Residence|Mobile Home", p$STRUCTURETYPE)
  p
}

# Every map uses Times New Roman: opens the png device as usual, then sets the font.
png <- function(...) {
  grDevices::png(...)
  graphics::par(family = "Times New Roman")
}

# Communities: sections grouped by nearest Census place, one row each. x has one row per section with nearest_place, county,
# domestic_wells, tier, near_high and near_any (share of the section in or near the high-risk zone, or either zone), dac and
# flood_damage_2023. A community takes the tier of its highest section. Its share counts every well nearest it, on the list
# or not: expected wells in or near the zone (high-risk for tier 1, either zone otherwise) over all its wells.
community_table <- function(x) {
  tiers <- c("1", "2", "known damage")
  a <- do.call(rbind, lapply(split(x, x$nearest_place), function(g) {
    t <- tiers[tiers %in% g$tier][1]; on <- g$tier %in% tiers
    near <- sum((if (t %in% "1") g$near_high else g$near_any) * g$domestic_wells)
    data.frame(tier = t, nearest_place = g$nearest_place[1], county = paste(sort(unique(g$county)), collapse = ", "),
               share = near / sum(g$domestic_wells), wells = sum(g$domestic_wells), wells_near = near, sections = sum(on),
               tier_1_sections = sum(g$tier == "1"), tier_2_sections = sum(g$tier == "2"), known_damage_sections = sum(g$tier == "known damage"),
               dac_sections = sum(on & g$dac == "yes"), damage_sections = sum(g$flood_damage_2023 == "damage found"))
  }))
  a <- a[!is.na(a$tier), ]
  a$rank <- ave(-a$share, a$tier, FUN = function(v) rank(round(v, 6), ties.method = "min"))
  a <- a[order(match(a$tier, tiers), a$rank, a$nearest_place), ]
  rownames(a) <- NULL
  a
}
