# 2.1 FEMA flood zones: NFHL flood hazard zones for the buffered study area, in four classes: 1% annual chance (the
# special flood hazard area: zones A, AE, AH, AO), 0.2% annual chance (shaded zone X: 0.2% chance, 1% chance less than
# a foot deep, and areas behind levees), minimal (unshaded zone X) and undetermined (zone D). Ground with no NFHL
# polygon is unmapped. Writes data/hazards.gpkg (layer "fema_nfhl") and outputs/fema_area_by_class.csv (area by class
# for each county and the buffer outside them). Map: outputs/maps/fema_zones.png.
source("R/spatial.R")
library(httr)
options(width = 140)

cfg <- config::get()
h <- cfg$hazards
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
study <- st_read("data/study_area.gpkg", "study_area", quiet = TRUE)

# Download: flood hazard zones intersecting the study area's bounding box, in pages of 50 (larger pages can exceed the
# server's response limit and fail with HTTP 500), saved as served (GeoJSON, lon/lat) and zipped (data-raw/*.zip is not
# in git; provenance keeps the checksum).
zones_url <- paste0(h$nfhl_url, "/28/query")
q <- list(where = "1=1", geometry = paste(st_bbox(st_transform(study, 4326)), collapse = ","),
          geometryType = "esriGeometryEnvelope", inSR = 4326, spatialRel = "esriSpatialRelIntersects")
n_server <- jsonlite::fromJSON(content(GET(zones_url, query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
page_size <- 50
pages <- file.path(tempdir(), sprintf("fema_nfhl_zones_%03d.geojson", seq_len(ceiling(n_server / page_size))))
for (i in seq_along(pages)) {
  r <- RETRY("GET", zones_url, timeout(600), times = 3, query = c(q, outFields = "OBJECTID,DFIRM_ID,FLD_AR_ID,FLD_ZONE,ZONE_SUBTY,SFHA_TF",
                                              orderByFields = "OBJECTID", resultOffset = (i - 1) * page_size,
                                              resultRecordCount = page_size, outSR = 4326, f = "geojson"))
  stop_for_status(r)
  writeBin(content(r, "raw"), pages[i])
}
raw <- "fema_nfhl_flood_zones.zip"
unlink(file.path("data-raw", raw))
zip(file.path("data-raw", raw), pages, flags = "-jq")
z <- do.call(rbind, lapply(pages, function(p) suppressMessages(read_layer(p))))
if (nrow(z) != n_server || anyDuplicated(z$OBJECTID)) stop("downloaded ", nrow(z), " zones; the server counts ", n_server)
log_provenance("FEMA NFHL flood hazard zones (S_FLD_HAZ_AR), study area bounding box; 50-record pages, zipped",
               sprintf("%s?%s", zones_url, paste(names(q), q, sep = "=", collapse = "&")), raw, nrow(z))

# Classes (any zone not listed stops the script).
z$hazard_class <- ifelse(z$SFHA_TF == "T", "1pct",
                  ifelse(z$FLD_ZONE == "X" & z$ZONE_SUBTY %in% c("0.2 PCT ANNUAL CHANCE FLOOD HAZARD", "1 PCT DEPTH LESS THAN 1 FOOT",
                                                                 "AREA WITH REDUCED FLOOD RISK DUE TO LEVEE"), "0.2pct",
                  ifelse(z$FLD_ZONE == "X" & z$ZONE_SUBTY %in% "AREA OF MINIMAL FLOOD HAZARD", "minimal",
                  ifelse(z$FLD_ZONE == "D", "undetermined", NA))))
if (anyNA(z$hazard_class)) {
  print(unique(st_drop_geometry(z[is.na(z$hazard_class), c("FLD_ZONE", "ZONE_SUBTY", "SFHA_TF")])))
  stop("unclassified zones")
}

# Clip to the study area and keep polygon parts.
z <- st_intersection(z, st_geometry(study))
z <- st_collection_extract(z, "POLYGON", warn = FALSE)
z <- z[!st_is_empty(z), ]
fema <- st_sf(dfirm_id = z$DFIRM_ID, fld_ar_id = z$FLD_AR_ID, fld_zone = z$FLD_ZONE, zone_subty = z$ZONE_SUBTY,
              hazard_class = z$hazard_class, geometry = st_geometry(z))
write_layer(fema, "hazards.gpkg", "fema_nfhl")

# Area by class in each county and in the buffer outside the counties; unmapped is ground with no NFHL polygon.
classes <- c("1pct", "0.2pct", "minimal", "undetermined")
cls <- lapply(setNames(classes, classes), function(k) st_union(st_geometry(fema)[fema$hazard_class == k]))
covered <- st_union(st_geometry(fema))
regions <- c(split(st_geometry(counties), counties$NAME),
             list(buffer = st_difference(st_geometry(study), st_union(st_geometry(counties)))))
km2 <- function(g) sum(as.numeric(st_area(g))) / 1e6
area <- do.call(rbind, lapply(names(regions), function(rn) {
  rg <- regions[[rn]]
  a <- c(vapply(cls, function(g) km2(st_intersection(g, rg)), numeric(1)), unmapped = km2(st_difference(rg, covered)))
  data.frame(region = rn, class = names(a), area_km2 = round(a, 1), share_pct = round(100 * a / km2(rg), 2))
}))
write.csv(area, "outputs/fema_area_by_class.csv", row.names = FALSE)

# Effective dates of the FIRM panels for each flood map in the study area.
pan <- content(GET(paste0(h$nfhl_url, "/3/query"), query = list(
  where = sprintf("DFIRM_ID IN (%s)", paste0("'", unique(fema$dfirm_id), "'", collapse = ",")),
  outStatistics = '[{"statisticType":"min","onStatisticField":"EFF_DATE","outStatisticFieldName":"first"},{"statisticType":"max","onStatisticField":"EFF_DATE","outStatisticFieldName":"latest"}]',
  groupByFieldsForStatistics = "DFIRM_ID", f = "json")), "text")
pan <- jsonlite::fromJSON(pan)$features$attributes
pan[c("first", "latest")] <- lapply(pan[c("first", "latest")], function(x) as.Date(as.POSIXct(x / 1000, origin = "1970-01-01", tz = "UTC")))

# Map: classes over the study area; unmapped ground in grey.
col <- c("1pct" = "#08519c", "0.2pct" = "#6baed6", minimal = "#f4f3ef", undetermined = "#eb6834", unmapped = "#bdbdbd")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/fema_zones.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(study), col = col["unmapped"], border = muted, lwd = 0.8)
for (k in classes) plot(cls[[k]], col = col[k], border = NA, add = TRUE)
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = col,
       legend = c("1% annual chance (A, AE, AH, AO)", "0.2% annual chance (shaded X)", "Minimal (unshaded X)",
                  "Undetermined (D)", "No NFHL polygon"))
title("FEMA flood zones (NFHL), study area", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("FEMA National Flood Hazard Layer, downloaded %s; three counties and a 20 km buffer", Sys.Date()),
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS, every zone classed; provenance row present; each region's
# classes and unmapped area add up to its area.
check <- st_read("data/hazards.gpkg", "fema_nfhl", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(fema), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)), !anyNA(check$hazard_class),
          raw %in% prov$file_name, !anyDuplicated(prov$file_name), all(abs(tapply(area$share_pct, area$region, sum) - 100) < 1))

# Summary.
cat(sprintf("\n%d NFHL zones in the bounding box; %d polygon parts from %d flood maps inside the study area.\n",
            n_server, nrow(fema), length(unique(fema$dfirm_id))))
cat("\nArea by class (km2), each county and the buffer outside them:\n")
print(xtabs(area_km2 ~ region + factor(class, c(classes, "unmapped")), area))
cat("\nShare of each region (%):\n")
print(xtabs(share_pct ~ region + factor(class, c(classes, "unmapped")), area))
cat("\nZone types in the 0.2% class (polygon parts):\n")
print(table(fema$zone_subty[fema$hazard_class == "0.2pct"]))
cat("\nFIRM panel effective dates by flood map:\n")
print(pan[order(pan$DFIRM_ID), ], row.names = FALSE)
cat("\nWrote data/hazards.gpkg (fema_nfhl), outputs/fema_area_by_class.csv and outputs/maps/fema_zones.png\n")
