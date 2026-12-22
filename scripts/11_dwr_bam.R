# 2.2 DWR Best Available Maps (BAM): the state's composite 100-, 200- and 500-year floodplains for the buffered study
# area. BAM assembles FEMA maps (effective and preliminary), DWR awareness floodplains and USACE Comprehensive Study
# floodplains; each polygon keeps its source so later steps can count FEMA once. Writes data/hazards.gpkg (layer
# "dwr_bam") and outputs/bam_area_by_return_period.csv (area by return period and source for each county and the
# buffer, and the 100-year area outside FEMA's 1% zone from 2.1). Map: outputs/maps/dwr_bam.png.
source("R/spatial.R")
library(httr)
options(width = 140)

cfg <- config::get()
h <- cfg$hazards
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
study <- st_read("data/study_area.gpkg", "study_area", quiet = TRUE)
fema <- st_read("data/hazards.gpkg", "fema_nfhl", quiet = TRUE)

# Download: floodplains intersecting the study area's bounding box, in pages of 50 with retries (as for the NFHL),
# saved as served (GeoJSON, lon/lat) and zipped (data-raw/*.zip is not in git; provenance keeps the checksum).
q_url <- paste0(h$bam_url, "/query")
q <- list(where = "1=1", geometry = paste(st_bbox(st_transform(study, 4326)), collapse = ","),
          geometryType = "esriGeometryEnvelope", inSR = 4326, spatialRel = "esriSpatialRelIntersects")
n_server <- jsonlite::fromJSON(content(RETRY("GET", q_url, timeout(300), times = 3,
                                             query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
page_size <- 50
pages <- file.path(tempdir(), sprintf("dwr_bam_%03d.geojson", seq_len(ceiling(n_server / page_size))))
for (i in seq_along(pages)) {
  r <- RETRY("GET", q_url, timeout(600), times = 3, query = c(q, outFields = "OBJECTID,FloodZone,FLD_ZONE,Group_,County",
                                                             orderByFields = "OBJECTID", resultOffset = (i - 1) * page_size,
                                                             resultRecordCount = page_size, outSR = 4326, f = "geojson"))
  stop_for_status(r)
  writeBin(content(r, "raw"), pages[i])
}
raw <- "dwr_bam_floodplains.zip"
unlink(file.path("data-raw", raw))
zip(file.path("data-raw", raw), pages, flags = "-jq")
b <- do.call(rbind, lapply(pages, function(p) suppressMessages(read_layer(p))))
if (nrow(b) != n_server || anyDuplicated(b$OBJECTID)) stop("downloaded ", nrow(b), " floodplains; the server counts ", n_server)
log_provenance("DWR Best Available Maps (State Geoportal Flood_Risk_State), 100/200/500-year composite, study area bounding box; 50-record pages, zipped",
               sprintf("%s?%s", q_url, paste(names(q), q, sep = "=", collapse = "&")), raw, nrow(b))

# Return period from FloodZone; FEMA zone D (no FloodZone) is undetermined. Any other value stops the script.
fz <- trimws(b$FloodZone); fz[is.na(fz)] <- ""
b$return_period <- unname(c("100" = "100", "200" = "200", "500" = "500")[fz])
b$return_period[fz == "" & trimws(b$FLD_ZONE) %in% "D"] <- "undetermined"
if (anyNA(b$return_period)) {
  print(unique(st_drop_geometry(b[is.na(b$return_period), c("FloodZone", "FLD_ZONE", "Group_")])))
  stop("unclassified floodplains")
}

# Clip to the study area and keep polygon parts.
b <- st_intersection(b, st_geometry(study))
b <- st_collection_extract(b, "POLYGON", warn = FALSE)
b <- b[!st_is_empty(b), ]
bam <- st_sf(return_period = b$return_period, source = b$Group_, fld_zone = trimws(b$FLD_ZONE), county_attr = trimws(b$County),
             geometry = st_geometry(b))
write_layer(bam, "hazards.gpkg", "dwr_bam")

# Area by return period and source in each county and in the buffer outside them, and the BAM 100-year area that lies
# outside FEMA's 1% zone (2.1).
regions <- c(split(st_geometry(counties), counties$NAME),
             list(buffer = st_difference(st_geometry(study), st_union(st_geometry(counties)))))
km2 <- function(g) sum(as.numeric(st_area(g))) / 1e6
groups <- split(st_geometry(bam), paste(bam$return_period, bam$source, sep = " | "))
groups <- lapply(groups, st_union)
fema1 <- st_union(st_geometry(fema)[fema$hazard_class == "1pct"])
rp_union <- lapply(split(st_geometry(bam), bam$return_period), st_union)
area <- do.call(rbind, lapply(names(regions), function(rn) {
  rg <- regions[[rn]]
  a <- vapply(groups, function(g) km2(st_intersection(g, rg)), numeric(1))
  out <- data.frame(region = rn, return_period = sub(" \\|.*", "", names(a)), source = sub(".*\\| ", "", names(a)),
                    area_km2 = round(a, 1))
  extra <- data.frame(region = rn, return_period = c(names(rp_union), "100"),
                      source = c(rep("all sources", length(rp_union)), "all sources, outside FEMA 1% (2.1)"),
                      area_km2 = round(c(vapply(rp_union, function(g) km2(st_intersection(g, rg)), numeric(1)),
                                         km2(st_intersection(st_difference(rp_union[["100"]], fema1), rg))), 1))
  rbind(out[out$area_km2 > 0, ], extra)
}))
write.csv(area, "outputs/bam_area_by_return_period.csv", row.names = FALSE)

# Map: 100-year by source, 200- and 500-year, and zone D, over the study area.
bam$map_class <- ifelse(bam$return_period == "100" & grepl("^FEMA", bam$source), "100-year, FEMA",
                 ifelse(bam$return_period == "100", "100-year, DWR awareness or USACE",
                 ifelse(bam$return_period == "200", "200-year (USACE)",
                 ifelse(bam$return_period == "500", "500-year", "Undetermined (FEMA D)"))))
col <- c("500-year" = "#c6dbef", "Undetermined (FEMA D)" = "#eb6834", "100-year, FEMA" = "#08519c",
         "100-year, DWR awareness or USACE" = "#7b3294", "200-year (USACE)" = "#41ab5d")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/dwr_bam.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(study), col = "#f4f3ef", border = muted, lwd = 0.8)
for (k in names(col)) if (any(bam$map_class == k)) plot(st_union(st_geometry(bam)[bam$map_class == k]), col = col[k], border = NA, add = TRUE)
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
shown <- names(col)[names(col) %in% bam$map_class]
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = col[shown], legend = shown)
title("DWR Best Available Maps (BAM), study area", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("State Geoportal Flood_Risk_State composite, downloaded %s; three counties and a 20 km buffer", Sys.Date()),
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS, every polygon has a return period and source; provenance row.
check <- st_read("data/hazards.gpkg", "dwr_bam", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(bam), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)), !anyNA(check$return_period),
          !anyNA(check$source), raw %in% prov$file_name, !anyDuplicated(prov$file_name))

# Summary.
cat(sprintf("\n%d BAM floodplains in the bounding box; %d polygon parts inside the study area.\n", n_server, nrow(bam)))
cat("\nPolygon parts by return period and source:\n")
print(table(bam$source, factor(bam$return_period, c("100", "200", "500", "undetermined"))))
cat("\nArea by return period (km2, footprint of all sources together), each county and the buffer:\n")
print(xtabs(area_km2 ~ region + factor(return_period, c("100", "200", "500", "undetermined")), area[area$source == "all sources", ]))
cat("\n100-year area (km2): all BAM sources, and the part outside FEMA's 1% zone from 2.1:\n")
x <- area[area$return_period == "100" & grepl("all sources", area$source), ]
print(reshape(x[, c("region", "source", "area_km2")], idvar = "region", timevar = "source", direction = "wide"), row.names = FALSE)
cat("\nWrote data/hazards.gpkg (dwr_bam), outputs/bam_area_by_return_period.csv and outputs/maps/dwr_bam.png\n")
