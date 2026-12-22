# P0.2 study area: download the Census county boundary file with tigris and keep the zip unedited in data-raw/
# with a provenance row, dissolve Kern, Kings and Tulare, buffer by config's buffer_km, and write
# data/study_area.gpkg (layers "counties" and "study_area", EPSG:3310). Maps the result with the 8 Project 1
# gauges to outputs/maps/study_area.png; gauge coordinates come from readNWISsite, also saved with provenance.
source("R/read_sites.R")
source("R/spatial.R")
library(dataRetrieval)

cfg <- config::get()
sa <- cfg$study_area
geoids <- vapply(sa$counties, `[[`, "", "geoid")

# tigris downloads the national county zip; a fresh session cache with keep_zipped_shapefile keeps the zip.
cache <- file.path(tempdir(), "tigris")
Sys.setenv(TIGRIS_CACHE_DIR = cache)
options(tigris_use_cache = TRUE)
invisible(tigris::counties(cb = TRUE, resolution = sa$boundary_resolution, year = sa$boundary_year,
                           keep_zipped_shapefile = TRUE, refresh = TRUE, progress_bar = FALSE))
zip_name <- basename(sa$boundary_url)
if (!file.exists(file.path(cache, zip_name))) stop("tigris did not download ", zip_name, "; check boundary_url in config.yml")
invisible(file.copy(file.path(cache, zip_name), file.path("data-raw", zip_name), overwrite = TRUE))

dsn <- file.path("/vsizip", "data-raw", zip_name)
shp <- st_layers(dsn)
log_provenance(sprintf("Census cartographic boundary counties, %s, 1:%s (national)", sa$boundary_year, sa$boundary_resolution),
               sa$boundary_url, zip_name, shp$features)

# All California counties: the three study counties, plus their neighbours for the area summary and map.
ca <- read_layer(dsn, query = sprintf("SELECT GEOID, NAME FROM \"%s\" WHERE STATEFP = '06'", shp$name))
counties <- ca[match(geoids, ca$GEOID), ]
stopifnot(identical(counties$GEOID, geoids))

# Dissolve, then buffer in metres (EPSG:3310).
county_union <- st_union(counties)
study_area <- st_sf(buffer_km = sa$buffer_km, geometry = st_buffer(county_union, sa$buffer_km * 1000))
# The buffer ring outside the three counties, split by the county it falls in.
ring <- st_difference(st_geometry(study_area), county_union)
neighbours <- st_intersection(st_set_agr(ca[!ca$GEOID %in% geoids, ], "constant"), ring)

write_layer(counties, "study_area.gpkg", "counties")
write_layer(study_area, "study_area.gpkg", "study_area")

# Project 1 gauges. Decimal coordinates are NAD83 for every site (asserted), so EPSG:4269.
sites <- read_sites(cfg)
meta <- readNWISsite(sites$site_no)
write.csv(meta, "data-raw/usgs_site_info.csv", row.names = FALSE)
log_provenance("USGS site information (expanded), Project 1 gauges", attr(meta, "url"), "usgs_site_info.csv", nrow(meta))
stopifnot(setequal(meta$site_no, sites$site_no), all(meta$dec_coord_datum_cd == "NAD83"))
gauges <- merge(sites[, c("site_no", "name", "group")], meta[, c("site_no", "dec_long_va", "dec_lat_va")])
gauges <- st_transform(st_as_sf(gauges, coords = c("dec_long_va", "dec_lat_va"), crs = 4269), cfg$crs)

# Map: neighbouring counties for context, study counties, buffered outline, gauges by group.
dir.create("outputs/maps", showWarnings = FALSE)
groups <- c(uncontrolled = "Uncontrolled creek", above_dam = "Above dam", below_dam = "Below dam")
group_col <- c(uncontrolled = "#2a78d6", above_dam = "#eb6834", below_dam = "#1baf7a")
group_pch <- c(uncontrolled = 21, above_dam = 24, below_dam = 25)
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"

png("outputs/maps/study_area.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
bb <- st_bbox(study_area)
plot(st_geometry(ca), xlim = bb[c(1, 3)], ylim = bb[c(2, 4)], col = "white", border = muted, lwd = 0.6)
plot(st_geometry(counties), col = "#eceae4", border = ink2, lwd = 1, add = TRUE)
text(st_coordinates(st_point_on_surface(st_geometry(counties))), labels = toupper(counties$NAME), col = ink2, cex = 1, font = 2)
text(st_coordinates(st_point_on_surface(st_geometry(neighbours))), labels = neighbours$NAME, col = muted, cex = 0.8)
plot(st_geometry(study_area), col = NA, border = ink, lwd = 1.6, lty = 2, add = TRUE)
plot(st_geometry(gauges), pch = group_pch[gauges$group], bg = group_col[gauges$group], col = "white",
     cex = 1.5, lwd = 1, add = TRUE)
# Labels to the right, except 11197800, which would collide with 11192501.
text(st_coordinates(gauges), labels = gauges$site_no, pos = ifelse(gauges$site_no == "11197800", 2, 4),
     offset = 0.6, cex = 0.7, col = ink)
# 50 km scale bar in the empty top-left corner.
x0 <- bb[["xmin"]] + 15000; y0 <- bb[["ymax"]] - 15000
segments(x0, y0, x0 + 50000, y0, lwd = 3, col = ink, lend = 1)
text(x0 + 25000, y0, "50 km", pos = 3, cex = 0.8, col = ink)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink,
       legend = c(groups, "Study counties", sprintf("Study area (%g km buffer)", sa$buffer_km)),
       pch = c(group_pch, 22, NA), pt.bg = c(group_col, "#eceae4", NA), col = c(rep("white", 3), ink2, ink),
       pt.cex = c(1.4, 1.4, 1.4, 2, NA), lty = c(NA, NA, NA, NA, 2), lwd = c(NA, NA, NA, NA, 1.6))
title("Study area: Kern, Kings and Tulare counties with Project 1 gauges", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("Census cartographic boundary counties %s (1:%s); California Albers (EPSG:%s)",
              sa$boundary_year, sa$boundary_resolution, cfg$crs), side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: read the GeoPackage back; layers are valid and in the config CRS; provenance rows present.
check <- lapply(setNames(nm = c("counties", "study_area")), function(l) st_read("data/study_area.gpkg", l, quiet = TRUE))
prov <- read.csv("data-raw/provenance.csv")
stopifnot(
  nrow(check$counties) == 3, nrow(check$study_area) == 1,
  all(vapply(check, function(x) st_crs(x)$epsg == cfg$crs && all(st_is_valid(x)), NA)),
  c(zip_name, "usgs_site_info.csv") %in% prov$file_name, !anyDuplicated(prov$file_name),
  file.exists("outputs/maps/study_area.png")
)

# Summary: areas, how the buffer splits across neighbouring counties, gauges inside, and the lon/lat bounding box.
km2 <- function(x) as.numeric(sum(st_area(x))) / 1e6
by_county <- data.frame(county = neighbours$NAME, km2 = round(as.numeric(st_area(neighbours)) / 1e6))
cat("\nCounty areas (km2):\n")
print(data.frame(county = counties$NAME, km2 = round(as.numeric(st_area(counties)) / 1e6)), row.names = FALSE)
cat(sprintf("\nDissolved counties: %.0f km2. Buffered study area (%g km): %.0f km2, adds %.0f km2 (%.0f%%).\n",
            km2(county_union), sa$buffer_km, km2(study_area), km2(ring), 100 * km2(ring) / km2(county_union)))
cat("Buffer ring by county (km2; the rest is outside California):\n")
print(by_county[order(-by_county$km2), ], row.names = FALSE)
cat("\nGauges inside the three counties:", sum(lengths(st_intersects(gauges, counties)) > 0), "of", nrow(gauges), "\n")
cat("Study area bounding box, lon/lat (NAD83):", round(st_bbox(st_transform(study_area, 4269)), 4), "\n")
cat("\nWrote data/study_area.gpkg (counties, study_area) and outputs/maps/study_area.png; provenance has", nrow(prov), "rows\n")
