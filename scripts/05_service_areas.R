# 1.1 Water system service areas: download the SWRCB Division of Drinking Water service area boundaries (SABL) that
# intersect the three counties' bounding box, keep one polygon per system (the water service area where a district
# also has a jurisdictional boundary), keep systems with at
# least min_share_in_counties of their area inside the three counties, and write data/assets.gpkg (layer
# "service_areas", EPSG:3310). Coverage check against EPA's federal inventory (SDWIS) of active systems based in the
# three counties: systems with no boundary are listed in outputs/service_areas_no_boundary.csv for 1.2 and 1.5.
# Contact names, emails and phone numbers are not downloaded (SABL) or not kept (SDWIS). Map:
# outputs/maps/service_areas.png.
source("R/spatial.R")
library(httr)

cfg <- config::get()
a <- cfg$assets
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
prefixes <- vapply(cfg$study_area$counties, `[[`, "", "pwsid_prefix")

# SABL: one query for every system intersecting the counties' bounding box, saved as served (GeoJSON, lon/lat).
fields <- c("SABL_PWSID", "WATER_SYSTEM_NAME", "FEDERAL_CLASSIFICATION", "POPULATION", "SERVICE_CONNECTIONS",
            "OWNER_TYPE_CODE", "BOUNDARY_TYPE", "VERIFIED_STATUS", "DT_VERIFIED", "COUNTY", "REGULATING_AGENCY",
            "ACTIVITY_STATUS_CD", "LAST_EDITED_DATE")
q <- list(where = "1=1", geometry = paste(st_bbox(st_transform(counties, 4326)), collapse = ","),
          geometryType = "esriGeometryEnvelope", inSR = 4326, spatialRel = "esriSpatialRelIntersects")
n_server <- jsonlite::fromJSON(content(GET(paste0(a$service_areas_url, "/query"),
                                           query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
r <- GET(paste0(a$service_areas_url, "/query"), timeout(300),
         query = c(q, outFields = paste(fields, collapse = ","), outSR = 4326, f = "geojson"))
stop_for_status(r)
raw_sa <- "swrcb_service_areas.geojson"
writeBin(content(r, "raw"), file.path("data-raw", raw_sa))
x <- read_layer(file.path("data-raw", raw_sa))
if (nrow(x) != n_server) stop("downloaded ", nrow(x), " features; the server counts ", n_server)
log_provenance("SWRCB DDW drinking water system area boundaries (SABL), systems intersecting the three-county bounding box",
               r$url, raw_sa, nrow(x))
stopifnot(all(trimws(x$ACTIVITY_STATUS_CD) == "A"))

# Systems with any polygon touching the three counties; the rest of the bounding box is not needed.
x <- x[x$SABL_PWSID %in% x$SABL_PWSID[lengths(st_intersects(x, counties)) > 0], ]

# One polygon per system. A district with both a water service area and a (larger) jurisdictional boundary keeps
# the service area; a system with only a jurisdictional boundary keeps that, and boundary_type says so.
x <- st_cast(st_collection_extract(x, "POLYGON", warn = FALSE), "MULTIPOLYGON")
multi <- unique(x$SABL_PWSID[duplicated(x$SABL_PWSID)])
for (id in multi) {
  if (!setequal(x$BOUNDARY_TYPE[x$SABL_PWSID == id], c("Water Service Area", "Jurisdictional")) || sum(x$SABL_PWSID == id) != 2) {
    stop(id, " has polygons other than one service area and one jurisdictional boundary")
  }
}
x <- x[order(x$SABL_PWSID, x$BOUNDARY_TYPE != "Water Service Area"), ]
x <- x[!duplicated(x$SABL_PWSID), ]

# ArcGIS returns dates as milliseconds since 1970 (UTC); DDW records them at local midnight.
esri_date <- function(ms) as.Date(as.POSIXct(ms / 1000, tz = "UTC"), tz = "America/Los_Angeles")

# Share of each system's area inside the three counties, and the county holding most of it.
pieces <- st_intersection(st_set_agr(x[, "SABL_PWSID"], "constant"), st_set_agr(counties[, "NAME"], "constant"))
pieces$km2 <- as.numeric(st_area(pieces)) / 1e6
by_county <- aggregate(km2 ~ SABL_PWSID + NAME, st_drop_geometry(pieces), sum)
by_county <- by_county[order(by_county$SABL_PWSID, -by_county$km2), ]
x$area_km2 <- as.numeric(st_area(x)) / 1e6
inside <- tapply(by_county$km2, by_county$SABL_PWSID, sum)[x$SABL_PWSID]
x$share_in_counties <- ifelse(is.na(inside), 0, inside / x$area_km2)
x$county <- by_county$NAME[!duplicated(by_county$SABL_PWSID)][match(x$SABL_PWSID, unique(by_county$SABL_PWSID))]

keep <- x$share_in_counties >= a$min_share_in_counties
outside_based <- keep & !substr(x$SABL_PWSID, 1, 4) %in% prefixes
dropped <- x[!keep & x$share_in_counties > 0, ]
sa <- x[keep, ]
sa <- st_sf(pwsid = sa$SABL_PWSID, name = sa$WATER_SYSTEM_NAME, system_type = tolower(sa$FEDERAL_CLASSIFICATION),
            population = sa$POPULATION, service_connections = sa$SERVICE_CONNECTIONS, owner_type = trimws(sa$OWNER_TYPE_CODE),
            boundary_type = sa$BOUNDARY_TYPE, verified_status = sa$VERIFIED_STATUS, date_verified = esri_date(sa$DT_VERIFIED),
            county = sa$county, ddw_county = tools::toTitleCase(tolower(sa$COUNTY)), regulating_agency = sa$REGULATING_AGENCY,
            area_km2 = round(sa$area_km2, 3), share_in_counties = round(sa$share_in_counties, 3),
            geometry = st_geometry(sa))
write_layer(sa, "assets.gpkg", "service_areas")

# SDWIS: active systems whose PWSID starts with a study county's prefix. Contact fields are dropped before saving.
sdwis_cols <- c("pwsid", "pws_name", "pws_type_code", "pws_activity_code", "population_served_count",
                "service_connections_count", "gw_sw_code", "owner_type_code", "is_school_or_daycare_ind", "is_wholesaler_ind")
urls <- sprintf("%s/PWSID/BEGINNING/%s/PWS_ACTIVITY_CODE/=/A/CSV", a$sdwis_url, prefixes)
sdwis <- do.call(rbind, lapply(urls, function(u) {
  r <- GET(u, timeout(300))
  stop_for_status(r)
  read.csv(text = content(r, "text", encoding = "UTF-8"), colClasses = "character")[sdwis_cols]
}))
raw_sdwis <- "sdwis_water_systems.csv"
write.csv(sdwis, file.path("data-raw", raw_sdwis), row.names = FALSE)
log_provenance(sprintf("EPA SDWIS active public water systems, PWSID prefixes %s (contact columns not kept)",
                       paste(prefixes, collapse = ", ")),
               sprintf("%s/PWSID/BEGINNING/{%s}/PWS_ACTIVITY_CODE/=/A/CSV", a$sdwis_url, paste(prefixes, collapse = ",")),
               raw_sdwis, nrow(sdwis))
stopifnot(!anyDuplicated(sdwis$pwsid), all(sdwis$pws_activity_code == "A"))
types <- c(CWS = "community", NTNCWS = "non-transient non-community", TNCWS = "transient non-community")
sdwis$system_type <- unname(types[sdwis$pws_type_code])
no_boundary <- sdwis[!sdwis$pwsid %in% sa$pwsid, c("pwsid", "pws_name", "system_type", "population_served_count",
                                                     "service_connections_count", "gw_sw_code", "is_school_or_daycare_ind")]
write.csv(no_boundary[order(no_boundary$system_type, no_boundary$pwsid), ], "outputs/service_areas_no_boundary.csv",
          row.names = FALSE)

# Map: service areas by system type over the three counties.
dir.create("outputs/maps", showWarnings = FALSE)
type_col <- c(community = "#2a78d6", `non-transient non-community` = "#eb6834", `transient non-community` = "#1baf7a")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/service_areas.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
plot(st_geometry(sa), col = adjustcolor(type_col[sa$system_type], 0.6), border = type_col[sa$system_type], lwd = 0.4, add = TRUE)
text(st_coordinates(st_point_on_surface(st_geometry(counties))), labels = toupper(counties$NAME), col = muted, cex = 1, font = 2)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, fill = adjustcolor(type_col, 0.6),
       border = type_col, legend = sprintf("%s (%d)", names(type_col), as.vector(table(factor(sa$system_type, names(type_col))))))
title("Drinking water system service areas, Kern, Kings and Tulare counties", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("SWRCB DDW service area boundaries, downloaded %s; %d systems", Sys.Date(), nrow(sa)),
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS, one row per PWSID; provenance rows present.
check <- st_read("data/assets.gpkg", "service_areas", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(sa), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)), !anyDuplicated(check$pwsid),
          c(raw_sa, raw_sdwis) %in% prov$file_name, !anyDuplicated(prov$file_name))

# Summary.
tab <- function(d, by) {
  d$systems <- 1
  out <- aggregate(d[c("systems", "population", "service_connections")], d[by], sum)
  out[do.call(order, out[by]), ]
}
cat(sprintf("\nDownloaded %d polygons in the bounding box. Kept the water service area over the jurisdictional boundary for %s.\n",
            n_server, paste(multi, collapse = ", ")))
cat(sprintf("Kept %d systems with at least %.0f%% of their area in the three counties, %d of them based in another county:\n",
            nrow(sa), 100 * a$min_share_in_counties, sum(outside_based)))
print(data.frame(pwsid = x$SABL_PWSID[outside_based], name = x$WATER_SYSTEM_NAME[outside_based],
                 ddw_county = x$COUNTY[outside_based], share = round(x$share_in_counties[outside_based], 3)), row.names = FALSE)
cat(sprintf("Dropped %d overlapping systems below the share (largest share %.3f).\n", nrow(dropped), max(c(0, dropped$share_in_counties))))
d <- st_drop_geometry(sa)
d$population[is.na(d$population)] <- 0; d$service_connections[is.na(d$service_connections)] <- 0
cat("\nSystems by county (largest overlap) and type:\n"); print(tab(d, c("county", "system_type")), row.names = FALSE)
cat("\nBy verification status:\n"); print(tab(d, "verified_status"), row.names = FALSE)
cat("\nBy boundary type:\n"); print(tab(d, "boundary_type"), row.names = FALSE)
cat("\nCounty differs from DDW's county attribute:", sum(d$county != d$ddw_county), "systems\n")
cov <- table(factor(sdwis$system_type, types), factor(sdwis$pwsid %in% sa$pwsid, c(TRUE, FALSE), c("with_boundary", "no_boundary")))
cat(sprintf("\nCoverage against SDWIS (%d active systems with prefixes %s):\n", nrow(sdwis), paste(prefixes, collapse = ", ")))
print(cov)
cat("Kept systems with a study-county prefix that SDWIS does not list as active:",
    sum(substr(sa$pwsid, 1, 4) %in% prefixes & !sa$pwsid %in% sdwis$pwsid), "\n")
cat("\nWrote data/assets.gpkg (service_areas), outputs/service_areas_no_boundary.csv and outputs/maps/service_areas.png\n")
