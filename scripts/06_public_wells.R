# 1.2 Public supply wells: GAMA public water system wells (DDW dataset) inside the three counties. Each well gets its
# system ID (PWSID) from the well ID, its status (active, inactive, unknown) from EPA SDWIS well facilities, the
# precision its coordinates are given to, and its distance to the system's service area from 1.1. Writes
# data/assets.gpkg (layer "public_wells"), outputs/public_wells_by_system.csv (well counts per system) and
# outputs/public_wells_unmatched.csv (wells with no active public system). Map: outputs/maps/public_wells.png.
source("R/spatial.R")
library(httr)
options(width = 140)

cfg <- config::get()
a <- cfg$assets
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
sa <- st_read("data/assets.gpkg", "service_areas", quiet = TRUE)
systems <- read.csv("data-raw/sdwis_water_systems.csv", colClasses = "character")

# GAMA: DDW wells in the counties' bounding box, saved as served (GeoJSON, lon/lat; maxRecordCount 300000).
q <- list(where = "gm_dataset_name = 'DDW'", geometry = paste(st_bbox(st_transform(counties, 4326)), collapse = ","),
          geometryType = "esriGeometryEnvelope", inSR = 4326, spatialRel = "esriSpatialRelIntersects")
n_server <- jsonlite::fromJSON(content(GET(paste0(a$gama_wells_url, "/query"),
                                           query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
r <- GET(paste0(a$gama_wells_url, "/query"), timeout(300), query = c(q, outFields = "*", outSR = 4326, f = "geojson"))
stop_for_status(r)
raw_gama <- "gama_ddw_wells.geojson"
writeBin(content(r, "raw"), file.path("data-raw", raw_gama))
w <- read_layer(file.path("data-raw", raw_gama))
if (nrow(w) != n_server) stop("downloaded ", nrow(w), " wells; the server counts ", n_server)
log_provenance("GAMA GIS well locations, DDW dataset (public water system wells), three-county bounding box",
               r$url, raw_gama, nrow(w))

w <- w[lengths(st_intersects(w, counties)) > 0, ]
stopifnot(!anyDuplicated(w$gm_well_id), all(grepl("^CA[0-9]{7}_[0-9A-Z]+_[0-9A-Z]+$", w$gm_well_id)))
w$pwsid <- substr(w$gm_well_id, 1, 9)
w$source_no <- sub("^[^_]+_([^_]+)_.*$", "\\1", w$gm_well_id)

# SDWIS well facilities for every PWSID prefix among the wells, saved as served (one file, prefixes in turn).
prefixes <- sort(unique(substr(w$pwsid, 1, 4)))
fac <- do.call(rbind, lapply(prefixes, function(p) {
  r <- GET(sprintf("%s/PWSID/BEGINNING/%s/FACILITY_TYPE_CODE/=/WL/CSV", a$sdwis_facility_url, p), timeout(300))
  stop_for_status(r)
  read.csv(text = content(r, "text", encoding = "UTF-8"), colClasses = "character")
}))
raw_fac <- "sdwis_well_facilities.csv"
write.csv(fac, file.path("data-raw", raw_fac), row.names = FALSE)
log_provenance(sprintf("EPA SDWIS well facilities (type WL), PWSID prefixes %s", paste(prefixes, collapse = ", ")),
               sprintf("%s/PWSID/BEGINNING/{%s}/FACILITY_TYPE_CODE/=/WL/CSV", a$sdwis_facility_url, paste(prefixes, collapse = ",")),
               raw_fac, nrow(fac))

# Well status: match PWSID and state facility ID (the GAMA source number). A key listed twice keeps an active row.
fk <- fac[fac$state_facility_id != "", ]
fk <- fk[order(fk$facility_activity_code != "A"), ]
fk <- fk[!duplicated(paste(fk$pwsid, fk$state_facility_id)), ]
m <- match(paste(w$pwsid, w$source_no), paste(fk$pwsid, fk$state_facility_id))
w$well_status <- c(A = "active", I = "inactive")[fk$facility_activity_code[m]]
w$well_status[is.na(w$well_status)] <- "unknown"
w$facility_name <- fk$facility_name[m]

# System match: the system has a service area (1.1); is active in SDWIS without one; changed to non-public in SDWIS
# (activity code N: below 15 connections or 25 people, often now a county-regulated state small system); is inactive;
# or is not in SDWIS.
sys_fac <- fac[!duplicated(fac$pwsid), c("pwsid", "pws_activity_code", "pws_deactivation_date", "pws_type_code")]
stopifnot(sys_fac$pws_activity_code %in% c("A", "I", "N"))
active <- unique(c(systems$pwsid, sys_fac$pwsid[sys_fac$pws_activity_code == "A"]))
act_code <- sys_fac$pws_activity_code[match(w$pwsid, sys_fac$pwsid)]
w$system_match <- ifelse(w$pwsid %in% sa$pwsid, "service_area",
                  ifelse(w$pwsid %in% active, "active_no_boundary",
                  ifelse(is.na(act_code), "not_in_sdwis", ifelse(act_code == "N", "non_public", "inactive_system"))))
types <- c(CWS = "community", NTNCWS = "non-transient non-community", TNCWS = "transient non-community")
w$system_name <- ifelse(w$pwsid %in% sa$pwsid, sa$name[match(w$pwsid, sa$pwsid)], systems$pws_name[match(w$pwsid, systems$pwsid)])
w$system_type <- ifelse(w$pwsid %in% sa$pwsid, sa$system_type[match(w$pwsid, sa$pwsid)],
                        unname(types[sys_fac$pws_type_code[match(w$pwsid, sys_fac$pwsid)]]))

# Coordinate precision: decimal places given (the coarser of lat and lon) as an approximate distance; coordinates
# that fall on whole seconds were converted from degrees-minutes-seconds and are good to about 30 m.
decimals <- function(v) nchar(sub("^[^.]*\\.?", "", sub("\\.?0+$", "", formatC(abs(v), format = "f", digits = 6))))
d <- pmin(decimals(w$gm_latitude), decimals(w$gm_longitude))
w$precision_m <- c(1e5, 1e4, 1e3, 100, 10, 1, 1)[d + 1]
whole_sec <- function(v) abs(v * 3600 - round(v * 3600)) < 0.01
w$precision_m[d >= 5 & whole_sec(w$gm_latitude) & whole_sec(w$gm_longitude)] <- 30

# Distance to the system's own service area (0 inside; NA with no service area), and the county the well is in.
has_sa <- w$pwsid %in% sa$pwsid
w$dist_service_area_m <- NA_real_
w$dist_service_area_m[has_sa] <- round(as.numeric(st_distance(w[has_sa, ], sa[match(w$pwsid[has_sa], sa$pwsid), ], by_element = TRUE)))
w$county <- counties$NAME[unlist(st_intersects(w, counties))]

wells <- st_sf(well_id = w$gm_well_id, pwsid = w$pwsid, source_no = w$source_no, well_status = w$well_status,
               facility_name = w$facility_name, system_match = w$system_match, system_name = w$system_name,
               system_type = w$system_type, county = w$county, well_depth_ft = w$gm_well_depth_ft,
               screen_top_ft = w$gm_top_depth_of_screen_ft, screen_bottom_ft = w$gm_bottom_depth_of_screen_ft,
               precision_m = w$precision_m, dist_service_area_m = w$dist_service_area_m, geometry = st_geometry(w))
write_layer(wells, "assets.gpkg", "public_wells")

# Well counts per system, and wells with no active public system.
by_sys <- as.data.frame.matrix(table(wells$pwsid, factor(wells$well_status, c("active", "inactive", "unknown"))))
by_sys <- data.frame(pwsid = rownames(by_sys), wells = rowSums(by_sys), by_sys, row.names = NULL)
info <- wells[!duplicated(wells$pwsid), c("pwsid", "system_name", "system_type", "system_match")]
by_sys <- merge(st_drop_geometry(info), by_sys, by = "pwsid")
by_sys <- by_sys[order(by_sys$system_match, -by_sys$active, by_sys$pwsid), ]
write.csv(by_sys, "outputs/public_wells_by_system.csv", row.names = FALSE)
unmatched <- st_drop_geometry(wells[!wells$system_match %in% c("service_area", "active_no_boundary"),
                                    c("well_id", "pwsid", "system_match", "well_status", "facility_name", "county")])
unmatched$system_activity <- sys_fac$pws_activity_code[match(unmatched$pwsid, sys_fac$pwsid)]
unmatched$system_deactivated <- substr(sys_fac$pws_deactivation_date[match(unmatched$pwsid, sys_fac$pwsid)], 1, 10)
write.csv(unmatched[order(unmatched$system_match, unmatched$pwsid, unmatched$well_id), ], "outputs/public_wells_unmatched.csv",
          row.names = FALSE)

# Map: wells by status over the service areas.
status_col <- c(active = "#2a78d6", inactive = "#9a9893", unknown = "#eb6834")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/public_wells.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
plot(st_geometry(sa), col = "#dcd9d0", border = NA, add = TRUE)
for (s in c("inactive", "unknown", "active")) {
  plot(st_geometry(wells[wells$well_status == s, ]), pch = 16, cex = 0.35, col = status_col[s], add = TRUE)
}
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = c(16, 16, 16, 15),
       col = c(status_col, "#dcd9d0"), pt.cex = c(1, 1, 1, 1.8),
       legend = c(sprintf("%s well (%d)", names(status_col), as.vector(table(factor(wells$well_status, names(status_col))))),
                  "Service area (1.1)"))
title("Public supply wells, Kern, Kings and Tulare counties", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("GAMA DDW well locations with SDWIS well status, downloaded %s; %d wells", Sys.Date(), nrow(wells)),
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS, one row per well ID; provenance rows present.
check <- st_read("data/assets.gpkg", "public_wells", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(wells), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)), !anyDuplicated(check$well_id),
          c(raw_gama, raw_fac) %in% prov$file_name, !anyDuplicated(prov$file_name), sum(by_sys$wells) == nrow(wells))

# Summary.
cat(sprintf("\n%d DDW wells in the bounding box, %d inside the three counties, from %d systems.\n",
            n_server, nrow(wells), length(unique(wells$pwsid))))
cat(sprintf("Status matched in SDWIS for %d wells (%d have no matching SDWIS well record).\n",
            sum(wells$well_status != "unknown"), sum(wells$well_status == "unknown")))
cat("\nWells by system match and status:\n")
print(addmargins(table(wells$system_match, factor(wells$well_status, c("active", "inactive", "unknown")))))
cat("\nWells by county and status:\n")
print(addmargins(table(wells$county, factor(wells$well_status, c("active", "inactive", "unknown")))))
act <- by_sys[by_sys$active > 0, ]
cat(sprintf("\nActive wells per system (%d systems with at least one): median %g, max %d (%s)\n", nrow(act),
            median(act$active), max(act$active), act$system_name[which.max(act$active)]))
cat("Systems with the most active wells:\n")
print(head(act[order(-act$active), c("pwsid", "system_name", "system_type", "active", "inactive", "unknown")], 10), row.names = FALSE)
cat(sprintf("\nSystems with a service area but no well listed here: %d of %d (surface water, purchased water or wells outside the counties)\n",
            sum(!sa$pwsid %in% wells$pwsid), nrow(sa)))
cat(sprintf("Active systems without a boundary that have wells here: %d of %d\n",
            length(unique(wells$pwsid[wells$system_match == "active_no_boundary"])), sum(!systems$pwsid %in% sa$pwsid)))
cat("\nCoordinate precision (approximate metres):\n"); print(table(wells$precision_m))
dd <- wells$dist_service_area_m[wells$well_status == "active" & !is.na(wells$dist_service_area_m)]
cat(sprintf("Active wells with a service area: %.0f%% inside it, %.0f%% within 500 m\n", 100 * mean(dd == 0), 100 * mean(dd <= 500)))
cat(sprintf("\nWells with no active public system: %d (listed in outputs/public_wells_unmatched.csv), from %d systems\n",
            nrow(unmatched), length(unique(unmatched$pwsid))))
cat("\nWrote data/assets.gpkg (public_wells), outputs/public_wells_by_system.csv, outputs/public_wells_unmatched.csv and outputs/maps/public_wells.png\n")
