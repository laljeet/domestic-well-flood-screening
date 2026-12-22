# 1.3 State small water systems: the state small water systems (5 to 14 connections, regulated by counties) of the
# Water Board's 2026 Needs Assessment that fall inside the three counties. The points are geocoded system addresses,
# not wells, so the script keeps the geocode quality and links each system to its GAMA wells from 1.2 where the PWSID
# matches. Writes data/assets.gpkg (layer "state_small_systems"). Map: outputs/maps/state_small_systems.png.
source("R/spatial.R")
library(httr)
options(width = 140)

cfg <- config::get()
a <- cfg$assets
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
sa <- st_read("data/assets.gpkg", "service_areas", quiet = TRUE)
wells <- st_read("data/assets.gpkg", "public_wells", quiet = TRUE)

# Download: systems in the counties' bounding box, only the fields used here (the layer has no contact fields), saved
# as served (GeoJSON, lon/lat).
fields <- c("pwsid", "sysname", "pop", "servconn", "mtrs", "cr", "wq", "ws", "se", "geo_conf", "geo_type", "geo_meth",
            "loc_source")
q <- list(where = "1=1", geometry = paste(st_bbox(st_transform(counties, 4326)), collapse = ","),
          geometryType = "esriGeometryEnvelope", inSR = 4326, spatialRel = "esriSpatialRelIntersects")
n_server <- jsonlite::fromJSON(content(GET(paste0(a$state_small_url, "/query"),
                                           query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
r <- GET(paste0(a$state_small_url, "/query"), timeout(300),
         query = c(q, outFields = paste(fields, collapse = ","), outSR = 4326, f = "geojson"))
stop_for_status(r)
raw <- "safer_state_small_systems_2026.geojson"
writeBin(content(r, "raw"), file.path("data-raw", raw))
s <- read_layer(file.path("data-raw", raw))
if (nrow(s) != n_server) stop("downloaded ", nrow(s), " systems; the server counts ", n_server)
log_provenance("SWRCB 2026 Combined Risk Assessment (Needs Assessment), state small water systems, three-county bounding box",
               r$url, raw, nrow(s))

s <- s[lengths(st_intersects(s, counties)) > 0, ]
stopifnot(!anyDuplicated(s$pwsid), all(grepl("^CA[0-9]{7}$", s$pwsid)))

# Links: GAMA wells listed under the same PWSID (1.2) and the distance to the nearest one; the nearest community
# service area (1.1) and the distance to it (0 inside).
own <- split(wells, wells$pwsid)[intersect(s$pwsid, wells$pwsid)]
s$gama_wells <- vapply(s$pwsid, function(p) if (p %in% names(own)) nrow(own[[p]]) else 0L, integer(1))
s$gama_active_wells <- vapply(s$pwsid, function(p) if (p %in% names(own)) sum(own[[p]]$well_status == "active") else 0L, integer(1))
s$dist_own_well_m <- vapply(seq_len(nrow(s)), function(i) {
  p <- s$pwsid[i]
  if (p %in% names(own)) round(min(as.numeric(st_distance(s[i, ], own[[p]])))) else NA_real_
}, numeric(1))
cws <- sa[sa$system_type == "community", ]
k <- st_nearest_feature(s, cws)
s$nearest_cws_pwsid <- cws$pwsid[k]
s$dist_cws_m <- round(as.numeric(st_distance(s, cws[k, ], by_element = TRUE)))
s$county <- counties$NAME[unlist(st_intersects(s, counties))]

ssws <- st_sf(pwsid = s$pwsid, name = s$sysname, population = s$pop,
              service_connections = suppressWarnings(as.integer(s$servconn)), county = s$county, mtrs = s$mtrs,
              combined_risk = s$cr, wq_risk = s$wq, ws_risk = s$ws, se_risk = s$se, geo_conf = s$geo_conf,
              geo_type = s$geo_type, geo_method = s$geo_meth, loc_source = s$loc_source, gama_wells = s$gama_wells,
              gama_active_wells = s$gama_active_wells, dist_own_well_m = s$dist_own_well_m,
              nearest_cws_pwsid = s$nearest_cws_pwsid, dist_cws_m = s$dist_cws_m, geometry = st_geometry(s))
write_layer(ssws, "assets.gpkg", "state_small_systems")

# Map: systems by geocode confidence over the counties and service areas.
conf_col <- c(High = "#2a78d6", Medium = "#eb6834", Low = "#c0392b")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/state_small_systems.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
plot(st_geometry(sa), col = "#dcd9d0", border = NA, add = TRUE)
for (g in names(conf_col)) plot(st_geometry(ssws[ssws$geo_conf %in% g, ]), pch = 16, cex = 0.8, col = conf_col[g], add = TRUE)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = c(16, 16, 16, 15),
       col = c(conf_col, "#dcd9d0"), pt.cex = c(1, 1, 1, 1.8),
       legend = c(sprintf("%s geocode confidence (%d)", names(conf_col), as.vector(table(factor(ssws$geo_conf, names(conf_col))))),
                  "Public system service area (1.1)"))
title("State small water systems, Kern, Kings and Tulare counties", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("SWRCB 2026 Needs Assessment (system addresses, geocoded), downloaded %s; %d systems", Sys.Date(), nrow(ssws)),
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS, one row per PWSID, none also a public system with a service area;
# provenance row present.
check <- st_read("data/assets.gpkg", "state_small_systems", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(ssws), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)), !anyDuplicated(check$pwsid),
          !any(ssws$pwsid %in% sa$pwsid), raw %in% prov$file_name, !anyDuplicated(prov$file_name))

# Summary.
cat(sprintf("\n%d state small systems in the bounding box, %d inside the three counties.\n", n_server, nrow(ssws)))
cat("\nBy county and combined risk (2026 Needs Assessment):\n")
print(addmargins(table(ssws$county, ssws$combined_risk)))
cat(sprintf("\nPopulation served: %d in total, median %g per system (%d with no population given)\n",
            sum(ssws$population, na.rm = TRUE), median(ssws$population, na.rm = TRUE), sum(is.na(ssws$population))))
cat("\nLocation: geocode confidence by location source\n")
print(addmargins(table(ssws$loc_source, factor(ssws$geo_conf, names(conf_col)))))
cat(sprintf("\nSystems with GAMA wells under the same PWSID (1.2): %d of %d (%d with an active well)\n",
            sum(ssws$gama_wells > 0), nrow(ssws), sum(ssws$gama_active_wells > 0)))
if (any(!is.na(ssws$dist_own_well_m))) {
  cat("Distance from the system point to its nearest own well (m):\n"); print(summary(ssws$dist_own_well_m[!is.na(ssws$dist_own_well_m)]))
}
np <- unique(wells$pwsid[wells$system_match == "non_public"])
cat(sprintf("Systems from 1.2 that changed to non-public in SDWIS: %d, of which %d are on this list\n",
            length(np), sum(np %in% ssws$pwsid)))
cat(sprintf("\nInside a community service area: %d; within 1 km of one: %d; median distance %g m\n",
            sum(ssws$dist_cws_m == 0), sum(ssws$dist_cws_m <= 1000), median(ssws$dist_cws_m)))
cat("\nWrote data/assets.gpkg (state_small_systems) and outputs/maps/state_small_systems.png\n")
