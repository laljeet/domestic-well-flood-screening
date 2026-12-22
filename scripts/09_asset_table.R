# 1.5 Unified asset table: the four asset layers from 1.1 to 1.4 in one layer, one row per asset, with a unique
# asset_id. Public supply wells enter if their system is an active public system (with or without a service area) and
# EPA does not list the well as inactive; state small systems enter as their own points. Writes data/assets.gpkg
# (layer "assets", mixed points and polygons) and outputs/asset_summary.csv (assets by type and county).
source("R/spatial.R")
options(width = 140)

cfg <- config::get()
rd <- function(layer) st_read("data/assets.gpkg", layer, quiet = TRUE)
sa <- rd("service_areas"); pw <- rd("public_wells"); ss <- rd("state_small_systems"); ds <- rd("domestic_sections")

pw <- pw[pw$system_match %in% c("service_area", "active_no_boundary") & pw$well_status != "inactive", ]

part <- function(x, type, prefix, key, pwsid, name, system_type, population, domestic_wells, well_status) {
  st_sf(asset_id = paste0(prefix, key), asset_type = type, pwsid = pwsid, name = name, system_type = system_type,
        county = x$county, population = as.integer(population), domestic_wells = as.integer(domestic_wells),
        well_status = well_status, geometry = st_geometry(x))
}
na <- function(x) rep(NA, nrow(x))
assets <- rbind(
  part(sa, "service_area", "SA_", sa$pwsid, sa$pwsid, sa$name, sa$system_type, sa$population, na(sa), na(sa)),
  part(pw, "public_well", "PW_", pw$well_id, pw$pwsid, pw$system_name, pw$system_type, na(pw), na(pw), pw$well_status),
  part(ss, "state_small_system", "SS_", ss$pwsid, ss$pwsid, ss$name, "state small", ss$population, na(ss), na(ss)),
  part(ds, "domestic_section", "DS_", ds$section_id, na(ds), ds$mtrs, na(ds), na(ds), ds$domestic_wells, na(ds))
)
write_layer(assets, "assets.gpkg", "assets")

# Summary by asset type and county: assets, population served (service areas and state small systems, each system
# counted once, in its main county) and domestic wells.
types <- c("service_area", "public_well", "state_small_system", "domestic_section")
a <- st_drop_geometry(assets)
a$asset_type <- factor(a$asset_type, types)
summ <- aggregate(cbind(assets = 1, population = population, domestic_wells = domestic_wells) ~ asset_type + county,
                  data = a, FUN = sum, na.rm = TRUE, na.action = na.pass)
summ <- summ[order(summ$asset_type, summ$county), ]
tot <- aggregate(cbind(assets = 1, population = population, domestic_wells = domestic_wells) ~ asset_type,
                 data = a, FUN = sum, na.rm = TRUE, na.action = na.pass)
summ <- rbind(summ, data.frame(county = "All", tot)[, names(summ)])
summ$population[summ$asset_type %in% c("public_well", "domestic_section")] <- NA
summ$domestic_wells[summ$asset_type != "domestic_section"] <- NA
write.csv(summ, "outputs/asset_summary.csv", row.names = FALSE)

# Checks: unique IDs, every geometry valid, in the config CRS; row counts add up to the source layers.
check <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
stopifnot(nrow(check) == nrow(assets), !anyDuplicated(check$asset_id), all(st_is_valid(check)), st_crs(check)$epsg == cfg$crs,
          nrow(check) == nrow(sa) + nrow(pw) + nrow(ss) + nrow(ds), !anyNA(check$county),
          sum(summ$assets[summ$county != "All"]) == nrow(check))

# Summary.
gt <- table(as.character(st_geometry_type(check)))
cat(sprintf("\n%d assets, IDs unique, all geometries valid (%s).\n", nrow(check), paste(gt, names(gt), collapse = ", ")))
cat(sprintf("Public supply wells kept: %d (%d active, %d with no EPA status) of %d in 1.2\n", nrow(pw),
            sum(pw$well_status == "active"), sum(pw$well_status == "unknown"), nrow(rd("public_wells"))))
cat("\nAssets by type and county (outputs/asset_summary.csv):\n")
print(summ, row.names = FALSE)
cat("\nWrote data/assets.gpkg (assets) and outputs/asset_summary.csv\n")
