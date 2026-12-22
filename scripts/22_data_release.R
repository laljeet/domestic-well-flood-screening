# 8.2 Data release: the asset, hazard, exposure and index layers in one GeoPackage, with a data dictionary that covers
# every field, ready for a Zenodo deposit. Writes release/drinking_water_flood_exposure.gpkg (not in git; rebuilt by
# this script) and release/data_dictionary.csv. Every layer is read back through GDAL as a check that it opens.
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
out <- "release/drinking_water_flood_exposure.gpkg"
dir.create("release", showWarnings = FALSE)
# Built outside OneDrive, which can lock a file while it is being written, and moved into release/ only after the checks.
tmp <- file.path(tempdir(), basename(out))
unlink(tmp)
csv <- function(f) read.csv(file.path("outputs", f), check.names = FALSE)
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
layers <- list(
  assets = a,
  hazard_set = st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE),
  priority_systems = st_read("data/priority.gpkg", "systems", quiet = TRUE),
  priority_sections = st_read("data/priority.gpkg", "domestic_sections", quiet = TRUE),
  exposure_points = csv("exposure_points.csv"),
  exposure_service_areas = csv("exposure_service_areas.csv"),
  exposure_domestic_sections = csv("exposure_domestic_sections.csv"),
  exposure_domestic_county = csv("exposure_domestic_county.csv"),
  agreement = csv("agreement.csv"),
  stream_links = csv("stream_links.csv"),
  hindcast_scores = csv("hindcast_scores.csv"))
for (nm in names(layers)) st_write(layers[[nm]], tmp, nm, quiet = TRUE, append = FALSE)

# Dictionary: exact field names first, then patterns for the per-layer columns.
hz <- c(fema_1pct = "FEMA 1% annual chance floodplain", "fema_0.2pct" = "FEMA 0.2% annual chance floodplain (includes the 1% zone)",
        dwr_awareness_100yr = "DWR awareness 100-year floodplain", observed_2023 = "water observed by Sentinel-1, January to May 2023",
        observed_2017 = "water observed by Sentinel-1, January to March 2017")
exact <- c(
  asset_id = "Unique asset ID: SA_ (service area) + PWSID, PW_ (public well) + well ID, SS_ (state small system) + PWSID, DS_ (domestic-well section) + section ID",
  asset_type = "service_area, public_well, state_small_system or domestic_section",
  pwsid = "Public water system ID (CA + 7 digits)", name = "System name (wells: their system's name; sections: PLSS MTRS code)",
  system_type = "community, non-transient non-community, transient non-community or state small", county = "County (Kern, Kings or Tulare)",
  population = "Population served (EPA SDWIS / Water Board SAFER)", domestic_wells = "Domestic wells in the section (2026 Needs Assessment count, completion reports from 1977 on)",
  well_status = "Public well status in EPA SDWIS: active or unknown (inactive wells are left out)",
  layer_id = "Hazard layer ID", layer_type = "planning (map) or observed (event)", source = "Data source of the hazard layer",
  event_or_return_period = "Event dates or return period of the hazard layer", area_km2 = "Area in square kilometres",
  location = "Location quality: coordinate precision (wells) or geocode confidence (state small systems)",
  wells_in_use = "Public wells in use for the system", section_id = "Section ID: county + PLSS MTRS code", seed = "Monte Carlo seed",
  layer = "Hazard layer ID", fema = "Flagged by FEMA (0.2% floodplain, which includes the 1% zone)", dwr_awareness = "Flagged by the DWR awareness floodplain",
  fema_level = "FEMA zone that flags the asset: 1pct, 0.2pct or none", planning_count = "Planning sources that flag the asset (0 to 2)",
  observed_count = "Observed events that flag the asset (0 to 2)", agreement = "Sources that flag the asset (0 to 4)",
  sources = "Sources that flag the unit, separated by semicolons (priority layers: flood zones only)", agreement_class = "none, single source, two sources, three or more",
  stream = "Nearest named NHDPlus HR natural stream within the link distance", stream_da_sqmi = "Drainage area of the linked stream reach, square miles",
  stream_distance_m = "Distance from the asset to the nearest named natural stream, metres", regulated_by = "Flood-control dam above the linked reach, if any",
  warning_class = "Warning-time class: flashy uncontrolled, intermediate, moderate uncontrolled, dam-regulated or unlinked",
  approximate = "TRUE if a named canal is nearer than the stream or the stream is a managed valley channel",
  nearest_canal = "Named canal nearer than the linked stream, if any", parts = "The system's assets by type",
  exposure = "Exposure component: 1 in or near a 1% annual chance flood zone (FEMA 1% or DWR awareness), 0.5 in FEMA's 0.2% zone only, 0 outside both", warning = "Warning-time component, 0 to 1",
  supply_exposed = "Third index component for systems, 0 to 1: share of sources in or near a flood zone (0.5 if unknown); built from the same flags as exposure, so it shows how much of the supply is exposed",
  well_age = "Third index component for sections, 0 to 1: percentile rank of the median well completion year, older higher (0.5 if unknown)",
  index = "Priority index, 0 to 1 (weighted components)",
  sources_flagged_share = "Share of the system's sources (wells in use, or its small-system point) in or near a flood zone",
  dac = "DWR disadvantaged community (2023 block group, ACS 2019-2023 income): yes, no or no data; shown, not weighted",
  mhi = "Median household income of the block group, ACS 2019-2023 (DWR DAC layer)",
  rank = "Rank among exposed units of the same type (1 = highest)", priority_bin = "High, Medium, Low or Not exposed",
  rank_median = "Median rank over 1,000 Dirichlet weight sets", rank_q05 = "5th percentile rank over the weight sets",
  rank_q95 = "95th percentile rank over the weight sets", top_n_share = "Share of weight sets with the unit in the top 20",
  weight_dependent = "TRUE if top-20 status depends on the weights (in the top 20 in 5% to 95% of weight sets)",
  year_median = "Median completion year of new domestic wells in the section (DWR well completion reports)",
  event = "Observed event used as truth", planning_layer = "Planning layer scored (any_planning: FEMA or DWR awareness)",
  hits = "Assets flagged by both the planning layer and the observed event", misses = "Assets flagged by the observed event only",
  false_alarms = "Assets flagged by the planning layer only", correct_negatives = "Assets flagged by neither",
  pod = "Probability of detection: hits / (hits + misses)", far = "False alarm ratio: false alarms / (hits + false alarms)",
  csi = "Critical success index: hits / (hits + misses + false alarms)",
  exposed_mean = "Mean exposed domestic wells over the Monte Carlo draws", exposed_q05 = "5th percentile of exposed domestic wells",
  exposed_q95 = "95th percentile of exposed domestic wells", geom = "Geometry (EPSG:3310, California Albers)")
pat <- list(
  "^dist_m_(.+)$" = "Distance in metres to the %s (0 inside)",
  "^exposed_(?!mean|q05|q95|wells_)(.+)$" = "TRUE if within the exposure distance (100 m) of the %s",
  "^share_inside_(.+)$" = "Share of the section inside the %s", "^share_near_(.+)$" = "Share of the section within 100 m of the %s",
  "^share_(.+)$" = "Share of the service area inside the %s", "^exposed_wells_(.+)$" = "Wells in use within 100 m of the %s",
  "^exposed_mean_(.+)$" = "Mean exposed domestic wells (within 100 m) for the %s", "^exposed_q05_(.+)$" = "5th percentile of exposed domestic wells for the %s",
  "^exposed_q95_(.+)$" = "95th percentile of exposed domestic wells for the %s")
describe <- function(f) {
  if (f %in% names(exact)) return(exact[[f]])
  if (f %in% names(hz)) return(paste("Flagged by the", hz[[f]]))
  for (p in names(pat)) if (grepl(p, f, perl = TRUE)) {
    l <- sub(p, "\\1", f, perl = TRUE)
    if (l %in% names(hz)) return(sprintf(pat[[p]], hz[[l]]))
  }
  NA_character_
}
dict <- do.call(rbind, lapply(st_layers(tmp)$name, function(nm) {
  x <- st_read(tmp, nm, quiet = TRUE)
  f <- names(x)
  data.frame(layer = nm, field = f, type = vapply(x, function(v) class(v)[1], ""), description = vapply(f, describe, ""), row.names = NULL)
}))
# Checks: every field described; every layer opens through GDAL with the rows written; spatial layers in EPSG:3310.
info <- st_layers(tmp)
stopifnot(!anyNA(dict$description), setequal(info$name, names(layers)),
          all(vapply(names(layers), function(nm) nrow(st_read(tmp, nm, quiet = TRUE)) == nrow(layers[[nm]]), logical(1))),
          all(vapply(c("assets", "hazard_set", "priority_systems", "priority_sections"), function(nm) st_crs(st_read(tmp, nm, quiet = TRUE))$epsg == cfg$crs, logical(1))))
stopifnot(file.copy(tmp, out, overwrite = TRUE))
write.csv(dict, "release/data_dictionary.csv", row.names = FALSE)

# Summary.
cat(sprintf("\nWrote %s (%.0f MB) and release/data_dictionary.csv (%d fields).\n", out, file.size(out) / 1e6, nrow(dict)))
print(data.frame(layer = info$name, geometry = vapply(info$geomtype, function(g) paste(g, collapse = "/"), ""), rows = info$features, fields = info$fields),
      row.names = FALSE)
