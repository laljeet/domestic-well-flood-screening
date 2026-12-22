# Data bundle for the results app (app/app.R): reads the committed tables in outputs/ and the layers in data/ and writes
# one small file, app/data/app_data.rds, in EPSG:4326. Nothing is re-analysed: tiers, shares and priority ranks are the
# values in outputs/; communities are the tier-by-nearest-community groups of the extension brief, ordered by the share
# of their wells near the flood zone. Flood zones and radar water are simplified (app$simplify_m) for drawing;
# radar water is a background layer, drawn without patches or gaps under app$min_patch_ha. Also copies the extension brief to app/www/ for the download link.
source("R/spatial.R")

cfg <- config::get()
sens <- unlist(cfg$testing$sensitivity_m)
near <- cfg$exposure$near_m
dists <- sort(c(near, sens))
tiers <- c("1", "2", "known damage")

# Display geometry: lon/lat rounded to 5 decimals (about 1 m), which keeps the file and the browser payload small.
display <- function(x) {
  x <- st_transform(x, 4326)
  g <- st_as_sfc(st_as_binary(st_geometry(x), precision = 1e5), crs = 4326)
  suppressMessages(sf_use_s2(FALSE))
  bad <- !st_is_valid(g)
  # Repairing a rounded polygon can leave stray lines or points beside it; only the polygons are kept.
  for (i in which(bad)) {
    v <- suppressMessages(st_make_valid(g[i]))
    if (st_geometry_type(v) == "GEOMETRYCOLLECTION") v <- st_combine(st_collection_extract(v, "POLYGON"))
    g[i] <- st_cast(v, "MULTIPOLYGON")
  }
  st_geometry(x) <- g
  x
}

# Domestic-well sections: tier and share at each distance; the flood zone named is at near_m.
sn <- read.csv("outputs/well_testing_sensitivity.csv")
ws <- read.csv("outputs/well_testing_sections.csv")
pz <- read.csv("outputs/priority_sections.csv")
sec <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
i <- match(sec$section_id, sn$section_id); j <- match(sec$section_id, ws$section_id); k <- match(sec$section_id, pz$section_id)
stopifnot(!anyNA(i), !anyNA(k))
blank <- function(x) ifelse(is.na(x), "", x)
s <- data.frame(section_id = sec$section_id, county = sec$county, nearest_place = sn$nearest_place[i],
                domestic_wells = sec$domestic_wells, year_median = sec$year_median, combined_risk = sec$combined_risk,
                dac = pz$dac[k], flood_zone = blank(ws$flood_zone[j]))
insp <- flood_inspections(cfg)
s$flood_damage_2023 <- vapply(st_intersects(sec, insp), function(v) if (!length(v)) "not inspected" else if (any(insp$damaged[v])) "damage found" else "none found", "")
stopifnot(all(s$flood_damage_2023[match(ws$section_id, s$section_id)] == ws$flood_damage_2023))
for (d in dists) for (v in c("tier", "share")) s[[sprintf("%s_%dm", v, d)]] <- sn[[sprintf("%s_%dm", v, d)]][i]

# Disadvantaged-community status of each nearest community (DWR, 2023), joined by Census place code as in script 23.
places <- read_layer(file.path("/vsizip", "data-raw", basename(cfg$testing$places_url)))
dac_pl <- read.csv("data-raw/dwr_dac_places_2023.csv", colClasses = c(GEOID = "character"))
pl <- places[st_nearest_feature(st_centroid(st_geometry(sec)), places), ]
stopifnot(all(pl$NAME == s$nearest_place), !anyDuplicated(unique(data.frame(pl$NAME, pl$GEOID))$pl.NAME))
pd <- dac_pl$DAC23[match(pl$GEOID, dac_pl$GEOID)]
s$place_dac <- ifelse(pd %in% "Y", "yes", ifelse(pd %in% "N", "no", "no data"))
stopifnot(all(s$place_dac[match(ws$section_id, s$section_id)] == ws$place_dac))

# Communities per distance and tier: share = wells-weighted share near the flood zone; rank within the tier, never by well count.
communities <- do.call(rbind, lapply(dists, function(d) {
  x <- data.frame(s[c("nearest_place", "county", "place_dac", "domestic_wells", "dac", "flood_damage_2023")],
                  tier = s[[sprintf("tier_%dm", d)]], share = s[[sprintf("share_%dm", d)]])
  x <- x[x$tier %in% tiers, ]
  do.call(rbind, lapply(split(x, list(x$tier, x$nearest_place), drop = TRUE), function(g)
    data.frame(distance_m = d, tier = g$tier[1], nearest_place = g$nearest_place[1],
               county = paste(sort(unique(g$county)), collapse = ", "), place_dac = g$place_dac[1], sections = nrow(g),
               dac_sections = sum(g$dac == "yes"), damage_sections = sum(g$flood_damage_2023 == "damage found"), wells = sum(g$domestic_wells),
               share = sum(g$share * g$domestic_wells) / max(sum(g$domestic_wells), 1))))
}))
communities$rank <- ave(-communities$share, communities$distance_m, communities$tier, FUN = function(v) rank(v, ties.method = "min"))
communities <- communities[order(communities$distance_m, match(communities$tier, tiers), communities$rank, communities$nearest_place), ]
rownames(communities) <- NULL
t1 <- communities[communities$tier == "1", ]
for (d in dists) {
  x <- t1[t1$distance_m == d, ]
  s[[sprintf("rank_place_%dm", d)]] <- x$rank[match(s$nearest_place, x$nearest_place)]
}
communities$share <- round(communities$share, 3)
# Middle of each section, for coordinates and a map link; a point inside it where the shape is irregular.
mid <- st_centroid(st_geometry(sec)); bad <- as.numeric(st_distance(mid, sec, by_element = TRUE)) > 0
mid[bad] <- st_point_on_surface(st_geometry(sec)[bad])
xy <- st_coordinates(st_transform(mid, 4326)); s$latitude <- round(xy[, 2], 5); s$longitude <- round(xy[, 1], 5)
sections <- display(st_sf(s, geometry = st_simplify(st_geometry(sec), preserveTopology = TRUE, dTolerance = 5)))

# Water systems: the priority table with its geometry (service area, or points for systems without one).
ps <- read.csv("outputs/priority_systems.csv", na.strings = "NA")
sy <- st_read("data/priority.gpkg", "systems", quiet = TRUE)
stopifnot(setequal(sy$pwsid, ps$pwsid), !anyDuplicated(ps$pwsid))
sy <- sy[match(ps$pwsid, sy$pwsid), ]
area <- grepl("POLYGON", st_geometry_type(sy))
g <- st_geometry(sy)
g[area] <- st_simplify(g[area], preserveTopology = TRUE, dTolerance = 10)
ps$sources <- blank(ps$sources)
ps$ranked_of <- sum(!is.na(ps$rank)); ps$tied <- as.vector(table(ps$rank)[as.character(ps$rank)]) - 1
systems <- display(st_sf(ps[c("pwsid", "name", "system_type", "county", "population", "sources",
                              "warning_class", "supply_exposed", "index", "rank", "ranked_of", "tied", "priority_bin", "dac")], geometry = g))

# Flood zones that touch the counties, simplified patch by patch, one feature per layer; and the sections with recorded
# 2023 flood damage (sections, not single structures). Radar water is background: it plays no part in tiers or ranks.
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
hz <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)
ring_m2 <- function(r) abs(sum(r[-1, 1] * r[-nrow(r), 2] - r[-nrow(r), 1] * r[-1, 2])) / 2
simple <- function(g, min_ha = 0) {
  if (any(st_geometry_type(g) == "GEOMETRYCOLLECTION")) g <- st_collection_extract(g, "POLYGON")
  p <- st_cast(st_cast(g, "MULTIPOLYGON"), "POLYGON")
  p <- p[lengths(st_intersects(p, st_union(st_geometry(counties)))) > 0 & as.numeric(st_area(p)) >= min_ha * 1e4]
  if (min_ha > 0) p <- st_sfc(lapply(p, function(x) st_polygon(unclass(x)[c(TRUE, vapply(unclass(x)[-1], ring_m2, 0) >= min_ha * 1e4)])), crs = st_crs(p))
  display(st_sf(geometry = st_combine(st_simplify(p, preserveTopology = TRUE, dTolerance = cfg$app$simplify_m))))
}
hz_id <- c(fema_1pct = "fema_1pct", dwr_awareness = "dwr_awareness_100yr", fema_0.2pct = "fema_0.2pct",
           observed_2023 = "observed_2023", observed_2017 = "observed_2017")
layers <- lapply(hz_id, function(id) simple(st_geometry(hz)[hz$layer_id == id], if (grepl("^observed", id)) cfg$app$min_patch_ha else 0))
layers$damage <- st_sf(geometry = st_geometry(sections)[sections$flood_damage_2023 == "damage found"])

# Headline figures for the Screening Methodology tab, from the same outputs as report/extension_brief.qmd.
gc <- read.csv("outputs/ground_check.csv")
pick <- function(unit, guide, col = "found_pct") { v <- gc[[col]][gc$unit == unit & gc$guide == guide]; stopifnot(length(v) == 1); v }
near_sens <- function(d) { a <- communities[communities$tier == "1", ]; x <- a[a$distance_m == near, ]; y <- a[a$distance_m == d, ]
  cor(x$rank, y$rank[match(x$nearest_place, y$nearest_place)], method = "spearman", use = "complete.obs") }
fa <- read.csv("outputs/fema_area_by_class.csv")
wt <- read.csv("outputs/well_testing_summary.csv"); all <- wt[wt$county == "All", ]
stopifnot(all$domestic_wells == sum(s$domestic_wells), all$share_near_high > 0.22, all$share_near_high < 0.25)   # "nearly one in four"
figures <- list(inspected = nrow(insp), damaged = sum(insp$damaged), major = sum(insp$major), homes = sum(insp$damaged & insp$home),
  wells_near_high = all$near_high, wells_inside_high = all$inside_high, share_near_high = all$share_near_high,
  major_map = pick("major or destroyed", "any_map"), undamaged_map = pick("damaged structures", "any_map", "reference_pct"),
  damaged_map = pick("damaged structures", "any_map"), sections_tiers = pick("sections with damage", "testing_tier_1_or_2"),
  tulare_tiers = pick("sections with damage", "testing_tier_1_or_2", "reference_pct"),
  order_agreement = round(vapply(sens, near_sens, 0), 2), kern_unstudied = round(fa$share_pct[fa$region == "Kern" & fa$class == "undetermined"]))
# Settings quoted in the Screening Methodology tab.
method <- c(cfg$streams[c("link_max_m", "flashy_max_sqmi")],
            cfg$priority[c("high_share", "medium_share", "zone_02_score")])
stopifnot(lengths(method) == 1)
meta <- list(built = Sys.Date(), figures = figures, near_m = near, distances = dists, area_min_share = cfg$exposure$area_min_share,
             method = method, counties = display(counties["NAME"]))

# Checks: complete, identical to outputs/, valid geometry, small enough for shinyapps.io.
at <- match(sn$section_id, sections$section_id)
stopifnot(nrow(sections) == 2909, nrow(sections) == nrow(sn), !anyNA(at), nrow(systems) == nrow(ps))
back <- st_transform(st_as_sf(st_drop_geometry(sections)[c("longitude", "latitude")], coords = 1:2, crs = 4326), st_crs(sec))
stopifnot(all(as.numeric(st_distance(back, sec, by_element = TRUE)) < 2))   # every point lies in its own section
for (d in dists) stopifnot(identical(sections[[sprintf("tier_%dm", d)]][at], sn[[sprintf("tier_%dm", d)]]),
                           identical(sections[[sprintf("share_%dm", d)]][at], sn[[sprintf("share_%dm", d)]]))
stopifnot(all(st_is_valid(sections)), all(st_is_valid(systems)), all(vapply(layers, function(x) all(st_is_valid(x)), TRUE)),
          !any(st_is_empty(sections)), !any(st_is_empty(systems)),
          all(grepl("POLYGON", unlist(lapply(c(list(sections), layers), st_geometry_type)) |> as.character())))

dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
out <- "app/data/app_data.rds"
saveRDS(list(sections = sections, systems = systems, layers = layers, communities = communities, meta = meta), out)
stopifnot(file.size(out) < cfg$app$max_bundle_mb * 1e6)
if (file.exists("report/extension_brief.pdf")) {
  dir.create("app/www", showWarnings = FALSE)
  stopifnot(file.copy("report/extension_brief.pdf", "app/www/extension_brief.pdf", overwrite = TRUE))
}

cat(sprintf("\n%d sections, %d water systems, %d community rows; %s is %.1f MB\n", nrow(sections), nrow(systems),
            nrow(communities), out, file.size(out) / 1e6))
cat("Drawing size of each layer (thousand vertices): ")
cat(paste(names(layers), vapply(layers, function(x) round(nrow(st_coordinates(x)) / 1e3), 0), collapse = ", "), "\n")
cat("Tier-1 rank at", paste(dists, collapse = " / "), "m:\n")
for (p in c("Alpaugh", "Allensworth", "Lost Hills", "Corcoran"))
  cat(" ", p, paste(vapply(dists, function(d) t1$rank[t1$distance_m == d & t1$nearest_place == p], 0), collapse = " / "), "\n")
