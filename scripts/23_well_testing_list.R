# Domestic well testing list for a future flood. Tiers the domestic-well sections (1.4) by the flood zone they are in or
# near. Water systems are left out: they treat and monitor their water. Tiers:
#   1  within near_m of a 1% annual chance flood zone (FEMA 1%, or DWR awareness on streams FEMA has not studied)
#   2  within near_m of FEMA's 0.2% annual chance zone only
#   known damage  in neither, but inspectors recorded flood damage there in 2023, so the section is not left off the list
# A section is in a tier when at least area_min_share of it lies within near_m of the zone. Radar water is not used: it
# was near 4% of the structures damaged in 2023, and ordinary winters look as wet on it as the flood did (26, 27).
# Within a tier, sections are ordered by the share of their wells near the zone (the chance a household's well is within
# near_m of it), never by how many wells they have. Communities (sections by nearest place) are ordered by the share of all
# the wells nearest them, on the list or not. Expected wells near the zone is shown only to size the
# testing effort. Shown beside the order, not weighted: disadvantaged-community status (DWR, 2023) and the 2023 damage
# inspections, which cover parts of Tulare County only. Each section is named by the nearest Census place.
# Writes outputs/well_testing_sections.csv, outputs/well_testing_areas.csv, outputs/well_testing_summary.csv (expected wells
# inside and near the zones by county, over all sections) and outputs/maps/well_testing.png.
source("R/spatial.R")
options(width = 160)

cfg <- config::get(); near_m <- cfg$exposure$near_m; min_share <- cfg$exposure$area_min_share
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
sec <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
hz <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)
exp <- read.csv("outputs/exposure_domestic_sections.csv", check.names = FALSE)
pz <- read.csv("outputs/priority_sections.csv")
dac_pl <- read.csv("data-raw/dwr_dac_places_2023.csv", colClasses = c(GEOID = "character"))
insp <- flood_inspections(cfg)

# Census places (incorporated cities and census-designated places), raw zip kept unedited with provenance.
zip <- file.path("data-raw", basename(cfg$testing$places_url))
if (!file.exists(zip)) {
  r <- httr::RETRY("GET", cfg$testing$places_url, httr::write_disk(zip, overwrite = TRUE), times = 5, pause_base = 5)
  if (httr::http_error(r)) { unlink(zip); httr::stop_for_status(r) }
  log_provenance("Census cartographic boundary places, California, 2025, 1:500k", cfg$testing$places_url,
                 basename(zip), nrow(st_read(file.path("/vsizip", zip), quiet = TRUE)))
}
places <- read_layer(file.path("/vsizip", zip))

d <- st_drop_geometry(sec)[, c("section_id", "county", "domestic_wells", "year_median", "combined_risk")]
z <- flood_zone_shares(sec, hz, near_m)
stopifnot(max(abs(z$fema_1pct - exp$share_near_fema_1pct[match(d$section_id, exp$section_id)])) < 1e-3)   # same as 3.3
d$dac <- pz$dac[match(d$section_id, pz$section_id)]
j <- st_intersects(sec, insp)
d$flood_damage_2023 <- vapply(j, function(i) if (!length(i)) "not inspected" else if (any(insp$damaged[i])) "damage found" else "none found", "")
stopifnot(!anyNA(d$dac))

d$tier <- ifelse(z$near_1pct >= min_share, "1", ifelse(z$near_any >= min_share, "2", ifelse(d$flood_damage_2023 == "damage found", "known damage", NA)))
big <- ifelse(z$fema_1pct >= z$dwr, "FEMA 1%", "DWR awareness")
d$flood_zone <- ifelse(d$tier %in% "1", ifelse(z$fema_1pct >= min_share & z$dwr >= min_share, "FEMA 1% and DWR awareness", big),
                       ifelse(d$tier %in% "2", "FEMA 0.2%", ""))
d$share_of_wells_near_zone <- round(ifelse(d$tier %in% "1", z$near_1pct, z$near_any), 3)
d$expected_wells_near_zone <- round(d$share_of_wells_near_zone * d$domestic_wells, 1)

# Nearest Census place to each section's centroid (distance 0 inside it), with the place's DAC status.
cen <- st_centroid(st_geometry(sec))
near <- st_nearest_feature(cen, places)
d$nearest_place <- places$NAME[near]
d$place_km <- round(as.numeric(st_distance(cen, places[near, ], by_element = TRUE)) / 1000, 1)
pd <- dac_pl$DAC23[match(places$GEOID[near], dac_pl$GEOID)]
d$place_dac <- ifelse(pd %in% "Y", "yes", ifelse(pd %in% "N", "no", "no data"))

# Expected wells by county over all sections, listed or not: each well equally likely anywhere in its section.
# High = 1% annual chance zone (FEMA or DWR); any = high or FEMA's 0.2% zone.
z0 <- flood_zone_shares(sec, hz, 0)
sm <- aggregate(cbind(domestic_wells, inside_high = z0$near_1pct * domestic_wells, near_high = z$near_1pct * domestic_wells, near_any = z$near_any * domestic_wells) ~ county, data = d, FUN = sum)
sm <- rbind(sm, data.frame(county = "All", t(colSums(sm[-1]))))
sm$share_near_high <- round(sm$near_high / sm$domestic_wells, 3)
sm[c("inside_high", "near_high", "near_any")] <- round(sm[c("inside_high", "near_high", "near_any")])
write.csv(sm, "outputs/well_testing_summary.csv", row.names = FALSE)

tiers <- c("1", "2", "known damage")
out <- d[!is.na(d$tier), ]
out <- out[order(match(out$tier, tiers), -out$share_of_wells_near_zone, out$year_median, out$section_id), ]
out$order <- seq_len(nrow(out))
cols <- c("order", "tier", "section_id", "county", "nearest_place", "place_km", "place_dac", "dac", "share_of_wells_near_zone",
          "flood_zone", "flood_damage_2023", "domestic_wells", "expected_wells_near_zone", "year_median", "combined_risk")
write.csv(out[, cols], "outputs/well_testing_sections.csv", row.names = FALSE)

# Communities: sections grouped by nearest place, ranked by the share of all their wells near the zone (community_table()).
out$dac_section <- as.integer(out$dac == "yes"); out$damage_section <- as.integer(out$flood_damage_2023 == "damage found")
areas <- community_table(data.frame(d[c("nearest_place", "county", "domestic_wells", "dac", "flood_damage_2023")],
                                    tier = ifelse(is.na(d$tier), "not listed", d$tier), near_high = round(z$near_1pct, 4), near_any = round(z$near_any, 4)))
areas$place_dac <- d$place_dac[match(areas$nearest_place, d$nearest_place)]
write.csv(with(areas, data.frame(tier, rank, nearest_place, county, place_dac, share_of_all_wells_near_zone = round(share, 4), all_domestic_wells = wells,
                                 expected_wells_near_zone = round(wells_near, 1), sections_listed = sections, tier_1_sections, tier_2_sections,
                                 known_damage_sections, dac_sections, sections_with_damage_2023 = damage_sections)),
          "outputs/well_testing_areas.csv", row.names = FALSE)

# Checks: every listed section once; every section with recorded damage is on the list; shares are shares.
stopifnot(!anyDuplicated(out$section_id), all(d$section_id[d$flood_damage_2023 == "damage found"] %in% out$section_id),
          all(out$share_of_wells_near_zone[out$tier != "known damage"] >= min_share - 5e-4), all(out$share_of_wells_near_zone <= 1),
          sum(areas$sections) == nrow(out))

# Map: sections by tier, shaded by share exactly as in the app (colors from app/R/helpers.R); sections with recorded 2023 damage outlined; labels are the tier-1 places with the highest shares, leaving out
# places outside the counties and labels that would overlap one already drawn.
ink <- "#0b0b0b"; ink2 <- "#52514e"
look <- new.env(); sys.source("app/R/helpers.R", look)
fill <- look$shade(out$tier, out$share_of_wells_near_zone)
lab <- c("1" = "Tier 1: high-risk flood zone", "2" = "Tier 2: moderate-risk flood zone", "known damage" = "Known flood damage in 2023")
g <- st_geometry(sec)[match(out$section_id, sec$section_id)]; dmg <- out$flood_damage_2023 == "damage found"
# The tier-1 communities ranked highest, as in the brief and the app.
top <- head(areas[areas$tier == "1", ], cfg$testing$top_areas)
png("outputs/maps/well_testing.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
plot(g, col = fill, border = NA, add = TRUE)
plot(g[dmg], col = NA, border = ink, lwd = 0.9, add = TRUE)
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
xy <- st_coordinates(st_point_on_surface(st_geometry(places[match(top$nearest_place, places$NAME), ])))
inside <- lengths(st_intersects(st_as_sf(as.data.frame(xy), coords = 1:2, crs = cfg$crs), counties)) > 0
w <- strwidth(top$nearest_place, cex = 0.7) + 2 * strwidth("M", cex = 0.7); h <- 1.6 * strheight("M", cex = 0.7); drawn <- integer()
for (i in which(inside)) if (all(xy[i, 1] > xy[drawn, 1] + w[drawn] | xy[i, 1] + w[i] < xy[drawn, 1] | abs(xy[i, 2] - xy[drawn, 2]) > h)) drawn <- c(drawn, i)
points(xy[drawn, , drop = FALSE], pch = 21, bg = "white", col = ink, cex = 0.8)
lx <- xy[drawn, 1] + 0.5 * strwidth("M", cex = 0.7)
rect(lx, xy[drawn, 2] - h / 2, lx + w[drawn] - strwidth("M", cex = 0.7), xy[drawn, 2] + h / 2, col = "#ffffffcc", border = NA)
text(xy[drawn, , drop = FALSE], labels = top$nearest_place[drawn], pos = 4, cex = 0.7, col = ink)
# Color key: a light-to-dark bar for tiers 1 and 2, one color for known damage, an outline for 2023 damage.
n_tier <- format(as.vector(table(factor(out$tier, tiers))), big.mark = ",", trim = TRUE)
k <- legend("topright", bg = "white", box.col = "#9a9893", cex = 0.85, text.col = ink, pch = NA, x.intersp = 2.6,
            legend = c(sprintf("%s (%s sections)", lab, n_tier), sprintf("Flood damage found by inspectors, 2023 (%d)", sum(dmg)), "Darker: more of the section is in or near the zone"))
x0 <- k$rect$left + 0.6 * strwidth("M", cex = 0.85); x1 <- k$text$x[1] - 0.5 * strwidth("M", cex = 0.85); dy <- 0.42 * strheight("M", cex = 0.85) * 1.6
for (t in names(look$tier_ramp)) { y <- k$text$y[match(t, tiers)]
  rasterImage(as.raster(matrix(look$shade(rep(t, 101), 0:100 / 100), nrow = 1)), x0, y - dy, x1, y + dy) }
rect(x0, k$text$y[3] - dy, x1, k$text$y[3] + dy, col = look$tier_palette()[["known damage"]], border = NA)
rect(x0, k$text$y[4] - dy, x1, k$text$y[4] + dy, col = NA, border = ink, lwd = 1.2)
title("Domestic well sections in and near flood zones, by tier", adj = 0, cex.main = 1.05, col.main = ink)
mtext("Labels: tier 1 communities with the highest share of all their wells near the zone. Inspections cover parts of Tulare County.",
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

cat("\nExpected wells inside and near the zones:\n"); print(sm, row.names = FALSE)
cat("\nSections by tier (wells; expected wells near the zone, for sizing only; sections in DAC block groups; with 2023 damage):\n")
print(aggregate(cbind(sections = 1, dac_sections = dac_section, damage_sections = damage_section, domestic_wells, expected_wells_near_zone) ~ tier,
                data = out, FUN = sum), row.names = FALSE)
cat("\nTier 1 communities by share of all their wells near the zone:\n"); print(head(areas[areas$tier == "1", ], 25), row.names = FALSE)
cat("\nCommunities on the list only for damage found in 2023:\n"); print(areas[areas$tier == "known damage", ], row.names = FALSE)
cat("\nWrote outputs/well_testing_sections.csv, outputs/well_testing_areas.csv and outputs/maps/well_testing.png\n")
