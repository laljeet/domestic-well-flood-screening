# Sensitivity of the domestic well testing list (23_well_testing_list.R) to the distance rule. The tiers of 23 are rebuilt
# with the flood zones taken within each distance in testing$sensitivity_m instead of exposure$near_m. Writes
# outputs/well_testing_sensitivity.csv (one row per section and, at every distance, its tier and share, and the share of
# every section in or near the high-risk zone and either zone, on the list or not) and prints how the tiers and the order
# of tier-1 communities change.
source("R/spatial.R")
options(width = 170)

cfg <- config::get()
near <- cfg$exposure$near_m; min_share <- cfg$exposure$area_min_share
dists <- sort(c(near, unlist(cfg$testing$sensitivity_m)))
ds <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
hz <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)
base <- read.csv("outputs/well_testing_sections.csv")
places <- read_layer(file.path("/vsizip", "data-raw", basename(cfg$testing$places_url)))
damage <- lengths(st_intersects(ds, { p <- flood_inspections(cfg); p[p$damaged, ] })) > 0

out <- data.frame(section_id = ds$section_id, county = ds$county, nearest_place = places$NAME[st_nearest_feature(st_centroid(st_geometry(ds)), places)],
                  domestic_wells = ds$domestic_wells)
for (d in dists) {
  z <- flood_zone_shares(ds, hz, d)
  tier <- ifelse(z$near_1pct >= min_share, "1", ifelse(z$near_any >= min_share, "2", ifelse(damage, "known damage", "not listed")))
  out[[paste0("tier_", d, "m")]] <- tier
  out[[paste0("share_", d, "m")]] <- ifelse(tier == "not listed", 0, round(ifelse(tier == "1", z$near_1pct, z$near_any), 3))
  out[[paste0("near_high_", d, "m")]] <- round(z$near_1pct, 4); out[[paste0("near_any_", d, "m")]] <- round(z$near_any, 4)
}
# Check: at near_m this is the testing list of 23.
k <- match(base$section_id, out$section_id)
stopifnot(identical(out[[paste0("tier_", near, "m")]][k], base$tier), max(abs(out[[paste0("share_", near, "m")]][k] - base$share_of_wells_near_zone)) < 1e-9,
          all(out[[paste0("tier_", near, "m")]][-k] == "not listed"), identical(out$nearest_place[k], base$nearest_place))
write.csv(out, "outputs/well_testing_sensitivity.csv", row.names = FALSE)

tiers <- c("1", "2", "known damage", "not listed")
cat("\nDomestic wells (and sections) by tier and distance:\n")
print(data.frame(tier = tiers, sapply(setNames(dists, paste0(dists, "m")), function(d) {
  t <- factor(out[[paste0("tier_", d, "m")]], tiers)
  sprintf("%d (%d)", as.vector(tapply(out$domestic_wells, t, sum, default = 0)), as.vector(table(t)))
}), check.names = FALSE), row.names = FALSE)

# Tier-1 communities by the share of all their wells near the high-risk zone at each distance (community_table(), as in 23).
top <- function(d) {
  a <- community_table(data.frame(out[c("nearest_place", "county", "domestic_wells")], dac = "", flood_damage_2023 = "",
                                  tier = out[[paste0("tier_", d, "m")]], near_high = out[[paste0("near_high_", d, "m")]], near_any = out[[paste0("near_any_", d, "m")]]))
  a <- a[a$tier == "1", ]
  setNames(data.frame(a$nearest_place, round(a$share, 3), a$rank), c("nearest_place", paste0("share_", d), paste0("rank_", d)))
}
m <- Reduce(function(x, y) merge(x, y, by = "nearest_place", all = TRUE), lapply(dists, top))
rk <- function(d) m[[paste0("rank_", d)]]
for (d in setdiff(dists, near)) cat(sprintf("Tier-1 places at both %d m and %d m: %d; rank correlation (Spearman) of their order: %.2f\n",
  near, d, sum(!is.na(rk(near)) & !is.na(rk(d))), cor(rk(near), rk(d), method = "spearman", use = "complete.obs")))
cat(sprintf("\nTop 15 tier-1 places at %d m, with share and rank at each distance:\n", near))
print(head(m[order(rk(near)), ], 15), row.names = FALSE)
cat("\nNamed places:\n"); print(m[m$nearest_place %in% c("Allensworth", "Alpaugh", "Corcoran", "Lost Hills", "Three Rivers", "Springville", "Lindsay", "Woodlake"), ], row.names = FALSE)
cat("\nWrote outputs/well_testing_sensitivity.csv\n")
