# 3.3 Domestic well sections (Monte Carlo): domestic wells are known only to the section (about one square mile). Each
# well is placed uniformly at random in its section; it counts as exposed to a hazard layer if it lands within
# exposure$near_m of the layer, as for the point assets in 3.1. With independent placement, the number exposed in a
# section is binomial with p = the share of the section within near_m of the layer, so each draw takes that count
# directly (the same Monte Carlo without simulating coordinates). Reports the mean and 5th to 95th percentile per
# section and layer, and county totals for two seeds. Writes outputs/exposure_domestic_sections.csv and
# outputs/exposure_domestic_county.csv.
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
ex <- cfg$exposure
ds <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
hz <- st_read("data/hazards.gpkg", "hazard_set", quiet = TRUE)
layers <- hz$layer_id
sec_area <- as.numeric(st_area(ds))

# Share of each section inside a geometry: intersect with its polygon parts and sum by section.
share_in <- function(g) {
  if (any(st_geometry_type(g) == "GEOMETRYCOLLECTION")) g <- st_collection_extract(g, "POLYGON")
  parts <- st_sf(geometry = st_cast(g, "POLYGON"))
  x <- suppressWarnings(st_intersection(st_sf(k = seq_len(nrow(ds)), geometry = st_geometry(ds)), parts))
  a <- tapply(as.numeric(st_area(x)), factor(x$k, levels = seq_len(nrow(ds))), sum)
  a[is.na(a)] <- 0
  pmin(as.numeric(a) / sec_area, 1)
}
# Each layer clipped near the sections first (the buffer only matters there), then buffered by near_m as one geometry,
# so overlapping buffers are not counted twice.
near_zone <- st_buffer(st_union(st_geometry(ds)), ex$near_m + 1)
inside <- near <- matrix(0, nrow(ds), length(layers), dimnames = list(NULL, layers))
for (i in seq_along(layers)) {
  g <- st_intersection(st_geometry(hz)[i], near_zone)
  inside[, i] <- share_in(g)
  near[, i] <- share_in(st_buffer(g, ex$near_m))
}

# Monte Carlo: draws of exposed wells per section and layer, for each seed.
n <- ds$domestic_wells
mc <- lapply(setNames(ex$seeds, paste0("seed", ex$seeds)), function(seed) {
  set.seed(seed)
  lapply(setNames(layers, layers), function(l) matrix(rbinom(length(n) * ex$mc_draws, n, near[, l]), nrow = length(n)))
})

# Per section (first seed): shares, mean and 5th to 95th percentile of exposed wells.
first <- mc[[1]]
q <- function(m, p) apply(m, 1, quantile, probs = p, names = FALSE)
per <- do.call(cbind, lapply(layers, function(l) {
  m <- first[[l]]
  setNames(data.frame(round(inside[, l], 4), round(near[, l], 4), round(rowMeans(m), 2), q(m, 0.05), q(m, 0.95)),
           paste0(c("share_inside_", "share_near_", "exposed_mean_", "exposed_q05_", "exposed_q95_"), l))
}))
sections <- data.frame(section_id = ds$section_id, county = ds$county, domestic_wells = n, per, check.names = FALSE)
write.csv(sections, "outputs/exposure_domestic_sections.csv", row.names = FALSE)

# County totals with intervals, for each seed: sum the draws over the county's sections.
cty <- do.call(rbind, lapply(names(mc), function(sd) do.call(rbind, lapply(layers, function(l) {
  do.call(rbind, lapply(c(sort(unique(ds$county)), "All"), function(cn) {
    rows <- if (cn == "All") rep(TRUE, nrow(ds)) else ds$county == cn
    tot <- colSums(mc[[sd]][[l]][rows, , drop = FALSE])
    data.frame(seed = sd, layer = l, county = cn, domestic_wells = sum(n[rows]), exposed_mean = round(mean(tot), 1),
               exposed_q05 = quantile(tot, 0.05, names = FALSE), exposed_q95 = quantile(tot, 0.95, names = FALSE))
  }))
}))))
write.csv(cty, "outputs/exposure_domestic_county.csv", row.names = FALSE)

# Checks: shares between 0 and 1 and nested (inside <= near; FEMA 1% <= FEMA 0.2%); draws never exceed the wells; the
# two seeds agree on every county mean within 1% (or 1 well) and on intervals within 2%.
s1 <- cty[cty$seed == names(mc)[1], ]; s2 <- cty[cty$seed == names(mc)[2], ]
dm <- abs(s1$exposed_mean - s2$exposed_mean)
dq <- pmax(abs(s1$exposed_q05 - s2$exposed_q05), abs(s1$exposed_q95 - s2$exposed_q95))
stopifnot(all(inside >= 0 & inside <= near + 1e-9 & near <= 1), all(near[, "fema_1pct"] <= near[, "fema_0.2pct"] + 1e-6),
          all(sapply(first, function(m) all(m <= n))), all(dm <= pmax(1, 0.01 * s1$exposed_mean)),
          all(dq <= pmax(2, 0.02 * s1$exposed_q95)))

# Summary.
cat(sprintf("\n%d sections, %d domestic wells; exposed means within %g m; %d draws, seeds %s.\n", nrow(ds), sum(n), ex$near_m,
            ex$mc_draws, paste(ex$seeds, collapse = " and ")))
cat("\nCounty totals of exposed domestic wells, mean [5th, 95th percentile], first seed:\n")
tab <- with(s1, tapply(sprintf("%.0f [%g, %g]", exposed_mean, exposed_q05, exposed_q95), list(county, factor(layer, layers)), c))
print(noquote(tab[c(sort(unique(ds$county)), "All"), ]))
cat(sprintf("\nSeed stability: largest difference in a county mean %.1f wells; in an interval bound %g wells.\n", max(dm), max(dq)))
cat("\nSections with the most expected exposed wells, observed 2023:\n")
print(head(sections[order(-sections$exposed_mean_observed_2023),
                    c("section_id", "county", "domestic_wells", "share_near_observed_2023", "exposed_mean_observed_2023",
                      "exposed_q05_observed_2023", "exposed_q95_observed_2023", "share_near_fema_1pct")], 10), row.names = FALSE)
cat("\nWrote outputs/exposure_domestic_sections.csv and outputs/exposure_domestic_county.csv\n")
