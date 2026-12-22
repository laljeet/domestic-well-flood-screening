# Phase 5 Priority index, per water system (PWSID) and per domestic-well section, ranked separately.
# 5.1 Three components on 0 to 1 (exposure, warning time, and supply exposed for systems or well age for sections; definitions
#     and weights in config.yml,
#     priority), combined by the weights; component distributions plot.
# 5.2 Weight sensitivity: 1,000 weight sets from a flat Dirichlet; median rank and 5th to 95th percentile rank among
#     exposed units, and a flag where top-n status depends on the weights.
# 5.3 SAFER-style output: CSV and GeoPackage per PWSID and per section, and a check against communities known to have
#     flooded in 2023.
# Exposure comes from the flood zones alone (Dec 21, 2026): radar water missed most of the structures damaged in 2023 and
# reads ordinary winters as wet (26, 27). No component depends on how many people or wells a unit has.
# Disadvantaged-community status (DWR, 2023) is carried beside the index, never weighted.
# Writes outputs/priority_systems.csv, outputs/priority_sections.csv, data/priority.gpkg (layers systems and
# domestic_sections), outputs/maps/priority_components.png and outputs/maps/priority_index.png.
source("R/spatial.R")
options(width = 170)

cfg <- config::get()
pr <- cfg$priority
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
ds <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
agr <- read.csv("outputs/agreement.csv", check.names = FALSE)
lk <- read.csv("outputs/stream_links.csv", check.names = FALSE)
sdwis <- read.csv("data-raw/sdwis_water_systems.csv", colClasses = "character")
src_cols <- c("fema", "dwr_awareness")

pct <- function(x) { r <- (rank(x, ties.method = "average", na.last = "keep") - 1) / (sum(!is.na(x)) - 1); r[is.na(r)] <- 0.5; r }
wscore <- function(cls) ifelse(is.na(cls), 0, unlist(pr$warning_scores)[cls])
# Zone score: 1 in or near a 1% annual chance zone (FEMA 1% or DWR awareness), zone_02_score in FEMA's 0.2% zone only, 0
# outside both. The same order as the tiers of 23_well_testing_list.R.
agr$zone_score <- ifelse(agr$fema_level == "1pct" | agr$dwr_awareness, 1, ifelse(agr$fema, pr$zone_02_score, 0))
agr$flagged <- agr$zone_score > 0
agr$sources <- apply(agr[src_cols], 1, function(r) paste(src_cols[r], collapse = ";"))
agr$warning_class <- lk$warning_class[match(agr$asset_id, lk$asset_id)]
agr$wscore <- wscore(agr$warning_class)

# Systems: every PWSID with a service area, wells in use or a small-system point; parts are its assets.
sys_assets <- agr[agr$asset_type != "domestic_section", ]
ids <- sort(unique(sys_assets$pwsid))
by <- split(sys_assets, sys_assets$pwsid)[ids]
pick <- function(x, type, col) { v <- x[[col]][x$asset_type == type]; if (length(v)) v[1] else NA }
sys <- data.frame(pwsid = ids, stringsAsFactors = FALSE)
sys$name <- vapply(by, function(x) { v <- x$name[x$asset_type %in% c("service_area", "state_small_system")]; if (length(v)) v[1] else x$name[1] }, "")
sys$system_type <- vapply(by, function(x) { v <- x$system_type[!is.na(x$system_type)]; if (length(v)) v[1] else NA_character_ }, "")
sys$county <- vapply(by, function(x) names(sort(table(x$county), decreasing = TRUE))[1], "")
sys$population <- vapply(by, function(x) { p <- c(pick(x, "service_area", "population"), pick(x, "state_small_system", "population"));
                                           p <- p[!is.na(p)]; if (length(p)) as.numeric(p[1]) else NA_real_ }, 0)
miss <- is.na(sys$population)
sys$population[miss] <- as.numeric(sdwis$population_served_count[match(sys$pwsid[miss], sdwis$pwsid)])
sys$parts <- vapply(by, function(x) paste(names(table(x$asset_type)), table(x$asset_type), collapse = ", "), "")
srcs <- t(vapply(by, function(x) colSums(x[src_cols]) > 0, logical(length(src_cols))))
sys[src_cols] <- srcs
sys$sources <- apply(srcs, 1, function(r) paste(src_cols[r], collapse = ";"))
sys$exposure <- vapply(by, function(x) max(x$zone_score), 0)
sys$warning_class <- vapply(by, function(x) { f <- x[x$flagged, ]; if (!nrow(f)) NA_character_ else f$warning_class[which.max(f$wscore)] }, "")
sys$warning <- wscore(sys$warning_class)
# Third component for systems, supply exposed: the share of its sources in or near a flood zone, independent of how
# many people it serves. It is built from the same flags as exposure, so it measures how much of the supply is exposed,
# not an independent vulnerability. Wells in use are its sources; a state small system's point is its one source;
# systems with neither take 0.5.
src_share <- vapply(by, function(x) {
  s <- x[x$asset_type %in% c("public_well", "state_small_system"), ]
  if (nrow(s)) mean(s$flagged) else NA_real_
}, 0)
sys$sources_flagged_share <- round(src_share, 3)
sys$supply_or_age <- ifelse(is.na(src_share), 0.5, src_share)

# Sections: exposure and warning from their own row; third component well age (older higher), not well count.
sec <- agr[agr$asset_type == "domestic_section", c("asset_id", "county", "domestic_wells", src_cols, "sources", "zone_score", "flagged", "warning_class", "wscore")]
sec$section_id <- sub("^DS_", "", sec$asset_id)
sec$year_median <- ds$year_median[match(sec$section_id, ds$section_id)]
sec$exposure <- sec$zone_score
sec$warning <- ifelse(sec$flagged, sec$wscore, 0)
sec$warning_class[!sec$flagged] <- NA
sec$supply_or_age <- pct(-sec$year_median)

# 5.1 Index, rank and bin. Ranks and bins are among exposed units of the type.
w <- unlist(pr$weights); w <- w / sum(w)
score <- function(d) {
  d$index <- round(w[["exposure"]] * d$exposure + w[["warning"]] * d$warning + w[["supply_or_age"]] * d$supply_or_age, 4)
  e <- d$exposure > 0
  d$rank <- NA_integer_
  d$rank[e] <- rank(-d$index[e], ties.method = "min")
  n <- sum(e)
  # Tied units share a bin, set by the average of their tied ranks.
  ra <- rep(NA_real_, nrow(d)); ra[e] <- rank(-d$index[e], ties.method = "average")
  d$priority_bin <- ifelse(!e, "Not exposed", ifelse(ra <= ceiling(pr$high_share * n), "High",
                                                     ifelse(ra <= ceiling(pr$medium_share * n), "Medium", "Low")))
  d
}
sys <- score(sys); sec <- score(sec)

# 5.2 Weight sensitivity: flat Dirichlet weights; ranks among exposed units for each draw.
set.seed(pr$seed)
g <- matrix(rgamma(3 * pr$dirichlet_draws, 1), ncol = 3)
W <- g / rowSums(g)
sens <- function(d) {
  e <- which(d$exposure > 0)
  comp <- as.matrix(d[e, c("exposure", "warning", "supply_or_age")])
  ranks <- apply(comp %*% t(W), 2, function(v) rank(-v, ties.method = "min"))
  d$rank_median <- d$rank_q05 <- d$rank_q95 <- d$top_n_share <- NA
  d$rank_median[e] <- apply(ranks, 1, median)
  d$rank_q05[e] <- apply(ranks, 1, quantile, 0.05, names = FALSE)
  d$rank_q95[e] <- apply(ranks, 1, quantile, 0.95, names = FALSE)
  d$top_n_share[e] <- rowMeans(ranks <= pr$top_n)
  d$weight_dependent <- !is.na(d$top_n_share) & d$top_n_share > pr$weight_dependent[[1]] & d$top_n_share < pr$weight_dependent[[2]]
  d
}
sys <- sens(sys); sec <- sens(sec)

# 5.3 Outputs: CSV per PWSID and per section, sorted by rank; GeoPackage with the service area (or the system's points)
# and the section polygons.
sys$supply_exposed <- sys$supply_or_age; sec$well_age <- sec$supply_or_age
sys_cols <- c("pwsid", "name", "system_type", "county", "population", "parts", "sources",
              "exposure", "warning_class", "warning", "sources_flagged_share", "supply_exposed", "index", "rank", "priority_bin",
              "rank_median", "rank_q05", "rank_q95", "top_n_share", "weight_dependent", "dac", "mhi")
sec_cols <- c("section_id", "county", "domestic_wells", "year_median", "sources",
              "exposure", "warning_class", "warning", "well_age", "index", "rank", "priority_bin", "rank_median", "rank_q05",
              "rank_q95", "top_n_share", "weight_dependent", "dac", "mhi")
sys <- sys[order(is.na(sys$rank), sys$rank, -sys$index), ]
sec <- sec[order(is.na(sec$rank), sec$rank, -sec$index), ]
geom_sys <- do.call(c, lapply(sys$pwsid, function(p) {
  x <- a[a$pwsid %in% p & a$asset_type != "domestic_section", ]
  sa <- x[x$asset_type == "service_area", ]
  if (nrow(sa)) st_geometry(sa)[1] else st_union(st_geometry(x))
}))

# Disadvantaged-community status (DWR IRWM DAC layers, 2023), shown beside the index and never weighted: the block
# group under a section's centroid or a system's service area (or its points). Downloaded once with provenance; the
# place table is for scripts/23_well_testing_list.R.
dac_bg_file <- "data-raw/dwr_dac_blockgroups_2023.geojson"
dac_pl_file <- "data-raw/dwr_dac_places_2023.csv"
arcgis_count <- function(url, where) httr::content(httr::RETRY("GET", paste0(url, "/query"), times = 5, pause_base = 10,
  query = list(where = where, returnCountOnly = "true", f = "json")))$count
if (!file.exists(dac_bg_file)) {
  where <- sprintf("COUNTYFP20 IN (%s)", paste0("'", substr(vapply(cfg$study_area$counties, `[[`, "", "geoid"), 3, 5), "'", collapse = ", "))
  r <- httr::RETRY("GET", paste0(cfg$dac$blockgroup_url, "/query"), times = 5, pause_base = 10,
                   query = list(where = where, outFields = "GEOID20,DAC23,MHI23,Pop23", outSR = 4326, f = "geojson"))
  httr::stop_for_status(r)
  writeLines(httr::content(r, "text", encoding = "UTF-8"), dac_bg_file)
  n <- arcgis_count(cfg$dac$blockgroup_url, where); got <- nrow(st_read(dac_bg_file, quiet = TRUE))
  if (got != n) { unlink(dac_bg_file); stop(sprintf("DAC block groups: %d of %d", got, n)) }
  log_provenance("DWR disadvantaged communities by Census block group, 2023 (ACS 2019-2023), Kern, Kings and Tulare",
                 cfg$dac$blockgroup_url, basename(dac_bg_file), got)
}
if (!file.exists(dac_pl_file)) {
  r <- httr::RETRY("GET", paste0(cfg$dac$place_url, "/query"), times = 5, pause_base = 10,
                   query = list(where = "1=1", outFields = "GEOID,PlaceNames,DAC23,MHI23,Pop23", returnGeometry = "false", f = "json"))
  httr::stop_for_status(r)
  pl <- jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"))$features$attributes
  n <- arcgis_count(cfg$dac$place_url, "1=1")
  if (nrow(pl) != n) stop(sprintf("DAC places: %d of %d", nrow(pl), n))
  write.csv(pl, dac_pl_file, row.names = FALSE)
  log_provenance("DWR disadvantaged communities by Census place, 2023 (ACS 2019-2023), California", cfg$dac$place_url,
                 basename(dac_pl_file), nrow(pl))
}
bg <- read_layer(dac_bg_file)
dac_at <- function(g) { j <- st_intersects(st_point_on_surface(g), bg); k <- vapply(j, function(v) if (length(v)) v[1] else NA_integer_, 0L)
  data.frame(dac = ifelse(bg$DAC23[k] %in% "Y", "yes", ifelse(bg$DAC23[k] %in% "N", "no", "no data")), mhi = bg$MHI23[k]) }
d_sys <- dac_at(geom_sys); sys$dac <- d_sys$dac; sys$mhi <- d_sys$mhi
d_sec <- dac_at(st_geometry(ds)[match(sec$section_id, ds$section_id)]); sec$dac <- d_sec$dac; sec$mhi <- d_sec$mhi
write.csv(sys[sys_cols], "outputs/priority_systems.csv", row.names = FALSE)
write.csv(sec[sec_cols], "outputs/priority_sections.csv", row.names = FALSE)
write_layer(st_sf(sys[sys_cols], geometry = geom_sys), "priority.gpkg", "systems")
write_layer(st_sf(sec[sec_cols], geometry = st_geometry(ds)[match(sec$section_id, ds$section_id)]), "priority.gpkg", "domestic_sections")

# Figure: component distributions among exposed units, by unit type.
ink <- "#0b0b0b"; ink2 <- "#52514e"
png("outputs/maps/priority_components.png", width = 10, height = 6, units = "in", res = 150)
par(mfrow = c(2, 4), mar = c(4, 4, 3, 1), oma = c(0, 0, 2, 0))
for (d in list(list("Systems", sys, "supply exposed"), list("Domestic-well sections", sec, "well age"))) {
  x <- d[[2]][d[[2]]$exposure > 0, ]
  for (k in c("exposure", "warning", "supply_or_age", "index")) {
    lab <- if (k == "supply_or_age") d[[3]] else k
    hist(x[[k]], breaks = seq(0, 1, 0.05), col = "#9ecae1", border = "white", main = sprintf("%s: %s", d[[1]], lab), xlab = lab,
         cex.main = 0.95, col.main = ink, font.main = 1)
  }
}
mtext("Priority index components among exposed units (0 to 1)", outer = TRUE, cex = 1, col = ink)
invisible(dev.off())

# Map: priority bins (sections filled, service areas outlined, other systems as points).
bcol <- c(High = "#b2182b", Medium = "#ef8a62", Low = "#fddbc7")
png("outputs/maps/priority_index.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
gs <- st_geometry(ds)[match(sec$section_id, ds$section_id)]
for (b in rev(names(bcol))) if (any(sec$priority_bin == b)) plot(gs[sec$priority_bin == b], col = bcol[b], border = NA, add = TRUE)
poly <- st_geometry_type(geom_sys) %in% c("POLYGON", "MULTIPOLYGON")
for (b in rev(names(bcol))) {
  m <- sys$priority_bin == b
  if (any(m & poly)) plot(geom_sys[m & poly], col = NA, border = bcol[b], lwd = 1.3, add = TRUE)
  if (any(m & !poly)) plot(st_centroid(geom_sys[m & !poly]), pch = 21, bg = bcol[b], col = ink, cex = 0.8, lwd = 0.4, add = TRUE)
}
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = "#9a9893", cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = bcol,
       legend = sprintf("%s (%d systems, %d sections)", names(bcol), as.vector(table(factor(sys$priority_bin, names(bcol)))),
                        as.vector(table(factor(sec$priority_bin, names(bcol))))))
title("Flood screening index: water systems and domestic-well sections", adj = 0, cex.main = 1.1, col.main = ink)
mtext("Equal weights on exposure, warning time and supply exposed (systems) or well age (sections); sections filled, service areas outlined",
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# 5.3 Sanity check: communities known to have flooded in 2023.
pts <- st_transform(st_as_sf(do.call(rbind, lapply(pr$check_communities, as.data.frame)), coords = c("lon", "lat"), crs = 4326), cfg$crs)
n_sys <- sum(sys$exposure > 0); n_sec <- sum(sec$exposure > 0)
chk <- do.call(rbind, lapply(seq_len(nrow(pts)), function(i) {
  s <- sys[grepl(pts$system[i], sys$name, ignore.case = TRUE) & sys$system_type %in% "community", ][1, ]
  near <- st_is_within_distance(gs, pts[i, ], pr$check_radius_km * 1000, sparse = FALSE)[, 1]
  ns <- sec[near, ]
  why <- if (is.na(s$pwsid) || s$priority_bin == "High") "" else
    paste(c(if (s$exposure == 0) "no flood zone reaches its service area or wells" else sprintf("flagged by %s", s$sources),
            sprintf("warning %s", ifelse(is.na(s$warning_class), "none", s$warning_class)),
            sprintf("supply exposed %.2f (share of sources flagged %s)", s$supply_or_age,
                    ifelse(is.na(s$sources_flagged_share), "unknown", format(s$sources_flagged_share)))), collapse = "; ")
  data.frame(community = pts$name[i], system = s$name, system_bin = s$priority_bin,
             system_rank = ifelse(is.na(s$rank), NA, sprintf("%d of %d", s$rank, n_sys)),
             sections_within_km = nrow(ns), sections_high = sum(ns$priority_bin == "High"), sections_medium = sum(ns$priority_bin == "Medium"),
             best_section_rank = ifelse(all(is.na(ns$rank)), NA, sprintf("%d of %d", min(ns$rank, na.rm = TRUE), n_sec)),
             why_system_not_high = why)
}))

# Checks: components in [0, 1]; one row per unit; every exposed unit ranked and binned; rank intervals contain the median.
stopifnot(all(unlist(sys[c("exposure", "warning", "supply_or_age", "index")]) >= 0), all(unlist(sys[c("exposure", "warning", "supply_or_age", "index")]) <= 1),
          all(unlist(sec[c("exposure", "warning", "supply_or_age", "index")]) >= 0), all(unlist(sec[c("exposure", "warning", "supply_or_age", "index")]) <= 1),
          !anyDuplicated(sys$pwsid), !anyDuplicated(sec$section_id), nrow(sec) == nrow(ds),
          all(!is.na(sys$rank[sys$exposure > 0])), all(sys$rank_q05 <= sys$rank_median & sys$rank_median <= sys$rank_q95, na.rm = TRUE),
          all(sec$rank_q05 <= sec$rank_median & sec$rank_median <= sec$rank_q95, na.rm = TRUE))

# Summary.
cat(sprintf("\nWeights: exposure %.2f, warning %.2f, supply exposed or well age %.2f.\n", w[["exposure"]], w[["warning"]], w[["supply_or_age"]]))
for (d in list(list("Systems", sys), list("Domestic-well sections", sec))) {
  x <- d[[2]][d[[2]]$exposure > 0, ]
  cat(sprintf("\n%s: %d of %d exposed. Components among exposed units (mean, SD, correlation with the index):\n", d[[1]], nrow(x), nrow(d[[2]])))
  print(round(sapply(c("exposure", "warning", "supply_or_age"), function(k) c(mean = mean(x[[k]]), sd = sd(x[[k]]), cor_index = cor(x[[k]], x$index))), 2))
  cat("Bins: "); print(table(factor(d[[2]]$priority_bin, c("High", "Medium", "Low", "Not exposed"))))
  cat(sprintf("Top-%d status depends on the weights for %d units.\n", pr$top_n, sum(d[[2]]$weight_dependent)))
}
cat("\nTop 15 systems:\n")
print(head(sys[c("pwsid", "name", "county", "population", "sources", "warning_class", "index", "rank", "rank_q05", "rank_q95")], 15), row.names = FALSE)
cat("\nTop 10 domestic-well sections:\n")
print(head(sec[c("section_id", "county", "domestic_wells", "year_median", "sources", "warning_class", "index", "rank", "rank_q05", "rank_q95")], 10), row.names = FALSE)
cat("\n5.3 check, communities known to have flooded in 2023:\n")
print(chk[, 1:8], row.names = FALSE)
for (i in which(chk$why_system_not_high != "")) cat(sprintf("  %s system not High: %s\n", chk$community[i], chk$why_system_not_high[i]))
cat("\nWrote outputs/priority_systems.csv, outputs/priority_sections.csv, data/priority.gpkg, outputs/maps/priority_components.png and outputs/maps/priority_index.png\n")
