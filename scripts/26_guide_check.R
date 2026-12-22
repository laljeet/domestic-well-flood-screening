# Does radar water mark flooding? The checks that took radar water out of the testing tiers (Dec 21, 2026). The tiers
# scored here are the earlier ones, built on radar water in 2017 and 2023, not the current list (23_well_testing_list.R).
#   A. Guides to 2023: sections with 2017 water, and sections in a flood map, scored against 2023 water: the share that
#      got water, beside the share of all sections, and at equal effort (the same number of visits, strongest first).
#   B. 2023 water by 2017 water and flood map together, the order of the earlier tiers.
#   C. The earlier tiers against winters not used to build them (testing$guide_check$winters).
# A and B use the flags of 3.4 (all radar water). Only sections the radar could mostly see (min_seen) are scored.
#   D. Is it flood water? 2023 against the same section's check winters: "above usual" is 2023 at least 10 (25) points of
#      the section's area over its highest check winter. Checked because the check winters look as wet as 2023.
#      A placebo applies the same rule to each ordinary winter; those exceed the others as often as 2023 does or more.
# Intervals are from a block bootstrap. Writes outputs/guide_check.csv, outputs/tier_check.csv,
# outputs/flood_vs_usual.csv and outputs/flood_vs_usual_placebo.csv.
source("R/spatial.R")
library(terra)
terraOptions(progress = 0)
options(width = 150)

cfg <- config::get()
o <- cfg$hazards$observed; gc <- cfg$testing$guide_check; near <- cfg$exposure$near_m; min_share <- cfg$exposure$area_min_share
sec <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
e <- read.csv("outputs/exposure_domestic_sections.csv", check.names = FALSE)
ag <- read.csv("outputs/agreement.csv", check.names = FALSE)
oc <- read.csv("outputs/observed_checks.csv", check.names = FALSE)
e <- e[match(sec$section_id, e$section_id), ]
ag <- ag[match(paste0("DS_", sec$section_id), ag$asset_id), ]
stopifnot(!anyNA(e$section_id), !anyNA(ag$asset_id))
d <- data.frame(section_id = sec$section_id, wells = sec$domestic_wells, map = ag$fema | ag$dwr_awareness, w17 = ag$observed_2017, w23 = ag$observed_2023,
                s17 = e$share_near_observed_2017, smap = pmax(e$share_near_fema_0.2pct, e$share_near_dwr_awareness_100yr))
# The earlier tiers: 1 water in both events, 2 in one event and a flood map, 3 in one event, 4 flood map only, after 17_observed_checks.R.
o2 <- oc[match(paste0("DS_", d$section_id), oc$asset_id), ]; wet <- o2$observed_2023_after_checks + o2$observed_2017_after_checks
d$tier <- ifelse(wet == 2, "1", ifelse(wet == 1 & d$map, "2", ifelse(wet == 1, "3", ifelse(d$map, "4", ifelse(o2$observed_2023 | o2$observed_2017, "confirm first", "not listed")))))

# Check winters by section, from Earth Engine (kept in data-raw with provenance; delete a file to fetch it again).
gj <- tempfile(fileext = ".geojson")
st_write(st_transform(st_simplify(sec["section_id"], dTolerance = 10), 4326), gj, quiet = TRUE, layer_options = "COORDINATE_PRECISION=5")
bb <- as.numeric(st_bbox(st_transform(st_buffer(st_as_sfc(st_bbox(sec)), 2000), 4326)))
ev <- setNames(lapply(gc$winters, function(y) list(flood = sprintf(c("%d-01-01", "%d-06-01"), y), baseline = sprintf(c("%d-08-01", "%d-11-01"), y - 1L))), gc$winters)
file_of <- function(y) sprintf("sentinel1_sections_wy%s.csv", y)
fetch <- names(ev)[!file.exists(file.path("data-raw", file_of(names(ev))))]
# Three winters at a time; each file is written only when its winter is complete.
runs <- parallel::mclapply(fetch, function(y) {
  args <- jsonlite::toJSON(c(list(bbox_lonlat = bb, flood = ev[[y]]$flood, baseline = ev[[y]]$baseline, near_m = near),
                             o[c("scale_m", "workers", "vv_max_db", "change_db", "max_slope_deg", "permanent_water_pct", "min_pixels")]), auto_unbox = TRUE)
  out <- system2(o$python, c("-I", "scripts/26_guide_check_gee.py", shQuote(args), shQuote(gj), shQuote(file.path("data-raw", file_of(y)))), stdout = TRUE)
  message("winter ", y, " ", tail(out, 1)); is.null(attr(out, "status"))
}, mc.cores = 3)
if (!all(vapply(runs, isTRUE, TRUE))) stop("Earth Engine step failed for winter(s) ", paste(fetch[!vapply(runs, isTRUE, TRUE)], collapse = ", "), "; rerun to fetch them")
logged <- read.csv("data-raw/provenance.csv")$file_name
for (y in names(ev)[!file_of(names(ev)) %in% logged]) log_provenance(
  sprintf("Sentinel-1 extra water by domestic-well section, winter %s (%s to %s against %s to %s), Earth Engine",
          y, ev[[y]]$flood[1], ev[[y]]$flood[2], ev[[y]]$baseline[1], ev[[y]]$baseline[2]),
  "https://developers.google.com/earth-engine/datasets/catalog/COPERNICUS_S1_GRD (scripts/26_guide_check_gee.py)", file_of(y), nrow(d))
W <- lapply(setNames(names(ev), names(ev)), function(y) { x <- read.csv(file.path("data-raw", file_of(y))); x[match(d$section_id, x$section_id), ] })
stopifnot(!anyNA(unlist(lapply(W, `[[`, "near"))))

# From the 2.4 tiles: the share of each section the radar could assess. The check winters flag a section by raster cells
# within near_m of flooded cells; on 300 random sections that rule is compared with the polygon rule of 3.4.
set.seed(1); smp <- sample(nrow(sec), 300)
tiles <- lapply(o$events, function(x) {
  r <- vrt(list.files(file.path("data-raw/sentinel1_tiles", x$name), "tif$", full.names = TRUE), overwrite = TRUE)
  v <- vect(st_transform(sec, crs(r)))
  m <- zonal(subst(r, NA, 0) == 255, rasterize(v, r, field = seq_len(nrow(sec))), "mean")   # 0 reads back as NA (2.4)
  near_share <- vapply(smp, function(i) {
    w <- subst(crop(r, ext(v[i]) + 2 * near, snap = "out"), NA, 0); w <- w > 0 & w < 255
    f <- focal(w, 1 * (focalMat(w, near, "circle") > 0), "max", na.rm = TRUE)
    mean(extract(f, v[i])[[2]], na.rm = TRUE)
  }, 0)
  y <- sub("wy", "", x$name); p <- e[[paste0("share_near_observed_", y)]][smp]
  cat(sprintf("Method check, %s: section shares correlate %.3f with 3.4; the flag agrees in %.0f%% of 300 sections\n", y,
              cor(near_share, p, use = "complete.obs"), 100 * mean((near_share >= min_share) == (p >= min_share), na.rm = TRUE)))
  data.frame(seen = 1 - m[match(seq_len(nrow(sec)), m[[1]]), 2])
})
names(tiles) <- vapply(o$events, `[[`, "", "name")
seen <- pmin(tiles$wy2017$seen, tiles$wy2023$seen); seen[is.na(seen)] <- 0   # one sliver section holds no pixel center
k <- seen >= gc$min_seen
cat(sprintf("\nRadar could see at least %.0f%% of %d of %d sections (%d of %d wells)\n", 100 * gc$min_seen, sum(k), nrow(d), sum(d$wells[k]), sum(d$wells)))

# Block bootstrap over block_km squares.
xy <- st_coordinates(st_centroid(st_geometry(sec))); bl <- paste(floor(xy[, 1] / (gc$block_km * 1e3)), floor(xy[, 2] / (gc$block_km * 1e3)))
boot <- function(rows, f) { L <- split(rows, bl[rows]); set.seed(1)
  quantile(replicate(gc$draws, f(unlist(L[sample.int(length(L), replace = TRUE)], use.names = FALSE))), c(.025, .975), na.rm = TRUE) }
row_of <- function(what, rows, pick) { g <- function(i) mean(d$w23[i][pick[i]]); q <- boot(rows, g)
  data.frame(comparison = what, sections = sum(pick[rows]), wet_2023 = g(rows), low = q[[1]], high = q[[2]]) }
strongest <- function(v, rows, n) { set.seed(1); p <- rep(FALSE, nrow(d)); p[rows[order(-v[rows], runif(length(rows)))][seq_len(n)]] <- TRUE; p }
score <- function(rows, scope) {
  n <- sum(d$w17[rows])
  cbind(scope = scope, rbind(
    row_of("all sections", rows, rep(TRUE, nrow(d))), row_of("water in 2017", rows, d$w17), row_of("in a flood map", rows, d$map),
    row_of("same number, strongest map signal", rows, strongest(d$smap, rows, n)),
    row_of("2017 water, in a map", rows, d$w17 & d$map), row_of("2017 water, no map", rows, d$w17 & !d$map),
    row_of("no 2017 water, in a map", rows, !d$w17 & d$map), row_of("no 2017 water, no map", rows, !d$w17 & !d$map)))
}
res <- rbind(score(which(k), "radar could see"), score(seq_len(nrow(d)), "all sections"))
res[c("wet_2023", "low", "high")] <- round(res[c("wet_2023", "low", "high")], 3)
write.csv(res, "outputs/guide_check.csv", row.names = FALSE)
cat("\nA and B. Share of sections with 2023 water (95% interval, block bootstrap)\n"); print(res, row.names = FALSE)

# C. Tiers in each check winter: share of sections with extra water.
tiers <- c("1", "2", "3", "4", "not listed")
tc <- do.call(rbind, lapply(as.character(gc$winters), function(y) { f <- W[[y]]$near >= min_share & W[[y]]$seen > 0; r <- k & W[[y]]$seen >= gc$min_seen
  data.frame(winter = as.integer(y), all = mean(f[r]), t(vapply(tiers, function(t) mean(f[r & d$tier == t]), 0)), sections = sum(r), check.names = FALSE) }))
names(tc)[3:7] <- c(paste0("tier_", 1:4), "not_listed")
tc[2:7] <- round(tc[2:7], 3)
write.csv(tc, "outputs/tier_check.csv", row.names = FALSE)
cat("\nC. Share of sections with extra water in winters not used to build the tiers\n"); print(tc, row.names = FALSE)
cat("Mean over winters:", paste(names(tc)[2:7], sprintf("%.2f", colMeans(tc[2:7])), collapse = " | "), "\n")

# D. 2023 against the section's own check winters.
N <- cbind(e$share_near_observed_2017, e$share_near_observed_2023, vapply(W, `[[`, numeric(nrow(d)), "near"))
colnames(N) <- c("2017", "2023", names(W)); N <- N[, order(colnames(N))]
cat("\nD. Share of sections with at least 5, 25 and 50% of their area near extra water, by winter\n")
print(round(t(vapply(c(.05, .25, .5), function(t) colMeans(N[k, ] >= t), numeric(ncol(N)))), 2))
usual <- apply(N[, names(W)], 1, max); fema1 <- e$share_near_fema_1pct >= min_share
fu <- do.call(rbind, lapply(c(.10, .25), function(g) {
  y <- N[, "2023"] - usual >= g
  do.call(rbind, lapply(list(c("in a flood map", "map"), c("in FEMA's 1% zone", "fema1"), c("water in 2017", "w17")), function(v) {
    pick <- if (v[2] == "fema1") fema1 else d[[v[2]]]; f <- function(i) mean(y[i][pick[i]]) / mean(y[i]); q <- boot(which(k), f)
    data.frame(above_usual_by = g, sections_above_usual = sum(y[k]), guide = v[1], times_average = round(f(which(k)), 2), low = round(q[[1]], 2), high = round(q[[2]], 2)) }))
}))
write.csv(fu, "outputs/flood_vs_usual.csv", row.names = FALSE)
cat("\nHow much more often each guide's sections were above usual in 2023 than the average section\n"); print(fu, row.names = FALSE)
# Placebo: the same rule applied to each ordinary winter. If "above usual" marked flooding, 2023 would stand out.
yr <- c(names(W), "2023")
placebo <- do.call(rbind, lapply(c(.10, .25), function(g) data.frame(above_others_by = g, winter = yr, sections =
  vapply(yr, function(y) sum(N[k, y] - apply(N[k, setdiff(yr, y)], 1, max) >= g), 0L))))
write.csv(placebo, "outputs/flood_vs_usual_placebo.csv", row.names = FALSE)
cat("\nPlacebo: sections where each winter is above the highest of the other three\n"); print(xtabs(sections ~ above_others_by + winter, placebo))
cat(sprintf("Tier-1 sections with extra water in every check winter: %.0f%%; above usual by 10 points in 2023: %d of %d\n",
            100 * mean(rowSums(N[k & d$tier == "1", names(W)] >= min_share) == length(W)), sum(N[, "2023"] - usual >= .1 & k & d$tier == "1"), sum(k & d$tier == "1")))
