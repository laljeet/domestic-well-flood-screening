# 3.4 Agreement score: for every asset (1.5), which hazard sources flag it and how many. A layer flags a point asset
# within exposure$near_m (3.1); a service area with at least area_min_share of its area inside or any exposed well
# (3.2); a domestic-well section with at least area_min_share of its area within near_m (3.3). Four sources, each
# counted once: FEMA (its 0.2% layer includes the 1% zone; fema_level keeps which zone), DWR awareness, observed 2023
# and observed 2017. Planning and observed counts are kept apart. Writes outputs/agreement.csv and
# outputs/maps/agreement.png.
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
ex <- cfg$exposure
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
pts <- read.csv("outputs/exposure_points.csv", check.names = FALSE)
sa <- read.csv("outputs/exposure_service_areas.csv", check.names = FALSE)
dom <- read.csv("outputs/exposure_domestic_sections.csv", check.names = FALSE)
layers <- c("fema_1pct", "fema_0.2pct", "dwr_awareness_100yr", "observed_2023", "observed_2017")

# Flag matrix: one row per asset, one column per layer.
flag <- matrix(FALSE, nrow(a), length(layers), dimnames = list(a$asset_id, layers))
i <- match(pts$asset_id, a$asset_id)
for (l in layers) flag[i, l] <- pts[[paste0("exposed_", l)]]
i <- match(paste0("SA_", sa$pwsid), a$asset_id)
for (l in layers) flag[i, l] <- sa[[paste0("share_", l)]] >= ex$area_min_share | sa[[paste0("exposed_wells_", l)]] > 0
i <- match(paste0("DS_", dom$section_id), a$asset_id)
for (l in layers) flag[i, l] <- dom[[paste0("share_near_", l)]] >= ex$area_min_share
stopifnot(!anyNA(match(pts$asset_id, a$asset_id)), !anyNA(match(paste0("SA_", sa$pwsid), a$asset_id)),
          !anyNA(match(paste0("DS_", dom$section_id), a$asset_id)))

src <- cbind(fema = flag[, "fema_0.2pct"], dwr_awareness = flag[, "dwr_awareness_100yr"],
             observed_2023 = flag[, "observed_2023"], observed_2017 = flag[, "observed_2017"])
out <- data.frame(st_drop_geometry(a[, c("asset_id", "asset_type", "pwsid", "name", "system_type", "county", "population",
                                         "domestic_wells")]),
                  fema_level = ifelse(flag[, "fema_1pct"], "1pct", ifelse(flag[, "fema_0.2pct"], "0.2pct", "none")),
                  src, planning_count = rowSums(src[, c("fema", "dwr_awareness")]),
                  observed_count = rowSums(src[, c("observed_2023", "observed_2017")]), agreement = rowSums(src),
                  sources = apply(src, 1, function(r) paste(colnames(src)[r], collapse = ";")), check.names = FALSE)
out$agreement_class <- cut(out$agreement, c(-1, 0, 1, 2, 4), c("none", "single source", "two sources", "three or more"))
write.csv(out, "outputs/agreement.csv", row.names = FALSE)

# Map: domestic-well sections and service areas filled by class, wells and small systems as points on top.
col <- c(none = NA, "single source" = "#9ecae1", "two sources" = "#3182bd", "three or more" = "#08306b")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
cls <- setNames(as.character(out$agreement_class), out$asset_id)
png("outputs/maps/agreement.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
for (k in names(col)[-1]) {
  sec <- a[a$asset_type == "domestic_section" & cls[a$asset_id] == k, ]
  if (nrow(sec)) plot(st_geometry(sec), col = col[k], border = NA, add = TRUE)
}
for (k in names(col)[-1]) {
  sv <- a[a$asset_type == "service_area" & cls[a$asset_id] == k, ]
  if (nrow(sv)) plot(st_geometry(sv), col = NA, border = col[k], lwd = 1.2, add = TRUE)
}
for (k in names(col)[-1]) {
  p <- a[a$asset_type %in% c("public_well", "state_small_system") & cls[a$asset_id] == k, ]
  if (nrow(p)) plot(st_geometry(p), pch = 21, bg = col[k], col = ink, cex = 0.7, lwd = 0.4, add = TRUE)
}
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = col[-1],
       legend = sprintf("%s (%d assets)", names(col)[-1], as.vector(table(out$agreement_class))[-1]))
title("Hazard agreement by asset: FEMA, DWR awareness, observed 2023, observed 2017", adj = 0, cex.main = 1.05, col.main = ink)
mtext("Domestic-well sections filled, service areas outlined, wells and small systems as points; unflagged assets not drawn.",
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: one row per asset; counts add up; sources list matches the count.
stopifnot(nrow(out) == nrow(a), !anyDuplicated(out$asset_id), all(out$agreement == out$planning_count + out$observed_count),
          all(lengths(strsplit(out$sources, ";")) == out$agreement))

# Summary.
cat(sprintf("\n%d assets; agreement counts FEMA, DWR awareness, observed 2023 and observed 2017 (0 to 4).\n", nrow(out)))
cat("\nAssets by agreement score and type:\n")
print(addmargins(table(out$asset_type, out$agreement)))
cat("\nPlanning maps (rows) against observed events (columns), by number of sources that flag the asset:\n")
for (t in unique(out$asset_type)) {
  cat("\n", t, "\n"); print(table(planning = out$planning_count[out$asset_type == t], observed = out$observed_count[out$asset_type == t]))
}
cat("\nMost common source combinations:\n")
print(head(sort(table(out$sources[out$agreement > 0]), decreasing = TRUE), 10))
gap <- out$observed_count > 0 & out$planning_count == 0
cat(sprintf("\nFlagged by observed water but by no planning map: %d assets (%s)\n", sum(gap),
            paste(names(table(out$asset_type[gap])), table(out$asset_type[gap]), collapse = ", ")))
cat("\nWrote outputs/agreement.csv and outputs/maps/agreement.png\n")
