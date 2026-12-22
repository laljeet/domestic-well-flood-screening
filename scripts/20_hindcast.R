# 7.1 Hindcast: treat the observed extent of an event (2.4) as truth and score each planning layer at the asset level,
# using the flags from 3.4 (a point within near_m; a service area or section with at least area_min_share flagged).
# For each planning layer, event and asset type: hits (planning and observed), misses (observed only), false alarms
# (planning only), correct negatives; probability of detection (POD), false alarm ratio (FAR) and critical success index
# (CSI). 2023 is the plan's test; 2017 is reported alongside. Writes outputs/hindcast_scores.csv,
# outputs/hindcast_missed_2023.csv and outputs/maps/hindcast_missed_2023.png.
source("R/spatial.R")
options(width = 160)

cfg <- config::get()
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
agr <- read.csv("outputs/agreement.csv", check.names = FALSE)
plan <- list(fema_1pct = agr$fema_level == "1pct", fema_0.2pct = agr$fema, dwr_awareness_100yr = agr$dwr_awareness,
             any_planning = agr$fema | agr$dwr_awareness)

score <- function(p, o) {
  h <- sum(p & o); m <- sum(!p & o); f <- sum(p & !o); cn <- sum(!p & !o)
  c(hits = h, misses = m, false_alarms = f, correct_negatives = cn, pod = h / (h + m), far = f / (h + f), csi = h / (h + m + f))
}
types <- c(sort(unique(agr$asset_type)), "all")
sc <- do.call(rbind, lapply(c("observed_2023", "observed_2017"), function(ev) do.call(rbind, lapply(names(plan), function(l) {
  do.call(rbind, lapply(types, function(t) {
    k <- if (t == "all") rep(TRUE, nrow(agr)) else agr$asset_type == t
    data.frame(event = ev, planning_layer = l, asset_type = t, t(round(score(plan[[l]][k], agr[[ev]][k]), 3)))
  }))
}))))
write.csv(sc, "outputs/hindcast_scores.csv", row.names = FALSE)

# Missed in 2023: assets with observed water and no planning layer.
missed <- agr[agr$observed_2023 & !plan$any_planning, c("asset_id", "asset_type", "pwsid", "name", "county", "population", "domestic_wells")]
write.csv(missed, "outputs/hindcast_missed_2023.csv", row.names = FALSE)
ink <- "#0b0b0b"; ink2 <- "#52514e"
col <- c(hit = "#2b8cbe", missed = "#d7301f")
cls <- ifelse(agr$observed_2023 & plan$any_planning, "hit", ifelse(agr$observed_2023, "missed", NA))
names(cls) <- agr$asset_id
png("outputs/maps/hindcast_missed_2023.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
for (k in names(col)) {
  sec <- a[a$asset_type == "domestic_section" & cls[a$asset_id] %in% k, ]
  if (nrow(sec)) plot(st_geometry(sec), col = col[k], border = NA, add = TRUE)
  sv <- a[a$asset_type == "service_area" & cls[a$asset_id] %in% k, ]
  if (nrow(sv)) plot(st_geometry(sv), col = NA, border = col[k], lwd = 1.3, add = TRUE)
}
for (k in names(col)) {
  p <- a[a$asset_type %in% c("public_well", "state_small_system") & cls[a$asset_id] %in% k, ]
  if (nrow(p)) plot(st_geometry(p), pch = 21, bg = col[k], col = ink, cex = 0.8, lwd = 0.4, add = TRUE)
}
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = "#9a9893", cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = col,
       legend = c(sprintf("Observed 2023, flagged by a planning map (%d)", sum(cls %in% "hit")),
                  sprintf("Observed 2023, missed by every planning map (%d)", sum(cls %in% "missed"))))
title("2023 hindcast: assets with observed water, hit or missed by the planning maps", adj = 0, cex.main = 1.05, col.main = ink)
mtext("Planning maps: FEMA 1% and 0.2%, DWR awareness. Sentinel-1 revisit (12 days in 2023) can miss short floods.",
      side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: the four outcomes add up to the assets of each type.
stopifnot(all(sc$hits + sc$misses + sc$false_alarms + sc$correct_negatives ==
              ifelse(sc$asset_type == "all", nrow(agr), as.vector(table(agr$asset_type)[sc$asset_type]))))

# Summary.
cat("\nHindcast at the asset level, all asset types (truth: observed water within the flag rules of 3.4):\n")
print(sc[sc$asset_type == "all", c("event", "planning_layer", "hits", "misses", "false_alarms", "pod", "far", "csi")], row.names = FALSE)
cat("\n2023, any planning layer, by asset type:\n")
print(sc[sc$event == "observed_2023" & sc$planning_layer == "any_planning", c("asset_type", "hits", "misses", "false_alarms", "pod", "far", "csi")],
      row.names = FALSE)
cat(sprintf("\nMissed in 2023 (observed water, no planning layer): %d assets; %s domestic wells in missed sections; service areas: %s\n",
            nrow(missed), format(sum(missed$domestic_wells, na.rm = TRUE), big.mark = ","),
            paste(unique(missed$name[missed$asset_type == "service_area"]), collapse = "; ")))
cat("Note: Sentinel-1 passed every 12 days in 2023 (6 in 2017); a short flood between passes that a map flags scores as a false\n")
cat("alarm of the map. Observed water includes any extra water (2.4), not only overbank flooding.\n")
cat("\nWrote outputs/hindcast_scores.csv, outputs/hindcast_missed_2023.csv and outputs/maps/hindcast_missed_2023.png\n")
