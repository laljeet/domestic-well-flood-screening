# 4.5 Asset to stream links: each asset flagged by at least one hazard source (3.4) is linked to the nearest named
# natural stream (NHDPlus HR) within streams$link_max_m and given the Project 1 warning-time class from that reach:
# dam-regulated (below a flood-control dam), flashy uncontrolled (drainage area up to flashy_max_sqmi), moderate
# uncontrolled (moderate_min_sqmi or more), or intermediate (in between: needs judgment). A link is approximate when a
# named canal is nearer than the stream or the stream is a managed valley channel (config). Assets with no stream within
# reach are "unlinked". Writes
# outputs/stream_links.csv. Map: outputs/maps/stream_links.png.
source("R/spatial.R")
library(httr)
options(width = 160)

cfg <- config::get()
st <- cfg$streams
study <- st_read("data/study_area.gpkg", "study_area", quiet = TRUE)
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
a <- st_read("data/assets.gpkg", "assets", quiet = TRUE)
agr <- read.csv("outputs/agreement.csv", check.names = FALSE)

# Download: named network flowlines (streams, artificial paths, canals) over the study area in tiles, pages of 1000,
# saved as served and zipped (not in git).
bb <- st_bbox(st_transform(study, 4326))
xs <- seq(floor(bb[["xmin"]] / st$tile_deg) * st$tile_deg, bb[["xmax"]], by = st$tile_deg)
ys <- seq(floor(bb[["ymin"]] / st$tile_deg) * st$tile_deg, bb[["ymax"]], by = st$tile_deg)
dir <- file.path(tempdir(), "nhdplus"); unlink(dir, recursive = TRUE); dir.create(dir)
where <- "gnis_name IS NOT NULL AND ftype IN (336, 460, 558)"
fields <- "nhdplusid,gnis_name,ftype,totdasqkm,streamorde,levelpathi,hydroseq"
for (x in xs) for (y in ys) {
  q <- list(where = where, geometry = paste(x, y, x + st$tile_deg, y + st$tile_deg, sep = ","), geometryType = "esriGeometryEnvelope",
            inSR = 4326, spatialRel = "esriSpatialRelIntersects")
  n <- jsonlite::fromJSON(content(RETRY("GET", paste0(st$nhdplus_url, "/query"), timeout(600), times = 4,
                                        query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
  if (n > 0) for (off in seq(0, n - 1, by = 1000)) {
    r <- RETRY("GET", paste0(st$nhdplus_url, "/query"), timeout(600), times = 4,
               query = c(q, outFields = fields, orderByFields = "nhdplusid", resultOffset = off, resultRecordCount = 1000,
                         outSR = 4326, f = "geojson"))
    stop_for_status(r)
    writeBin(content(r, "raw"), file.path(dir, sprintf("nhdplus_%.1f_%.1f_%05d.geojson", x, y, off)))
  }
}
files <- list.files(dir, full.names = TRUE)
fl <- do.call(rbind, lapply(files, function(f) suppressMessages(read_layer(f))[, c("nhdplusid", "gnis_name", "ftype", "totdasqkm",
                                                                                   "streamorde", "levelpathi", "hydroseq")]))
n_tiles <- nrow(fl)
fl <- fl[!duplicated(fl$nhdplusid), ]   # a flowline crossing a tile edge comes back from both tiles
raw <- "nhdplus_hr_named_flowlines.zip"
unlink(file.path("data-raw", raw))
zip(file.path("data-raw", raw), files, flags = "-jq")
log_provenance(sprintf("NHDPlus HR network flowlines, named, ftype 336/460/558, study area bounding box in %g-degree tiles; zipped",
                       st$tile_deg), st$nhdplus_url, raw, nrow(fl))
fl$da_sqmi <- fl$totdasqkm / 2.58999
named_canal <- grepl(st$canal_name_pattern, fl$gnis_name)   # canals NHDPlus HR codes as streams (e.g. Friant-Kern Canal)
natural <- fl[fl$ftype %in% c(460, 558) & !named_canal, ]
canal <- fl[fl$ftype == 336 | named_canal, ]

# Dams: snap each to the nearest reach of its river; that reach's drainage area marks where regulation starts.
dams <- do.call(rbind, lapply(st$dams, function(d) {
  pt <- st_transform(st_sfc(st_point(c(d$lon, d$lat)), crs = 4326), cfg$crs)
  riv <- natural[natural$gnis_name == d$river, ]
  k <- st_nearest_feature(pt, riv)
  dist <- as.numeric(st_distance(pt, riv[k, ]))
  if (dist > 5000) stop(d$name, " Dam is ", round(dist), " m from the nearest reach of ", d$river)
  data.frame(dam = d$name, river = d$river, snap_m = round(dist), da_sqmi_at_dam = round(riv$da_sqmi[k]))
}))

# Links for flagged assets: nearest natural stream, distance, and whether a named canal is nearer.
fa <- a[a$asset_id %in% agr$asset_id[agr$agreement > 0], ]
k <- st_nearest_feature(fa, natural)
d_stream <- as.numeric(st_distance(fa, natural[k, ], by_element = TRUE))
kc <- st_nearest_feature(fa, canal)
d_canal <- as.numeric(st_distance(fa, canal[kc, ], by_element = TRUE))
s <- natural[k, ]
below <- vapply(seq_len(nrow(s)), function(j) {
  m <- dams$river == s$gnis_name[j]
  any(m) && s$da_sqmi[j] >= 0.99 * dams$da_sqmi_at_dam[m]
}, logical(1))
dam <- ifelse(below, dams$dam[match(s$gnis_name, dams$river)], NA)
dam[s$gnis_name %in% st$regulated_distributaries] <- "distributary of a regulated river"
cls <- ifelse(!is.na(dam), "dam-regulated",
       ifelse(s$da_sqmi <= st$flashy_max_sqmi, "flashy uncontrolled",
       ifelse(s$da_sqmi >= st$moderate_min_sqmi, "moderate uncontrolled", "intermediate")))
linked <- d_stream <= st$link_max_m
links <- data.frame(asset_id = fa$asset_id, asset_type = fa$asset_type, county = fa$county,
                    stream = ifelse(linked, s$gnis_name, NA), stream_da_sqmi = ifelse(linked, round(s$da_sqmi, 1), NA),
                    stream_distance_m = round(d_stream), regulated_by = ifelse(linked, dam, NA),
                    warning_class = ifelse(linked, cls, "unlinked"),
                    approximate = linked & (d_canal < d_stream | s$gnis_name %in% st$managed_channels),
                    nearest_canal = ifelse(linked & d_canal < d_stream, canal$gnis_name[kc], NA))
write.csv(links, "outputs/stream_links.csv", row.names = FALSE)

# Map: flagged assets by warning class (sections filled, points on top), with the named natural streams.
ccol <- c("flashy uncontrolled" = "#d7301f", intermediate = "#fc8d59", "moderate uncontrolled" = "#fdcc8a",
          "dam-regulated" = "#2b8cbe", unlinked = "#bdbdbd")
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
lc <- setNames(links$warning_class, links$asset_id)
png("outputs/maps/stream_links.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = ink2, lwd = 1)
for (k2 in names(ccol)) {
  sec <- fa[fa$asset_type == "domestic_section" & lc[fa$asset_id] == k2, ]
  if (nrow(sec)) plot(st_geometry(sec), col = ccol[k2], border = NA, add = TRUE)
}
plot(st_geometry(natural[natural$streamorde >= 3, ]), col = "#4a6fa5", lwd = 0.5, add = TRUE)
for (k2 in names(ccol)) {
  p <- fa[fa$asset_type %in% c("public_well", "state_small_system") & lc[fa$asset_id] == k2, ]
  if (nrow(p)) plot(st_geometry(p), pch = 21, bg = ccol[k2], col = ink, cex = 0.7, lwd = 0.4, add = TRUE)
}
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = ccol,
       legend = sprintf("%s (%d)", names(ccol), as.vector(table(factor(links$warning_class, names(ccol))))))
title("Warning-time class of flagged assets, by linked stream", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("Nearest named NHDPlus HR stream within %g m; Project 1 rule; sections filled, wells and small systems as points",
              st$link_max_m), side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: every flagged asset carries a class or "unlinked"; regulated links are on a dammed river or a listed distributary.
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(links) == sum(agr$agreement > 0), !anyNA(links$warning_class), !anyDuplicated(links$asset_id),
          all(links$stream[links$warning_class == "dam-regulated"] %in% c(dams$river, st$regulated_distributaries)),
          raw %in% prov$file_name, !anyDuplicated(prov$file_name))

# Summary.
cat(sprintf("\n%d named flowlines (%d from tiles before removing duplicates): %d natural, %d canal.\n", nrow(fl), n_tiles,
            nrow(natural), nrow(canal)))
cat("\nDams snapped to their rivers:\n"); print(dams, row.names = FALSE)
cat(sprintf("\nFlagged assets: %d. Warning class by asset type:\n", nrow(links)))
print(addmargins(table(links$asset_type, factor(links$warning_class, names(ccol)))))
cat(sprintf("\nLinks marked approximate: %d (a named canal nearer than the stream: %d)\n", sum(links$approximate),
            sum(!is.na(links$nearest_canal))))
cat("\nStreams with the most linked assets:\n")
print(head(sort(table(links$stream), decreasing = TRUE), 12))
cat("\nWrote outputs/stream_links.csv and outputs/maps/stream_links.png\n")
