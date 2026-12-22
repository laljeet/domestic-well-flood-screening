# 6.1 FIM forecast archiver: snapshot each NWS inundation layer in config.yml (fim) for the bounding box of the
# buffered study area. Issue and update (publication) times come from the service (issue_time_field and
# update_time_field, one pair per layer nationwide). A new issue time is saved as
# <archive_dir>/<layer>/<layer>_<YYYYmmddTHHMMZ>.gpkg.zip, one zipped GeoPackage with geometries as served
# (EPSG:3857), including a zero-feature result; an issue time already in the log is skipped. Layers with
# key_on_update_time, which republish under the same issue time, add _upd<YYYYmmddTHHMMSSZ> and keep every
# publication. Layers with skip_unchanged save a new issue time only when its content (geometry and attributes
# other than the times and id) differs from the layer's last forecast; otherwise the log row points to that
# earlier file. Every attempt is appended to <archive_dir>/log.csv. A failed layer is logged and skipped, so the
# next run retries it. Dropped Dec 16, 2026, when the project became a static analysis; kept as the record of how
# the snapshots in the archive were made. Runs on demand with Rscript scripts/fim_snapshot.R.
library(sf)
library(httr)

fim <- config::get("fim")
log_path <- file.path(fim$archive_dir, "log.csv")
dir.create(fim$archive_dir, showWarnings = FALSE, recursive = TRUE)
run_time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
archive_log <- if (file.exists(log_path)) read.csv(log_path) else
  data.frame(layer = character(), issue_time = character(), update_time = character(), n_features = integer(),
             status = character(), file = character(), content_md5 = character())

# Envelope of the buffered study area in lon/lat; the server projects it to the layer's CRS.
sa <- st_read("data/study_area.gpkg", "study_area", quiet = TRUE)
bbox <- paste(st_bbox(st_transform(sa, 4326)), collapse = ",")

# Query a layer and return the response text. ArcGIS reports errors in a 200 response, so check the body too.
arcgis_query <- function(lyr, ...) {
  r <- RETRY("GET", sprintf("%s/%s/query", lyr$url, lyr$layer_id), query = list(..., f = "json"),
             timeout(120), times = 3, quiet = TRUE)
  stop_for_status(r)
  txt <- content(r, "text", encoding = "UTF-8")
  if (grepl('^\\s*\\{\\s*"error"', txt)) {
    err <- jsonlite::fromJSON(txt)$error
    stop("ArcGIS error ", err$code, ": ", err$message, " ", paste(unlist(err$details), collapse = " "))
  }
  txt
}

# The layer's current issue and update times, as served. Zero or several distinct pairs (mid-update) is an error.
served_times <- function(lyr) {
  fields <- c(lyr$issue_time_field, lyr$update_time_field)
  stats <- sprintf('[{"statisticType":"count","onStatisticField":"%s","outStatisticFieldName":"n"}]', lyr$id_field)
  res <- jsonlite::fromJSON(arcgis_query(lyr, where = "1=1", outStatistics = stats,
                                         groupByFieldsForStatistics = paste(fields, collapse = ",")))
  t <- res$features$attributes
  if (NROW(t) != 1) stop(NROW(t), " distinct ", paste(fields, collapse = "/"), " pairs nationwide; expected one")
  unlist(t[fields])
}

# All features intersecting the bounding box, paged past maxRecordCount in id_field order; the result must
# match the server's count with no repeated ids.
query_bbox <- function(lyr) {
  q <- list(lyr, where = "1=1", geometry = bbox, geometryType = "esriGeometryEnvelope", inSR = 4326,
            spatialRel = "esriSpatialRelIntersects")
  n <- jsonlite::fromJSON(do.call(arcgis_query, c(q, returnCountOnly = "true")))$count
  pages <- list()
  offset <- 0
  repeat {
    page <- st_read(do.call(arcgis_query, c(q, outFields = "*", orderByFields = lyr$id_field,
                                        resultOffset = offset)), quiet = TRUE)
    pages[[length(pages) + 1]] <- page
    offset <- offset + nrow(page)
    if (offset >= n || nrow(page) == 0) break
  }
  # rbind of a lone empty page warns about an empty bounding box, so bind only when there are several.
  x <- if (length(pages) == 1) pages[[1]] else do.call(rbind, pages)
  if (nrow(x) != n || anyDuplicated(x[[lyr$id_field]])) {
    stop("paging returned ", nrow(x), " features (", sum(duplicated(x[[lyr$id_field]])), " repeated ids); server count ", n)
  }
  x
}

# Fingerprint of a snapshot's content: each polygon's geometry and its attributes other than the issue time,
# update time and id, which change with every publication. Independent of feature order.
content_md5 <- function(x, lyr) {
  keep <- setdiff(names(st_drop_geometry(x)), c(lyr$issue_time_field, lyr$update_time_field, lyr$id_field))
  attrs <- do.call(paste, c(st_drop_geometry(x)[keep], sep = "|"))
  wkb <- st_as_binary(st_geometry(x))
  rows <- vapply(seq_len(nrow(x)), function(i) digest::digest(list(attrs[i], wkb[[i]]), "md5"), "")
  digest::digest(sort(rows, method = "radix"), "md5")
}

# Write the GeoPackage, zip it beside the target, then rename, so an interrupted write never looks archived.
save_zipped <- function(x, layer, path) {
  gpkg <- file.path(tempdir(), sub("\\.zip$", "", basename(path)))
  part <- file.path(dirname(path), paste0(".part_", basename(path)))
  unlink(c(gpkg, part))
  dir.create(dirname(path), showWarnings = FALSE)
  st_write(x, gpkg, layer, driver = "GPKG", quiet = TRUE)
  if (zip(part, gpkg, flags = "-9jq") != 0) stop("zip failed for ", gpkg)
  unlink(gpkg)
  if (!file.rename(part, path)) stop("could not rename ", part)
}

# One attempt at one layer, returned as a log row. file is the archive file holding the forecast's polygons.
snapshot <- function(lyr) {
  row <- data.frame(run_time, layer = lyr$name, issue_time = NA, update_time = NA, n_features = NA,
                    status = "error", file = NA, content_md5 = NA, message = "")
  tryCatch({
    served <- served_times(lyr)
    # Trailing " UTC" on the update time is ignored by the format.
    t <- as.POSIXct(served, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
    if (anyNA(t)) stop("unexpected time format: ", paste(served, collapse = " / "))
    row$issue_time <- format(t[1], "%Y-%m-%dT%H:%M:%SZ")
    row$update_time <- format(t[2], "%Y-%m-%dT%H:%M:%SZ")
    stamp <- format(t[1], "%Y%m%dT%H%MZ")
    if (isTRUE(lyr$key_on_update_time)) stamp <- paste0(stamp, "_upd", format(t[2], "%Y%m%dT%H%M%SZ"))
    # This layer's forecasts already archived, as saved files or as unchanged from one.
    past <- archive_log[archive_log$layer == lyr$name & archive_log$status %in% c("saved", "unchanged"), ]
    seen <- which(past$issue_time == row$issue_time &
                    (!isTRUE(lyr$key_on_update_time) | past$update_time == row$update_time))
    if (length(seen) > 0) {
      row[c("n_features", "file", "content_md5")] <- past[seen[1], c("n_features", "file", "content_md5")]
      row$status <- "duplicate"
    } else {
      x <- query_bbox(lyr)
      # A service update during the pull would mix or mislabel issue times; the next run retries.
      if (!all(x[[lyr$issue_time_field]] == served[1] & x[[lyr$update_time_field]] == served[2]) ||
          !identical(served_times(lyr), served)) {
        stop("service updated during the pull")
      }
      row$n_features <- nrow(x)
      row$content_md5 <- content_md5(x, lyr)
      last <- tail(past[!is.na(past$content_md5), ], 1)
      if (isTRUE(lyr$skip_unchanged) && nrow(last) == 1 && last$content_md5 == row$content_md5) {
        row$file <- last$file
        row$status <- "unchanged"
      } else {
        row$file <- sprintf("%s_%s.gpkg.zip", lyr$name, stamp)
        save_zipped(x, lyr$name, file.path(fim$archive_dir, lyr$name, row$file))
        row$status <- "saved"
      }
    }
  }, error = function(e) row$message <<- trimws(gsub("\\s+", " ", conditionMessage(e))))
  row
}

rows <- list()
for (lyr in fim$layers) {
  t0 <- Sys.time()
  row <- snapshot(lyr)
  rows[[length(rows) + 1]] <- row
  cat(sprintf("%-22s issued %-21s updated %-21s %6s features  %-9s %5.1f s  %s\n", row$layer, row$issue_time,
              row$update_time, row$n_features, row$status, as.numeric(Sys.time() - t0, units = "secs"),
              if (row$status == "error") row$message else row$file))
}
# One append per run: OneDrive turns appends to a syncing file a moment apart into conflict copies.
write.table(do.call(rbind, rows), log_path, sep = ",", qmethod = "double", row.names = FALSE,
            append = file.exists(log_path), col.names = !file.exists(log_path))
