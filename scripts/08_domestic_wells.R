# 1.4 Domestic wells by section: PLSS sections in the three counties with the 2026 Needs Assessment's domestic well
# count, and completion years from DWR well completion reports for new domestic wells in each section. Domestic wells
# are known only to the section (about one square mile). Writes data/assets.gpkg (layer "domestic_sections").
# Map: outputs/maps/domestic_wells.png.
source("R/spatial.R")
library(httr)
options(width = 140)

cfg <- config::get()
a <- cfg$assets
counties <- st_read("data/study_area.gpkg", "counties", quiet = TRUE)
study <- vapply(cfg$study_area$counties, `[[`, "", "name")
cn <- paste0("'", study, "'", collapse = ",")

# Sections with at least one domestic well, by the layer's own county split, saved as served (GeoJSON, lon/lat).
q <- list(where = sprintf("name IN (%s) AND dwr_dom_count > 0", cn))
n_server <- jsonlite::fromJSON(content(GET(paste0(a$domestic_sections_url, "/query"),
                                           query = c(q, returnCountOnly = "true", f = "json")), "text"))$count
r <- GET(paste0(a$domestic_sections_url, "/query"), timeout(300),
         query = c(q, outFields = "countymtrs,mtrs,name,dwr_dom_count,cr", outSR = 4326, f = "geojson"))
stop_for_status(r)
raw_sec <- "safer_domestic_well_sections_2026.geojson"
writeBin(content(r, "raw"), file.path("data-raw", raw_sec))
sec <- read_layer(file.path("data-raw", raw_sec))
if (nrow(sec) != n_server) stop("downloaded ", nrow(sec), " sections; the server counts ", n_server)
log_provenance("SWRCB 2026 Combined Risk Assessment (Needs Assessment), domestic well sections with at least one well, three counties",
               r$url, raw_sec, nrow(sec))
stopifnot(!anyDuplicated(sec$countymtrs), sec$name %in% study)

# Well completion reports: new domestic wells in the three counties, section and date fields only.
wcr_sql <- function(select) {
  sql <- sprintf("SELECT %s FROM \"%s\" WHERE \"COUNTYNAME\" IN (%s) AND \"PLANNEDUSEFORMERUSE\" = 'Water Supply Domestic' AND \"RECORDTYPE\" = 'New'",
                 select, a$wcr_resource_id, cn)
  r <- GET(a$wcr_sql_url, timeout(600), query = list(sql = sql))
  stop_for_status(r)
  list(url = r$url, records = jsonlite::fromJSON(content(r, "text", encoding = "UTF-8"))$result$records)
}
n_wcr <- as.integer(wcr_sql("count(*) AS n")$records$n)
cols <- c("WCRNUMBER", "COUNTYNAME", "BASELINEMERIDIAN", "TOWNSHIP", "RANGE", "SECTION", "DATEWORKENDED")
res <- wcr_sql(paste0("\"", cols, "\"", collapse = ","))
wcr <- res$records[, cols]
if (nrow(wcr) != n_wcr) stop("downloaded ", nrow(wcr), " well completion reports; the datastore counts ", n_wcr)
raw_wcr <- "dwr_wcr_domestic_new.csv"
write.csv(wcr, file.path("data-raw", raw_wcr), row.names = FALSE)
log_provenance("DWR well completion reports, new domestic wells (Water Supply Domestic), three counties; section and date fields",
               res$url, raw_wcr, nrow(wcr))

# Section key as the layer writes it (county, meridian letter, township, range, section: "TulareM13S28E31") and the
# completion year (blank or implausible dates count as undated).
mer <- c("Mount Diablo" = "M", "San Bernardino" = "S", "Humboldt" = "H")[wcr$BASELINEMERIDIAN]
s_no <- suppressWarnings(as.integer(wcr$SECTION))
ok <- !is.na(mer) & grepl("^[0-9]{2}[NS]$", wcr$TOWNSHIP) & grepl("^[0-9]{2}[EW]$", wcr$RANGE) & s_no %in% 1:36
wcr$key <- ifelse(ok, paste0(wcr$COUNTYNAME, mer, wcr$TOWNSHIP, wcr$RANGE, sprintf("%02d", s_no)), NA)
wcr$year <- suppressWarnings(as.integer(substr(wcr$DATEWORKENDED, 1, 4)))
wcr$year[!wcr$year %in% 1900:as.integer(format(Sys.Date(), "%Y"))] <- NA

# Per section: reports matched, how many are undated or before 1977 (the Needs Assessment's cutoff), and the first,
# median and last completion year.
m <- wcr[!is.na(wcr$key) & wcr$key %in% sec$countymtrs, ]
yrs <- split(m$year, m$key)
i <- match(sec$countymtrs, names(yrs))
f <- function(fun) vapply(yrs[i], function(y) if (is.null(y) || all(is.na(y))) NA_real_ else fun(y, na.rm = TRUE), numeric(1))
sec$wcr_new <- vapply(yrs[i], length, integer(1))
sec$wcr_undated <- vapply(yrs[i], function(y) sum(is.na(y)), integer(1))
sec$wcr_pre1977 <- vapply(yrs[i], function(y) sum(y < 1977, na.rm = TRUE), integer(1))
sec$year_first <- f(min); sec$year_median <- round(f(median)); sec$year_last <- f(max)

ds <- st_sf(section_id = sec$countymtrs, mtrs = sec$mtrs, county = sec$name, domestic_wells = sec$dwr_dom_count,
            combined_risk = sec$cr, wcr_new = sec$wcr_new, wcr_undated = sec$wcr_undated, wcr_pre1977 = sec$wcr_pre1977,
            year_first = sec$year_first, year_median = sec$year_median, year_last = sec$year_last,
            area_km2 = round(as.numeric(st_area(sec)) / 1e6, 3), geometry = st_geometry(sec))
write_layer(ds, "assets.gpkg", "domestic_sections")

# Map: sections shaded by domestic well count.
brk <- c(0, 1, 5, 20, Inf); lab <- c("1", "2 to 5", "6 to 20", "more than 20")
pal <- c("#c6dbef", "#6baed6", "#2171b5", "#08306b")
cls <- cut(ds$domestic_wells, brk, lab)
ink <- "#0b0b0b"; ink2 <- "#52514e"; muted <- "#9a9893"
png("outputs/maps/domestic_wells.png", width = 9, height = 8, units = "in", res = 150)
par(mar = c(1, 1, 3, 1))
plot(st_geometry(counties), col = "#f4f3ef", border = NA)
plot(st_geometry(ds), col = pal[cls], border = NA, add = TRUE)
plot(st_geometry(counties), col = NA, border = ink2, lwd = 1, add = TRUE)
legend("topright", bg = "white", box.col = muted, cex = 0.85, text.col = ink, pch = 15, pt.cex = 1.8, col = pal,
       title = "Domestic wells per section", legend = sprintf("%s (%d sections)", lab, as.vector(table(cls))))
title("Domestic wells by PLSS section, Kern, Kings and Tulare counties", adj = 0, cex.main = 1.1, col.main = ink)
mtext(sprintf("SWRCB 2026 Needs Assessment well counts (completion reports from 1977 on), downloaded %s; %d wells in %d sections",
              Sys.Date(), sum(ds$domestic_wells), nrow(ds)), side = 3, adj = 0, line = 0.3, cex = 0.8, col = ink2)
invisible(dev.off())

# Checks: layer reads back valid, in the config CRS, one row per section, every section has a well; provenance rows.
check <- st_read("data/assets.gpkg", "domestic_sections", quiet = TRUE)
prov <- read.csv("data-raw/provenance.csv")
stopifnot(nrow(check) == nrow(ds), st_crs(check)$epsg == cfg$crs, all(st_is_valid(check)), !anyDuplicated(check$section_id),
          all(check$domestic_wells > 0), c(raw_sec, raw_wcr) %in% prov$file_name, !anyDuplicated(prov$file_name))

# Summary.
cat(sprintf("\n%d sections with at least one domestic well in the three counties.\n", nrow(ds)))
cat("\nDomestic wells by county (2026 Needs Assessment count):\n")
by_cty <- aggregate(cbind(sections = 1, domestic_wells, wcr_new) ~ county, data = st_drop_geometry(ds), FUN = sum)
by_cty <- rbind(by_cty, data.frame(county = "Total", t(colSums(by_cty[, -1]))))
print(by_cty, row.names = FALSE)
cat(sprintf("\nWell completion reports, new domestic wells: %d downloaded; %d with no usable section; %d in a section kept here;\n",
            nrow(wcr), sum(is.na(wcr$key)), nrow(m)))
cat(sprintf("%d in sections with no well in the Needs Assessment count (dropped sections).\n",
            sum(!is.na(wcr$key) & !wcr$key %in% sec$countymtrs)))
# The Needs Assessment counted reports from an extract of about early 2025: wells completed 1977 to 2024 match it best.
post <- as.integer(table(factor(m$key[m$year %in% 1977:2024], levels = ds$section_id)))
cat(sprintf("Check against the Needs Assessment count: reports for wells completed 1977 to 2024 equal it in %.0f%% of sections (total %d vs %d)\n",
            100 * mean(post == ds$domestic_wells), sum(post), sum(ds$domestic_wells)))
cat("\nMedian completion year per section, by county:\n")
print(tapply(ds$year_median, ds$county, quantile, probs = c(0.1, 0.5, 0.9), na.rm = TRUE))
cat(sprintf("Sections whose median well predates 1977: %d of %d with a dated report\n",
            sum(ds$year_median < 1977, na.rm = TRUE), sum(!is.na(ds$year_median))))
cat("\nWrote data/assets.gpkg (domestic_sections) and outputs/maps/domestic_wells.png\n")
