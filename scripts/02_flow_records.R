# P1.3 flow records: save USGS daily discharge and annual peak files unedited in data-raw/ with provenance rows,
# plot each site's daily and annual peak series with gaps marked (outputs/flow_records/), and report the
# peak record length next to the usable daily span (outputs/peak_record_length.csv).
# Usable and pre-regulation daily water years come from P1.2 (outputs/record_check_wy.csv).
source("R/read_sites.R")
library(dataRetrieval)

cfg <- config::get()
sites <- read_sites(cfg)
wy_table <- read.csv("outputs/record_check_wy.csv", colClasses = c(site_no = "character"))
stopifnot(all(sites$site_no %in% wy_table$site_no))
prov_path <- "data-raw/provenance.csv"

water_year <- function(date) as.integer(format(date, "%Y")) + (as.integer(format(date, "%m")) >= 10)

# Same helper as scripts/01_record_check.R: collapse sorted years into spans, e.g. "1943-1953, 1972-2005".
year_spans <- function(y) {
  if (!length(y)) return(NA_character_)
  run <- cumsum(c(1, diff(y) != 1))
  paste(tapply(y, run, function(r) if (length(r) == 1) r else paste(range(r), collapse = "-")),
        collapse = ", ")
}

# Write a download as returned to data-raw/ and replace its provenance row (keyed by file name).
save_raw <- function(x, dataset, file_name) {
  path <- file.path("data-raw", file_name)
  write.csv(x, path, row.names = FALSE)
  prov <- read.csv(prov_path, colClasses = c(rep("character", 5), "integer"))
  row <- data.frame(dataset, source_url = attr(x, "url"), access_date = format(Sys.Date()),
                    file_name, checksum = unname(tools::md5sum(path)), n_records = nrow(x))
  write.csv(rbind(prov[prov$file_name != file_name, ], row), prov_path, row.names = FALSE)
  file_name
}

# Daily flow for every site, plus each peak_site_no that differs from its site_no:
# P1.4 pairs those peaks with the peak gauge's own daily flow (11186000 for Kern above Isabella).
dv_sites <- unique(c(sites$site_no, sites$peak_site_no))
dv <- lapply(setNames(nm = dv_sites), function(s)
  readNWISdv(s, parameterCd = "00060", statCd = "00003"))
peak <- lapply(setNames(nm = unique(sites$peak_site_no)), readNWISpeak)

raw_files <- c(
  vapply(dv_sites, function(s) save_raw(dv[[s]], paste("USGS daily mean discharge (00060, 00003), site", s),
                                        paste0("usgs_dv_", s, ".csv")), ""),
  vapply(names(peak), function(s) save_raw(peak[[s]], paste("USGS annual instantaneous peak discharge, site", s),
                                           paste0("usgs_peak_", s, ".csv")), "")
)

for (p in peak) stopifnot(nrow(p) > 0, !anyNA(p$peak_dt), !anyNA(p$peak_va), !anyDuplicated(water_year(p$peak_dt)))

# Plots: one PNG per site, daily series above, annual peaks below, on a shared axis of whole water years.
# Grey marks water years with no usable daily record (P1.2) or no annual peak; amber marks pre-regulation years.
dir.create("outputs/flow_records", showWarnings = FALSE)
gap_col <- "grey85"
pre_col <- "#F5D9A8"
line_col <- "#1F4E79"
gap_label <- sprintf("Not usable (< %g%% of days)", 100 * cfg$thresholds$min_complete_fraction)

for (i in seq_len(nrow(sites))) {
  s <- sites[i, ]
  d <- dv[[s$site_no]]
  q_col <- grep("_00060_00003$", names(d), value = TRUE)
  stopifnot(length(q_col) == 1)
  p <- peak[[s$peak_site_no]]
  p_wy <- water_year(p$peak_dt)
  wy <- wy_table[wy_table$site_no == s$site_no, ]

  # P1.2's usable flags describe its own download; say so if the daily counts have changed since.
  n_now <- table(water_year(d$Date[!is.na(d[[q_col]])]))
  n_p12 <- with(wy[wy$n_values > 0, ], setNames(n_values, water_year))
  all_wy <- union(names(n_now), names(n_p12))
  a <- as.integer(n_now[all_wy]); b <- as.integer(n_p12[all_wy])
  changed <- sort(as.integer(all_wy[is.na(a) | is.na(b) | a != b]))
  if (length(changed)) message(s$site_no, ": daily value counts differ from outputs/record_check_wy.csv in WY ",
                               year_spans(changed), "; rerun scripts/01_record_check.R if usable years may change")

  wys <- seq(min(wy$water_year, p_wy), max(wy$water_year, p_wy))
  wy_start <- as.Date(paste0(wys - 1, "-10-01"))
  wy_end <- as.Date(paste0(wys, "-10-01"))
  usable <- wys %in% wy$water_year[wy$usable]
  daily_pre <- wys %in% wy$water_year[wy$usable & wy$pre_regulation]
  has_peak <- wys %in% p_wy
  peak_pre <- has_peak & !is.na(s$dam_completed) & wys <= s$dam_completed  # same rule as P1.2's pre_regulation

  # Shade gap and pre-regulation water years, with a key above the panel for the shadings present.
  shade <- function(gap, pre, gap_text) {
    usr <- par("usr")
    if (any(gap)) rect(wy_start[gap], usr[3], wy_end[gap], usr[4], col = gap_col, border = NA)
    if (any(pre)) rect(wy_start[pre], usr[3], wy_end[pre], usr[4], col = pre_col, border = NA)
    shown <- c(any(gap), any(pre))
    if (any(shown)) legend("topright", inset = c(0, -0.13), horiz = TRUE, bty = "n", xpd = NA, cex = 0.85, border = NA,
                           fill = c(gap_col, pre_col)[shown], legend = c(gap_text, "Pre-regulation")[shown])
  }

  # Fill missing days with NA so the line breaks at gaps.
  days <- merge(data.frame(Date = seq(min(d$Date), max(d$Date), by = "day")), d[, c("Date", q_col)], all.x = TRUE)

  png(file.path("outputs/flow_records", paste0(s$site_no, ".png")), width = 10, height = 7, units = "in", res = 150)
  par(mfrow = c(2, 1), mar = c(3, 6, 3.5, 1), mgp = c(4.2, 0.7, 0), las = 1, cex.axis = 0.85)

  plot(days$Date, days[[q_col]], type = "n", xlim = range(wy_start, wy_end), ylim = c(0, max(days[[q_col]], na.rm = TRUE)),
       xaxs = "i", xlab = "", ylab = "Daily mean discharge (cfs)", frame.plot = FALSE)
  shade(!usable, daily_pre, gap_label)
  lines(days$Date, days[[q_col]], col = line_col, lwd = 0.6)
  box(col = "grey60")
  title(paste(s$site_no, s$name), adj = 0, line = 2, cex.main = 1)
  mtext("Daily series", side = 3, adj = 0, line = 0.6, cex = 0.85)

  plot(p$peak_dt, p$peak_va, type = "n", xlim = range(wy_start, wy_end), ylim = c(0, max(p$peak_va)),
       xaxs = "i", xlab = "", ylab = "Peak discharge (cfs)", frame.plot = FALSE)
  shade(!has_peak, peak_pre, "No annual peak")
  segments(p$peak_dt, 0, p$peak_dt, p$peak_va, col = line_col, lwd = 1)
  points(p$peak_dt, p$peak_va, pch = 19, cex = 0.6, col = line_col)
  box(col = "grey60")
  mtext(paste0("Annual instantaneous peaks",
               if (s$peak_site_no != s$site_no) paste0(" (from ", s$peak_site_no, ")") else ""),
        side = 3, adj = 0, line = 0.6, cex = 0.85)
  dev.off()
}

# Peak record length per site next to the usable daily span; peaks can cover years the daily record does not.
usable_wy <- split(wy_table$water_year[wy_table$usable], wy_table$site_no[wy_table$usable])
peak_table <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
  s <- sites[i, ]
  p_wy <- sort(water_year(peak[[s$peak_site_no]]$peak_dt))
  u <- usable_wy[[s$site_no]]
  data.frame(
    site_no = s$site_no,
    name = s$name,
    peak_site_no = s$peak_site_no,
    n_peaks = length(p_wy),
    first_peak_wy = min(p_wy),
    last_peak_wy = max(p_wy),
    missing_peak_wy = year_spans(setdiff(seq(min(p_wy), max(p_wy)), p_wy)),
    n_usable_daily_wy = length(u),
    usable_daily_spans = year_spans(u),
    peak_wy_without_usable_daily = year_spans(setdiff(p_wy, u))
  )
}))
write.csv(peak_table, "outputs/peak_record_length.csv", row.names = FALSE)

prov <- read.csv(prov_path, colClasses = c(rep("character", 5), "integer"))
plots <- file.path("outputs/flow_records", paste0(sites$site_no, ".png"))
stopifnot(!anyDuplicated(prov$file_name), all(raw_files %in% prov$file_name), all(file.exists(plots)))

cat("Peak record length per site (water years) next to the usable daily span (P1.2):\n")
print(peak_table[, -2], row.names = FALSE)
cat("\nSaved", length(raw_files), "raw files to data-raw/ (provenance.csv has", nrow(prov), "rows);",
    length(plots), "plots to outputs/flow_records/; wrote outputs/peak_record_length.csv\n")
