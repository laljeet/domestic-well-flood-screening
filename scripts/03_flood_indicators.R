# P1.4 flood indicators: per site and usable water year, compute magnitude, timing, frequency, duration,
# rate of rise and flashiness from the raw daily and peak files P1.3 saved in data-raw/ (no new downloads).
# Writes outputs/flood_indicators_wy.csv (site by water year) and outputs/flood_indicators_summary.csv
# (median and interquartile range per site and indicator), and prints the summary.
# Usable, no-flow and pre-regulation water years come from P1.2 (outputs/record_check_wy.csv).
source("R/read_sites.R")
library(EflowStats)

cfg <- config::get()
sites <- read_sites(cfg)
wy_table <- read.csv("outputs/record_check_wy.csv", colClasses = c(site_no = "character"))
stopifnot(all(sites$site_no %in% wy_table$site_no))
min_frac <- cfg$thresholds$min_complete_fraction
pulse_q <- cfg$thresholds$high_pulse_quantile

# Same helper as scripts/01_record_check.R: collapse sorted years into spans, e.g. "1943-1953, 1972-2005".
year_spans <- function(y) {
  if (!length(y)) return(NA_character_)
  run <- cumsum(c(1, diff(y) != 1))
  paste(tapply(y, run, function(r) if (length(r) == 1) r else paste(range(r), collapse = "-")),
        collapse = ", ")
}

# Daily flow on every calendar day from first to last record, NA where USGS has no value,
# so day-to-day changes and 3-day means never bridge a gap.
read_daily <- function(site_no) {
  d <- read.csv(file.path("data-raw", paste0("usgs_dv_", site_no, ".csv")),
                colClasses = c(site_no = "character", Date = "Date"))
  q_col <- grep("_00060_00003$", names(d), value = TRUE)
  stopifnot(length(q_col) == 1, !anyDuplicated(d$Date))
  d <- d[!is.na(d[[q_col]]), ]
  days <- data.frame(date = seq(min(d$Date), max(d$Date), by = "day"))
  days$q <- d[[q_col]][match(days$date, d$Date)]
  days$water_year <- get_waterYear(days$date)  # EflowStats: October to September, named by the ending year
  days
}

# Usable water years: P1.2's flags for the eight sites; for a peak gauge outside that table (11186000),
# the same rule (share of days with a value >= min_complete_fraction) applied to its own daily counts.
usable_years <- function(site_no, days) {
  if (site_no %in% wy_table$site_no) return(wy_table$water_year[wy_table$site_no == site_no & wy_table$usable])
  n <- table(days$water_year[!is.na(days$q)])
  wy <- as.integer(names(n))
  days_in_wy <- as.integer(as.Date(paste0(wy, "-10-01")) - as.Date(paste0(wy - 1, "-10-01")))
  wy[n / days_in_wy >= min_frac]
}

# USGS peak code 1: the annual peak is a maximum daily average, not an instantaneous peak.
daily_avg_peak <- function(peak_cd) grepl("(^|,)1(,|$)", peak_cd)

# 1-day annual maximum per usable water year (denominator of the peak ratio).
annual_max <- function(days, wys) sapply(wys, function(y) max(days$q[days$water_year == y], na.rm = TRUE))

# Indicators for each usable water year of one site's daily series.
site_indicators <- function(days, wys, threshold) {
  do.call(rbind, lapply(wys, function(y) {
    d <- days[days$water_year == y & !is.na(days$q), ]
    stopifnot(all(diff(d$date) == 1))  # pulses below need consecutive days; no usable year has an internal gap
    # Day-to-day change in daily mean flow within the water year, attributed to the later day (none on Oct 1).
    d$dq <- c(NA, diff(d$q))
    # Centred 3-day moving mean as in EflowStats DH2, but only for windows fully inside the water year.
    d$q3 <- as.numeric(stats::filter(d$q, rep(1 / 3, 3), sides = 2))
    i_max <- which.max(d$q)  # first day of the maximum
    rises <- d$dq[!is.na(d$dq) & d$dq > 0]
    has_dq <- !is.na(d$dq)
    # EflowStats find_events: a high pulse is a run of consecutive days with flow > threshold, numbered within the year.
    ev <- find_events(d$q, threshold, type = "high")$event
    n_pulse <- if (all(is.na(ev))) 0L else as.integer(max(ev, na.rm = TRUE))
    data.frame(
      water_year = y,
      n_days = nrow(d),
      # 1-day maximum: largest daily mean flow in the water year (EflowStats DH1, per-year step).
      max_1day_cfs = d$q[i_max],
      # 3-day maximum: largest centred 3-day mean flow within the water year (EflowStats DH2, per-year step).
      max_3day_cfs = max(d$q3, na.rm = TRUE),
      # Date of the 1-day maximum (first day if tied) and its day of water year (EflowStats get_waterYearDay, Oct 1 = 1).
      max_1day_date = d$date[i_max],
      max_1day_wyday = as.integer(get_waterYearDay(d$date[i_max])),
      high_pulse_threshold_cfs = threshold,
      # High pulse count: pulses within the water year (EflowStats FH1, per-year step).
      high_pulse_count = n_pulse,
      # Mean pulse duration: days above threshold / pulse count (EflowStats DH15, per-year step); NA with no pulse.
      high_pulse_mean_days = if (n_pulse > 0) sum(!is.na(ev)) / n_pulse else NA_real_,
      # Mean rise rate: mean of positive day-to-day changes, cfs/day (EflowStats RA1, per-year step).
      mean_rise_cfs_per_day = if (length(rises)) mean(rises) else NA_real_,
      # Richards-Baker flashiness index (Baker et al. 2004): sum |q_t - q_t-1| / sum q_t; not in EflowStats.
      rb_flashiness = sum(abs(d$dq[has_dq])) / sum(d$q[has_dq])
    )
  }))
}

ind <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
  s <- sites[i, ]
  days <- read_daily(s$site_no)
  wys <- usable_years(s$site_no, days)

  # P1.2's usable flags describe its own download; stop if these raw files count differently in a usable year.
  n_raw <- sapply(wys, function(y) sum(days$water_year == y & !is.na(days$q)))
  n_p12 <- wy_table$n_values[match(paste(s$site_no, wys), paste(wy_table$site_no, wy_table$water_year))]
  stopifnot(identical(as.integer(n_raw), as.integer(n_p12)))

  # High pulse threshold: the configured quantile of all daily flows in the site's usable years
  # (type 6, as in EflowStats FH1 and DH15).
  threshold <- quantile(days$q[days$water_year %in% wys], pulse_q, type = 6, names = FALSE, na.rm = TRUE)
  out <- site_indicators(days, wys, threshold)

  # Peak to 1-day ratio: annual instantaneous peak / 1-day maximum of the same gauge's daily flow.
  # For 11186001 both come from 11186000, which like its peaks excludes the No. 3 conduit.
  pk <- read.csv(file.path("data-raw", paste0("usgs_peak_", s$peak_site_no, ".csv")),
                 colClasses = c(peak_dt = "Date", peak_cd = "character"))
  pk_wy <- get_waterYear(pk$peak_dt)
  if (s$peak_site_no == s$site_no) {
    pk_max <- out$max_1day_cfs
  } else {
    pk_days <- read_daily(s$peak_site_no)
    pk_wys <- usable_years(s$peak_site_no, pk_days)
    pk_max <- annual_max(pk_days, pk_wys)[match(out$water_year, pk_wys)]
  }
  j <- match(out$water_year, pk_wy)
  out$peak_site_no <- s$peak_site_no
  out$peak_cfs <- pk$peak_va[j]
  out$peak_cd <- pk$peak_cd[j]
  out$peak_gauge_max_1day_cfs <- pk_max
  # NA where the year has no peak, the peak gauge has no usable daily year, or the peak is a
  # daily average rather than instantaneous (peak code 1; every 11192501 peak).
  out$peak_to_1day_ratio <- ifelse(daily_avg_peak(out$peak_cd), NA_real_, out$peak_cfs / out$peak_gauge_max_1day_cfs)

  flags <- wy_table[wy_table$site_no == s$site_no, ]
  out$pre_regulation <- flags$pre_regulation[match(out$water_year, flags$water_year)]
  out$no_flow <- flags$no_flow[match(out$water_year, flags$water_year)]
  cbind(site_no = s$site_no, group = s$group, out)
}))

# Timing indicators are undefined when the river never flows: blank them in zero-flow water years.
ind$max_1day_date[ind$no_flow] <- NA
ind$max_1day_wyday[ind$no_flow] <- NA

ind <- ind[, c("site_no", "group", "water_year", "pre_regulation", "no_flow", "n_days",
               "max_1day_cfs", "max_3day_cfs", "max_1day_date", "max_1day_wyday",
               "high_pulse_threshold_cfs", "high_pulse_count", "high_pulse_mean_days",
               "mean_rise_cfs_per_day", "rb_flashiness",
               "peak_site_no", "peak_cfs", "peak_cd", "peak_gauge_max_1day_cfs", "peak_to_1day_ratio")]

# Every site has one row per usable water year.
n_usable <- tapply(wy_table$usable, wy_table$site_no, sum)
stopifnot(identical(as.integer(table(ind$site_no)[sites$site_no]), as.integer(n_usable[sites$site_no])),
          !anyNA(ind[, c("max_1day_cfs", "max_3day_cfs", "high_pulse_count", "rb_flashiness")]))

# Site summary: median and interquartile range per indicator, with pre-regulation years summarised apart.
indicators <- c("max_1day_cfs", "max_3day_cfs", "max_1day_wyday", "high_pulse_count", "high_pulse_mean_days",
                "mean_rise_cfs_per_day", "rb_flashiness", "peak_to_1day_ratio")
summ <- do.call(rbind, lapply(split(ind, list(ind$pre_regulation, ind$site_no), drop = TRUE), function(d) {
  do.call(rbind, lapply(indicators, function(v) {
    x <- d[[v]][!is.na(d[[v]])]
    q <- if (length(x)) quantile(x, c(0.25, 0.5, 0.75), names = FALSE) else rep(NA_real_, 3)
    note <- if (v == "max_1day_wyday") {
      paste("zero-flow WY excluded from timing:", if (any(d$no_flow)) year_spans(d$water_year[d$no_flow]) else "none")
    } else if (v == "peak_to_1day_ratio" && any(daily_avg_peak(d$peak_cd))) {
      paste(sum(daily_avg_peak(d$peak_cd)), "daily-average peaks (code 1) excluded")
    } else ""
    data.frame(site_no = d$site_no[1], pre_regulation = d$pre_regulation[1], indicator = v, n_wy = length(x),
               first_wy = min(d$water_year), last_wy = max(d$water_year),
               median = q[2], q25 = q[1], q75 = q[3], iqr = q[3] - q[1], note = note)
  }))
}))
summ <- merge(sites[, c("site_no", "name", "group")], summ, by = "site_no")
summ <- summ[order(match(summ$site_no, sites$site_no), summ$pre_regulation, match(summ$indicator, indicators)), ]

write.csv(ind, "outputs/flood_indicators_wy.csv", row.names = FALSE)
write.csv(summ, "outputs/flood_indicators_summary.csv", row.names = FALSE)

thr <- ind[!duplicated(ind$site_no), c("site_no", "group", "high_pulse_threshold_cfs")]
thr$n_usable_wy <- as.integer(table(ind$site_no)[thr$site_no])
cat("High pulse threshold: ", pulse_q, " quantile (type 6) of daily flow over each site's usable water years\n", sep = "")
print(thr, row.names = FALSE)
cat("\nZero-flow water years excluded from timing (date of annual maximum):",
    if (any(ind$no_flow)) paste(ind$site_no[ind$no_flow], ind$water_year[ind$no_flow], collapse = "; ") else "none", "\n")
low_ratio <- ind[!is.na(ind$peak_to_1day_ratio) & ind$peak_to_1day_ratio < 1,
                 c("site_no", "water_year", "peak_cfs", "peak_gauge_max_1day_cfs")]
cat("Peak to 1-day ratios below 1 (peak smaller than a daily mean):", if (nrow(low_ratio)) "" else "none", "\n")
if (nrow(low_ratio)) print(low_ratio, row.names = FALSE)

# Print medians and IQRs as site by indicator grids; "pre" rows are the pre-regulation years.
lab <- paste0(summ$site_no, ifelse(summ$pre_regulation, " pre", ""))
row_lab <- factor(lab, unique(lab))
grid <- function(v) {
  m <- signif(tapply(v, list(row_lab, factor(summ$indicator, indicators)), c), 3)
  colnames(m) <- c("max1d", "max3d", "wyday", "pulses", "pulse_d", "rise", "RB", "pk_ratio")
  cbind(n_wy = tapply(summ$n_wy, row_lab, max), m)
}
cat("\nSite summary, median. Columns: 1-day max (cfs), 3-day max (cfs), day of WY of 1-day max, high pulses per WY,\n",
    "mean pulse duration (days), mean rise (cfs/day), Richards-Baker index, instantaneous peak / 1-day max\n", sep = "")
print(grid(summ$median))
cat("\nSite summary, interquartile range (q75 - q25):\n")
print(grid(summ$iqr))
cat("\nWrote outputs/flood_indicators_wy.csv (", nrow(ind), " rows) and outputs/flood_indicators_summary.csv (",
    nrow(summ), " rows)\n", sep = "")
