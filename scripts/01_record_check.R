# P1.2 record check: daily discharge completeness per water year (October to September) for every site.
# Writes outputs/record_check_wy.csv (site by water year) and outputs/record_check_sites.csv (per site).
# Raw downloads are not saved here; P1.3 saves them with provenance rows.
source("R/read_sites.R")
library(dataRetrieval)

cfg <- config::get()
sites <- read_sites(cfg)
min_frac <- cfg$thresholds$min_complete_fraction

# Collapse sorted years into spans, e.g. "1943-1953, 1972-2005, 2026".
year_spans <- function(y) {
  if (!length(y)) return(NA_character_)
  run <- cumsum(c(1, diff(y) != 1))
  paste(tapply(y, run, function(r) if (length(r) == 1) r else paste(range(r), collapse = "-")),
        collapse = ", ")
}

meta <- readNWISsite(sites$site_no)
stopifnot(setequal(meta$site_no, sites$site_no))

# One row per water year from first to last year of record, so missing years show as zero values.
wy_table <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
  s <- sites[i, ]
  dv <- readNWISdv(s$site_no, parameterCd = "00060", statCd = "00003")
  value_col <- grep("_00060_00003$", names(dv), value = TRUE)
  stopifnot(length(value_col) == 1, !anyDuplicated(dv$Date))

  has_value <- !is.na(dv[[value_col]])
  date <- dv$Date[has_value]
  q <- dv[[value_col]][has_value]
  wy <- as.integer(format(date, "%Y")) + (as.integer(format(date, "%m")) >= 10)

  water_year <- seq(min(wy), max(wy))
  days_in_wy <- as.integer(as.Date(paste0(water_year, "-10-01")) - as.Date(paste0(water_year - 1, "-10-01")))
  n_values <- tabulate(match(wy, water_year), nbins = length(water_year))
  n_zero_days <- tabulate(match(wy[q == 0], water_year), nbins = length(water_year))

  data.frame(
    site_no = s$site_no,
    water_year,
    days_in_wy,
    n_values,
    complete_fraction = round(n_values / days_in_wy, 3),
    usable = n_values / days_in_wy >= min_frac,
    n_zero_days,
    no_flow = n_values > 0 & n_zero_days == n_values,
    pre_regulation = !is.na(s$dam_completed) & water_year <= s$dam_completed
  )
}))

record_summary <- do.call(rbind, lapply(split(wy_table, wy_table$site_no), function(d) {
  u <- d$water_year[d$usable]
  data.frame(
    site_no = d$site_no[1],
    first_record_wy = min(d$water_year),
    last_record_wy = max(d$water_year),
    n_usable_wy = length(u),
    first_usable_wy = if (length(u)) min(u) else NA_integer_,
    last_usable_wy = if (length(u)) max(u) else NA_integer_,
    usable_spans = year_spans(u),
    no_flow_usable_wy = year_spans(d$water_year[d$usable & d$no_flow]),
    pre_regulation_usable_wy = year_spans(d$water_year[d$usable & d$pre_regulation])
  )
}))

usgs_info <- data.frame(site_no = meta$site_no, usgs_name = meta$station_nm, drain_area_sqmi = meta$drain_area_va)
site_summary <- merge(sites[, c("site_no", "name", "group", "dam", "dam_completed")], usgs_info, by = "site_no")
site_summary <- merge(site_summary, record_summary, by = "site_no")
site_summary <- site_summary[match(sites$site_no, site_summary$site_no), ]

stopifnot(nrow(site_summary) == nrow(sites), all(site_summary$n_usable_wy > 0))

write.csv(wy_table, "outputs/record_check_wy.csv", row.names = FALSE)
write.csv(site_summary, "outputs/record_check_sites.csv", row.names = FALSE)

cat("Usable when at least", min_frac, "of days in the water year have a daily value\n\n")
print(site_summary[, c("site_no", "name", "drain_area_sqmi", "n_usable_wy", "usable_spans")], row.names = FALSE)
cat("\nFlags (usable years only):\n")
print(site_summary[, c("site_no", "no_flow_usable_wy", "pre_regulation_usable_wy")], row.names = FALSE)
cat("\nWrote outputs/record_check_wy.csv (", nrow(wy_table), " rows) and outputs/record_check_sites.csv (",
    nrow(site_summary), " rows)\n", sep = "")
