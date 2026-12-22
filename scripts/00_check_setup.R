# P1.1 check: config loads, site table is complete, provenance file has its header.
source("R/read_sites.R")

cfg <- config::get()
sites <- read_sites(cfg)

stopifnot(
  nrow(sites) == 8,
  !anyDuplicated(sites$site_no),
  all(sites$group %in% c("uncontrolled", "above_dam", "below_dam")),
  cfg$thresholds$min_complete_fraction > 0, cfg$thresholds$min_complete_fraction <= 1,
  cfg$thresholds$high_pulse_quantile > 0, cfg$thresholds$high_pulse_quantile < 1,
  identical(names(read.csv("data-raw/provenance.csv")),
            c("dataset", "source_url", "access_date", "file_name", "checksum", "n_records"))
)

print(sites, row.names = FALSE)
cat("\nThresholds:\n"); str(cfg$thresholds)
cat("\nSites by group:\n"); print(table(sites$group))
cat("\nSetup OK\n")
