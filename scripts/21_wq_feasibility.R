# 7.3 Water quality outcome feasibility: can microbial outcomes after the 2017 and 2023 floods be matched to exposed
# systems? Uses EPA SDWIS violations (Envirofacts) for public water systems in the three counties: health-based
# microbial violations (Total Coliform Rule and Revised Total Coliform Rule, coliform and E. coli), by month, and, for
# the first half of 2017 and 2023 against the same months of other years, whether systems flagged by observed water
# (Phase 5 systems table) had more of them. Tier 1 public notification (acute) is the closest federal record to a boil
# water notice. Writes outputs/wq_microbial_by_year.csv and outputs/wq_systems_2023.csv; the note is
# report/wq_feasibility_note.md.
source("R/spatial.R")
library(httr)
options(width = 160)

cfg <- config::get()
prefixes <- vapply(cfg$study_area$counties, `[[`, "", "pwsid_prefix")
keep <- c("pwsid", "violation_id", "pws_type_code", "population_served_count", "violation_code", "violation_category_code",
          "is_health_based_ind", "contaminant_code", "rule_code", "rule_group_code", "rule_family_code", "compl_per_begin_date",
          "compl_per_end_date", "public_notification_tier")
v <- do.call(rbind, lapply(prefixes, function(p) {
  r <- RETRY("GET", sprintf("%s/PWSID/BEGINNING/%s/CSV", sub("WATER_SYSTEM$", "VIOLATION", cfg$assets$sdwis_url), p), timeout(600), times = 3)
  stop_for_status(r)
  read.csv(text = content(r, "text", encoding = "UTF-8"), colClasses = "character")[keep]
}))
raw <- "sdwis_violations.csv"
write.csv(v, file.path("data-raw", raw), row.names = FALSE)
log_provenance(sprintf("EPA SDWIS violations, PWSID prefixes %s (no contact fields)", paste(prefixes, collapse = ", ")),
               sprintf("%s/PWSID/BEGINNING/{%s}/CSV", sub("WATER_SYSTEM$", "VIOLATION", cfg$assets$sdwis_url), paste(prefixes, collapse = ",")),
               raw, nrow(v))

# Health-based microbial violations: TCR (rule 110) or RTCR (rule 111), or a coliform, fecal coliform or E. coli code.
mic <- v[v$is_health_based_ind == "Y" & (v$rule_code %in% c("110", "111") | v$contaminant_code %in% c("3100", "3013", "3014", "8000")), ]
mic$date <- as.Date(substr(mic$compl_per_begin_date, 1, 10))
mic$year <- as.integer(format(mic$date, "%Y")); mic$month <- as.integer(format(mic$date, "%m"))
mic <- mic[!is.na(mic$date) & mic$year %in% 2013:2025, ]
h1 <- mic[mic$month %in% 1:6, ]
by_year <- data.frame(year = 2013:2025)
by_year$violations_jan_jun <- as.vector(table(factor(h1$year, by_year$year)))
by_year$systems_jan_jun <- vapply(by_year$year, function(y) length(unique(h1$pwsid[h1$year == y])), 0L)
by_year$tier1_jan_jun <- vapply(by_year$year, function(y) sum(h1$year == y & h1$public_notification_tier %in% "1"), 0L)
by_year$violations_full_year <- as.vector(table(factor(mic$year, by_year$year)))
write.csv(by_year, "outputs/wq_microbial_by_year.csv", row.names = FALSE)

# 2023 (and 2017): systems flagged by observed water against microbial violations in January to June.
ps <- read.csv("outputs/priority_systems.csv", check.names = FALSE)
oc <- read.csv("outputs/observed_checks.csv", check.names = FALSE)
ps <- ps[grepl("^CA", ps$pwsid) & ps$system_type %in% c("community", "non-transient non-community", "transient non-community"), ]
tab <- lapply(c(2023, 2017), function(y) {
  flagged <- factor(ps$pwsid %in% oc$pwsid[oc[[sprintf("observed_%d_after_checks", y)]]], c(FALSE, TRUE))
  viol <- factor(ps$pwsid %in% h1$pwsid[h1$year == y], c(FALSE, TRUE))
  list(year = y, table = table(flagged_by_observed_water = flagged, microbial_violation_jan_jun = viol),
       fisher = fisher.test(table(flagged, viol)))
})
sys23 <- ps[, c("pwsid", "name", "system_type", "county", "population", "sources", "priority_bin")]
sys23$microbial_violations_jan_jun_2023 <- as.vector(table(factor(h1$pwsid[h1$year == 2023], sys23$pwsid)))
sys23$tier1_jan_jun_2023 <- as.vector(table(factor(h1$pwsid[h1$year == 2023 & h1$public_notification_tier %in% "1"], sys23$pwsid)))
sys23 <- sys23[sys23$microbial_violations_jan_jun_2023 > 0, ]
write.csv(sys23[order(-sys23$microbial_violations_jan_jun_2023), ], "outputs/wq_systems_2023.csv", row.names = FALSE)

# Checks: provenance row; counts add up.
prov <- read.csv("data-raw/provenance.csv")
stopifnot(raw %in% prov$file_name, !anyDuplicated(prov$file_name), sum(by_year$violations_jan_jun) == nrow(h1))

# Summary.
cat(sprintf("\n%d SDWIS violations downloaded; %d health-based microbial violations 2013 to 2025 (%d in January to June).\n",
            nrow(v), nrow(mic), nrow(h1)))
cat("\nHealth-based microbial violations by year:\n"); print(by_year, row.names = FALSE)
for (x in tab) {
  cat(sprintf("\n%d, community and non-community systems: flagged by observed water against a microbial violation in January to June\n", x$year))
  print(x$table)
  cat(sprintf("Fisher exact test: odds ratio %.2f, p = %.2f\n", x$fisher$estimate, x$fisher$p.value))
}
cat("\nSystems with microbial violations in January to June 2023:\n")
print(sys23[order(-sys23$microbial_violations_jan_jun_2023), ], row.names = FALSE)
cat("\nWrote outputs/wq_microbial_by_year.csv and outputs/wq_systems_2023.csv\n")
