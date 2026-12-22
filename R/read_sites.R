# Site table from config.yml, one row per gauge. Optional fields are NA when absent.
read_sites <- function(cfg = config::get()) {
  rows <- lapply(cfg$sites, function(s) data.frame(
    site_no = s$site_no,
    name = s$name,
    group = s$group,
    status = s$status %||% NA_character_,
    dam = s$dam %||% NA_character_,
    dam_completed = s$dam_completed %||% NA_integer_,
    peak_site_no = s$peak_site_no %||% s$site_no
  ))
  do.call(rbind, rows)
}
