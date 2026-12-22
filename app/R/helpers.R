# Display helpers for the results app: colors, click cards, the screening list and its filters. Nothing here changes a
# tier, share or rank; they are read from app/data/app_data.rds (scripts/25_app_data.R). Tested by tests/test_app_helpers.R.
esc <- htmltools::htmlEscape
tier_ids <- c("1", "2", "known damage")

# Tier colors, checked for color blindness and contrast on a street map; the brief's map uses the same ones.
tier_palette <- function() c("1" = "#9e1428", "2" = "#e0a020", "known damage" = "#4a86c8", "not listed" = "#c9c7c0")
# On the map each tier runs from light to dark by the share of the square in or near its flood zone, so the places to
# start stand out. Shading only: tiers, shares and the order of the list are unchanged. Sections with little or no flood
# zone (known damage, not listed) keep one color.
tier_ramp <- list("1" = c("#f3aeb2", "#d6544f", "#7d0b1c"), "2" = c("#fff0a0", "#f0cf45", "#d4a800"))
shade <- function(tier, share) {
  out <- unname(tier_palette()[tier])
  for (t in names(tier_ramp)) { k <- tier == t; out[k] <- colorRampPalette(tier_ramp[[t]], space = "Lab")(101)[round(100 * pmin(share[k], 1)) + 1] }
  out
}
# Color key of a group: its ramp, or its one color.
tier_key <- function(t) if (t %in% names(tier_ramp)) sprintf("linear-gradient(to right,%s)", paste(tier_ramp[[t]], collapse = ",")) else tier_palette()[[t]]
key_badge <- function(text, t) sprintf('<span class="badge-key"><i class="ramp" style="background:%s"></i>%s</span>', tier_key(t), esc(text))
bin_palette <- function() c("High" = "#4a2a86", "Medium" = "#8a63c4", "Low" = "#c0a6e0", "Not exposed" = "#dddbd5")

# Plain names: high-risk is the 1% annual chance zone (FEMA or DWR), moderate-risk is FEMA's 0.2% zone outside it.
tier_label <- c("1" = "Tier 1: high-risk flood zone", "2" = "Tier 2: moderate-risk flood zone",
                "known damage" = "Known flood damage in 2023", "not listed" = "Not on the list")
tier_what <- c("1" = "In or near a high-risk flood zone, which is land with at least a 1 in 100 chance of flooding each year",
               "2" = "In or near a moderate-risk flood zone, which is land with a 1 in 500 to 1 in 100 chance of flooding each year",
               "known damage" = "Little or none of it is in or near a flood zone, but inspectors found flood damage here in 2023",
               "not listed" = "Little or none of it is in or near a flood zone, so it is not on the screening list at this distance. It can still flood")
tier_name <- function(t) ifelse(t %in% c("1", "2"), paste("Tier", t), ifelse(t == "known damage", "Known damage", "Not listed"))
damage_text <- function(x) unname(c("damage found" = "Flood damage found", "none found" = "Inspected, no flood damage found", "not inspected" = "Not inspected")[x])

zone_text <- function(x) unname(c("FEMA 1%" = "High-risk (FEMA)", "DWR awareness" = "High-risk (state)", "FEMA 1% and DWR awareness" = "High-risk (FEMA and state)",
                                  "FEMA 0.2%" = "Moderate-risk (FEMA)", "none" = "Little or none")[ifelse(x == "", "none", x)])
feet <- function(m) 5 * round(m * 3.281 / 5)

pct <- function(x) paste0(round(100 * x), "%")
or_none <- function(x, none = "none") ifelse(is.na(x) | x == "", none, as.character(x))
yes_no <- function(x) unname(c(yes = "Yes", no = "No", "no data" = "No data")[x])
# The Needs Assessment rates a section At-risk or Other.
risk_text <- function(x) ifelse(x == "At-risk", "At-risk", "Not at-risk")
badge <- function(text, fill) sprintf('<span class="badge-key"><i style="background:%s"></i>%s</span>', fill, esc(text))
rows <- function(x) paste0("<dl>", paste0("<dt>", esc(names(x)), "</dt><dd>", esc(unlist(x)), "</dd>", collapse = ""), "</dl>")
at_dist <- function(row, v, d) row[[sprintf("%s_%dm", v, d)]]

# Middle of a section as coordinates and a Google Maps link.
maps_link <- function(lat, lon, text) sprintf('<a href="https://www.google.com/maps/search/?api=1&amp;query=%.5f,%.5f" target="_blank" rel="noopener">%s</a>', lat, lon, text)

# Card for one domestic-well section at distance d (50, 100 or 250).
section_card <- function(row, d) {
  t <- at_dist(row, "tier", d)
  ds <- c(50, 100, 250)
  x <- list()
  if (t != "not listed") x[[sprintf("Chance a well here is in or within %d m of %s", d, if (t == "1") "a high-risk flood zone" else "a flood zone")]] <- pct(at_dist(row, "share", d))
  x[["Domestic wells"]] <- row$domestic_wells
  x[["Median year wells were completed"]] <- or_none(row$year_median, "not recorded")
  x[["Flood zone (at 100 m)"]] <- zone_text(row$flood_zone)
  x[["State inspections after the 2023 flood"]] <- damage_text(row$flood_damage_2023)
  x[["Disadvantaged community area (census block group)"]] <- yes_no(row$dac)
  x[["State water-quality risk rating"]] <- risk_text(row$combined_risk)
  x[["Tier at 50 / 100 / 250 m"]] <- paste(vapply(ds, function(k) sub("^Tier ", "", tier_name(at_dist(row, "tier", k))), ""), collapse = " / ")
  paste0("<h3>Section near ", esc(row$nearest_place), "</h3><p class='sub'>", esc(row$county), " County, section ", esc(row$section_id), "</p>",
         "<p class='lead'>", badge(tier_name(t), shade(t, at_dist(row, "share", d))), " ", esc(tier_what[[t]]), "</p>",
         sprintf("<p>Middle of the square:<br><strong>%.5f, %.5f</strong><br>%s</p>", row$latitude, row$longitude, maps_link(row$latitude, row$longitude, "Open in Google Maps")), rows(x),
         "<p class='note'>One square mile of land. Wells are mapped to the section, so these results describe the section as a whole.</p>")
}

source_label <- c(fema = "FEMA flood zones", dwr_awareness = "DWR awareness floodplains")
source_text <- function(s) vapply(strsplit(s, ";"), function(v) if (length(v)) paste(source_label[v], collapse = ", ") else "none", "")
warning_label <- c("flashy uncontrolled" = "Small, flashy stream with no dam: least warning", intermediate = "Mid-sized stream",
                   "moderate uncontrolled" = "Larger stream with no dam", "dam-regulated" = "River below a dam: most warning",
                   unlinked = "No named stream within 3 km")
system_name <- function(name) ifelse(is.na(name) | name == "", "name not listed", name)

# Card for one water system.
system_card <- function(row) {
  x <- list("Flagged by" = source_text(row$sources))
  if (!is.na(row$rank)) x[["Screening rank"]] <- paste0(row$rank, " of ", row$ranked_of, " flagged systems", if (row$tied > 0) sprintf(", tied with %d others", row$tied))
  x[["Share of its wells or sources in or near a flood zone"]] <- pct(row$supply_exposed)
  if (!is.na(row$warning_class)) x[["Stream nearest its flagged sites"]] <- warning_label[[row$warning_class]]
  x[["People served"]] <- if (is.na(row$population)) "not listed" else format(row$population, big.mark = ",")
  x[["Disadvantaged community"]] <- yes_no(row$dac)
  paste0("<h3>", esc(system_name(row$name)), "</h3><p class='sub'>", esc(row$pwsid), ", ",
         esc(trimws(paste(or_none(row$system_type, ""), "water system"))), ", ", esc(row$county), " County</p><p class='lead'>", badge(paste("Screening group:", row$priority_bin), bin_palette()[[row$priority_bin]]), "</p>",
         rows(x), "<p class='note'>Water systems are on their own list, because an operator monitors their water.</p>")
}

# Card for one community: all its sections and wells by tier at distance d, its share near the zone and its tier-1 rank at each distance.
community_card <- function(communities, sections, place, d) {
  x <- communities[communities$nearest_place == place & communities$distance_m == d, ]
  s <- sections[sections$nearest_place == place, ]; t <- at_dist(s, "tier", d); ids <- intersect(names(tier_palette()), t)
  rk <- vapply(c(50, 100, 250), function(k) {
    v <- communities$rank[communities$nearest_place == place & communities$distance_m == k & communities$tier == "1"]
    if (length(v)) as.character(v) else "not tier 1"
  }, "")
  head <- paste0("<h3>Near ", esc(place), "</h3><p class='sub'>", nrow(s), " rural sections, ", esc(paste(sort(unique(s$county)), collapse = " and ")),
                 if (length(unique(s$county)) > 1) " counties" else " County", "</p>")
  body <- if (!nrow(x)) "<p class='lead'>No sections on the screening list at this distance</p>" else
    paste0("<table><tr><th></th><th>Sections</th><th>Wells</th></tr>",
           paste0("<tr><td>", mapply(badge, tier_name(ids), tier_palette()[ids]), "</td><td>", as.vector(table(t)[ids]), "</td><td>",
                  as.vector(tapply(s$domestic_wells, t, sum)[ids]), "</td></tr>", collapse = ""), "</table>",
           rows(c(setNames(list(pct(x$share)), sprintf("Share of all its wells likely in or near a %sflood zone", if (x$tier == "1") "high-risk " else "")),
                  list("Rank among tier 1 communities at 50 / 100 / 250 m" = paste(rk, collapse = " / "),
                       "Disadvantaged community" = yes_no(s$place_dac[1])))))
  paste0(head, body, "<p class='note'>These are the rural sections nearest ", esc(place), ". ", if (nrow(x)) "The share counts every well here, on the list or not. ", "Click a section for details.</p>")
}
community_bbox <- function(sections, place) unname(as.numeric(sf::st_bbox(sections[sections$nearest_place == place, ])))

# Screening list at distance d, in the order of scripts/23_well_testing_list.R: tier, share near the zone, older wells, section ID.
testing_list <- function(sections, d) {
  x <- as.data.frame(sections)
  x <- data.frame(tier = at_dist(x, "tier", d), nearest_place = x$nearest_place, county = x$county, section_id = x$section_id,
                  share = at_dist(x, "share", d), dac = x$dac, domestic_wells = x$domestic_wells, year_median = x$year_median,
                  combined_risk = x$combined_risk, flood_zone = x$flood_zone, flood_damage_2023 = x$flood_damage_2023,
                  latitude = x$latitude, longitude = x$longitude)
  x$damage <- x$flood_damage_2023 == "damage found"
  x <- x[x$tier != "not listed", ]
  x <- x[order(match(x$tier, tier_ids), -x$share, x$year_median, x$section_id), ]
  rownames(x) <- NULL
  x
}
community_list <- function(communities, d) {
  x <- communities[communities$distance_m == d, ]
  x <- data.frame(tier = x$tier, rank = x$rank, nearest_place = x$nearest_place, county = x$county, share = x$share, dac = x$place_dac,
                  sections = x$sections, dac_sections = x$dac_sections, damage_sections = x$damage_sections, domestic_wells = x$wells, damage = x$damage_sections > 0)
  rownames(x) <- NULL
  x
}

source_short <- function(s) {
  for (i in seq_along(short <- c(fema = "FEMA", dwr_awareness = "DWR")))
    s <- gsub(names(short)[i], short[[i]], s, fixed = TRUE)
  or_none(gsub(";", ", ", s, fixed = TRUE))
}

# Water systems in priority order; the bin and the share of supply flagged take the filter columns tier and share.
system_list <- function(systems) {
  x <- as.data.frame(systems)
  x <- data.frame(tier = x$priority_bin, rank = x$rank, name = system_name(x$name), pwsid = x$pwsid, system_type = or_none(x$system_type, "not listed"),
                  county = x$county, flagged_by = source_short(x$sources), share = x$supply_exposed, dac = x$dac, damage = FALSE)
  x <- x[order(x$rank, x$name), ]
  rownames(x) <- NULL
  x
}

# Shared filters. An empty county or tier choice means all; a row's county may name several ("Kings, Tulare").
filter_list <- function(x, county, tier, dac_only, damage_only, min_share) {
  keep <- rep(TRUE, nrow(x))
  if (length(county)) keep <- keep & vapply(strsplit(x$county, ", "), function(v) any(v %in% county), TRUE)
  if (length(tier)) keep <- keep & x$tier %in% tier
  if (isTRUE(dac_only)) keep <- keep & x$dac == "yes"
  if (isTRUE(damage_only)) keep <- keep & x$damage
  x <- x[keep & x$share >= min_share, ]
  rownames(x) <- NULL
  x
}

# The landing page: what the colors and flood zones mean, in plain words. actions holds the buttons (app.R).
start_page <- function(sections, meta, actions) {
  h <- htmltools::tags
  x <- as.data.frame(sections); f <- meta$figures; near <- meta$near_m; t <- at_dist(x, "tier", near)
  n <- function(v) format(v, big.mark = ",")
  in30 <- function(p) round(1 / (1 - (1 - p)^30))   # one chance in ... of at least one flood in 30 years
  link <- function(text, url) h$a(text, href = url, target = "_blank", rel = "noopener", .noWS = "outside")
  row <- function(id, name, todo, text) h$tr(h$td(class = "name", htmltools::HTML(key_badge(name, id))), h$td(todo), h$td(text),
                                             h$td(class = "text-end", n(sum(t == id))), h$td(class = "text-end", n(sum(x$domestic_wells[t == id]))))
  htmltools::div(class = "start",
    h$h1("Which private wells are likely in or near a flood zone?"),
    h$p(class = "lead", "Floodwater can carry harmful bacteria into a drinking water well. Private wells, also called domestic wells, supply thousands of homes in Kern, Kings and Tulare counties, and each owner is responsible for testing. This map shows which areas are in or near a flood zone."),
    h$ul(
      h$li(sprintf("The state counts %s private wells in the three counties.", n(sum(x$domestic_wells)))),
      h$li(sprintf("About %s of them, nearly 1 in 4, are likely in or near a high-risk flood zone.", n(round(f$wells_near_high, -2)))),
      h$li("Each square on the map is about one square mile. Darker squares have more of their land in or near a flood zone."),
      h$li("The map and list are meant to help counties, community groups and well owners with their own planning.")),
    actions,

    h$h2("What the colors mean"),
    h$p("The colors show mapped flood exposure. Within tiers 1 and 2, darker squares have more of their land in or near the flood zone, so a well there is more likely to be too. A well that floodwater reached needs attention right away, whatever its color. The steps are at the bottom of this page."),
    h$div(class = "table-responsive", h$table(class = "table tier-table", h$thead(h$tr(h$th("Group"), h$th("Flood exposure"), h$th("What it means"), h$th(class = "text-end", "Squares"), h$th(class = "text-end", "Wells"))), h$tbody(
      row("1", "Tier 1", "High", "In or near a high-risk flood zone. Land in that zone has at least a 1 in 100 chance of flooding every year."),
      row("2", "Tier 2", "Moderate", "In or near a moderate-risk flood zone. The yearly chance there is lower, from 1 in 500 up to 1 in 100."),
      row("known damage", "Known damage", "Damage in 2023", "Little or no mapped flood zone, but state inspectors found flood damage here after the 2023 flood."),
      row("not listed", "Not on the list", "Low or none mapped", sprintf("Less than %s of the square is in or near a mapped flood zone. It can still flood.", pct(meta$area_min_share)))))),
    h$p(class = "count", sprintf("A square joins a tier when at least %s of it is in or near the zone. Tier 1 squares therefore hold more wells than the %s likely to be in or near the zone itself.",
                                 pct(meta$area_min_share), n(round(f$wells_near_high, -2)))),

    h$h2("What is a flood zone?"),
    h$p("A flood zone is land that official maps show as likely to flood. The Federal Emergency Management Agency (FEMA) draws most of them. The California Department of Water Resources (DWR) adds streams that FEMA has not studied in detail."),
    h$div(class = "table-responsive", h$table(class = "table", h$thead(h$tr(h$th("Zone"), h$th("Also called"), h$th("Chance of a flood in any year"), h$th("Chance of at least one flood in 30 years"))),
      h$tbody(h$tr(h$td(h$strong("High-risk")), h$td("1% zone, or 100-year floodplain"), h$td("1 in 100 or more"), h$td(sprintf("About 1 in %d or more", in30(0.01)))),
              h$tr(h$td(h$strong("Moderate-risk")), h$td("0.2% zone, or 500-year floodplain"), h$td("1 in 500 up to 1 in 100"), h$td(sprintf("About 1 in %d up to 1 in %d", in30(0.002), in30(0.01))))))),
    h$p("The name \u201c100-year flood\u201d can mislead. The chance is the same every year, so a high-risk zone can flood two years in a row."),

    h$h2("How to read the map"),
    h$dl(
      h$dt("Square"), h$dd("About one square mile of land, called a section. Public records give a well's square but not its exact spot, so the color describes the whole square. Click a square for its coordinates and a Google Maps link."),
      h$dt("Near"), h$dd(sprintf("Within %s meters (%s feet) of a flood zone, about the length of a football field. The map can also use %s or %s meters.", near, feet(near), min(meta$distances), max(meta$distances))),
      h$dt("Share near the zone"), h$dd("The chance that a well in the square is in or near the flood zone. The list is ordered by this share, so a small community counts as much as a large one. A community\u2019s share counts every well nearest to it."),
      h$dt("Disadvantaged community"), h$dd("A community or area with a median household income below 80% of the state's, as listed by DWR.")),

    h$h2("Did floodwater reach your well?"),
    h$p("Follow these steps, whatever color your square is:"),
    h$ol(
      h$li("Do not drink or wash with the water, and leave the pump off. A flooded pump can cause an electric shock."),
      h$li("Have a well or pump contractor check the wiring, then clean and disinfect the well."),
      h$li("Test the water for coliform bacteria and E. coli 7 to 10 days after disinfection, once the chlorine has flushed out. Use another source of water until the results are clear.")),
    h$p("If fuel, pesticides or other chemicals may have reached the well, use bottled water and call your county environmental health office. Disinfecting will not make that water safe. The same office can name a certified laboratory. ",
        "These steps follow ", link("EPA", "https://www.epa.gov/privatewells/what-do-your-private-well-after-flood"), " and ",
        link("CDC", "https://www.cdc.gov/water-emergency/about/how-to-disinfect-wells-after-an-emergency.html"), " guidance."))
}

# The Screening Methodology tab. Every number comes from the app data; the settings in meta$method come from config.yml.
screening_methodology <- function(sections, systems, meta, has_brief) {
  h <- htmltools::tags
  x <- as.data.frame(sections); ds <- meta$distances; near <- meta$near_m; f <- meta$figures; m <- meta$method
  n <- function(v) format(v, big.mark = ",")
  p100 <- function(v) paste0(v, "%")
  link <- function(text, url) h$a(text, href = url, target = "_blank", rel = "noopener", .noWS = "outside")
  wells <- function(t, d) sum(x$domestic_wells[at_dist(x, "tier", d) == t])
  tiers <- h$table(class = "table table-sm", h$caption(sprintf("Domestic wells in each group of the screening list when flood zones are taken within %s, %s or %s m.", ds[1], ds[2], ds[3])),
                   h$thead(h$tr(h$th("Group"), h$th("Evidence"), lapply(ds, function(d) h$th(class = "text-end", paste(d, "m"))))),
                   h$tbody(lapply(tier_ids, function(t) h$tr(h$td(tier_name(t)), h$td(tier_what[[t]]), lapply(ds, function(d) h$td(class = "text-end", n(wells(t, d))))))))
  al <- vapply(ds, function(d) at_dist(x, "rank_place", d)[x$nearest_place == "Allensworth"][1], 0)
  sources <- rbind(
    c("FEMA, National Flood Hazard Layer", "High-risk (1% annual chance) and moderate-risk (0.2%) flood zones"),
    c("DWR, Best Available Maps", "Awareness floodplains, used as high-risk zones (1% annual chance)"),
    c("State Water Board, 2026 Drinking Water Needs Assessment", "Domestic wells by section, water-quality risk rating, state small systems"),
    c("DWR, well completion reports", "Median completion year of domestic wells"),
    c("CAL FIRE, damage inspections of the 2023 Tulare flooding incident", "Check of the flood zones, and sections with known damage"),
    c("Copernicus Sentinel-1 radar", "Background layers of surface water in 2017 and 2023 (contains modified Copernicus Sentinel data, 2016, 2017, 2022 and 2023)"),
    c("State Water Board service areas and GAMA wells; EPA SDWIS", "Water systems, their wells and status"),
    c("USGS, NHDPlus High Resolution", "Nearest named stream to each water system"),
    c("DWR, disadvantaged communities (2023)", "Community and block group status"))
  htmltools::tagList(
    h$p("After a flood, the owner of a domestic well is responsible for having it tested. ",
        sprintf("The State Water Board counts %s of these wells in %s square-mile sections of Kern, Kings and Tulare counties. ", n(sum(x$domestic_wells)), n(nrow(x))),
        "This screening compares the sections by how much of each lies in or near a flood zone on official maps, to support local planning. ",
        "The maps come from the Federal Emergency Management Agency (FEMA) and the California Department of Water Resources (DWR)."),
    h$p(sprintf("About %s of the wells, or %s, are likely in or within %s m of a high-risk flood zone. ", n(round(f$wells_near_high, -1)), pct(f$share_near_high), near),
        sprintf("About %s of those are likely inside the zone itself.", n(round(f$wells_inside_high, -1)))),
    h$p(if (has_brief) htmltools::tagList(h$a("Short summary (PDF)", href = "extension_brief.pdf", target = "_blank"), " and "), link("code and data on GitHub", "https://github.com/laljeet/domestic-well-flood-screening"), "."),

    h$h2("Domestic wells"),
    h$p("Well counts came from the ", link("2026 Drinking Water Needs Assessment", "https://www.waterboards.ca.gov/drinking_water/certlic/drinkingwater/needs.html"),
        ", which reports domestic wells completed since 1977 by Public Land Survey section. DWR well completion reports gave the median completion year in each section. ",
        "Public records place a well in its section, an area of about one square mile. The screening treated each well as equally likely to be anywhere in that area, so the results describe sections and groups of sections."),
    h$p("Each section took the name of the nearest Census place. Sections that share a nearest place form a community group, which covers the rural land around that place."),

    h$h2("Flood zones"),
    h$p("Two maps supplied the zones. FEMA's National Flood Hazard Layer gave the high-risk zone, which has a 1% annual chance of flooding, and the moderate-risk zone, which has a 0.2% annual chance. ",
        "DWR's awareness floodplains added high-risk zones (1% annual chance) along streams that FEMA has not studied in detail."),
    h$p(sprintf("FEMA lists about %s of Kern County as unstudied, mostly in the east and along the southern edge. Local knowledge of flooding should fill in the list there. ", p100(f$kern_unstudied)),
        "Elsewhere in the three counties, a FEMA or DWR zone marks the ground most likely to flood."),

    h$h2("Screening tiers"),
    h$p(sprintf("A section joined a tier when at least %s of its area lay in or within %s m of a flood zone. ", pct(meta$area_min_share), near),
        "Tier 1 is the high-risk zone from either map, and tier 2 is the moderate-risk zone alone. ",
        "Sections below that threshold follow under \u201cknown damage\u201d if inspectors found a flood-damaged structure there in 2023, which keeps places with a recent flood on the list."),
    h$p(sprintf("The threshold leaves out sections that only touch a zone at the edge. Tier 1 still holds %s of the wells likely in or near a high-risk zone.", pct(f$tier1_keeps))),
    tiers,
    h$p("Within a tier, sections are ordered by the share of their wells in or near the zone, so every household counts equally whatever the size of its community. ",
        sprintf("With wells equally likely anywhere in a section, that share is the fraction of the section in or within %s m of the zone. ", near),
        "The map shades each tier by this share, from light to dark. ",
        "A community takes the tier of its highest section, and communities are ordered by the share of all the wells nearest them, listed or not. ",
        "The number of wells, disadvantaged-community status (DWR, 2023) and the 2023 inspection result are listed beside the order for use in local planning."),

    h$h2("Distance to the zone"),
    h$p(sprintf("Floodwater enters a well mainly at a submerged wellhead or along a leaking casing seal, so the screening looks for wells at or close to the flood zone. The %s m margin allows for error in the mapped boundary. ", near),
        sprintf("Repeating the screening at %s and %s m tested that choice. ", min(ds), max(ds)),
        sprintf("The order of tier 1 communities changed little, with rank correlations of %.2f and %.2f against the order at %s m.", f$order_agreement[1], f$order_agreement[2], near)),
    h$p(sprintf("Single communities can still move. Allensworth ranks %s, %s and %s among tier 1 communities at %s, %s and %s m, respectively.", al[1], al[2], al[3], ds[1], ds[2], ds[3])),

    h$h2("Check against the 2023 flood"),
    h$p(sprintf("CAL FIRE inspectors recorded the condition of %s structures after the 2023 Tulare County flood and found flood damage at %s of them. ", n(f$inspected), n(f$damaged)),
        sprintf("Flood zones reached %s of the structures with major damage or worse, against %s of the undamaged structures inspected nearby. ", p100(f$major_map), p100(f$undamaged_map)),
        sprintf("Counting any level of damage, the zones reached %s of damaged structures, close to the figure for undamaged neighbors.", p100(f$damaged_map))),
    h$p("The inspections cover one flood and mainly one county, and structures stand in for wells. ",
        sprintf("Tiers 1 and 2 hold %s of the Tulare County sections with damage and %s of all Tulare County sections. They also hold most of the sections inspectors visited, so that gap says little about the order of the list. ", p100(f$sections_tiers), p100(f$tulare_tiers)),
        sprintf("Recorded damage showed no consistent decline down tier 1: the first quarter of its Tulare County sections holds %d with damage and the last quarter holds %d. ", f$damaged_first_quarter, f$damaged_last_quarter),
        "The zones describe exposure over the long run, and flood reports from the event itself show which homes were affected."),

    h$h2("Background layers"),
    h$p("The map can also show surface water mapped from Sentinel-1 radar images in early 2017 and early 2023, each compared with the dry season before it. ",
        "Buildings, trees and short floods hide water from this method, and routine winter water can look like flood water. ",
        "The layers serve as background to the flood zones, and they trace broad, open water well, such as the refilled Tulare Lake bed in 2023. Patches and gaps under one hectare (2.5 acres) are smoothed out of the drawing."),

    h$h2("Water system screening"),
    h$p(sprintf("Water systems have an operator responsible for monitoring their water, so the %s systems are ranked on a separate list. ", n(nrow(systems))),
        "Each system scored from 0 to 1 on exposure, warning time and supply exposed, with equal weight."),
    h$p(sprintf("Exposure is 1 in or near a high-risk zone, %s in the moderate-risk zone alone and 0 outside both. ", m$zone_02_score),
        sprintf("A zone counts when it covers at least %s of the service area or lies within %s m of a well. State small systems use their mapped location. ", pct(meta$area_min_share), near),
        sprintf("Warning time comes from the nearest named stream within %s km, and the flagged site with the least warning sets the score. It is 1 for undammed streams draining up to %s square miles, 0.25 below a flood-control dam, and 0.5 to 0.75 otherwise. ", m$link_max_m / 1000, m$flashy_max_sqmi),
        "Supply exposed is the share of the system's wells or other sources in or near a flood zone, set to 0.5 where none is mapped."),
    h$p(sprintf("The average of the three scores sets the rank. The High group is about the top %s of the %s flagged systems and Medium runs to about the top %s. Many systems tie, and tied systems share a rank and a group.", pct(m$high_share), n(sum(!is.na(systems$rank))), pct(m$medium_share))),

    h$h2("Using the results"),
    h$p("Counties and community groups can combine the list with flood reports, local knowledge and their own priorities to plan outreach and testing. ",
        sprintf("Tier 1 covers %s sections, and the share for each one shows how much of it is in or near the zone. ", n(sum(at_dist(x, "tier", near) == "1"))),
        "Before a flood, the list also shows where raised and sealed wellheads may matter most."),
    h$p("A well that floodwater reached needs attention right away, whatever the map shows. It should be disinfected, preferably by a contractor, and then tested for bacteria 7 to 10 days later (",
        link("EPA", "https://www.epa.gov/privatewells/what-do-your-private-well-after-flood"), ", ",
        link("CDC", "https://www.cdc.gov/water-emergency/about/how-to-disinfect-wells-after-an-emergency.html"), "). The Start here page lists the steps for owners."),

    h$h2("Data sources"),
    h$table(class = "table table-sm", h$thead(h$tr(h$th("Source"), h$th("Used for"))), h$tbody(lapply(seq_len(nrow(sources)), function(i) h$tr(h$td(sources[i, 1]), h$td(sources[i, 2]))))),
    h$p(sprintf("All sources were accessed in December 2026. Tiers were computed from full-detail data, and shapes on the map are simplified for display. App data built %s.", format(meta$built, "%B %d, %Y"))))
}
