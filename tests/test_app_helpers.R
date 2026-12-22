# Tests for the results app's display helpers (app/R/helpers.R), run from the project root: Rscript tests/test_app_helpers.R
suppressMessages(library(sf))
source("app/R/helpers.R")
app <- readRDS("app/data/app_data.rds")
s <- app$sections
ws <- read.csv("outputs/well_testing_sections.csv")
has <- function(html, ...) all(vapply(c(...), grepl, TRUE, x = html, fixed = TRUE))

# A tier-1 section's card: its zone, its wells, its disadvantaged-community status and the 2023 inspection result.
r <- s[which(s$tier_100m == "1" & s$dac == "yes" & s$domestic_wells > 1 & s$flood_damage_2023 == "damage found")[1], ]
stopifnot(has(section_card(r, 100), "In or near a high-risk flood zone", "at least a 1 in 100 chance", paste0(r$domestic_wells, "</dd>"), "Disadvantaged community", "Yes", "Flood damage found"))

# A section on no list says so instead of failing, at every distance.
for (d in app$meta$distances) {
  r <- s[which(s[[paste0("tier_", d, "m")]] == "not listed")[1], ]
  stopifnot(has(section_card(r, d), "not on the screening list at this distance"))
}

# The card follows the distance.
r <- s[which(s$tier_50m == "2" & s$tier_250m == "1")[1], ]
stopifnot(has(section_card(r, 50), "In or near a moderate-risk flood zone"), has(section_card(r, 250), "In or near a high-risk flood zone", "within 250 m"))

# A known-damage section is outside the zones and on the list.
r <- s[which(s$tier_100m == "known damage")[1], ]
stopifnot(has(section_card(r, 100), "Known damage", "Flood damage found"), r$section_id %in% ws$section_id)

# Every section and system makes a card with no NA showing through.
for (d in app$meta$distances) for (i in seq(1, nrow(s), by = 25)) stopifnot(!grepl("\\bNA\\b", section_card(s[i, ], d)))
for (i in seq_len(nrow(app$systems))) stopifnot(!grepl("\\bNA\\b", system_card(app$systems[i, ])))

ps <- read.csv("outputs/priority_systems.csv"); flagged <- sum(!is.na(ps$rank)); tied <- sum(ps$rank %in% 1) - 1
stopifnot(has(system_card(app$systems[app$systems$pwsid == "CA5410517", ]), "CA5410517, water system, Tulare County"),
          has(system_card(app$systems[which(app$systems$rank == 1)[1], ]), sprintf("1 of %d flagged systems, tied with %d others", flagged, tied)))

# A water system with no name shows its ID; names are escaped.
stopifnot(has(system_card(app$systems[app$systems$pwsid == "CA1010029", ]), "CA1010029", "name not listed"))
x <- app$systems[1, ]; x$name <- "<b>A & B</b>"
stopifnot(has(system_card(x), "&lt;b&gt;A &amp; B&lt;/b&gt;"))

# The testing list at 100 m is outputs/well_testing_sections.csv, in the same order.
l <- testing_list(s, 100)
stopifnot(identical(l$section_id, ws$section_id), identical(l$tier, ws$tier), identical(l$share, ws$share_of_wells_near_zone),
          identical(l$flood_zone, ifelse(is.na(ws$flood_zone), "", ws$flood_zone)), identical(l$flood_damage_2023, ws$flood_damage_2023))
for (d in app$meta$distances) {
  l <- testing_list(s, d); t <- match(l$tier, tier_ids)
  stopifnot(!any(l$tier == "not listed"), !is.unsorted(t), all(tapply(-l$share, t, function(v) !is.unsorted(v))))
}

# Filters: the same rows as filtering the output table; a filter that matches nothing keeps the columns.
l <- testing_list(s, 100)
f <- filter_list(l, county = "Tulare", tier = "1", dac_only = FALSE, damage_only = FALSE, min_share = 0)
stopifnot(identical(f$section_id, ws$section_id[ws$county == "Tulare" & ws$tier == "1"]), nrow(f) > 0)
stopifnot(identical(filter_list(l, NULL, NULL, FALSE, FALSE, 0), l))
f <- filter_list(l, NULL, NULL, TRUE, FALSE, 0.5)
stopifnot(identical(f$section_id, ws$section_id[ws$dac == "yes" & ws$share_of_wells_near_zone >= 0.5]))
stopifnot(nrow(filter_list(l, NULL, NULL, FALSE, TRUE, 0)) == sum(ws$flood_damage_2023 == "damage found"))
f <- filter_list(l, "Kern", "known damage", TRUE, TRUE, 1)
stopifnot(nrow(f) == 0, identical(names(f), names(l)))
tmp <- tempfile(); write.csv(f, tmp, row.names = FALSE); stopifnot(length(readLines(tmp)) == 1)

# Water systems: every system once, in the order of outputs/priority_systems.csv ranks; flagged by flood zones only.
y <- system_list(app$systems)
stopifnot(setequal(y$pwsid, ps$pwsid), nrow(y) == nrow(ps), identical(y$rank, sort(ps$rank, na.last = TRUE)),
          y$name[y$pwsid == "CA1010029"] == "name not listed", all(y$flagged_by %in% c("none", "FEMA", "DWR", "FEMA, DWR")),
          all(y$flagged_by[y$tier == "Not exposed"] == "none"), !anyNA(y[names(y) != "rank"]))
stopifnot(nrow(filter_list(y, NULL, "High", FALSE, FALSE, 0)) == sum(ps$priority_bin == "High"))

# Communities: Corcoran lies in two counties and is found from either; its map extent covers all its sections.
co <- community_list(app$communities, 100)
for (k in c("Kings", "Tulare")) stopifnot("Corcoran" %in% filter_list(co, k, "1", FALSE, FALSE, 0)$nearest_place)
b <- community_bbox(s, "Corcoran"); x <- st_bbox(s[s$nearest_place == "Corcoran", ])
stopifnot(length(unique(s$county[s$nearest_place == "Corcoran"])) == 2, isTRUE(all.equal(unname(b), unname(as.numeric(x)))))
stopifnot(identical(names(community_list(app$communities, 50)), names(co)), !any(co$tier == "not listed"))

# The community card gives the ranks at 50, 100 and 250 m, recomputed here from the distance table.
sn <- read.csv("outputs/well_testing_sensitivity.csv")
# The share counts every well nearest the community, listed or not; the ranking is among communities with a tier-1 section.
share_of <- function(d) { x <- sn[sn$nearest_place %in% sn$nearest_place[sn[[paste0("tier_", d, "m")]] == "1"], ]
  tapply(x[[paste0("near_high_", d, "m")]] * x$domestic_wells, x$nearest_place, sum) / tapply(x$domestic_wells, x$nearest_place, sum) }
rank_of <- function(p) paste(vapply(app$meta$distances, function(d) rank(-round(share_of(d), 6), ties.method = "min")[[p]], 0), collapse = " / ")
for (p in c("Alpaugh", "Allensworth", "Corcoran")) stopifnot(has(community_card(app$communities, s, p, 100), p, rank_of(p)))
stopifnot(has(community_card(app$communities, s, "Silver City", 100), "Silver City"))
# Lakeside: 3 of its 66 wells are in tier 1, so its share is of 66, and the card shows the wells that are not listed.
stopifnot(sum(s$domestic_wells[s$nearest_place == "Lakeside"]) == 66, co$domestic_wells[co$nearest_place == "Lakeside"] == 66, share_of(100)[["Lakeside"]] < 0.05,
          has(community_card(app$communities, s, "Lakeside", 100), "Tier 1", "Not listed", "Share of all its wells", pct(share_of(100)[["Lakeside"]])),
          !anyDuplicated(co$nearest_place), all(co$domestic_wells == tapply(s$domestic_wells, s$nearest_place, sum)[co$nearest_place]))

# The landing page explains every tier, both flood zones and the words on the map; its numbers are those of outputs/.
sm <- read.csv("outputs/well_testing_summary.csv"); all <- sm[sm$county == "All", ]; big <- function(v) format(v, big.mark = ",")
lp <- as.character(start_page(s, app$meta, NULL))
stopifnot(has(lp, "Tier 1", "Tier 2", "Known damage", "Not on the list", "1% zone, or 100-year floodplain", "0.2% zone, or 500-year floodplain", "14,007", "100 meters (330 feet)",
              "About 1 in 4 or more", "About 1 in 17 up to 1 in 4", paste("About", big(round(all$near_high, -2)), "of them, nearly 1 in 4"), "Did floodwater reach your well?"),
          round(100 * (1 - 0.99^30)) == 26, round(100 * (1 - 0.998^30)) == 6, identical(unname(feet(c(50, 100, 250))), c(165, 330, 820)))
for (k in c("1", "2", "known damage")) stopifnot(has(lp, big(sum(ws$tier == k)), big(sum(ws$domestic_wells[ws$tier == k]))))
# Shading: darker with the share in tiers 1 and 2, one color elsewhere, a valid color for every section at every distance.
light <- function(hex) colSums(col2rgb(hex) * c(0.299, 0.587, 0.114))
for (k in names(tier_ramp)) stopifnot(all(diff(light(shade(rep(k, 11), seq(0, 1, 0.1)))) < 0))
stopifnot(length(unique(shade(rep("known damage", 3), c(0, 0.02, 0.04)))) == 1, identical(shade("not listed", 0), unname(tier_palette()["not listed"])))
for (d in app$meta$distances) stopifnot(all(grepl("^#[0-9A-Fa-f]{6}$", shade(s[[paste0("tier_", d, "m")]], s[[paste0("share_", d, "m")]]))))
stopifnot(!anyNA(zone_text(s$flood_zone)), setequal(names(tier_label), names(tier_palette())))

# The method tab gives the figures of outputs/ground_check.csv and links the brief only when it is there.
h <- as.character(screening_methodology(s, app$systems, app$meta, TRUE)); gc <- read.csv("outputs/ground_check.csv")
g <- function(u, v, col = "found_pct") paste0(gc[[col]][gc$unit == u & gc$guide == v], "%")
stopifnot(has(h, "14,007", "2,909", "2,056 structures", "at 856 of them", "extension_brief.pdf",
              sprintf("About %s of the wells, or %s,", big(round(all$near_high, -1)), pct(all$share_near_high)), paste("About", big(round(all$inside_high, -1)), "of those are likely inside"),
              paste(g("major or destroyed", "any_map"), "of the structures with major damage"), paste("against", g("major or destroyed", "any_map", "reference_pct"), "of the undamaged"),
              paste("hold", g("sections with damage", "testing_tier_1_or_2"), "of the Tulare County sections with damage"),
              format(sum(ws$domestic_wells[ws$tier == "1"]), big.mark = ","), format(sum(ws$tier == "1"), big.mark = ",")),
          !has(as.character(screening_methodology(s, app$systems, app$meta, FALSE)), "extension_brief.pdf"))
# Owners: disinfect first, then test, on the landing page and nowhere the other way round. The flood sets the area first.
at <- function(x) regexpr(x, lp, fixed = TRUE)[[1]]
stopifnot(at("leave the pump off") > 0, at("clean and disinfect the well") > at("leave the pump off"), at("7 to 10 days after disinfection") > at("clean and disinfect the well"),
          has(h, "should be disinfected", "7 to 10 days later"), has(lp, "A well that floodwater reached needs attention right away", "with their own planning"), !grepl("If bacteria are found|smells|were sent", paste(h, lp)), has(lp, "use bottled water", "once the chlorine has flushed out"))
# An unlisted square may hold a small piece of a zone, so nothing says it lies outside the zones.
small <- read.csv("outputs/exposure_domestic_sections.csv", check.names = FALSE); small <- small[!small$section_id %in% ws$section_id, ]
stopifnot(sum(pmax(small[["share_inside_fema_0.2pct"]], small$share_inside_dwr_awareness_100yr) > 0) > 0, has(lp, "Less than 5% of the square"),
          !grepl("outside the (mapped )?(flood )?zones", paste(h, lp, paste(tier_what, tier_label, collapse = " ")), ignore.case = TRUE))
# Neutral wording: the app describes exposure and leaves decisions on testing and resources to the agencies.
seen <- paste(h, lp, section_card(s[1, ], 100), system_card(app$systems[1, ]), community_card(app$communities, s, "Allensworth", 100), paste(grep('"', readLines("app/app.R"), value = TRUE), collapse = " "))
for (bad in c("test first", "tested first", "start with", "where to start", "testing list", "priority list", "Priority:", "\"Priority\"", "What to do")) stopifnot(!grepl(bad, seen, ignore.case = !grepl("Priority", bad), fixed = grepl("Priority", bad)))
# No draft label, no first person, no em dash, nothing on what the ranking leaves out, nothing left of the radar tiers.
page <- paste(c(h, lp, readLines("app/app.R")), collapse = "\n")
for (bad in c("peer review", "for discussion", "never by", "does not use", "How this works", "confirm first", "water in both", "near water", "\u2014"))
  stopifnot(!grepl(bad, page, ignore.case = TRUE))
stopifnot(!grepl("\\b(we|our|us|my)\\b", gsub("<[^>]+>", " ", paste(h, lp)), ignore.case = TRUE))

# Colors cover every tier and bin.
stopifnot(all(c(s$tier_50m, s$tier_100m, s$tier_250m) %in% names(tier_palette())), all(app$systems$priority_bin %in% names(bin_palette())))
cat("App helper tests passed\n")

# The radar layers are background: drawn, named as such, and absent from every tier, rank and list.
stopifnot(all(c("observed_2023", "observed_2017") %in% names(app$layers)), !any(grepl("observed|water_seen|radar", c(names(s), names(app$systems), names(app$communities)))),
          sum(gregexpr("Background: radar water", page)[[1]] > 0) == 2)
cat("Radar background checks passed\n")

# Location: every square gives its middle as coordinates and a Google Maps link, on the card and in the list.
r <- s[s$section_id == "TulareM24S24E09", ]
stopifnot(!anyNA(s$latitude), all(s$latitude > 34.7 & s$latitude < 36.8), all(s$longitude > -120.4 & s$longitude < -117.5),
          has(section_card(r, 100), sprintf("%.5f, %.5f", r$latitude, r$longitude), sprintf("query=%.5f,%.5f", r$latitude, r$longitude)),
          identical(testing_list(s, 100)$latitude, s$latitude[match(ws$section_id, s$section_id)]), !grepl("germ", lp, ignore.case = TRUE))
cat("Location checks passed\n")
