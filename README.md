# Flood Exposure of Domestic Wells in the Southern San Joaquin Valley

A flood screening of domestic wells and drinking water systems in Kern, Kings and Tulare counties, California, by
Laljeet Sangha, University of California Agriculture and Natural Resources (UC ANR).

Nearly one in four of the 14,007 domestic wells in the three counties, about 3,200, is likely in or within 100 m of a
high-risk flood zone (1% annual chance, FEMA or DWR). The screening list has 1,497 square-mile sections in or near
those zones (tier 1), ordered by the share of their wells near the zone, never by how many wells they have. It is meant to
help counties, community groups and well owners with their own planning. File names keep the earlier words "testing" and
"priority".

## Start here

- **Brief, three pages:** [report/extension_brief.pdf](report/extension_brief.pdf)
- **Screening list:** [outputs/well_testing_sections.csv](outputs/well_testing_sections.csv), one row per section;
  [outputs/well_testing_summary.csv](outputs/well_testing_summary.csv), counts by county
- **App:** <https://lsanghaucanr.shinyapps.io/domestic-well-flood-screening/>, with a map, the list with filters and downloads, and the method
- **Technical report:** `report/flood_exposure_report.html` (download it and open it in a browser)

The app, its tests, the brief and the report run from a fresh clone. Rebuilding every table from the sources takes the
numbered scripts in order, downloads of several hundred MB and, for the radar water layers, a Google Earth Engine
account. Several sources are live, so a rebuild picks up their later edits; `data-raw/provenance.csv` records the
versions used here.

## Layout

| Folder | Contents |
|---|---|
| `data-raw/` | Downloads as received, never edited. `provenance.csv` has one row per file: dataset, source URL, access date, file name, MD5 checksum, record count. Large archives (`*.zip`) stay out of git; rerun the script named below to fetch them again. |
| `data/` | Cleaned spatial layers in GeoPackages, all in California Albers (EPSG:3310). |
| `R/` | Functions sourced by the scripts: `read_sites.R` (gauge table from config), `spatial.R` (`read_layer()`, `write_layer()`, `log_provenance()`). |
| `scripts/` | Numbered scripts, run in order. |
| `outputs/` | Tables, plots and maps. |
| `report/` | Quarto notes. |

`config.yml` holds the gauge table, thresholds, CRS, study area counties, boundary file and buffer distance.

## Setup

R 4.4 with renv. The renv package library lives outside the project folder: `.Rprofile` sets `RENV_PATHS_LIBRARY_ROOT`
to `~/.local/share/renv/project-libraries` before activating renv, so only code, config and data sync.
It is set there rather than in a project `.Renviron`, which would hide the keys in `~/.Renviron`.
Open `Flood.Rproj` in RStudio: it sets the working directory to the project root, which every script assumes,
and activates renv through `.Rprofile`.

```r
renv::restore()
```

## Run

From the project root, in order:

| Script | Chunk | What it does |
|---|---|---|
| `scripts/00_check_setup.R` | P1.1 | Checks the config and the provenance header. |
| `scripts/01_record_check.R` | P1.2 | Usable water years per gauge (outputs/record_check_*.csv). |
| `scripts/02_flow_records.R` | P1.3 | Saves USGS daily and peak flow to data-raw/, plots each record (outputs/flow_records/). |
| `scripts/03_flood_indicators.R` | P1.4 | Per-year flood indicators and site summaries (outputs/flood_indicators_*.csv). |
| `scripts/04_study_area.R` | P0.2 | County boundaries via tigris, dissolved and buffered study area (data/study_area.gpkg), map (outputs/maps/study_area.png). |
| `scripts/05_service_areas.R` | 1.1 | SWRCB DDW service area boundaries for the three counties (data/assets.gpkg, layer service_areas), coverage check against EPA SDWIS (outputs/service_areas_no_boundary.csv), map (outputs/maps/service_areas.png). Downloads a live layer, so a rerun picks up DDW's latest edits. |
| `scripts/06_public_wells.R` | 1.2 | GAMA public water system wells in the three counties with SDWIS well status, system match, coordinate precision and distance to the service area (data/assets.gpkg, layer public_wells); per-system counts and unmatched wells (outputs/public_wells_*.csv), map (outputs/maps/public_wells.png). Needs 1.1. |
| `scripts/07_state_small_systems.R` | 1.3 | State small water systems (5 to 14 connections) from the Water Board's 2026 Needs Assessment, inside the three counties, with geocode quality, links to their GAMA wells (1.2) and distance to the nearest community service area (1.1) (data/assets.gpkg, layer state_small_systems), map (outputs/maps/state_small_systems.png). Points are geocoded system addresses, not wells. Needs 1.1 and 1.2. |
| `scripts/08_domestic_wells.R` | 1.4 | PLSS sections in the three counties with at least one domestic well, with the 2026 Needs Assessment well count and completion years from DWR well completion reports for new domestic wells (data/assets.gpkg, layer domestic_sections), map (outputs/maps/domestic_wells.png). Domestic wells are known only to the section. The completion reports are updated daily, so the access date in provenance.csv fixes the version. |
| `scripts/09_asset_table.R` | 1.5 | The four asset layers in one layer, one row per asset with a unique asset_id (SA_, PW_, SS_ or DS_ and the source ID), type, PWSID, county, population or domestic well count (data/assets.gpkg, layer assets); assets by type and county (outputs/asset_summary.csv). Public supply wells enter if their system is an active public system and EPA does not list the well as inactive. Needs 1.1 to 1.4. |
| `scripts/10_fema_zones.R` | 2.1 | FEMA NFHL flood hazard zones for the buffered study area, classed 1% annual chance (A, AE, AH, AO), 0.2% annual chance (shaded X), minimal (unshaded X) and undetermined (D) (data/hazards.gpkg, layer fema_nfhl); area by class for each county and the buffer, including ground with no NFHL polygon (outputs/fema_area_by_class.csv); map (outputs/maps/fema_zones.png). The raw download (data-raw/fema_nfhl_flood_zones.zip, 68 MB) and data/hazards.gpkg (61 MB, growing with each Phase 2 layer) are not in git; rerun the scripts to rebuild them. |
| `scripts/11_dwr_bam.R` | 2.2 | DWR Best Available Maps (State Geoportal composite) for the buffered study area, with return period (100, 200, 500, undetermined) and source (FEMA effective or preliminary, DWR awareness, USACE) on each polygon (data/hazards.gpkg, layer dwr_bam); area by return period and source, and the 100-year area outside FEMA's 1% zone from 2.1 (outputs/bam_area_by_return_period.csv); map (outputs/maps/dwr_bam.png). Needs 2.1. The raw download (data-raw/dwr_bam_floodplains.zip, 29 MB) is not in git. |
| `scripts/12_observed_floods.R` (with `scripts/12_observed_floods_gee.py`) | 2.4 | Maximum surface-water extent of the 2017 and 2023 floods from Sentinel-1 radar in Google Earth Engine: change detection against a dry-season baseline, permanent water, steep ground and specks removed; any extra water counts, whatever its cause (data/hazards.gpkg, layer observed_floods); flooded, dry and unassessed area per county (outputs/observed_flood_area.csv); map (outputs/maps/observed_floods.png). Needs a conda env with earthengine-api (config: hazards$observed$python) and an Earth Engine Cloud project set with `earthengine set_project`. Tiles go to data-raw/sentinel1_tiles/ (a rerun with the same settings resumes) and zipped copies to data-raw/; none are in git. 2.3 (CatFIM) was skipped. |
| `scripts/13_hazard_set.R` | 2.5 | The hazard layers in one schema, one dissolved row per layer with layer_id, layer_type (planning map or observed event), source and event_or_return_period: FEMA 1% and 0.2% floodplains (the 0.2% layer includes the 1% zone), DWR awareness 100-year floodplains, observed 2023 and 2017 (data/hazards.gpkg, layer hazard_set); pairwise overlap within the three counties (outputs/hazard_overlap.csv); map panel (outputs/maps/hazard_set_panel.png). Needs 2.1, 2.2 and 2.4. |
| `scripts/14_exposure_points.R` | 3.1 | Distance from every public supply well in use and state small system to each hazard layer (0 inside), with an exposed flag within exposure$near_m (100 m) and each point's location quality (outputs/exposure_points.csv). Needs 1.5 and 2.5. |
| `scripts/15_exposure_service_areas.R` | 3.2 | Share of each service area inside each hazard layer, and wells in use and exposed wells per system (outputs/exposure_service_areas.csv); every system with at least one exposed well, with or without a service area (outputs/systems_with_exposed_wells.csv). Needs 1.1, 2.5 and 3.1. |
| `scripts/16_exposure_domestic.R` | 3.3 | Domestic wells exposed (within 100 m) to each hazard layer, by Monte Carlo placement of each section's wells (binomial draws, 1,000 per section and layer, two seeds): shares, mean and 5th to 95th percentile per section (outputs/exposure_domestic_sections.csv) and county totals for both seeds (outputs/exposure_domestic_county.csv). Needs 1.4 and 2.5. |
| `scripts/17_agreement.R` | 3.4 | For every asset, which hazard sources flag it (FEMA, DWR awareness, observed 2023, observed 2017, each counted once; FEMA zone kept as fema_level), planning and observed counts, total agreement and the source list (outputs/agreement.csv); map of agreement classes (outputs/maps/agreement.png). Flag rules: config.yml, exposure. Needs 3.1 to 3.3. |
| `scripts/17_observed_checks.R` | 3.4 check | Checks on the observed water: MODIS snow (2+ days above 600 m, via scripts/17_observed_checks_gee.py in Earth Engine), NHD dry lakebeds (playas) and the flood-control reservoir pools. Recomputes each observed flag under the 3.4 rules with those areas removed; flags that rest only on them are marked confirm first (the 3.4 flags are unchanged). Writes outputs/observed_checks.csv, layer observed_check_masks in data/hazards.gpkg and outputs/maps/observed_checks.png. Needs 3.4. |
| `scripts/18_stream_links.R` | 4.5 | Each flagged asset linked to the nearest named NHDPlus HR natural stream within 3 km, with the Project 1 warning-time class from that reach (flashy uncontrolled, intermediate, moderate uncontrolled, dam-regulated below Isabella, Success, Terminus or Pine Flat, or unlinked); links near canals or managed valley channels marked approximate (outputs/stream_links.csv); map (outputs/maps/stream_links.png). The raw download (data-raw/nhdplus_hr_named_flowlines.zip) is not in git. Needs 3.4. |
| `scripts/19_priority_index.R` | 5.1-5.3 | Priority index per water system (PWSID) and per domestic-well section, ranked separately: exposure (1 in or near a 1% annual chance flood zone, 0.5 in FEMA's 0.2% zone only; radar water is not used), warning time, and a third component independent of how many people or wells a unit has (systems: supply exposed, the share of sources in or near a flood zone; sections: well age), each on 0 to 1, equal weights (config.yml, priority); DWR disadvantaged-community status (2023 block groups, downloaded here with the place table) shown, not weighted; tied units share a bin; rank, bin (High, Medium, Low, Not exposed) and rank intervals over 1,000 Dirichlet weight sets (outputs/priority_systems.csv, outputs/priority_sections.csv, data/priority.gpkg); component distributions (outputs/maps/priority_components.png); map (outputs/maps/priority_index.png); check against communities that flooded in 2023 (printed). Needs 3.4 and 4.5. |
| `scripts/20_hindcast.R` | 7.1 | Observed water (2023, and 2017) as truth: hits, misses, false alarms, POD, FAR and CSI for each planning map at the asset level, by asset type (outputs/hindcast_scores.csv); assets with 2023 water missed by every planning map (outputs/hindcast_missed_2023.csv, outputs/maps/hindcast_missed_2023.png). Needs 3.4. |
| `scripts/21_wq_feasibility.R` | 7.3 | EPA SDWIS violations for the three counties: health-based microbial violations by year and, for 2017 and 2023, against systems flagged by observed water (outputs/wq_microbial_by_year.csv, outputs/wq_systems_2023.csv); the feasibility note is report/wq_feasibility_note.md. Needs Phase 5. |
| `scripts/22_data_release.R` | 8.2 | Data release: assets, hazard set, exposure, agreement, stream links, priority and hindcast layers in release/drinking_water_flood_exposure.gpkg (not in git, about 80 MB) with release/data_dictionary.csv covering every field; see release/README.md. Needs everything above. |
| `scripts/23_well_testing_list.R` | Screening list | Domestic well sections by flood zone exposure: tier 1 in or within 100 m of a 1% annual chance zone (FEMA 1% or DWR awareness), tier 2 FEMA's 0.2% zone only, then sections outside both where inspectors found flood damage in 2023. Sections are ordered within a tier by the share of wells near the zone, and communities by the share of all the wells nearest them, never by well counts; each section named by the nearest Census place, with DWR disadvantaged-community status and the 2023 inspection result shown, not weighted. Downloads the CAL FIRE inspections. Writes outputs/well_testing_sections.csv, outputs/well_testing_areas.csv, outputs/well_testing_summary.csv (expected wells inside and near the zones by county) and outputs/maps/well_testing.png. Needs 1.4, 2.5, 3.3 and Phase 5. |
| `scripts/24_testing_distance_sensitivity.R` | Screening list check | Sensitivity of the screening list to the distance rule: rebuilds the tiers with the flood zones taken within each of testing$sensitivity_m (50 and 250 m) instead of 100 m, after checking that the same code reproduces the list at 100 m. Writes outputs/well_testing_sensitivity.csv. Needs the screening list. |
| `report/flood_exposure_report.qmd` | 8.1 | The report: methods, figures and tables read from outputs/ and config.yml only; render with `quarto render report/flood_exposure_report.qmd` (report/flood_exposure_report.html). |
| `report/extension_brief.qmd` | Brief | Extension brief on domestic wells in and near flood zones, read from outputs/ and config.yml; render with `quarto render report/extension_brief.qmd` (report/extension_brief.pdf, Typst). |
| `scripts/25_app_data.R` | App | Data for the results app: tiers and shares at 50, 100 and 250 m, water systems and simplified map layers in one file (app/data/app_data.rds, 2 MB), all read from outputs/, data/ and data-raw/, plus a copy of the brief for its download link. Checked by `Rscript tests/test_app_helpers.R`. |
| `scripts/26_guide_check.R` | Guide check | The checks that took radar water out of the screening list. Scores the 2017 water, the flood maps and the earlier radar-based tiers against 2023 and against winters not used to build the tiers (2016, 2018, 2019; Earth Engine helper scripts/26_guide_check_gee.py), and compares 2023 with each section's ordinary winters (outputs/guide_check.csv, outputs/tier_check.csv, outputs/flood_vs_usual.csv, with a placebo in outputs/flood_vs_usual_placebo.csv). Finding: the check winters look as wet as 2023, so "extra water" is mostly routine, and counting only water above the ordinary winters does not single out 2023 either. |
| `scripts/27_ground_check.R` | Ground check | Scores the flood maps, the radar water and the screening list against CAL FIRE's inspections of 2,162 structures after the 2023 Tulare County flood (outputs/ground_check.csv, outputs/maps/ground_check.png). Used as a modest check on the list (the flood zones reach 82% of structures with major damage or worse, against 56% of undamaged ones inspected; recorded damage shows no consistent decline down tier 1, outputs/ground_check_order.csv) and as the reason the radar water set no tier: this method saw water within 100 m of 4% of flood-damaged structures. |
| `app/app.R` | App | The results app (Shiny): a Start here page that explains the tiers and flood zones in plain words, map shaded by the share of each section in or near its flood zone, with tier switches and click cards (coordinates and a Google Maps link), screening list, water systems and method. The 2017 and 2023 radar water are optional background layers and play no part in the tiers or ranks. Display helpers in app/R/helpers.R. |
| `scripts/fim_snapshot.R` | 6.1 | Archived NWS inundation forecasts for the study area (data-raw/fim_archive/). Dropped Dec 16, 2026; kept as the record of the saved snapshots. |

```bash
Rscript scripts/04_study_area.R
Rscript scripts/05_service_areas.R
Rscript scripts/06_public_wells.R
Rscript scripts/07_state_small_systems.R
Rscript scripts/08_domestic_wells.R
Rscript scripts/09_asset_table.R
Rscript scripts/10_fema_zones.R
Rscript scripts/11_dwr_bam.R
Rscript scripts/12_observed_floods.R
Rscript scripts/13_hazard_set.R
Rscript scripts/14_exposure_points.R
Rscript scripts/15_exposure_service_areas.R
Rscript scripts/16_exposure_domestic.R
Rscript scripts/17_agreement.R
Rscript scripts/17_observed_checks.R
Rscript scripts/18_stream_links.R
Rscript scripts/19_priority_index.R
Rscript scripts/20_hindcast.R
Rscript scripts/21_wq_feasibility.R
Rscript scripts/22_data_release.R
Rscript scripts/23_well_testing_list.R
Rscript scripts/24_testing_distance_sensitivity.R
Rscript scripts/26_guide_check.R
Rscript scripts/27_ground_check.R
quarto render report/flood_exposure_report.qmd
Rscript scripts/25_app_data.R
quarto render report/extension_brief.qmd
Rscript scripts/25_app_data.R   # again, to copy the new brief into the app
Rscript tests/test_app_helpers.R
```

The Project 1 closing note renders from the committed outputs:

```bash
quarto render report/project1_note.qmd
```

## Results app

The app is live at <https://lsanghaucanr.shinyapps.io/domestic-well-flood-screening/>. To run it on your own computer, from the project root:

```bash
Rscript -e 'shiny::runApp("app", launch.browser = TRUE)'
```

To publish it on shinyapps.io, connect the account once in R (the name, token and secret are under Account > Tokens on
shinyapps.io; do not save them in the project), then deploy. Deploying makes the app public. Rerun
`scripts/25_app_data.R` and deploy again after any change to the results.

```r
# rsconnect goes in its own library: installing it here would update packages that renv.lock pins.
lib <- path.expand("~/.local/share/R-publish"); dir.create(lib, recursive = TRUE, showWarnings = FALSE)
install.packages("rsconnect", lib = lib); .libPaths(c(lib, .libPaths()))
rsconnect::setAccountInfo(name = "...", token = "...", secret = "...")
rsconnect::deployApp("app", appName = "domestic-well-flood-screening")
```

## License and citation

The code is under the [MIT License](LICENSE). The data keep the terms of the agencies that publish them; sources, URLs
and access dates are in `data-raw/provenance.csv`. The radar layers contain modified Copernicus Sentinel data (2016,
2017, 2022, 2023).

Cite as: Sangha, L. (2026). *Flood Exposure of Domestic Wells in the Southern San Joaquin Valley: a screening
of Kern, Kings and Tulare counties.* University of California Agriculture and Natural Resources. https://github.com/laljeet/domestic-well-flood-screening

## FIM forecast archive

Dropped Dec 16, 2026, when the project became a static analysis. NWS keeps no archive of past inundation forecasts,
so `scripts/fim_snapshot.R` saved them as they were issued; the archive holds snapshots from Oct 15 and Dec 16, 2026 only.
Provenance: NWS HydroVIS ArcGIS services (experimental), endpoints, layer ids and issue time field in `config.yml` (`fim`).
Files: `data-raw/fim_archive/<layer>/<layer>_<YYYYmmddTHHMMZ>.gpkg.zip`, one zipped GeoPackage per forecast issue
time (UTC, from the service), holding every polygon that intersects the study area bounding box, as served in
EPSG:3857; a forecast with no polygons there is saved as an empty layer. The RFC layer is republished under the same
issue time, so its files add the publication time (`_upd<YYYYmmddTHHMMSSZ>`) and keep every publication. The two NWM
layers save a new issue time only when its polygons or flows differ from the layer's last forecast; an unchanged one
is logged as `unchanged` and points to the earlier file. Read a file in place with
`sf::st_read("/vsizip/<path>.gpkg.zip/<name>.gpkg")`. Record: `data-raw/fim_archive/log.csv`, one row per layer per
run (run time, issue time, update time, feature count, status, file holding the forecast, content fingerprint,
error), in place of `provenance.csv` rows. Update time is NA for the first runs on Oct 15, 2026, before it was
logged, and the fingerprint is NA for all Oct 15 runs; their files were zipped on Dec 16, 2026, contents unchanged.
The archive stays out of git and cannot be rebuilt from the source, so back it up.
