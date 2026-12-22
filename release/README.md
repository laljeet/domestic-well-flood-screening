# Drinking water flood exposure, Kern, Kings and Tulare counties: data release

One GeoPackage, `drinking_water_flood_exposure.gpkg` (EPSG:3310, California Albers), and a data dictionary,
`data_dictionary.csv`, that describes every field. Both are built by `scripts/22_data_release.R`; the GeoPackage is
not kept in git (about 80 MB) and is rebuilt by that script.

## Layers

| Layer | Rows | What it holds |
|---|---|---|
| assets | 4,916 | Every drinking water asset: service areas (polygons), public wells in use and state small systems (points), domestic-well sections (polygons) |
| hazard_set | 5 | FEMA 1% and 0.2% floodplains, DWR awareness 100-year floodplains, water observed by Sentinel-1 in 2023 and 2017 |
| priority_systems | 784 | Screening index per water system (PWSID), with components, rank, bin and rank interval over weight sets |
| priority_sections | 2,909 | Screening index per domestic-well section |
| exposure_points | 1,533 | Distance from each public well and small system to each hazard layer, and exposed flags (within 100 m) |
| exposure_service_areas | 474 | Share of each service area inside each layer; wells in use and exposed wells |
| exposure_domestic_sections | 2,909 | Monte Carlo exposure of domestic wells per section and layer (mean, 5th and 95th percentile) |
| exposure_domestic_county | 40 | County totals of exposed domestic wells, two seeds |
| agreement | 4,916 | Which sources flag each asset (FEMA, DWR awareness, observed 2023, observed 2017) and how many |
| stream_links | 3,100 | Linked stream and warning-time class of each flagged asset |
| hindcast_scores | 40 | Each planning map scored against observed water at the asset level (POD, FAR, CSI) |

Tables without geometry join to `assets` on `asset_id`, to `priority_systems` on `pwsid`, or to `priority_sections` on
`section_id`. Layers with mixed points and polygons (`assets`, `priority_systems`) open in QGIS as one sub-layer per
geometry type.

## Sources

Every download is logged with its URL, access date, record count and checksum in `data-raw/provenance.csv`. Main
sources: State Water Resources Control Board (service area boundaries, GAMA well locations, 2026 Needs Assessment
state small systems and domestic well counts), U.S. EPA SDWIS (water systems, well facilities, violations), DWR well
completion reports, FEMA National Flood Hazard Layer, DWR Best Available Maps (California State Geoportal), USGS
NHDPlus High Resolution, Copernicus Sentinel-1 (processed in Google Earth Engine with JRC Global Surface Water and
SRTM), and Census county boundaries. Check each source's terms before a public deposit. Products derived from the
Sentinel-1 data must carry: "Contains modified Copernicus Sentinel data (2016, 2017, 2022, 2023)."

## Methods and limits

See `report/flood_exposure_report.html` (rebuilt from `outputs/` with `quarto render report/flood_exposure_report.qmd`)
and the assumptions recorded in `config.yml`. Domestic wells are known only to the section; state small systems are
geocoded addresses; observed water includes any extra water, and likely wet snow in the mountains reads as water.
