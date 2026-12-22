# Snow days per pixel in each event's flood window from MODIS Terra daily snow cover (MOD10A1), for the snow check of
# scripts/17_observed_checks.R. A day counts as snow where NDSI_Snow_Cover is between min_ndsi and 100 (values above
# 100 are cloud, night, water and fill codes). Writes one GeoTIFF per event, EPSG:3310: band 1 snow-day counts,
# band 2 SRTM elevation (m) on the same grid.
# Usage: python -I 17_observed_checks_gee.py args.json. Uses the Earth Engine project set with `earthengine set_project`.
import json, sys, urllib.request
import ee

ee.Initialize()
args = json.load(open(sys.argv[1]))
region = ee.Geometry.Rectangle(args["bbox"])
for ev in args["events"]:
    col = ee.ImageCollection(args["collection"]).filterDate(ev["start"], ev["end"]).select("NDSI_Snow_Cover")
    snow = col.map(lambda im: im.gte(args["min_ndsi"]).And(im.lte(100)).unmask(0))
    days = snow.sum().toInt16().rename("snow_days")
    elev = ee.Image("USGS/SRTMGL1_003").toInt16().rename("elevation")
    n = col.size().getInfo()
    url = days.addBands(elev).getDownloadURL({"region": region, "scale": args["scale_m"], "crs": "EPSG:3310", "format": "GEO_TIFF"})
    urllib.request.urlretrieve(url, ev["out"])
    print(f"{ev['name']}: {n} MODIS days, {ev['start']} to {ev['end']}")
