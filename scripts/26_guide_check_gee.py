"""Earth Engine part of scripts/26_guide_check.R: the 2.4 flood mapping (scripts/12_observed_floods_gee.py, same steps
and thresholds) for one winter, summarized per domestic-well section instead of downloaded as tiles.

Columns: seen = share of the section the radar could assess (slope, permanent water and coverage masks); near = share of
the section within near_m of extra water, the rule of 3.4.

Usage: python scripts/26_guide_check_gee.py '<json arguments>' <sections.geojson, lon/lat> <output.csv>
The Cloud project comes from `earthengine set_project`. The last line printed is a JSON summary.
"""
import csv
import json
import sys
import time
from concurrent.futures import ThreadPoolExecutor

import ee

a = json.loads(sys.argv[1])
feats = json.load(open(sys.argv[2]))["features"]
ee.Initialize()
region = ee.Geometry.Rectangle(a["bbox_lonlat"])


def s1(dates):
    return (ee.ImageCollection("COPERNICUS/S1_GRD").filterBounds(region).filterDate(dates[0], dates[1])
            .filter(ee.Filter.eq("instrumentMode", "IW"))
            .filter(ee.Filter.listContains("transmitterReceiverPolarisation", "VV")))


def prep(img):
    vv, ang = img.select("VV"), img.select("angle")
    ok = vv.gt(-30).And(ang.gt(31)).And(ang.lt(45))
    out = vv.updateMask(ok).focalMedian(50, "circle", "meters")
    return ee.Image(out.copyProperties(img, ["relativeOrbitNumber_start", "system:time_start"]))


base = s1(a["baseline"]).map(prep)
flags = None
for orbit in base.aggregate_array("relativeOrbitNumber_start").distinct().getInfo():
    same = ee.Filter.eq("relativeOrbitNumber_start", orbit)
    b = base.filter(same).median()
    f = s1(a["flood"]).filter(same).map(prep).map(
        lambda img: ee.Image(img).lt(a["vv_max_db"]).And(ee.Image(img).subtract(b).lt(a["change_db"])).rename("n"))
    flags = f if flags is None else flags.merge(f)
n = (flags.sum().updateMask(ee.Terrain.slope(ee.Image("USGS/SRTMGL1_003")).lte(a["max_slope_deg"]))
     .updateMask(ee.Image("JRC/GSW1_4/GlobalSurfaceWater").select("occurrence").unmask(0).lt(a["permanent_water_pct"])))
flood = n.gt(0)
wet = flood.And(flood.selfMask().connectedPixelCount(a["min_pixels"], True).unmask(0).gte(a["min_pixels"])).unmask(0)
near = wet.focalMax(a["near_m"], "circle", "meters").unmask(0)
img = n.mask().unmask(0).rename("seen").addBands(near.rename("near")).toFloat()


def one(chunk):
    fc = ee.FeatureCollection([ee.Feature(ee.Geometry(f["geometry"]), {"id": f["properties"]["section_id"]}) for f in chunk])
    for attempt in range(5):
        try:
            return (img.reduceRegions(fc, ee.Reducer.mean(), a["scale_m"], "EPSG:3310", tileScale=4)
                    .reduceColumns(ee.Reducer.toList(3), ["id", "seen", "near"]).get("list").getInfo())
        except ee.EEException:
            if attempt == 4:
                raise
            time.sleep(10 * (attempt + 1))


chunks = [feats[i:i + 40] for i in range(0, len(feats), 40)]
with ThreadPoolExecutor(a["workers"]) as pool:
    rows = [r for part in pool.map(one, chunks) for r in part]
assert len(rows) == len(feats), f"{len(rows)} rows for {len(feats)} sections"
with open(sys.argv[3], "w", newline="") as fh:
    csv.writer(fh, lineterminator="\n").writerows([["section_id", "seen", "near"]] + [[r[0], round(r[1], 4), round(r[2], 4)] for r in rows])
print(json.dumps({"flood_images": s1(a["flood"]).size().getInfo(), "sections": len(rows)}))
