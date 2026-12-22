"""Earth Engine part of 2.4, called by scripts/12_observed_floods.R: maximum Sentinel-1 flood extent for one event,
downloaded as GeoTIFF tiles on a fixed EPSG:3310 grid.

Band n_flood: 0 = observed and never flagged; k = flagged as flooded in k images; 255 = not assessed (never observed
with a baseline, steep ground, or permanent water).

Usage: python scripts/12_observed_floods_gee.py '<json arguments>' <output directory>
The Cloud project comes from `earthengine set_project`. The last line printed is a JSON summary.
A rerun with the same arguments resumes: tiles listed in <output directory>/done.txt are skipped. With different
arguments the directory is emptied first.
"""
import json
import os
import shutil
import sys
import time
import urllib.error
import urllib.request
from concurrent.futures import ThreadPoolExecutor

import ee

a = json.loads(sys.argv[1])
out_dir = sys.argv[2]
ee.Initialize()

# Resume only if the arguments that shape the result are unchanged (workers does not).
key = json.dumps({k: v for k, v in a.items() if k != "workers"}, sort_keys=True)
args_path, done_path = os.path.join(out_dir, "args.json"), os.path.join(out_dir, "done.txt")
if os.path.isdir(out_dir) and (not os.path.exists(args_path) or open(args_path).read() != key):
    shutil.rmtree(out_dir)
os.makedirs(out_dir, exist_ok=True)
open(args_path, "w").write(key)
done = set(open(done_path).read().splitlines()) if os.path.exists(done_path) else set()

crs = "EPSG:3310"
x0, y0, x1, y1 = a["bbox"]
s = a["scale_m"]
region = ee.Geometry.Rectangle([x0, y0, x1, y1], ee.Projection(crs), False)


def s1(dates):
    return (ee.ImageCollection("COPERNICUS/S1_GRD").filterBounds(region).filterDate(dates[0], dates[1])
            .filter(ee.Filter.eq("instrumentMode", "IW"))
            .filter(ee.Filter.listContains("transmitterReceiverPolarisation", "VV")))


def prep(img):
    # VV backscatter (dB); drop border noise and the swath edges; 50 m median against speckle.
    vv = img.select("VV")
    ang = img.select("angle")
    ok = vv.gt(-30).And(ang.gt(31)).And(ang.lt(45))
    out = vv.updateMask(ok).focalMedian(50, "circle", "meters")
    return ee.Image(out.copyProperties(img, ["relativeOrbitNumber_start", "system:time_start"]))


# Baseline: median of the dry-season images, once per relative orbit; flood-period images are compared with the
# baseline of their own orbit (orbits without a baseline are left out).
base = s1(a["baseline"]).map(prep)
orbits = base.aggregate_array("relativeOrbitNumber_start").distinct().getInfo()
flags = []
for orbit in orbits:
    same = ee.Filter.eq("relativeOrbitNumber_start", orbit)
    b = base.filter(same).median()
    ev = s1(a["flood"]).filter(same).map(prep)
    flags.append(ev.map(lambda img: ee.Image(img).lt(a["vv_max_db"]).And(ee.Image(img).subtract(b).lt(a["change_db"]))
                        .rename("n_flood")))
merged = flags[0]
for f in flags[1:]:
    merged = merged.merge(f)
n = merged.sum()
slope = ee.Terrain.slope(ee.Image("USGS/SRTMGL1_003"))
occurrence = ee.Image("JRC/GSW1_4/GlobalSurfaceWater").select("occurrence").unmask(0)
n = n.updateMask(slope.lte(a["max_slope_deg"])).updateMask(occurrence.lt(a["permanent_water_pct"]))

# Drop flooded patches smaller than min_pixels (8-connected) as speckle.
flood = n.gt(0)
size = flood.selfMask().connectedPixelCount(a["min_pixels"], True).unmask(0)
n = n.where(flood.And(size.lt(a["min_pixels"])), 0)
out = n.unmask(255).clamp(0, 255).toUint8().rename("n_flood")

# Download on a fixed grid: tiles of tile_px x tile_px, origin at the top-left corner of the bounding box, several at
# a time. Server errors (429, 5xx) and stalled downloads (10-minute timeout) are retried; any other error stops the run.
width, height, t = round((x1 - x0) / s), round((y1 - y0) / s), a["tile_px"]


def fetch(r0, c0, size):
    """Download the tile at pixel offset (r0, c0); if Earth Engine runs out of memory, split it into quarters."""
    w, h = min(size, width - c0), min(size, height - r0)
    path = os.path.join(out_dir, f"tile_{r0:05d}_{c0:05d}_{size}.tif")
    for attempt in range(4):
        url = out.getDownloadURL({"crs": crs, "crs_transform": [s, 0, x0 + c0 * s, 0, -s, y1 - r0 * s],
                                  "dimensions": f"{w}x{h}", "format": "GEO_TIFF"})
        try:
            with urllib.request.urlopen(url, timeout=600) as resp, open(path, "wb") as fh:
                shutil.copyfileobj(resp, fh)
            return [path]
        except urllib.error.HTTPError as e:  # Earth Engine puts the reason in the response body
            msg = f"tile at row {r0}, col {c0}, size {size}: HTTP {e.code}: {e.read().decode()[:300]}"
            if "memory limit" in msg and size > 250:
                half = size // 2
                return [p for dr in (0, half) for dc in (0, half) if r0 + dr < height and c0 + dc < width
                        for p in fetch(r0 + dr, c0 + dc, half)]
            if e.code not in (429, 500, 502, 503, 504) or attempt == 3:
                raise RuntimeError(msg)
            time.sleep(30 * (attempt + 1))
        except (TimeoutError, urllib.error.URLError) as e:
            if attempt == 3:
                raise RuntimeError(f"tile at row {r0}, col {c0}, size {size}: {e}")
            time.sleep(30 * (attempt + 1))


grid = [(r0, c0) for r0 in range(0, height, t) for c0 in range(0, width, t) if f"{r0} {c0}" not in done]
with ThreadPoolExecutor(max_workers=a["workers"]) as pool:
    for (r0, c0), paths in zip(grid, pool.map(lambda rc: fetch(rc[0], rc[1], t), grid)):
        with open(done_path, "a") as fh:
            fh.write(f"{r0} {c0}\n")
        print("\n".join(paths), flush=True)

print(json.dumps({"flood_images": s1(a["flood"]).filter(ee.Filter.inList("relativeOrbitNumber_start", orbits)).size().getInfo(),
                  "baseline_images": base.size().getInfo(), "orbits": sorted(orbits)}))
