"""DSWE time series per area -- standalone Python (earthengine-api) version.

Same algorithm as dswe_gee_code_editor.js / extract_dswe_timeseries() in
dswe_functions.R, including Landsat 4/5/7 so the record can start in 1984.

Setup (once):
    python3 -m venv .venv && source .venv/bin/activate
    pip install earthengine-api
    earthengine authenticate          # opens a browser; no rgee/reticulate involved
Run:
    python data-raw/dswe/dswe_gee.py --project ee-maddeewiggins \
        --start 1984-01-01 --end 2026-01-01
Exports are CSVs written to the Google Drive folder `klamath_dswe`
(start them via the script; monitor at https://code.earthengine.google.com/tasks).
"""
import argparse
import ee

AREAS = {  # [west, south, east, north]
    "upper_klamath_lake": [-122.107301, 42.214015, -121.787324, 42.602368],
    "clear_lake": [-121.289207, 41.781010, -121.015256, 41.995292],
    "tule_lake": [-121.598288, 41.800411, -121.347044, 41.995232],
    "bear_valley": [-121.979966, 42.034977, -121.889353, 42.096687],
    "lower_klamath_sheepy": [-121.851156, 41.883384, -121.591674, 42.033576],
    "klamath_marsh": [-121.806202, 42.827148, -121.517889, 43.072530],
}

SR_OLD = ["SR_B1", "SR_B2", "SR_B3", "SR_B4", "SR_B5", "SR_B7", "QA_PIXEL"]  # L4/5/7
SR_NEW = ["SR_B2", "SR_B3", "SR_B4", "SR_B5", "SR_B6", "SR_B7", "QA_PIXEL"]  # L8/9
NAMES = ["blue", "green", "red", "nir", "swir1", "swir2", "QA_PIXEL"]


def load(coll_id, bands, aoi, start, end, cloud_max):
    return (
        ee.ImageCollection(coll_id)
        .filterBounds(aoi)
        .filterDate(start, end)
        .filter(ee.Filter.lt("CLOUD_COVER", cloud_max))
        .select(bands, NAMES)
    )


def calculate_dswe(image):
    optical = (
        image.select(["blue", "green", "red", "nir", "swir1", "swir2"])
        .multiply(0.0000275)
        .add(-0.2)
    )
    blue, green, nir = optical.select("blue"), optical.select("green"), optical.select("nir")
    swir1, swir2 = optical.select("swir1"), optical.select("swir2")

    mndwi = green.subtract(swir1).divide(green.add(swir1))
    mbsrv = green.add(swir1)
    mbsrn = nir.add(swir1)
    awesh = (
        blue.add(green.multiply(2.5))
        .subtract(nir.multiply(1.5))
        .subtract(swir1.multiply(0.25))
        .subtract(swir2.multiply(0.25))
    )

    test1 = mndwi.gt(0.124)
    test2 = mbsrv.gt(mbsrn)
    test3 = awesh.gt(0)
    test5 = mndwi.gt(-0.5).And(swir1.lt(0.3)).And(swir2.lt(0.1)).And(nir.lt(0.25))

    dswe = (
        ee.Image(0)
        .where(test1, 1)
        .where(test1.And(test2).And(test3), 1)
        .where(test5, 2)
        .where(test1.And(test2.Not()).And(test3), 3)
        .rename("dswe")
    )
    clear = image.select("QA_PIXEL").bitwiseAnd(31).eq(0)
    return dswe.updateMask(clear).copyProperties(image, image.propertyNames())


def time_series(bbox, start, end, cloud_max, scale):
    aoi = ee.Geometry.Rectangle(bbox)
    landsat = (
        load("LANDSAT/LT04/C02/T1_L2", SR_OLD, aoi, start, end, cloud_max)
        .merge(load("LANDSAT/LT05/C02/T1_L2", SR_OLD, aoi, start, end, cloud_max))
        .merge(load("LANDSAT/LE07/C02/T1_L2", SR_OLD, aoi, start, end, cloud_max))
        .merge(load("LANDSAT/LC08/C02/T1_L2", SR_NEW, aoi, start, end, cloud_max))
        .merge(load("LANDSAT/LC09/C02/T1_L2", SR_NEW, aoi, start, end, cloud_max))
    )
    reducer = ee.Reducer.mean().combine(reducer2=ee.Reducer.sum(), sharedInputs=True)

    def per_image(img):
        dswe = img.select("dswe")
        stacked = ee.Image.cat([
            dswe.gte(1).And(dswe.lte(3)).rename("water"),
            dswe.eq(1).rename("class1"),
            dswe.eq(2).rename("class2"),
            dswe.eq(3).rename("class3"),
            ee.Image.constant(1).updateMask(dswe.mask()).rename("valid"),
        ])
        s = stacked.reduceRegion(
            reducer=reducer, geometry=aoi, scale=scale, maxPixels=1e9, tileScale=4
        )
        return ee.Feature(None, {
            "date": ee.Date(img.get("system:time_start")).format("YYYY-MM-dd"),
            "sensor": img.get("SPACECRAFT_ID"),
            "total_pixels": s.get("valid_sum"),
            "water_percent": s.get("water_mean"),
            "class1_percent": s.get("class1_mean"),
            "class2_percent": s.get("class2_mean"),
            "class3_percent": s.get("class3_mean"),
        })

    return landsat.map(calculate_dswe).map(per_image).filter(ee.Filter.notNull(["water_percent"]))


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--project", required=True, help="Earth Engine / Cloud project id")
    ap.add_argument("--start", default="1984-01-01")
    ap.add_argument("--end", default="2026-01-01", help="exclusive")
    ap.add_argument("--cloud", type=float, default=20)
    ap.add_argument("--scale", type=float, default=30)
    ap.add_argument("--folder", default="klamath_dswe")
    args = ap.parse_args()

    ee.Initialize(project=args.project)
    for name, bbox in AREAS.items():
        fc = time_series(bbox, args.start, args.end, args.cloud, args.scale)
        task = ee.batch.Export.table.toDrive(
            collection=fc,
            description=f"dswe_{name}_timeseries",
            folder=args.folder,
            fileNamePrefix=f"{name}_timeseries",
            fileFormat="CSV",
            selectors=["date", "sensor", "total_pixels", "water_percent",
                       "class1_percent", "class2_percent", "class3_percent"],
        )
        task.start()
        print("started", name, task.id)
