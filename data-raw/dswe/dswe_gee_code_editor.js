// DSWE time series per area -- Google Earth Engine Code Editor version
// Paste into https://code.earthengine.google.com/ and click Run, then start
// each export from the Tasks tab. No rgee / Python / authentication setup needed.
//
// Port of extract_dswe_timeseries() in data-raw/dswe/dswe_functions.R:
//   same DSWE tests, same QA_PIXEL cloud mask, same per-image reduceRegion
//   (scale 30 m), same output columns. Differences (intentional, so you can
//   change the time range): Landsat 4/5/7 are added so the record can start
//   in 1984 (the R version only used Landsat 8/9, i.e. ~2013 onward).

// ---------------------------------------------------------------- PARAMETERS
var START_DATE = '1984-01-01';
var END_DATE   = '2026-01-01';   // end is exclusive
var CLOUD_COVER_MAX = 20;        // scene-level CLOUD_COVER filter (%)
var SCALE = 30;                  // m; use 60 for very large boxes
var EXPORT_FOLDER = 'klamath_dswe';  // Google Drive folder

// [west, south, east, north] -- edit / add areas here
var AREAS = {
  upper_klamath_lake:        [-122.107301, 42.214015, -121.787324, 42.602368],
  clear_lake:                [-121.289207, 41.781010, -121.015256, 41.995292],
  tule_lake:                 [-121.598288, 41.800411, -121.347044, 41.995232],
  bear_valley:               [-121.979966, 42.034977, -121.889353, 42.096687],
  lower_klamath_sheepy:      [-121.851156, 41.883384, -121.591674, 42.033576],
  klamath_marsh:             [-121.806202, 42.827148, -121.517889, 43.072530]
};

// ------------------------------------------------------------ LANDSAT STACK
// Collection 2 Level 2 band numbers differ by sensor; rename to common names.
var SR_OLD = ['SR_B1', 'SR_B2', 'SR_B3', 'SR_B4', 'SR_B5', 'SR_B7', 'QA_PIXEL']; // L4/5/7
var SR_NEW = ['SR_B2', 'SR_B3', 'SR_B4', 'SR_B5', 'SR_B6', 'SR_B7', 'QA_PIXEL']; // L8/9
var NAMES  = ['blue', 'green', 'red', 'nir', 'swir1', 'swir2', 'QA_PIXEL'];

function load(id, bands, aoi) {
  return ee.ImageCollection(id)
    .filterBounds(aoi)
    .filterDate(START_DATE, END_DATE)
    .filter(ee.Filter.lt('CLOUD_COVER', CLOUD_COVER_MAX))
    .select(bands, NAMES);
}

// ----------------------------------------------------------------- ALGORITHM
function calculateDswe(image) {
  var optical = image.select(['blue', 'green', 'red', 'nir', 'swir1', 'swir2'])
    .multiply(0.0000275).add(-0.2);
  var blue = optical.select('blue'), green = optical.select('green'),
      nir = optical.select('nir'), swir1 = optical.select('swir1'),
      swir2 = optical.select('swir2');

  var mndwi = green.subtract(swir1).divide(green.add(swir1));
  var mbsrv = green.add(swir1);
  var mbsrn = nir.add(swir1);
  var ndvi  = nir.subtract(blue).divide(nir.add(blue));
  var awesh = blue.add(green.multiply(2.5)).subtract(nir.multiply(1.5))
    .subtract(swir1.multiply(0.25)).subtract(swir2.multiply(0.25));

  var test1 = mndwi.gt(0.124);
  var test2 = mbsrv.gt(mbsrn);
  var test3 = awesh.gt(0);
  var test5 = mndwi.gt(-0.5).and(swir1.lt(0.3)).and(swir2.lt(0.1)).and(nir.lt(0.25));

  var dswe = ee.Image(0)
    .where(test1, 1)
    .where(test1.and(test2).and(test3), 1)
    .where(test5, 2)
    .where(test1.and(test2.not()).and(test3), 3)
    .rename('dswe');

  var clear = image.select('QA_PIXEL').bitwiseAnd(31).eq(0);
  return dswe.updateMask(clear).copyProperties(image, image.propertyNames());
}

// ------------------------------------------------------- PER-AREA TIME SERIES
function timeSeries(bbox) {
  var aoi = ee.Geometry.Rectangle(bbox);

  var landsat = load('LANDSAT/LT04/C02/T1_L2', SR_OLD, aoi)
    .merge(load('LANDSAT/LT05/C02/T1_L2', SR_OLD, aoi))
    .merge(load('LANDSAT/LE07/C02/T1_L2', SR_OLD, aoi))   // SLC-off stripes after May 2003
    .merge(load('LANDSAT/LC08/C02/T1_L2', SR_NEW, aoi))
    .merge(load('LANDSAT/LC09/C02/T1_L2', SR_NEW, aoi));

  var reducer = ee.Reducer.mean().combine({reducer2: ee.Reducer.sum(), sharedInputs: true});

  return landsat.map(calculateDswe).map(function (img) {
    var dswe = img.select('dswe');
    var stacked = ee.Image.cat([
      dswe.gte(1).and(dswe.lte(3)).rename('water'),
      dswe.eq(1).rename('class1'),
      dswe.eq(2).rename('class2'),
      dswe.eq(3).rename('class3'),
      ee.Image.constant(1).updateMask(dswe.mask()).rename('valid')
    ]);
    var s = stacked.reduceRegion({
      reducer: reducer, geometry: aoi, scale: SCALE,
      maxPixels: 1e9, tileScale: 4
    });
    return ee.Feature(null, {
      date: ee.Date(img.get('system:time_start')).format('YYYY-MM-dd'),
      sensor: img.get('SPACECRAFT_ID'),
      total_pixels: s.get('valid_sum'),
      water_percent: s.get('water_mean'),
      class1_percent: s.get('class1_mean'),
      class2_percent: s.get('class2_mean'),
      class3_percent: s.get('class3_mean')
    });
  }).filter(ee.Filter.notNull(['water_percent']));
}

// ------------------------------------------------------------------- EXPORTS
Object.keys(AREAS).forEach(function (name) {
  var fc = timeSeries(AREAS[name]);
  print(name + ' scenes with valid pixels:', fc.size());
  Export.table.toDrive({
    collection: fc,
    description: 'dswe_' + name + '_timeseries',
    folder: EXPORT_FOLDER,
    fileNamePrefix: name + '_timeseries',
    fileFormat: 'CSV',
    selectors: ['date', 'sensor', 'total_pixels', 'water_percent',
                'class1_percent', 'class2_percent', 'class3_percent']
  });
});
// Then: Tasks tab -> RUN each export -> download CSVs from Drive into
// data-raw/dswe/ (they match the existing <area>_timeseries.csv layout).
