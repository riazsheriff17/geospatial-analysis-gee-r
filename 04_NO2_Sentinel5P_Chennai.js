/*****************************************************************************
 * Script   : 04 - Seasonal nitrogen dioxide (NO2) composites for Chennai
 * Author   : Riaz Sheriff (georiaz17@gmail.com)
 * Affil.   : Ecoinformatics Lab, Ashoka Trust for Research in Ecology and the Environment (ATREE), India
 * Platform : Google Earth Engine (JavaScript API)
 * Project  : Remote Sensing-Based Assessment of Vegetation and Land Surface
 *            Temperature Effects on Nitrogen Dioxide Concentrations in Chennai and
 *            Bengaluru Using Google Earth Engine, Engineering Reports (2025)
 *            https://doi.org/10.1002/eng2.70436
 * 
 * Purpose  : Maps tropospheric NO2 over Chennai from Sentinel-5P (TROPOMI) for the
 *            summer season, after removing cloudy observations.
 * Input    : Chennai district boundary (Earth Engine asset)
 * Output   : Mean, median, mode, max and min NO2 composites; mean NO2 exported to
 *            Google Drive
 * Steps    : 1) mask cloudy pixels (cloud fraction > 0.3)  2) filter by season
 *            3) build composites  4) clip to the city  5) summarise and export
 * Related  : Script 05 relates the NO2 values to land surface temperature in R.
 *****************************************************************************/

// Load the Sentinel 5-P NO2 image collection
var s5pCollection = ee.ImageCollection("COPERNICUS/S5P/NRTI/L3_NO2");

// Function to mask clouds using the 'cloud_fraction' band
function maskClouds(image) {
  var cloudFraction = image.select('cloud_fraction');
  // Mask out pixels where cloud fraction is greater than 0.3 (adjust threshold as needed)
  var mask = cloudFraction.lte(0.3);
  return image.updateMask(mask);
}

// Filter by date
var startDate = '2023-03-01';
var endDate = '2023-06-30';
var filteredCollection = s5pCollection.filterDate(startDate, endDate)
                                       .map(maskClouds); // Apply cloud masking

// Select the NO2 band
var no2Image = filteredCollection.select('tropospheric_NO2_column_number_density');

// Define visualization parameters
var visParams = {
  min: 0,
  max: 0.0002,
  palette: 'white, blue, green, orange, red'
};

// Load the Chennai shapefile from your assets
var chennaiBoundary = ee.FeatureCollection('projects/ee-georiaz17797/assets/Chennai_District_Boundary');

// Composite images
var meanComposite = no2Image.mean();
var medianComposite = no2Image.median();
var modeComposite = no2Image.reduce(ee.Reducer.mode());
var maxComposite = no2Image.max();
var minComposite = no2Image.min();

// Clip the composites to the Chennai boundary
var clippedMean = meanComposite.clipToCollection(chennaiBoundary);
var clippedMedian = medianComposite.clipToCollection(chennaiBoundary);
var clippedMode = modeComposite.clipToCollection(chennaiBoundary);
var clippedMax = maxComposite.clipToCollection(chennaiBoundary);
var clippedMin = minComposite.clipToCollection(chennaiBoundary);

// Display the composites on the map
Map.addLayer(clippedMean, visParams, 'Mean Composite (Cloud Masked)');
Map.addLayer(clippedMedian, visParams, 'Median Composite (Cloud Masked)');
Map.addLayer(clippedMode, visParams, 'Mode Composite (Cloud Masked)');
Map.addLayer(clippedMax, visParams, 'Max Composite (Cloud Masked)');
Map.addLayer(clippedMin, visParams, 'Min Composite (Cloud Masked)');

// Print out mean values from Mean Composite
var meanValue = clippedMean.reduceRegion({
  reducer: ee.Reducer.mean(),
  geometry: chennaiBoundary,
  scale: 1000 // Adjust scale as needed
});

print('Mean NO2 Value:', meanValue.get('tropospheric_NO2_column_number_density'));

// Export the composite images
Export.image.toDrive({
  image: clippedMean.toFloat(), // Convert to float as Export requires floating-point images
  description: 'Summer_Chennai_No2_2023_CloudMasked',
  folder: 'Chennai_Pollution_Research', // Specify your Google Drive folder
  fileNamePrefix: 'Summer_Chennai_No2_2023_CloudMasked',
  region: chennaiBoundary.geometry(),
  scale: 10,
  crs: 'EPSG:4326', // Set the CRS according to your preference
  maxPixels: 1e9
});
