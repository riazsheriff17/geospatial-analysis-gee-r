/*****************************************************************************
 * Script   : 07 - Land use / land cover around Cochin International Airport
 * Author   : Riaz Sheriff (georiaz17@gmail.com)
 * Affil.   : Ecoinformatics Lab, Ashoka Trust for Research in Ecology and the Environment (ATREE), India
 * Platform : Google Earth Engine (JavaScript API)
 * Project  : Bird/Wildlife Hazard Mitigation in Cochin International Airport (CIAL),
 *            SACON-Wildlife Institute of India
 * 
 * Purpose  : Produces a land use / land cover map of the 10 km zone around the
 *            airport, used to identify habitats that attract birds and wildlife.
 * Input    : 10 km airport buffer (Earth Engine asset)
 * Output   : Classified land cover map (Dynamic World, 10 m), exported to Drive
 * Steps    : 1) filter Dynamic World by season  2) mosaic and clip
 *            3) display the land cover classes  4) export
 *****************************************************************************/

// Import the shapefile from your assets
var shapefile = ee.FeatureCollection('projects/elemental-vent-438307-t5/assets/Cochine_buffer_10kms');

// Define start date and end date
var startDate = '2025-01-01';
var endDate = '2025-04-30';

// Load DYNAMIC WORLD Data
var dw = ee.ImageCollection('GOOGLE/DYNAMICWORLD/V1')
  .filterDate(startDate, endDate)
  .filterBounds(shapefile);

// Clip with the shapefile boundaries
var dwImage = ee.Image(dw.mosaic()).clip(shapefile);

print('Dynamic World EE Image:', dwImage);

// Display the classified image using the label band.
var classification = dwImage.select('label');
var dwVisParams = {
  min: 0,
  max: 8,
  palette: ['#419BDF', '#397D49', '#888053', '#7A87C6', '#E49635', '#DFC35A', '#C4281B', '#A59B8F', '#B39FE1']
};

Map.addLayer(classification, dwVisParams, 'Classified Image');
Map.centerObject(shapefile);

// Export classified map to Google Drive
Export.image.toDrive({
  image: classification,
  description: 'Cochin_2025_LULC',
  folder: 'Delhi Pollution', // Replace 'Experimental' with your actual folder name in Google Drive
  scale: 10,
  region: shapefile.geometry().bounds(),
  maxPixels: 1e13,
});
