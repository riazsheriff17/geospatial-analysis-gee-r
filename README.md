# Geospatial Analysis Workflows (Google Earth Engine and R)

Selected scripts from my applied and published work on air quality, land cover, species data and predictor screening.

## Scripts
| File | Platform | What it does |
|---|---|---|
| `04_NO2_Sentinel5P_Chennai.js` | Earth Engine | Cloud-masked seasonal NO₂ composites over Chennai from Sentinel-5P (TROPOMI) |
| `05_NO2_LST_Linear_Regression.R` | R | Relationship between NO₂ and land surface temperature, with a fitted trend |
| `07_Cochin_Airport_LULC_DynamicWorld.js` | Earth Engine | Land cover in a 10 km zone around Cochin International Airport, to identify habitats that attract birds (bird-strike risk) |
| `08_GBIF_Endemic_Mammals_Extraction.R` | R | Occurrence records of Western Ghats endemic mammals from GBIF, cleaned for exposure analysis |
| `09_Multi_Year_Raster_Correlation_Matrix.R` | R | Multi-year correlation analysis of 18 satellite predictors (optical, radar, terrain) to remove redundant variables before modelling |

Scripts 04 and 05 support the published study:

> Sheriff, R. et al. (2025). Remote sensing-based assessment of vegetation and land surface temperature effects on nitrogen dioxide concentrations in Chennai and Bengaluru using Google Earth Engine. *Engineering Reports*. https://doi.org/10.1002/eng2.70436

Script 07 comes from the bird and wildlife hazard work at Cochin International Airport carried out at SACON–Wildlife Institute of India.

## How to run
- **Earth Engine scripts (.js):** paste into the [Earth Engine Code Editor](https://code.earthengine.google.com/) and replace the asset paths with your own study boundaries.
- **R scripts (.R):** install the packages listed at the top of each script and update the file paths to your own data.

## Author
Riaz Sheriff – Ecoinformatics Lab, ATREE, Bengaluru, India · georiaz17@gmail.com
