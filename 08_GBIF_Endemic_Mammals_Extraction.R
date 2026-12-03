# =============================================================================
# Script   : 08 - Occurrence records of Western Ghats endemic mammals from GBIF
# Author   : Riaz Sheriff (georiaz17@gmail.com)
# Affil.   : Ecoinformatics Lab, Ashoka Trust for Research in Ecology and the Environment (ATREE), India
# Language : R (rgbif, plyr)
# 
# Purpose  : Downloads occurrence records for eight Western Ghats endemic mammals
#            from GBIF, keeps records from the Western Ghats states, and saves a
#            clean table for species exposure and vulnerability analysis.
# Output   : CSV of occurrence records with coordinates, year and source
# Steps    : 1) list the species  2) fetch records from GBIF with error handling
#            3) combine all species  4) filter to Western Ghats states  5) export
# =============================================================================

# --- Load libraries ---
library(rgbif)
library(plyr)

# --- Step 1: List of Western Ghats endemic mammal species ---
western_ghats_species <- c(
  "Macaca silenus",
  "Semnopithecus johnii",
  "Nilgiritragus hylocrius",
  "Paradoxurus jerdoni",
  "Martes gwatkinsii",
  "Viverra civettina",
  "Urva fusca",
  "Ratufa macroura"
)

# --- Step 2: Fields to retrieve ---
fields <- c('name', 'scientificName', 'year', 'basisOfRecord',
            'decimalLatitude', 'decimalLongitude', 'stateProvince',
            'country', 'locality', 'family', 'genus',
            'catalogNumber', 'institutionCode')

# --- Step 3: Function to fetch GBIF records ---
fetch_species_data <- function(species) {
  message("Fetching: ", species)
  result <- tryCatch({
    occ <- occ_search(scientificName = species,
                      country = "IN",
                      year = '1900,2025',
                      limit = 500000,
                      fields = fields)
    occ$data
  }, error = function(e) {
    warning("Error fetching data for ", species, ": ", e$message)
    NULL
  })
  return(result)
}

# --- Step 4: Fetch all species data ---
wg_data_list <- lapply(western_ghats_species, fetch_species_data)
wg_data_list <- Filter(Negate(is.null), wg_data_list)

# --- Step 5: Combine all records ---
wg_all <- rbind.fill(wg_data_list)

# --- Optional Step 6: Filter for Western Ghats states ---
wg_only <- wg_all[
  grepl("Kerala|Tamil Nadu|Karnataka|Goa|Maharashtra", wg_all$stateProvince, ignore.case = TRUE), ]

# --- Step 7: Export to CSV ---
output_path <- "E:/ATR/Forest Fire/GBIF Species Data/Other Species/Western_Ghats_Endemic_Mammals.csv"
write.csv(wg_only, output_path, row.names = FALSE)

message("✅ Western Ghats endemic species data saved to: ", output_path)
