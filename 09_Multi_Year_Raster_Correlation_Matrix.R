# =============================================================================
# Script   : 09 - Multi-year correlation analysis of satellite predictors
# Author   : Riaz Sheriff (georiaz17@gmail.com)
# Affil.   : Ecoinformatics Lab, Ashoka Trust for Research in Ecology and the Environment (ATREE), India
# Language : R (terra, dplyr, ggplot2, reshape2)
# Study    : Nilgiri Biosphere Reserve, 2015-2024
# 
# Purpose  : Checks how 18 satellite-derived predictors (optical indices, radar
#            backscatter and terrain) are related to each other, to avoid
#            redundant variables before building machine learning models.
# Output   : Correlation tables (CSV) and heatmaps (PNG) per year and averaged
# Steps    : 1) inventory raster files by variable and year
#            2) correlate annual means (temporal variables)
#            3) correlate pixel samples per year (all variables)
#            4) average across years  5) plot heatmaps and save outputs
# (The original section notes follow below.)
# =============================================================================

# =============================================================================
# Multi-Year Raster Pearson Correlation Matrix Analysis
# Variables: BSI, Elevation, Slope, Aspect, EVI, GNDVI, MSI, NBR, NDMI,
#            NDVI, RFDI, SAVI, Hillshade, TC Brightness, TC Greeness,
#            TC Wetness, VH, VV
# Years: 2015-2024
#
# NOTE: Elevation, Slope, Aspect, Hillshade are STATIC (single file, no year).
#       They are loaded once and reused across all years.
# =============================================================================

# --- 1. Install & Load Required Libraries ------------------------------------

required_packages <- c("terra", "dplyr", "tidyr", "ggplot2", "reshape2",
                       "writexl", "stringr", "corrplot", "RColorBrewer")

installed  <- rownames(installed.packages())
to_install <- required_packages[!required_packages %in% installed]
if (length(to_install) > 0) install.packages(to_install, dependencies = TRUE)

lapply(required_packages, library, character.only = TRUE)
cat("All packages loaded successfully.\n")


# --- 2. Configuration --------------------------------------------------------

BASE_DIR <- "E:/Nilgiri Biosphere Reserve/New folder"
YEARS    <- 2015:2024

TEMPORAL_VARIABLES <- c(
  "BSI",
  "EVI",
  "GNDVI",
  "MSI",
  "NBR",
  "NDMI",
  "NDVI",
  "RFDI",
  "SAVI",
  "TC Brightness",
  "TC Greeness",
  "TC Wetness",
  "VH",
  "VV"
)

STATIC_VARIABLES <- c(
  "Elevation",
  "Slope",
  "Aspect",
  "Hillshade"
)

ALL_VARIABLES <- c(TEMPORAL_VARIABLES, STATIC_VARIABLES)

cat(sprintf("Temporal variables : %d\n", length(TEMPORAL_VARIABLES)))
cat(sprintf("Static variables   : %d\n", length(STATIC_VARIABLES)))
cat(sprintf("Total variables    : %d\n", length(ALL_VARIABLES)))

OUTPUT_DIR <- file.path(BASE_DIR, "Correlation_Results")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)


# --- 3. Inventory Files ------------------------------------------------------

cat("\n========== FOLDER INVENTORY ==========\n")

# -- 3a. Temporal variables ---------------------------------------------------

file_inventory <- data.frame(
  variable = character(),
  year     = integer(),
  file     = character(),
  stringsAsFactors = FALSE
)

for (var in TEMPORAL_VARIABLES) {
  var_path <- file.path(BASE_DIR, var)
  
  if (!dir.exists(var_path)) {
    cat(sprintf("  [WARNING] Folder not found: %s\n", var_path))
    next
  }
  
  raster_files <- list.files(
    var_path,
    pattern     = "\\.(tif|tiff|img|hdf|nc|vrt)$",
    ignore.case = TRUE,
    full.names  = TRUE,
    recursive   = TRUE
  )
  
  cat(sprintf("\n[%s] - %d file(s) found:\n", var, length(raster_files)))
  
  for (f in raster_files) {
    cat(sprintf("   %s\n", basename(f)))
    
    year_match    <- stringr::str_extract(basename(f), paste(YEARS, collapse = "|"))
    detected_year <- ifelse(!is.na(year_match), as.integer(year_match), NA)
    
    file_inventory <- rbind(file_inventory, data.frame(
      variable = var,
      year     = detected_year,
      file     = f,
      stringsAsFactors = FALSE
    ))
  }
}

# -- 3b. Static variables -----------------------------------------------------

static_inventory <- data.frame(
  variable = character(),
  file     = character(),
  stringsAsFactors = FALSE
)

cat("\n--- Static (terrain) variables ---\n")

for (var in STATIC_VARIABLES) {
  var_path <- file.path(BASE_DIR, var)
  
  if (!dir.exists(var_path)) {
    cat(sprintf("  [WARNING] Folder not found: %s\n", var_path))
    next
  }
  
  raster_files <- list.files(
    var_path,
    pattern     = "\\.(tif|tiff|img|hdf|nc|vrt)$",
    ignore.case = TRUE,
    full.names  = TRUE,
    recursive   = TRUE
  )
  
  if (length(raster_files) == 0) {
    cat(sprintf("  [WARNING] No raster files found in: %s\n", var_path))
    next
  }
  
  if (length(raster_files) > 1) {
    cat(sprintf("  [INFO] %s has %d files - using first: %s\n",
                var, length(raster_files), basename(raster_files[1])))
  } else {
    cat(sprintf("  [%s] - Found: %s\n", var, basename(raster_files[1])))
  }
  
  static_inventory <- rbind(static_inventory, data.frame(
    variable = var,
    file     = raster_files[1],
    stringsAsFactors = FALSE
  ))
}

# -- 3c. Summary --------------------------------------------------------------

cat("\n========== TEMPORAL INVENTORY SUMMARY ==========\n")
print(table(file_inventory$variable, file_inventory$year))

cat("\n========== STATIC INVENTORY ==========\n")
print(static_inventory[, c("variable", "file")])

write.csv(file_inventory,
          file.path(OUTPUT_DIR, "file_inventory_temporal.csv"),
          row.names = FALSE)
write.csv(static_inventory,
          file.path(OUTPUT_DIR, "file_inventory_static.csv"),
          row.names = FALSE)

cat("\n--- Missing temporal variable/year combinations ---\n")
missing_flag <- FALSE
for (var in TEMPORAL_VARIABLES) {
  for (yr in YEARS) {
    n <- sum(file_inventory$variable == var & file_inventory$year == yr, na.rm = TRUE)
    if (n == 0) {
      cat(sprintf("  [MISSING] %s / %d\n", var, yr))
      missing_flag <- TRUE
    }
  }
}
if (!missing_flag) cat("  None - all temporal variable/year combinations found.\n")


# --- 4. Helper: Extract Mean Value -------------------------------------------

extract_raster_mean <- function(filepath) {
  tryCatch({
    r   <- terra::rast(filepath)
    val <- terra::global(r[[1]], fun = "mean", na.rm = TRUE)[[1]]
    return(as.numeric(val))
  }, error = function(e) {
    message(sprintf("  [ERROR] Could not read: %s\n  Reason: %s", filepath, e$message))
    return(NA)
  })
}


# --- 5. Build Mean-per-Year Data Matrix --------------------------------------

cat("\n========== EXTRACTING RASTER MEANS ==========\n")

mean_matrix <- data.frame(year = YEARS)

# Temporal variables
for (var in TEMPORAL_VARIABLES) {
  var_means <- numeric(length(YEARS))
  
  for (i in seq_along(YEARS)) {
    yr        <- YEARS[i]
    match_row <- dplyr::filter(file_inventory, variable == var, year == yr)
    
    if (nrow(match_row) == 0) {
      cat(sprintf("  [MISSING] %s / %d\n", var, yr))
      var_means[i] <- NA
    } else {
      if (nrow(match_row) > 1)
        cat(sprintf("  [MULTI-FILE] %s / %d - using first file\n", var, yr))
      cat(sprintf("  Processing: %s / %d ... ", var, yr))
      var_means[i] <- extract_raster_mean(match_row$file[1])
      cat(sprintf("mean = %.4f\n", var_means[i]))
    }
  }
  
  mean_matrix[[make.names(var)]] <- var_means
}

# Static variables — compute once, replicate
for (var in STATIC_VARIABLES) {
  match_row <- dplyr::filter(static_inventory, variable == var)
  
  if (nrow(match_row) == 0) {
    cat(sprintf("  [MISSING STATIC] %s - filling with NA\n", var))
    mean_matrix[[make.names(var)]] <- rep(NA, length(YEARS))
    next
  }
  
  cat(sprintf("  Processing static: %s ... ", var))
  static_mean <- extract_raster_mean(match_row$file[1])
  cat(sprintf("mean = %.4f (replicated for all years)\n", static_mean))
  mean_matrix[[make.names(var)]] <- rep(static_mean, length(YEARS))
}

cat("\n--- Mean Matrix (rows = years, cols = variables) ---\n")
print(mean_matrix)

write.csv(mean_matrix,
          file.path(OUTPUT_DIR, "mean_values_per_year.csv"),
          row.names = FALSE)


# --- 6. Pearson Correlation Matrix (Temporal-only, Mean-Based) ---------------
# Static variables are excluded here because identical values across years
# produce SD = 0, making Pearson correlation undefined (NaN).
# Their correlations are captured in the pixel-wise matrices (Section 8 & 9).

cat("\n[NOTE] Static variables (Elevation, Slope, Aspect, Hillshade) are excluded\n")
cat("       from the temporal mean-based matrix — constant values across years\n")
cat("       produce undefined (NaN) correlations. See per-year and average\n")
cat("       pixel-wise matrices for their full correlations with all variables.\n\n")

numeric_cols       <- dplyr::select(mean_matrix, -year)
col_names          <- colnames(numeric_cols)
static_col_names   <- make.names(STATIC_VARIABLES)
temporal_col_names <- col_names[!col_names %in% static_col_names]
valid_temporal     <- temporal_col_names[colSums(!is.na(numeric_cols[, temporal_col_names, drop = FALSE])) >= 3]

if (length(valid_temporal) < 2)
  stop("Not enough valid temporal variables to compute a correlation matrix.")

corr_data  <- numeric_cols[, valid_temporal, drop = FALSE]
corr_mat   <- cor(corr_data, use = "pairwise.complete.obs", method = "pearson")
nice_names <- TEMPORAL_VARIABLES[make.names(TEMPORAL_VARIABLES) %in% valid_temporal]
rownames(corr_mat) <- nice_names
colnames(corr_mat) <- nice_names

cat("\n========== PEARSON CORRELATION MATRIX — TEMPORAL VARIABLES ONLY (2015-2024) ==========\n")
print(round(corr_mat, 3))

write.csv(round(corr_mat, 4),
          file.path(OUTPUT_DIR, "pearson_correlation_matrix_temporal_only.csv"))

corr_long <- as.data.frame(as.table(corr_mat))
colnames(corr_long) <- c("Variable_A", "Variable_B", "Pearson_r")
corr_long <- corr_long[as.character(corr_long$Variable_A) < as.character(corr_long$Variable_B), ]
corr_long <- corr_long[order(-abs(corr_long$Pearson_r)), ]

cat("\n--- Top 15 Strongest Temporal Correlations ---\n")
print(head(corr_long, 15))

write.csv(corr_long,
          file.path(OUTPUT_DIR, "pearson_correlation_long_table_temporal_only.csv"),
          row.names = FALSE)


# --- 7. Pre-load Static Rasters Once -----------------------------------------

cat("\n--- Pre-loading static rasters ---\n")
static_rasters <- list()

for (var in STATIC_VARIABLES) {
  match_row <- dplyr::filter(static_inventory, variable == var)
  if (nrow(match_row) == 0) next
  tryCatch({
    r <- terra::rast(match_row$file[1])[[1]]
    names(r) <- make.names(var)
    static_rasters[[var]] <- r
    cat(sprintf("  Loaded static: %s\n", var))
  }, error = function(e) {
    cat(sprintf("  [ERROR] Static %s: %s\n", var, e$message))
  })
}


# --- 8. Per-Year Pixel-Wise Correlation (ALL variables) ----------------------

SAMPLE_SIZE      <- 5000
yearly_corr_list <- list()

cat("\n========== PER-YEAR PIXEL-WISE CORRELATION ==========\n")
cat("[All 18 variables: 14 temporal + 4 static terrain]\n\n")

for (yr in YEARS) {
  cat(sprintf("\n--- Year: %d ---\n", yr))
  
  year_files  <- dplyr::filter(file_inventory, year == yr)
  raster_list <- list()
  var_labels  <- character()
  
  for (v in seq_len(nrow(year_files))) {
    var_name <- year_files$variable[v]
    fpath    <- year_files$file[v]
    tryCatch({
      r <- terra::rast(fpath)[[1]]
      names(r) <- make.names(var_name)
      raster_list[[length(raster_list) + 1]] <- r
      var_labels <- c(var_labels, var_name)
      cat(sprintf("  Loaded temporal : %s\n", var_name))
    }, error = function(e) {
      cat(sprintf("  [ERROR] %s: %s\n", var_name, e$message))
    })
  }
  
  # Append static rasters
  for (var in names(static_rasters)) {
    raster_list[[length(raster_list) + 1]] <- static_rasters[[var]]
    var_labels <- c(var_labels, var)
    cat(sprintf("  Appended static : %s\n", var))
  }
  
  if (length(raster_list) < 2) {
    cat(sprintf("  [SKIP] Not enough variables for year %d\n", yr))
    next
  }
  
  ref_rast <- raster_list[[1]]
  aligned  <- lapply(raster_list, function(r) {
    if (!terra::compareGeom(ref_rast, r, stopOnError = FALSE)) {
      terra::resample(r, ref_rast, method = "bilinear")
    } else { r }
  })
  
  stacked    <- terra::rast(aligned)
  names(stacked) <- make.names(var_labels)
  
  set.seed(42)
  pixel_vals <- terra::spatSample(stacked, size = SAMPLE_SIZE,
                                  method = "random", na.rm = TRUE,
                                  as.df = TRUE)
  
  if (nrow(pixel_vals) < 10) {
    cat(sprintf("  [SKIP] Too few valid pixels for year %d\n", yr))
    next
  }
  
  yr_cor <- cor(pixel_vals, use = "pairwise.complete.obs", method = "pearson")
  rownames(yr_cor) <- var_labels[make.names(var_labels) %in% colnames(yr_cor)]
  colnames(yr_cor) <- rownames(yr_cor)
  
  yearly_corr_list[[as.character(yr)]] <- yr_cor
  
  write.csv(round(yr_cor, 4),
            file.path(OUTPUT_DIR, sprintf("pearson_corr_%d.csv", yr)))
  cat(sprintf("  Saved: pearson_corr_%d.csv  [%d x %d matrix]\n",
              yr, nrow(yr_cor), ncol(yr_cor)))
}


# --- 9. Average Correlation Across All Years (ALL 18 Variables) --------------

if (length(yearly_corr_list) >= 2) {
  all_vars <- Reduce(union, lapply(yearly_corr_list, rownames))
  
  cat(sprintf("\n[INFO] Building average matrix for %d variables across %d years.\n",
              length(all_vars), length(yearly_corr_list)))
  cat(sprintf("       Variables included: %s\n\n", paste(all_vars, collapse = ", ")))
  
  arr <- array(NA,
               dim      = c(length(all_vars), length(all_vars), length(yearly_corr_list)),
               dimnames = list(all_vars, all_vars, names(yearly_corr_list)))
  
  for (yr_name in names(yearly_corr_list)) {
    m   <- yearly_corr_list[[yr_name]]
    idx <- which(all_vars %in% rownames(m))
    arr[idx, idx, yr_name] <- m[all_vars[idx], all_vars[idx]]
  }
  
  avg_corr <- apply(arr, c(1, 2), mean, na.rm = TRUE)
  
  cat("========== AVERAGE PEARSON CORRELATION — ALL 18 VARIABLES (2015-2024) ==========\n")
  cat("[14 temporal + 4 static terrain | Pixel-wise spatial sample averaged across 10 years]\n\n")
  print(round(avg_corr, 3))
  
  write.csv(round(avg_corr, 4),
            file.path(OUTPUT_DIR, "pearson_corr_AVERAGE_ALL_VARIABLES_2015_2024.csv"))
  
  avg_long <- as.data.frame(as.table(avg_corr))
  colnames(avg_long) <- c("Variable_A", "Variable_B", "Pearson_r")
  avg_long <- avg_long[as.character(avg_long$Variable_A) < as.character(avg_long$Variable_B), ]
  avg_long <- avg_long[order(-abs(avg_long$Pearson_r)), ]
  
  cat("\n--- Top 15 Strongest Average Correlations (all 18 variables) ---\n")
  print(head(avg_long, 15))
  
  write.csv(avg_long,
            file.path(OUTPUT_DIR, "pearson_corr_AVERAGE_ALL_VARIABLES_long_table.csv"),
            row.names = FALSE)
}


# --- 10. Heatmap Visualisation -----------------------------------------------
# White background, black text, correct titles

plot_corr_heatmap <- function(corr_matrix, title, filename) {
  melted <- reshape2::melt(corr_matrix)
  colnames(melted) <- c("Var1", "Var2", "value")
  
  p <- ggplot2::ggplot(melted, ggplot2::aes(x = Var1, y = Var2, fill = value)) +
    ggplot2::geom_tile(color = "grey90", linewidth = 0.4) +
    ggplot2::geom_text(
      ggplot2::aes(label = round(value, 2)),
      size  = 2.6,
      color = "black"          # all cell text is black
    ) +
    ggplot2::scale_fill_gradientn(
      colors   = c("#2166ac", "#67a9cf", "#d1e5f0", "#f7f7f7",
                   "#fddbc7", "#ef8a62", "#b2182b"),
      limits   = c(-1, 1),
      name     = "Pearson r",
      na.value = "grey85"
    ) +
    ggplot2::theme_bw(base_size = 11) +        # white background, black border
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid       = ggplot2::element_blank(),
      axis.text.x      = ggplot2::element_text(angle = 45, hjust = 1,
                                               size = 9,  color = "black"),
      axis.text.y      = ggplot2::element_text(size = 9,  color = "black"),
      axis.ticks       = ggplot2::element_line(color = "black"),
      plot.title       = ggplot2::element_text(face = "bold", hjust = 0.5,
                                               size = 12, color = "black"),
      legend.text      = ggplot2::element_text(color = "black"),
      legend.title     = ggplot2::element_text(color = "black")
    ) +
    ggplot2::labs(title = title, x = NULL, y = NULL)
  
  ggplot2::ggsave(file.path(OUTPUT_DIR, filename),
                  plot = p, width = 12, height = 10, dpi = 200,
                  bg   = "white")           # force white background on export
  cat(sprintf("  Heatmap saved: %s\n", filename))
}

# -- Temporal-only heatmap ----------------------------------------------------
if (exists("corr_mat")) {
  plot_corr_heatmap(
    corr_mat,
    "Pearson Correlation Matrix — Temporal Variables Only (2015\u20132024)\n[14 Spectral / SAR Variables | Based on Annual Spatial Means]",
    "heatmap_temporal_variables_only.png"
  )
}

# -- Per-year heatmaps (all 18 variables) -------------------------------------
for (yr_name in names(yearly_corr_list)) {
  plot_corr_heatmap(
    yearly_corr_list[[yr_name]],
    sprintf("Pearson Correlation Matrix — %s\n[All 18 Variables: 14 Temporal + 4 Terrain | Pixel Sample n=%d]",
            yr_name, SAMPLE_SIZE),
    sprintf("heatmap_all_variables_%s.png", yr_name)
  )
}

# -- Average heatmap (all 18 variables) ---------------------------------------
if (exists("avg_corr")) {
  plot_corr_heatmap(
    avg_corr,
    "Average Pearson Correlation Matrix — All 18 Variables (2015\u20132024)\n[14 Temporal + 4 Static Terrain Variables | Pixel-Wise Sample Averaged Across 10 Years]",
    "heatmap_AVERAGE_all_variables_2015_2024.png"
  )
}


# --- 11. Summary -------------------------------------------------------------

cat("\n========== ALL OUTPUTS SAVED TO ==========\n")
cat(OUTPUT_DIR, "\n\n")
cat("Files produced:\n")
cat("  file_inventory_temporal.csv                       - temporal raster files\n")
cat("  file_inventory_static.csv                         - static terrain files\n")
cat("  mean_values_per_year.csv                          - spatial means per variable per year\n")
cat("  pearson_correlation_matrix_temporal_only.csv      - 14 temporal vars, mean-based\n")
cat("  pearson_correlation_long_table_temporal_only.csv  - pairwise table, temporal only\n")
cat("  pearson_corr_<YEAR>.csv                           - per-year matrix, all 18 vars\n")
cat("  pearson_corr_AVERAGE_ALL_VARIABLES_2015_2024.csv  - average matrix, all 18 vars\n")
cat("  pearson_corr_AVERAGE_ALL_VARIABLES_long_table.csv - average pairwise table\n")
cat("  heatmap_temporal_variables_only.png               - heatmap, 14 temporal vars\n")
cat("  heatmap_all_variables_<YEAR>.png                  - heatmap per year, all 18 vars\n")
cat("  heatmap_AVERAGE_all_variables_2015_2024.png       - heatmap, 18 vars averaged\n")
