#!/usr/bin/env Rscript

# Create lower-resolution copies of the primary prediction stacks for deployment.
#
# Run from the project root:
#   Rscript R_preamble/coarsen_prediction_rasters.R
#
# Only the ten primary preds_medians.tif files listed in R/config.R are
# processed. Downstream products, including country_prediction_rasters and
# country_prediction_metadata.csv, remain untouched in output_raw.

source(file.path("R", "config.R"), local = FALSE)
source(file.path("R", "helpers.R"), local = FALSE)
assert_packages("terra")

project_root <- getwd()
input_root <- file.path(project_root, "output_raw")
output_root <- file.path(project_root, "outputs")
aggregation_factor <- 2L

if (!dir.exists(input_root)) {
  stop("Missing input directory: ", input_root, call. = FALSE)
}
if (!dir.exists(output_root) && !dir.create(output_root, recursive = TRUE)) {
  stop("Could not create output directory: ", output_root, call. = FALSE)
}

for (model_id in MODEL_CATALOG$model_id) {
  relative_path <- file.path(model_id, "preds_medians.tif")
  input_path <- file.path(input_root, relative_path)
  output_path <- file.path(output_root, relative_path)

  if (!file.exists(input_path)) {
    stop("Missing prediction raster: ", input_path, call. = FALSE)
  }
  if (!dir.exists(dirname(output_path)) &&
      !dir.create(dirname(output_path), recursive = TRUE)) {
    stop("Could not create output directory: ", dirname(output_path), call. = FALSE)
  }

  message("Aggregating ", relative_path, " by factor ", aggregation_factor, "...")
  prediction <- terra::rast(input_path)
  coarse_prediction <- terra::aggregate(
    prediction,
    fact = aggregation_factor,
    fun = "mean",
    na.rm = TRUE
  )

  terra::writeRaster(
    coarse_prediction,
    output_path,
    overwrite = TRUE,
    datatype = "FLT4S",
    gdal = c(
      "COMPRESS=DEFLATE",
      "PREDICTOR=3",
      "TILED=YES",
      "BIGTIFF=IF_SAFER"
    )
  )
}

message("Finished writing coarsened prediction rasters to ", output_root, ".")
