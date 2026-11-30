#!/usr/bin/env Rscript

# Validate the complete deployment bundle before publishing it.
script_argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (!length(script_argument)) stop("Could not determine the script path.", call. = FALSE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]), mustWork = TRUE)
project_root <- dirname(dirname(script_path))
setwd(project_root)

source(file.path(project_root, "R", "config.R"), local = FALSE)
source(file.path(project_root, "R", "helpers.R"), local = FALSE)
assert_packages(c("terra", "sf"))

message("Checking country boundaries...")
countries <- load_african_countries()

message("Checking model raster structure and values...")
stacks <- load_model_stacks(check_values = TRUE)
reference <- stacks[[1]]
for (model_id in names(stacks)[-1]) {
  same_geometry <- terra::compareGeom(
    reference, stacks[[model_id]],
    lyrs = FALSE, crs = TRUE, ext = TRUE, rowcol = TRUE, res = TRUE,
    stopOnError = FALSE
  )
  if (!isTRUE(same_geometry)) {
    stop(model_id, ": raster geometry differs from the other models.", call. = FALSE)
  }
}
message("  Model rasters passed.")

message("Checking country prediction metadata...")
invisible(load_country_metadata(
  file.path(project_root, "outputs", "country_prediction_metadata.csv"),
  countries
))
message("  Country metadata passed.")

message("Checking national raster files and manifest...")
raster_root <- file.path(project_root, "outputs", "country_prediction_rasters")
manifest <- load_country_raster_manifest(
  file.path(raster_root, "manifest.csv"),
  raster_root,
  countries
)
actual_md5 <- unname(tools::md5sum(manifest$absolute_path))
if (anyNA(actual_md5) || any(tolower(actual_md5) != tolower(manifest$md5))) {
  stop("National raster checksums do not match the manifest.", call. = FALSE)
}
message("  National raster files and manifest passed.")

message("Deployment checks passed. The bundle is ready to publish.")
