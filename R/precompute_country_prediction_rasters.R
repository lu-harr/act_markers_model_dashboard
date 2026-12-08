#!/usr/bin/env Rscript

# This file lives under R/ with app helpers. Keep the expensive preprocessing
# isolated so sourcing project R files at Shiny startup cannot rebuild rasters.
if (sys.nframe() == 0L) {

source(file.path("R", "config.R"), local = FALSE)
source(file.path("R", "helpers.R"), local = FALSE)
assert_packages(c("terra", "sf"))

# Build the complete replacement away from the live output directory.
output_root <- file.path( "outputs", "country_prediction_rasters")
backup_root <- paste0(output_root, ".bak")
if (file.exists(output_root) && !dir.exists(output_root)) {
  stop("The output path exists but is not a directory: ", output_root, call. = FALSE)
}
if (file.exists(backup_root)) {
  stop(
    "A previous backup still exists at ", backup_root,
    ". Inspect or remove it before rebuilding.",
    call. = FALSE
  )
}
dir.create(dirname(output_root), recursive = TRUE, showWarnings = FALSE)
staging_root <- tempfile(
  "country_prediction_rasters_",
  tmpdir = dirname(output_root)
)
if (!dir.create(staging_root, recursive = TRUE)) {
  stop("Could not create staging directory: ", staging_root, call. = FALSE)
}

# Remove incomplete staging output and restore a displaced prior build on failure.
on.exit({
  if (dir.exists(staging_root)) unlink(staging_root, recursive = TRUE)
  if (dir.exists(backup_root) && !dir.exists(output_root)) {
    file.rename(backup_root, output_root)
  }
}, add = TRUE)

message("Loading and validating model rasters...")
stacks <- load_model_stacks(check_values = TRUE)
countries_wgs84 <- load_african_countries()
expected_files <- nrow(MODEL_CATALOG) * nrow(countries_wgs84)
manifest_rows <- vector("list", expected_files)
manifest_index <- 0L
skipped_keys <- character()

# Crop and mask one complete annual prediction stack to one national boundary.
build_country_stack <- function(raster, country, model_id, years) {
  polygon <- terra::vect(country)
  raster_extent <- terra::ext(raster)
  polygon_extent <- terra::ext(polygon)
  overlaps <- !(
    terra::xmax(polygon_extent) < terra::xmin(raster_extent) ||
      terra::xmin(polygon_extent) > terra::xmax(raster_extent) ||
      terra::ymax(polygon_extent) < terra::ymin(raster_extent) ||
      terra::ymin(polygon_extent) > terra::ymax(raster_extent)
  )
  if (!overlaps) return(NULL)

  national <- terra::crop(raster, polygon, snap = "out")
  national <- terra::mask(national, polygon, touches = TRUE)
  valid_counts <- terra::global(national, "notNA")[[1]]
  if (!any(valid_counts > 0)) return(NULL)

  national <- terra::trim(national)
  names(national) <- paste0("prediction_", years)

  if (terra::ncell(national) < 1L) {
    stop(model_id, "/", country$country_iso3, ": national crop contains no cells.", call. = FALSE)
  }
  ranges <- terra::minmax(national)
  invalid <- !is.finite(ranges[1, ]) | !is.finite(ranges[2, ])
  if (any(invalid)) {
    stop(
      model_id, "/", country$country_iso3,
      ": no valid prediction cells for year(s) ",
      paste(years[invalid], collapse = ", "), ".",
      call. = FALSE
    )
  }
  national
}

# Verify a written file before it can be included in the final manifest.
validate_written_stack <- function(path, expected_raster, model_id, country_iso3, years) {
  written <- terra::rast(path)
  if (terra::nlyr(written) != length(years)) {
    stop(model_id, "/", country_iso3, ": written layer count is invalid.", call. = FALSE)
  }
  written_years <- extract_layer_years(names(written))
  if (!identical(written_years, years)) {
    stop(model_id, "/", country_iso3, ": written year names are invalid.", call. = FALSE)
  }
  same_geometry <- terra::compareGeom(
    expected_raster,
    written,
    lyrs = TRUE,
    crs = TRUE,
    ext = TRUE,
    rowcol = TRUE,
    res = TRUE,
    stopOnError = FALSE
  )
  if (!isTRUE(same_geometry)) {
    stop(model_id, "/", country_iso3, ": written raster geometry changed.", call. = FALSE)
  }
  ranges <- terra::minmax(written)
  invalid <- !is.finite(ranges[1, ]) | !is.finite(ranges[2, ])
  if (any(invalid)) {
    stop(
      model_id, "/", country_iso3,
      ": written raster has invalid layer(s): ",
      paste(years[invalid], collapse = ", "), ".",
      call. = FALSE
    )
  }
  invisible(written)
}

for (model_index in seq_len(nrow(MODEL_CATALOG))) {
  model <- MODEL_CATALOG[model_index, , drop = FALSE]
  raster <- stacks[[model$model_id]]
  years <- extract_layer_years(names(raster))
  countries_model_crs <- sf::st_transform(countries_wgs84, terra::crs(raster))
  model_directory <- file.path(staging_root, model$model_id)
  dir.create(model_directory, recursive = TRUE, showWarnings = FALSE)

  message(sprintf("[%d/%d] %s", model_index, nrow(MODEL_CATALOG), model$model_label))
  for (country_index in seq_len(nrow(countries_model_crs))) {
    country <- countries_model_crs[country_index, ]
    country_iso3 <- country$country_iso3[[1]]
    country_name <- country$country_name[[1]]
    national <- build_country_stack(raster, country, model$model_id, years)
    if (is.null(national)) {
      skipped_keys <- c(skipped_keys, paste(model$model_id, country_iso3, sep = "|"))
      message(
        "  Skipping ", country_iso3,
        ": no overlapping, non-missing prediction pixels."
      )
      next
    }
    download_name <- paste0(
      country_iso3, "_", model$model_id,
      "_annual_predictions_", min(years), "_", max(years), ".tif"
    )
    staged_path <- file.path(model_directory, download_name)

    terra::writeRaster(
      national,
      staged_path,
      overwrite = TRUE,
      filetype = "GTiff",
      datatype = "FLT4S",
      NAflag = -9999,
      gdal = c(
        "COMPRESS=DEFLATE",
        "PREDICTOR=3",
        "TILED=YES",
        "BIGTIFF=IF_SAFER"
      )
    )
    validate_written_stack(
      staged_path, national, model$model_id, country_iso3, years
    )

    manifest_index <- manifest_index + 1L
    manifest_rows[[manifest_index]] <- data.frame(
      model_id = model$model_id,
      model_label = model$model_label,
      country_iso3 = country_iso3,
      country_name = country_name,
      first_year = min(years),
      last_year = max(years),
      n_layers = length(years),
      relative_path = file.path(
        "outputs", "country_prediction_rasters",
        model$model_id, download_name
      ),
      download_name = download_name,
      file_size_bytes = unname(file.info(staged_path)$size),
      md5 = unname(tools::md5sum(staged_path)),
      stringsAsFactors = FALSE
    )
  }
}

# Validate complete, unique model/country coverage before publishing the build.
if (!manifest_index) stop("No national prediction rasters contain valid pixels.", call. = FALSE)
manifest <- do.call(rbind, manifest_rows[seq_len(manifest_index)])
manifest <- manifest[order(manifest$model_id, manifest$country_iso3), ]
row.names(manifest) <- NULL
key <- paste(manifest$model_id, manifest$country_iso3, sep = "|")
expected_key <- as.vector(outer(
  MODEL_CATALOG$model_id,
  countries_wgs84$country_iso3,
  paste,
  sep = "|"
))
if (anyDuplicated(key) || length(setdiff(key, expected_key))) {
  stop("National raster manifest has duplicate or unexpected keys.", call. = FALSE)
}
missing_key <- setdiff(expected_key, key)
if (!setequal(missing_key, skipped_keys)) {
  stop("National raster manifest does not match the recorded all-NA skips.", call. = FALSE)
}
if (
  any(manifest$n_layers != length(EXPECTED_YEARS)) ||
    any(manifest$first_year != min(EXPECTED_YEARS)) ||
    any(manifest$last_year != max(EXPECTED_YEARS))
) {
  stop("National raster manifest has invalid temporal coverage.", call. = FALSE)
}
if (any(!nzchar(manifest$md5)) || any(manifest$file_size_bytes <= 0)) {
  stop("National raster manifest contains an invalid file checksum or size.", call. = FALSE)
}

manifest_path <- file.path(staging_root, "manifest.csv")
utils::write.csv(manifest, manifest_path, row.names = FALSE, na = "NA")

# Swap the fully validated directory into place, retaining recoverability on failure.
if (dir.exists(output_root) && !file.rename(output_root, backup_root)) {
  stop("Could not prepare the existing national raster directory for replacement.", call. = FALSE)
}
if (!file.rename(staging_root, output_root)) {
  if (dir.exists(backup_root)) file.rename(backup_root, output_root)
  stop("Could not publish the completed national raster directory.", call. = FALSE)
}
if (dir.exists(backup_root)) unlink(backup_root, recursive = TRUE)

message(
  "Done: wrote ", nrow(manifest), " national annual prediction rasters for ",
  length(unique(manifest$model_id)), " models and ",
  length(unique(manifest$country_iso3)), " countries to ", output_root, ". ",
  "Skipped ", length(skipped_keys), " all-NA model/country combination(s)."
)

}
