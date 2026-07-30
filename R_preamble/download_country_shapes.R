#!/usr/bin/env Rscript

# Download and prepare the Natural Earth country boundaries used by the app.
#
# Run from any working directory:
#   Rscript R_preamble/download_country_shapes.R
#
# rnaturalearth is needed only for this preprocessing step. The deployed app
# reads the resulting shapefile with sf and does not need rnaturalearth or
# rnaturalearthdata at runtime.

script_argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (!length(script_argument)) stop("Could not determine the script path.", call. = FALSE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]), mustWork = TRUE)
project_root <- dirname(dirname(script_path))
setwd(project_root)

source(file.path("R", "config.R"), local = FALSE)
source(file.path("R", "helpers.R"), local = FALSE)
assert_packages(c("sf", "rnaturalearth"))

output_directory <- dirname(COUNTRY_SHAPE_PATH)
staging_directory <- tempfile("country_shps_", tmpdir = dirname(output_directory))
backup_directory <- paste0(output_directory, ".bak")

if (file.exists(output_directory) && !dir.exists(output_directory)) {
  stop("The output path exists but is not a directory: ", output_directory, call. = FALSE)
}
if (file.exists(backup_directory)) {
  stop(
    "A previous backup still exists at ", backup_directory,
    ". Inspect or remove it before rebuilding.",
    call. = FALSE
  )
}
if (!dir.create(staging_directory, recursive = TRUE)) {
  stop("Could not create staging directory: ", staging_directory, call. = FALSE)
}

on.exit({
  if (dir.exists(staging_directory)) unlink(staging_directory, recursive = TRUE)
  if (dir.exists(backup_directory) && !dir.exists(output_directory)) {
    file.rename(backup_directory, output_directory)
  }
}, add = TRUE)

message("Downloading Natural Earth 1:50m country boundaries...")
source_countries <- rnaturalearth::ne_download(
  scale = 50,
  type = "countries",
  category = "cultural",
  load = TRUE,
  returnclass = "sf"
)
if (is.null(source_countries) || !inherits(source_countries, "sf")) {
  stop("Natural Earth country-boundary download failed.", call. = FALSE)
}
names(source_countries) <- tolower(names(source_countries))
source_countries <- source_countries[source_countries$continent == "Africa", ]
countries <- prepare_african_countries(source_countries)

# Shapefile field names are limited to ten characters; use short names on disk.
shapefile_countries <- countries
shapefile_countries$iso3 <- shapefile_countries$country_iso3
shapefile_countries$country <- shapefile_countries$country_name
shapefile_countries <- shapefile_countries[c("iso3", "country", "geometry")]

staged_path <- file.path(staging_directory, basename(COUNTRY_SHAPE_PATH))
sf::st_write(
  shapefile_countries,
  staged_path,
  driver = "ESRI Shapefile",
  delete_layer = TRUE,
  quiet = TRUE
)

required_extensions <- c(".shp", ".shx", ".dbf", ".prj")
staged_stem <- tools::file_path_sans_ext(staged_path)
missing_components <- paste0(staged_stem, required_extensions)
missing_components <- missing_components[!file.exists(missing_components)]
if (length(missing_components)) {
  stop(
    "Written shapefile is missing component(s): ",
    paste(basename(missing_components), collapse = ", "),
    call. = FALSE
  )
}

written <- load_african_countries(staged_path)
if (
  nrow(written) != nrow(countries) ||
    !identical(written$country_iso3, countries$country_iso3) ||
    !identical(written$country_name, countries$country_name)
) {
  stop("Written country shapefile failed validation.", call. = FALSE)
}

if (dir.exists(output_directory) && !file.rename(output_directory, backup_directory)) {
  stop("Could not prepare the existing country shape directory for replacement.", call. = FALSE)
}
if (!file.rename(staging_directory, output_directory)) {
  if (dir.exists(backup_directory)) file.rename(backup_directory, output_directory)
  stop("Could not publish the completed country shapefile.", call. = FALSE)
}
if (dir.exists(backup_directory)) unlink(backup_directory, recursive = TRUE)

message(
  "Done: wrote ", nrow(written), " country boundaries to ", COUNTRY_SHAPE_PATH, "."
)
