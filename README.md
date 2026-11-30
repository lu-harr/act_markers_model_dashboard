# ACT molecular markers model dashboard

\~ Courtesy of ChatGPT 5.6 \~

An R Shiny and Leaflet dashboard for exploring predictions described in the ten spatiotemporal models of molecular markers of artemisinin and ACT partner drug resistance/reduced susceptibility/drug pressure described in Harrison et al. (<https://doi.org/10.64898/2026.03.03.26347488>).

## Requirements

Use R 4.1 or newer. Install the required packages once:

```r
install.packages(c(
  "shiny", "bslib", "leaflet", "terra", "sf",
  "viridisLite", "htmltools", "dplyr"
))

# for IDDO blue-red palette
devtools::install_github("lu-harr/iddoPal")
```

The app uses public basemap tiles, so the map requires an internet connection. Map PNG export and its bundled `html2canvas` dependency are temporarily disabled while cloud deployment is being diagnosed.

## Download country boundaries

Country boundaries are precomputed so the deployed app does not depend on
`rnaturalearth` or `rnaturalearthdata`. To rebuild them, install the
preprocessing-only package and run:

```r
install.packages("rnaturalearth")
```

```sh
Rscript R_preamble/download_country_shapes.R
```

This downloads the Natural Earth 1:50m countries and writes the filtered
African boundaries to `data/country_shps/`.

## Precompute country summaries

From the project root, run:

```sh
Rscript R/precompute_country_metadata.R
```

This validates every model stack and writes `outputs/country_prediction_metadata.csv`. It calculates an area-weighted median using the fraction of each boundary cell covered by the country. Algeria, Egypt, Libya, Morocco, Tunisia, and Western Sahara are deliberately excluded from both the output and the dashboard boundary layer. The calculation reads large raster stacks and can take several minutes.

The existing CSV is replaced only after the new output has been fully calculated and validated.

## Run the dashboard

From the project root:

```r
shiny::runApp()
```

At startup, the dashboard checks model raster structure (layer count, years, CRS, and values-present metadata) without scanning every raster cell. It loads the precomputed country metadata and national raster manifest. If the country metadata is missing or invalid, map predictions still render, but country profiles show the validation error.

## Check the deployment bundle

Before publishing, run the full data checks from the project root:

```sh
Rscript R_preamble/check_deployment.R
```

This scans every model raster for valid values, confirms model raster geometry is consistent, validates the country metadata grid and national raster manifest, checks that all referenced files are present and the recorded file sizes match, and verifies each national raster checksum. It validates the existing precomputed outputs; it does not regenerate them. The full raster value scan can take several minutes.

## Deploy to Posit Connect

`R_preamble/deploy_app.R` deploys the app with `rsconnect` and, optionally, assigns it a vanity (custom) URL. Install `rsconnect` (and `connectapi`, only if you want a vanity URL) once:

```r
install.packages(c("rsconnect", "connectapi"))
```

Set credentials via environment variables rather than hard-coding them (e.g. in an untracked `.Renviron`):

```sh
export CONNECT_SERVER="https://connect.example.org"
export CONNECT_API_KEY="..."

# Optional
export CONNECT_APP_NAME="act-marker-model-explorer"       # stable ID reused on redeploys
export CONNECT_APP_TITLE="ACT Marker Model Explorer"
export CONNECT_VANITY_URL="act-marker-model-explorer"     # e.g. https://connect.example.org/act-marker-model-explorer/
```

Then, from the project root:

```sh
Rscript R_preamble/deploy_app.R
```

The script registers the server/account with `rsconnect` if needed, deploys `app.R` along with `data/` and `outputs/` (the precomputed rasters and CSVs the app reads at startup), and — if `CONNECT_VANITY_URL` is set and available — assigns that path via `connectapi`, since `rsconnect` itself has no vanity URL support. If the requested path is already taken, the deploy still succeeds; the script just leaves the existing content URL unchanged and tells you so.

`.rscignore` excludes `R_preamble/`, `R/edit_data.R`, `README.md`, and `PROMPT.md` from the deployment bundle, since none of them are needed by the running app. Run the deployment check locally before publishing; the check script itself is excluded from the bundle.
