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

The app uses public basemap tiles and Google Fonts, so those visual features require an internet connection. Map PNG export and its bundled `html2canvas` dependency are temporarily disabled while cloud deployment is being diagnosed.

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
Rscript R_preamble/precompute_country_metadata.R
```

This validates every model stack and writes `outputs/country_prediction_metadata.csv`. It calculates an area-weighted median using the fraction of each boundary cell covered by the country. Algeria, Egypt, Libya, Morocco, Tunisia, and Western Sahara are deliberately excluded from both the output and the dashboard boundary layer. The calculation reads large raster stacks and can take several minutes.

The existing CSV is replaced only after the new output has been fully calculated and validated.

## Run the dashboard

From the project root:

```r
shiny::runApp()
```

The dashboard validates all raster stacks and the country-metadata CSV at startup. If the CSV is missing or invalid, predictions still render, but country tooltips report that no prediction is available and the sidebar shows the preprocessing command.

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
export CONNECT_APP_NAME="marcse-dashboard"       # stable ID reused on redeploys
export CONNECT_APP_TITLE="MARC SE-Africa molecular surveillance model and data dashboard"
export CONNECT_VANITY_URL="marcse-dashboard"     # e.g. https://connect.example.org/marcse-dashboard/
```

Then, from the project root:

```sh
Rscript R_preamble/deploy_app.R
```

The script registers the server/account with `rsconnect` if needed, deploys `app.R` along with `data/` and `outputs/` (the precomputed rasters and CSVs the app reads at startup), and — if `CONNECT_VANITY_URL` is set and available — assigns that path via `connectapi`, since `rsconnect` itself has no vanity URL support. If the requested path is already taken, the deploy still succeeds; the script just leaves the existing content URL unchanged and tells you so.

`.rscignore` excludes `R_preamble/`, `R/edit_data.R`, `README.md`, and `PROMPT.md` from the deployment bundle, since none of them are needed by the running app.
