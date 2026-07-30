# Load shared constants and helper functions before constructing the app.
source(file.path("R", "config.R"), local = FALSE)
source(file.path("R", "helpers.R"), local = FALSE)

# Validate static spatial inputs once at process startup.
countries <- load_african_countries()
model_stacks <- load_model_stacks(check_values = TRUE)

# Cache one fixed display domain per model for consistent temporal comparison.
model_domains <- setNames(vector("list", nrow(MODEL_CATALOG)), MODEL_CATALOG$model_id)
for (i in seq_len(nrow(MODEL_CATALOG))) {
  model_domains[[MODEL_CATALOG$model_id[[i]]]] <- model_domain(
    model_stacks[[MODEL_CATALOG$model_id[[i]]]], MODEL_CATALOG$is_k13[[i]]
  )
}

# Load the precomputed country prediction grid once for profile charts.
country_metadata_state <- tryCatch(
  {
    data <- load_country_metadata(
      file.path("outputs", "country_prediction_metadata.csv"),
      countries
    )
    list(data = data, error = NULL)
  },
  error = function(error) list(data = NULL, error = conditionMessage(error))
)

# Load the precomputed national raster lookup once for direct file downloads.
country_raster_state <- tryCatch(
  {
    raster_root <- file.path("outputs", "country_prediction_rasters")
    data <- load_country_raster_manifest(
      file.path(raster_root, "manifest.csv"),
      raster_root,
      countries
    )
    list(data = data, error = NULL)
  },
  error = function(error) list(data = NULL, error = conditionMessage(error))
)

# Load the prepared observation table once and retain a readable startup error if invalid.
observation_state <- tryCatch(
  {
    data <- load_observation_data(file.path("data", "moldm_reorged.csv"))
    data <- link_observations_to_countries(data, countries)
    missing_coordinates <- attr(data, "missing_coordinate_count")
    if (missing_coordinates > 0) {
      message(
        "Observation data: ", missing_coordinates,
        " record(s) with missing coordinates will not be mapped."
      )
    }
    list(data = data, error = NULL)
  },
  error = function(error) list(data = NULL, error = conditionMessage(error))
)

# Named vectors give Shiny readable labels while retaining stable IDs as values.
model_choices <- stats::setNames(MODEL_CATALOG$model_id, MODEL_CATALOG$model_label)
country_choices <- c(
  "All Africa" = "ALL",
  stats::setNames(countries$country_iso3, countries$country_name)
)

# CARTO provides a transparent label-only layer that can sit above either basemap.
label_providers <- list(
  "CartoDB.PositronNoLabels" = leaflet::providers$CartoDB.PositronOnlyLabels,
  # bug here ... todo:
  "OpenStreetMap.Mapnik" = leaflet::providers$CartoDB.PositronOnlyLabels
)

# Apply the visual theme consistently to inputs, typography, and notifications.
theme <- bslib::bs_theme(
  version = 5,
  bg = "#F3EEED",
  fg = "#675957",
  primary = "#9D2123",
  secondary = "#D36F5E",
  base_font = bslib::font_google("DM Sans"),
  heading_font = bslib::font_google("DM Sans")
)

# The UI uses a compact control sidebar and a map that fills the remaining area.
ui <- shiny::fluidPage(
  theme = theme,
  shiny::tags$head(
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::includeCSS(file.path("www", "styles.css")),
    # Map PNG export is temporarily disabled while diagnosing cloud deployment.
    # shiny::includeScript(file.path("www", "html2canvas.min.js")),
    # shiny::includeScript(file.path("www", "html2canvas-browser-bridge.js")),
    # shiny::includeScript(file.path("www", "map-screenshot.js")),
    shiny::includeScript(file.path("www", "observation-slider.js"))
  ),
  shiny::div(
    class = "app-shell",
    shiny::tags$aside(
      class = "control-panel",
      shiny::div(
        class = "brand-block",
        shiny::div(class = "eyebrow", "MARC SE-AFRICA · MODEL EXPLORER"),
        shiny::h1("Molecular surveillance data & model predictions"),
        shiny::p("Explore modelled mutation prevalence across Africa, 2000–2028.")
      ),
      shiny::div(
        class = "controls",
        shiny::selectInput(
          "model", "Model", choices = model_choices, selected = "k13_all",
          width = "100%"
        ),
        shiny::sliderInput(
          "year", "Prediction year", min = 2000, max = 2028,
          value = 2026, step = 1, sep = "", width = "100%"
        ),
        shiny::actionButton(
          "toggle_data", "Show data",
          icon = shiny::icon("circle-dot"), class = "btn-data-toggle", width = "100%"
        ),
        shiny::conditionalPanel(
          condition = "input.toggle_data % 2 === 1",
          class = "observation-year-controls",
          shiny::sliderInput(
            "observation_years", "Observation years",
            min = OBSERVATION_YEAR_SENTINEL, max = OBSERVATION_MAX_YEAR,
            value = c(OBSERVATION_YEAR_SENTINEL, OBSERVATION_MAX_YEAR),
            step = 1, sep = "", width = "100%"
          )
        ),
        shiny::selectizeInput(
          "country", "Country profile", choices = country_choices,
          selected = "ALL", options = list(placeholder = "Choose a country"),
          width = "100%"
        ),
        shiny::uiOutput("country_profile_panel"),
        shiny::selectInput(
          "basemap", "Basemap",
          choices = c("Light map" = "CartoDB.PositronNoLabels", "Street map" = "OpenStreetMap.Mapnik"),
          selected = "CartoDB.PositronNoLabels", width = "100%"
        ),
        shiny::div(
          class = "map-label-control",
          shiny::checkboxInput(
            "labels_on_top", "Map labels on top", value = FALSE, width = "100%"
          )
        ),
        # shiny::actionButton(
        #   "download_map", "Save map as PNG",
        #   icon = shiny::icon("camera"), class = "btn-screenshot", width = "100%"
        # ),
        shiny::uiOutput("country_raster_download_ui")
      ) #,
      # shiny::div(
      #   class = "panel-footer",
      #   shiny::uiOutput("metadata_notice"),
      #   shiny::p("Country values are area-aware medians from the precomputed metadata file.")
      # )
    ),
    shiny::div(
      class = "map-panel",
      shiny::div(
        id = "map-shell",
        class = "map-shell",
        leaflet::leafletOutput("prediction_map", width = "100%", height = "100%"),
        shiny::uiOutput("map_status"),
        shiny::div(
          class = "map-info-controls",
          shiny::conditionalPanel(
            condition = "input.model === 'k13_all'",
            class = "map-info-k13",
            shiny::actionButton(
              "show_k13_info", "K13 aggregate",
              icon = shiny::icon("circle-info"),
              class = "map-info-button map-info-button--k13",
              title = "About the Kelch 13-aggregate model",
              `aria-label` = "About the Kelch 13-aggregate model"
            )
          ),
          shiny::actionButton(
            "show_dashboard_info", NULL,
            icon = shiny::icon("circle-info"),
            class = "map-info-button map-info-button--general",
            title = "About this dashboard",
            `aria-label` = "About this dashboard"
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  # Keep a small per-session LRU cache to avoid repeatedly reopening recent layers.
  raster_cache <- new.env(parent = emptyenv())
  cache_order <- character()
  cache_limit <- 4L

  # Resolve one precomputed national raster without performing geoprocessing.
  country_raster_download <- shiny::reactive({
    if (is.null(input$country) || identical(input$country, "ALL")) {
      return(list(data = NULL, error = NULL))
    }
    if (!is.null(country_raster_state$error)) {
      return(list(data = NULL, error = country_raster_state$error))
    }

    row <- country_raster_state$data[
      country_raster_state$data$model_id == input$model &
        country_raster_state$data$country_iso3 == input$country,
      ,
      drop = FALSE
    ]
    if (nrow(row) != 1L) {
      return(list(
        data = NULL,
        error = "National annual predictions are unavailable for this model and country."
      ))
    }
    if (!file.exists(row$absolute_path[[1]])) {
      return(list(
        data = NULL,
        error = "The national prediction raster file is no longer available."
      ))
    }
    list(data = row, error = NULL)
  })

  # Show an active download or a clear unavailable state only for country profiles.
  output$country_raster_download_ui <- shiny::renderUI({
    if (is.null(input$country) || identical(input$country, "ALL")) return(NULL)
    download <- country_raster_download()

    if (!is.null(download$error)) {
      return(shiny::div(
        class = "national-raster-download national-raster-download--unavailable",
        shiny::tags$button(
          type = "button",
          class = "btn btn-national-raster",
          disabled = "disabled",
          shiny::icon("download"),
          shiny::span("Download national annual predictions rasters")
        ),
        shiny::p(download$error)
      ))
    }

    shiny::div(
      class = "national-raster-download",
      shiny::downloadButton(
        "download_country_predictions",
        "Download national annual predictions rasters",
        class = "btn-national-raster"
      )
    )
  })

  # Copy the already-precomputed GeoTIFF directly into Shiny's download response.
  output$download_country_predictions <- shiny::downloadHandler(
    filename = function() {
      download <- country_raster_download()
      shiny::req(
        is.null(download$error),
        !is.null(download$data),
        nrow(download$data) == 1L
      )
      download$data$download_name[[1]]
    },
    content = function(file) {
      download <- country_raster_download()
      if (
        !is.null(download$error) ||
          is.null(download$data) ||
          nrow(download$data) != 1L
      ) {
        shiny::showNotification(
          if (is.null(download$error)) {
            "National annual predictions are unavailable."
          } else {
            download$error
          },
          type = "error",
          duration = 8
        )
        stop("National annual predictions are unavailable.", call. = FALSE)
      }
      source_path <- download$data$absolute_path[[1]]
      if (!file.exists(source_path) || !file.copy(source_path, file, overwrite = TRUE)) {
        shiny::showNotification(
          "The national prediction raster could not be downloaded.",
          type = "error",
          duration = 8
        )
        stop("Could not copy the national prediction raster.", call. = FALSE)
      }
    },
    contentType = "image/tiff"
  )

  # Resolve and, if necessary, reproject one model/year raster layer.
  get_raster_layer <- function(model_id, year) {
    key <- paste(model_id, year, sep = "|")
    if (exists(key, envir = raster_cache, inherits = FALSE)) {
      cache_order <<- c(setdiff(cache_order, key), key)
      return(get(key, envir = raster_cache, inherits = FALSE))
    }

    raster <- model_stacks[[model_id]]
    years <- extract_layer_years(names(raster))
    layer_index <- which(years == year)
    if (length(layer_index) != 1L) {
      stop("Year ", year, " does not match exactly one layer for ", model_id, ".", call. = FALSE)
    }
    layer <- raster[[layer_index]]
    ranges <- terra::minmax(layer)
    if (!all(is.finite(ranges))) stop("The selected raster layer contains no valid values.", call. = FALSE)
    if (!terra::is.lonlat(layer)) {
      layer <- terra::project(layer, "EPSG:4326", method = "bilinear")
    }

    assign(key, layer, envir = raster_cache)
    cache_order <<- c(cache_order, key)
    while (length(cache_order) > cache_limit) {
      remove(list = cache_order[[1]], envir = raster_cache)
      cache_order <<- cache_order[-1]
    }
    layer
  }

  # Expose the selected catalog row to all dependent reactives and observers.
  active_model <- shiny::reactive({
    shiny::req(input$model)
    model_row(input$model)
  })

  # Interpret the action-button count as a persistent Show data / Hide data toggle.
  data_visible <- shiny::reactive({
    toggle_count <- if (is.null(input$toggle_data)) 0L else input$toggle_data
    toggle_count %% 2L == 1L
  })

  shiny::observeEvent(input$toggle_data, {
    visible <- data_visible()
    shiny::updateActionButton(
      session, "toggle_data",
      label = if (visible) "Hide data" else "Show data",
      icon = shiny::icon(if (visible) "circle-xmark" else "circle-dot")
    )
    if (visible && !is.null(observation_state$error)) {
      shiny::showNotification(observation_state$error, type = "error", duration = NULL)
    }
  }, ignoreInit = TRUE)

  # Filter prepared records independently of the selected prediction year.
  active_observations <- shiny::reactive({
    shiny::req(data_visible(), is.null(observation_state$error), input$observation_years)
    years <- as.integer(input$observation_years)
    observations <- observation_state$data
    keep <- observations$model == input$model &
      is.finite(observations$Longitude) & is.finite(observations$Latitude) &
      observations$year <= years[[2]]
    if (years[[1]] != OBSERVATION_YEAR_SENTINEL) {
      keep <- keep & observations$year >= years[[1]]
    }
    observations[keep, , drop = FALSE]
  })

  # Redraw non-interactive national borders above the active prediction raster.
  add_country_borders <- function(proxy) {
    proxy |>
      leaflet::clearGroup("National borders") |>
      leaflet::addPolygons(
        data = countries,
        group = "National borders",
        color = "#675957",
        weight = 1,
        opacity = 0.9,
        fill = FALSE,
        options = leaflet::pathOptions(
          pane = "border-pane",
          interactive = FALSE
        )
      )
  }

  # Draw the active country above the standard national-border layer.
  add_selected_country_border <- function(proxy, country_iso3) {
    proxy <- proxy |> leaflet::clearGroup("Selected country")
    if (identical(country_iso3, "ALL")) return(proxy)

    selected <- countries[countries$country_iso3 == country_iso3, ]
    if (nrow(selected) != 1L) return(proxy)
    proxy |>
      leaflet::addPolygons(
        data = selected,
        group = "Selected country",
        color = "#9D2123",
        weight = 4,
        opacity = 1,
        fill = FALSE,
        options = leaflet::pathOptions(
          pane = "selected-border-pane",
          interactive = FALSE
        )
      )
  }

  # Build an unrestricted world map, initially centred on Africa.
  output$prediction_map <- leaflet::renderLeaflet({
    leaflet::leaflet(options = leaflet::leafletOptions(
      worldCopyJump = TRUE, preferCanvas = TRUE
    )) |>
      leaflet::addMapPane("prediction-pane", zIndex = 250) |>
      leaflet::addMapPane("border-pane", zIndex = 410) |>
      leaflet::addMapPane("selected-border-pane", zIndex = 420) |>
      leaflet::addMapPane("labels", zIndex = 416) |>
      leaflet::addMapPane("observation-pane", zIndex = 440) |>
      leaflet::addProviderTiles(
        leaflet::providers$CartoDB.PositronNoLabels,
        group = "Basemap"
      ) |>
      leaflet::setView(
        lng = INITIAL_MAP_VIEW[["lng"]],
        lat = INITIAL_MAP_VIEW[["lat"]],
        zoom = INITIAL_MAP_VIEW[["zoom"]]
      ) |>
      leaflet::addScaleBar(position = "bottomleft", options = leaflet::scaleBarOptions(imperial = FALSE))
  })

  # Replace only the basemap; the street option explicitly uses OSM Mapnik.
  shiny::observeEvent(input$basemap, {
    provider <- switch(
      input$basemap,
      "OpenStreetMap.Mapnik" = leaflet::providers$OpenStreetMap.Mapnik,
      leaflet::providers$CartoDB.PositronNoLabels
    )
    leaflet::leafletProxy("prediction_map") |>
      leaflet::clearGroup("Basemap") |>
      leaflet::addProviderTiles(provider, group = "Basemap")
  }, ignoreInit = TRUE)

  # Optionally redraw a transparent place-label layer above the prediction raster.
  shiny::observeEvent(list(input$labels_on_top, input$basemap), {
    proxy <- leaflet::leafletProxy("prediction_map") |>
      leaflet::clearGroup("Map labels")

    if (isTRUE(input$labels_on_top)) {
      provider <- label_providers[[input$basemap]]
      proxy |>
        leaflet::addProviderTiles(
          provider,
          group = "Map labels",
          options = leaflet::providerTileOptions(pane = "labels", zIndex = 416)
        )
    }
  }, ignoreInit = TRUE)

  # Replace the raster, legend, and national borders when model or year changes.
  shiny::observeEvent(list(input$model, input$year), {
    model <- active_model()
    year <- as.integer(input$year)

    tryCatch(
      shiny::withProgress(message = "Loading prediction surface", value = 0.2, {
        layer <- get_raster_layer(model$model_id, year)
        shiny::incProgress(0.35, detail = "Preparing colours")
        domain <- model_domains[[model$model_id]]
        palette <- make_palette(domain, model$is_k13)
        legend <- legend_html(
          model$model_label, model$legend_note, domain, palette, model$is_k13
        )

        proxy <- leaflet::leafletProxy("prediction_map") |>
          leaflet::clearGroup("Prediction") |>
          leaflet::removeControl("prediction-legend") |>
          leaflet::addRasterImage(
            layer,
            colors = palette,
            opacity = 0.82,
            project = TRUE,
            method = "bilinear",
            group = "Prediction",
            layerId = "active-prediction",
            maxBytes = 24 * 1024^2,
            options = leaflet::gridOptions(pane = "prediction-pane")
          ) |>
          leaflet::addControl(
            html = htmltools::HTML(legend), position = "bottomright",
            layerId = "prediction-legend"
          )

        shiny::incProgress(0.35, detail = "Updating national borders")
        add_country_borders(proxy)
      }),
      error = function(error) {
        shiny::showNotification(conditionMessage(error), type = "error", duration = NULL)
      }
    )
  }, ignoreInit = FALSE)

  # Replace all map observations using the standard prevalence-coloured styling.
  shiny::observe({
    visible <- data_visible()
    model <- active_model()
    proxy <- leaflet::leafletProxy("prediction_map") |>
      leaflet::clearGroup("Observations") |>
      leaflet::removeControl("observation-size-legend")

    if (!visible || !is.null(observation_state$error)) return(invisible(NULL))

    points <- active_observations()
    all_model_points <- observation_state$data[
      observation_state$data$model == model$model_id &
        is.finite(observation_state$data$Longitude) &
        is.finite(observation_state$data$Latitude),
      , drop = FALSE
    ]
    if (!nrow(points) || !nrow(all_model_points)) return(invisible(NULL))

    domain <- model_domains[[model$model_id]]
    palette <- make_palette(domain, model$is_k13)
    size_scale <- observation_size_scale(all_model_points$Tested)

    point_order <- order(
      ifelse(is.finite(points$Tested), points$Tested, -Inf),
      decreasing = TRUE
    )
    points <- points[point_order, , drop = FALSE]
    popups <- lapply(seq_len(nrow(points)), function(index) {
      observation_popup_html(points[index, , drop = FALSE])
    })

    proxy |>
      leaflet::addCircleMarkers(
        data = points,
        lng = ~Longitude,
        lat = ~Latitude,
        radius = size_scale$radius(points$Tested),
        layerId = paste0("observation-", seq_len(nrow(points))),
        group = "Observations",
        stroke = TRUE,
        color = "#F3EEED",
        weight = 1.25,
        opacity = 1,
        fillColor = palette(points$Prevalence),
        fillOpacity = 0.9,
        popup = popups,
        popupOptions = leaflet::popupOptions(maxWidth = 340, maxHeight = 360),
        options = leaflet::pathOptions(pane = "observation-pane")
      ) |>
      leaflet::addControl(
        html = htmltools::HTML(observation_size_legend_html(size_scale)),
        position = "bottomright",
        layerId = "observation-size-legend"
      )
  })

  # Zoom to a country or return to the standard Africa-centred camera.
  shiny::observeEvent(input$country, {
    proxy <- leaflet::leafletProxy("prediction_map")
    if (identical(input$country, "ALL")) {
      add_selected_country_border(proxy, input$country) |>
        leaflet::setView(
          lng = INITIAL_MAP_VIEW[["lng"]],
          lat = INITIAL_MAP_VIEW[["lat"]],
          zoom = INITIAL_MAP_VIEW[["zoom"]]
        )
    } else {
      selected <- countries[countries$country_iso3 == input$country, ]
      shiny::req(nrow(selected) == 1L)
      bounds <- sf::st_bbox(selected)
      add_selected_country_border(proxy, input$country) |>
        leaflet::fitBounds(bounds[["xmin"]], bounds[["ymin"]], bounds[["xmax"]], bounds[["ymax"]])
    }
  }, ignoreInit = TRUE)

  # Assemble country predictions and the median prediction across included countries.
  country_profile_data <- shiny::reactive({
    shiny::req(!identical(input$country, "ALL"), is.null(country_metadata_state$error))
    model_metadata <- country_metadata_state$data[
      country_metadata_state$data$model_id == input$model,
      , drop = FALSE
    ]
    africa <- stats::aggregate(
      model_metadata$median_prediction,
      by = list(year = model_metadata$year),
      FUN = stats::median,
      na.rm = TRUE
    )
    names(africa)[[2]] <- "median_prediction"

    list(
      country = model_metadata[
        model_metadata$country_iso3 %in% input$country,
        c("year", "median_prediction"),
        drop = FALSE
      ],
      africa = africa[order(africa$year), , drop = FALSE]
    )
  })

  # Use the active map-data filter for hollow observations in the profile chart.
  country_profile_observations <- shiny::reactive({
    if (
      identical(input$country, "ALL") ||
        !data_visible() ||
        !is.null(observation_state$error)
    ) {
      return(data.frame())
    }
    points <- active_observations()
    points[
      points$country_iso3 %in% input$country &
        is.finite(points$Prevalence) &
        is.finite(points$Tested) &
        points$Tested > 0,
      ,
      drop = FALSE
    ]
  })

  output$country_profile_panel <- shiny::renderUI({
    if (identical(input$country, "ALL")) return(NULL)
    selected <- countries[countries$country_iso3 == input$country, ]
    shiny::req(nrow(selected) == 1L)

    if (!is.null(country_metadata_state$error)) {
      return(shiny::div(
        class = "country-profile",
        shiny::h2(selected$country_name),
        shiny::p(class = "country-profile__empty", country_metadata_state$error)
      ))
    }

    profile <- country_profile_data()
    profile_observations <- country_profile_observations()
    if (!nrow(profile$country) || !any(is.finite(profile$country$median_prediction))) {
      return(shiny::div(
        class = "country-profile",
        shiny::h2(selected$country_name),
        shiny::p(
          class = "country-profile__empty",
          "No model predictions are available for this marker."
        )
      ))
    }

    shiny::div(
      class = "country-profile",
      shiny::div(
        class = "country-profile__heading",
        shiny::h2(selected$country_name),
        shiny::span("Median model prediction")
      ),
      shiny::div(
        class = "country-profile__legend",
        shiny::span(
          class = "country-profile__legend-item is-country",
          shiny::span(), selected$country_name
        ),
        shiny::span(
          class = "country-profile__legend-item is-africa",
          shiny::span(), "Africa"
        ),
        if (nrow(profile_observations)) {
          shiny::span(
            class = "country-profile__legend-item is-observation",
            shiny::span(), "Observations"
          )
        }
      ),
      shiny::plotOutput("country_profile_plot", height = "190px"),
      shiny::p(
        class = "country-profile__note",
        "Lines are predictions; uniform hollow circles are filtered observations."
      )
    )
  })

  output$country_profile_plot <- shiny::renderPlot({
    profile <- country_profile_data()
    profile_observations <- country_profile_observations()
    shiny::req(nrow(profile$country))
    model <- active_model()
    years <- sort(unique(c(profile$country$year, profile$africa$year)))
    country_values <- profile$country$median_prediction[
      match(years, profile$country$year)
    ]
    africa_values <- profile$africa$median_prediction[
      match(years, profile$africa$year)
    ]
    y_max <- if (isTRUE(model$is_k13)) 0.6 else 1
    y_breaks <- if (isTRUE(model$is_k13)) {
      seq(0, 0.6, by = 0.1)
    } else {
      seq(0, 1, by = 0.25)
    }
    x_range <- range(years)
    if (nrow(profile_observations)) {
      x_range <- range(c(x_range, profile_observations$year), na.rm = TRUE)
    }

    graphics::par(
      mar = c(3.2, 3.8, 0.5, 0.7),
      mgp = c(2.1, 0.55, 0),
      tcl = -0.25,
      family = "sans",
      cex.axis = 0.72,
      cex.lab = 0.76
    )
    graphics::plot(
      x_range, c(0, y_max),
      type = "n", xlab = "Year", ylab = "Model prevalence",
      axes = FALSE, xaxs = "i", yaxs = "i"
    )
    graphics::abline(h = y_breaks, col = "#E6D5D2", lwd = 0.8)
    graphics::axis(
      1, at = pretty(range(years), n = 4),
      col = "#BDA7A3", col.axis = "#675957"
    )
    graphics::axis(
      2, at = y_breaks,
      labels = paste0(round(y_breaks * 100), "%"),
      las = 1, col = "#BDA7A3", col.axis = "#675957"
    )
    graphics::lines(years, africa_values, col = "#9B8D8A", lwd = 2)
    graphics::lines(years, country_values, col = "#9D2123", lwd = 2.4)

    if (nrow(profile_observations)) {
      graphics::points(
        profile_observations$year,
        profile_observations$Prevalence,
        pch = 21,
        cex = 0.58,
        col = "#675957",
        bg = NA,
        lwd = 0.65
      )
    }
  }, bg = "transparent", res = 120)

  # Keep the floating model/year status synchronized with the active controls.
  output$map_status <- shiny::renderUI({
    model <- active_model()
    shiny::div(
      class = "map-status",
      shiny::span(class = "map-status__dot"),
      shiny::strong(model$model_label),
      shiny::span(" · ", as.integer(input$year))
    )
  })

  # Open the general dashboard guide from the map information control.
  shiny::observeEvent(input$show_dashboard_info, {
    publication_link <- shiny::tags$a(
      "(Harrison et al., 2026)",
      href = "https://doi.org/10.64898/2026.03.03.26347488",
      target = "_blank", rel = "noopener noreferrer"
    )
    model_items <- lapply(
      MODEL_CATALOG$model_label,
      function(label) shiny::tags$li(label)
    )

    shiny::showModal(shiny::modalDialog(
      title = "MARC SE-Africa molecular surveillance model and data dashboard",
      shiny::div(
        class = "dashboard-info-modal",
        shiny::p(
          "Use the dashboard to explore the models described in ",
          shiny::tags$i("Estimating the changing prevalence of molecular markers of artemisinin partial resistance in Plasmodium falciparum malaria in Sub-Saharan Africa"),
          publication_link,
          ". There are ten spatiotemporal models in the dashboard:"
        ),
        shiny::tags$ul(class = "dashboard-info-modal__models", model_items),
        shiny::h3("In the toolbar"),
        shiny::tags$ol(
          shiny::tags$li("Select the model to view from the drop-down menu."),
          shiny::tags$li("Select the model prediction year to show from the slider."),
          shiny::tags$li(
            "Select “Show data” to map the molecular surveillance data the models were fitted to.",
            shiny::tags$ul(
              shiny::tags$li("Click on data points in the map to see further detail about the data.")
            )
          ),
          shiny::tags$li(
            "Select a country under the “Country profile” drop-down menu to zoom the map and view the country-level model summary."
          ),
          shiny::tags$li("Control the basemap and location labelling."),
            # shiny::tags$li("Save the map currently shown as a .png."),
          shiny::tags$li(
            "When a country profile is selected, download its annual prediction rasters for the active model."
          )
        ),
        shiny::p(
          "The data informing the models are from the ",
          shiny::tags$a(
            "IDDO/WWARN Molecular Surveyor database",
            href = "https://surveyor.iddo.org",
            target = "_blank", rel = "noopener noreferrer"
          ),
          " and the ",
          shiny::tags$a(
            "MARC SE-Africa antimalarial resistance dashboard",
            href = "https://doi.org/10.1371/journal.pdig.0000743",
            target = "_blank", rel = "noopener noreferrer"
          ),
          " and can be downloaded from those sources. The model prediction surfaces are available on ",
          shiny::tags$a(
            "Zenodo",
            href = "https://zenodo.org/records/19049858",
            target = "_blank", rel = "noopener noreferrer"
          ),
          "."
        )
      ),
      size = "l",
      easyClose = TRUE,
      footer = shiny::modalButton("Close")
    ))
  })

  # Explain the marker composition of the aggregate Kelch 13 model.
  shiny::observeEvent(input$show_k13_info, {
    shiny::showModal(shiny::modalDialog(
      title = "ART-associated Kelch 13 markers aggregate model",
      shiny::div(
        class = "dashboard-info-modal",
        shiny::p(
          "Markers were included in the model according to the ",
          shiny::tags$a(
            "WHO Compendium of molecular markers for antimalarial drug resistance",
            href = "https://www.who.int/tools/compendium-of-molecular-markers-for-antimalarial-drug-resistance",
            target = "_blank", rel = "noopener noreferrer"
          ),
          "."
        ),
        shiny::tags$ul(
          shiny::tags$li(
            shiny::tags$strong("Validated: "),
            "F446I, N458Y, C469Y, M476I, Y493H, G533S, R539T, I543T, P553L, R561H, P574L, C580Y, R622I, A675V"
          ),
          shiny::tags$li(
            shiny::tags$strong("Candidate: "),
            "E252Q, P441L, C469F, N537I, G538V, V568G"
          ),
          shiny::tags$li(
            "(“Potential” markers are excluded due to less evidence of association with ART-R/low prevalence.)"
          )
        ),
        shiny::p(
          "Where all codons >440 were sequenced and no validated or candidate mutations were identified, testing is shown in the map as ",
          shiny::tags$q("Any WHO-listed"),
          ", with Present = 0."
        )
      ),
      size = "l",
      easyClose = TRUE,
      footer = shiny::modalButton("Close")
    ))
  })

  # Map PNG export is temporarily disabled while diagnosing cloud deployment.
  # shiny::observeEvent(input$screenshot_error, {
  #   shiny::showNotification(input$screenshot_error, type = "error", duration = 8)
  # })
}

shiny::shinyApp(ui, server)
