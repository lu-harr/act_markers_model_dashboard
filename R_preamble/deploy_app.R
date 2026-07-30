#!/usr/bin/env Rscript

# Deploy the Shiny dashboard to Posit Connect using rsconnect, and
# optionally assign it a memorable vanity (custom) URL.
#
# Run this locally from the project root with:
#   Rscript R_preamble/deploy_app.R
#
# rsconnect handles the deployment itself, but it has no support for
# vanity URLs (that's an admin-level Content Settings feature). The
# optional 'connectapi' package talks directly to the Connect Server API
# for that step, so it's only required if CONNECT_VANITY_URL is set.
#
# Configuration is read from environment variables so credentials are
# never hard-coded or committed to version control. Set these before
# running (e.g. in an untracked .Renviron, a CI secret store, or your
# shell session):
#
#   CONNECT_SERVER       Base URL of your Posit Connect server, e.g.
#                        "https://connect.example.org"
#   CONNECT_API_KEY      API key for the account that should own/update
#                        this deployment.
#   CONNECT_APP_NAME     (optional) stable app identifier used to find
#                        and update the same deployment on repeat runs.
#                        Defaults to "marcse-dashboard".
#   CONNECT_APP_TITLE    (optional) human-readable title shown in Connect.
#   CONNECT_ACCOUNT_NAME (optional) local rsconnect account name to
#                        register. Defaults to a name derived from
#                        CONNECT_SERVER.
#   CONNECT_VANITY_URL   (optional) custom URL path to assign to the
#                        content, e.g. "marcse-dashboard". Leave unset to
#                        skip vanity URL assignment and keep whatever
#                        Connect already has (a GUID-based URL on first
#                        deploy).

source(file.path("R", "config.R"), local = FALSE)
source(file.path("R", "helpers.R"), local = FALSE)
assert_packages(c("rsconnect"))

# ---- Read and validate deployment configuration ------------------------

project_root <- getwd()

server_url <- Sys.getenv("CONNECT_SERVER", unset = NA)
api_key <- Sys.getenv("CONNECT_API_KEY", unset = NA)
if (is.na(server_url) || !nzchar(server_url)) {
  stop(
    "Set CONNECT_SERVER to your Posit Connect server URL before deploying.",
    call. = FALSE
  )
}
if (is.na(api_key) || !nzchar(api_key)) {
  stop(
    "Set CONNECT_API_KEY to a valid Posit Connect API key before deploying.",
    call. = FALSE
  )
}

app_name <- Sys.getenv("CONNECT_APP_NAME", unset = "marcse-dashboard")
app_title <- Sys.getenv(
  "CONNECT_APP_TITLE",
  unset = "MARC SE-Africa molecular surveillance model and data dashboard"
)
vanity_path_input <- Sys.getenv("CONNECT_VANITY_URL", unset = NA)

# The app reads these directly at startup; deploying without them would
# just produce a dashboard that fails immediately on Connect.
required_paths <- c(
  "app.R",
  file.path("data", "moldm_reorged.csv"),
  COUNTRY_SHAPE_PATH,
  file.path("outputs", "country_prediction_metadata.csv"),
  file.path("outputs", "country_prediction_rasters", "manifest.csv")
)
missing_paths <- required_paths[!file.exists(required_paths)]
if (length(missing_paths)) {
  stop(
    "Cannot deploy: missing required file(s): ",
    paste(missing_paths, collapse = ", "),
    ". Run the R_preamble precomputation scripts first.",
    call. = FALSE
  )
}

# ---- Register the server and account non-interactively -----------------

# Derive a stable, reusable name so repeat runs find the same rsconnect
# server/account registration instead of duplicating or prompting for one.
server_name <- gsub("[^A-Za-z0-9]+", "-", sub("^https?://", "", server_url))
server_name <- gsub("-+$", "", server_name)
account_name <- Sys.getenv("CONNECT_ACCOUNT_NAME", unset = server_name)

known_servers <- tryCatch(rsconnect::servers(local = TRUE), error = function(error) NULL)
if (is.null(known_servers) || !(server_name %in% known_servers$name)) {
  message("Registering Posit Connect server: ", server_url)
  rsconnect::addServer(url = server_url, name = server_name, quiet = TRUE)
}

known_accounts <- tryCatch(
  rsconnect::accounts(server = server_name),
  error = function(error) NULL
)
if (is.null(known_accounts) || !nrow(known_accounts)) {
  message("Registering Posit Connect account for deployment.")
  rsconnect::connectApiUser(
    account = account_name,
    server = server_name,
    apiKey = api_key,
    quiet = TRUE
  )
}

# ---- Deploy --------------------------------------------------------------

message("Deploying '", app_title, "' (", app_name, ") to ", server_url, "...")
rsconnect::deployApp(
  appDir = project_root,
  appName = app_name,
  appTitle = app_title,
  account = account_name,
  server = server_name,
  forceUpdate = TRUE,
  launch.browser = FALSE,
  logLevel = "normal"
)
message("Deployment complete.")

# ---- Optionally assign a vanity (custom) URL -----------------------------
# rsconnect has no vanity-URL support (see the rsconnect and connectapi
# reference docs); connectapi talks directly to the Connect Server API's
# content vanity endpoint for this admin-level setting.
if (!is.na(vanity_path_input) && nzchar(vanity_path_input)) {
  if (!requireNamespace("connectapi", quietly = TRUE)) {
    stop(
      "CONNECT_VANITY_URL was set but the 'connectapi' package is not installed. ",
      "Install it with install.packages(\"connectapi\") to assign vanity URLs.",
      call. = FALSE
    )
  }

  # Look up the GUID Connect assigned to this deployment by matching on the
  # stable app name, rather than trying to parse it out of a returned URL.
  deployed_apps <- rsconnect::applications(account = account_name, server = server_name)
  matched_app <- deployed_apps[deployed_apps$name == app_name, , drop = FALSE]
  if (!nrow(matched_app)) {
    stop(
      "Deployed successfully, but could not find '", app_name,
      "' on the server afterwards to assign a vanity URL.",
      call. = FALSE
    )
  }
  content_guid <- as.character(matched_app$id[[1]])

  vanity_path <- paste0("/", gsub("^/+|/+$", "", vanity_path_input), "/")
  client <- connectapi::connect(server = server_url, api_key = api_key)

  if (connectapi::vanity_is_available(client, vanity_path)) {
    content <- connectapi::content_item(client, content_guid)
    connectapi::set_vanity_url(content, vanity_path)
    message("Vanity URL set: ", sub("/+$", "", server_url), vanity_path)
  } else {
    message(
      "Vanity URL '", vanity_path, "' is already in use or reserved; ",
      "leaving the current content URL unchanged. Choose a different ",
      "CONNECT_VANITY_URL, or reassign it manually from the content's ",
      "Access settings in Connect."
    )
  }
}
