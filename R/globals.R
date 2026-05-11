# R/globals.R
# Packages, app-level constants, and small helpers.
# Sourced once by app.R before any module is loaded.

# ------------------------------------------------------------
# Package check and load
# ------------------------------------------------------------
required_packages <- c(
  "shiny", "bslib", "bs4Dash", "bs4Dashkit", "tidyverse", "lubridate", "httr2",
  "DT", "plotly", "scales", "bsicons", "shinycssloaders",
  "shinybusy", "shinyjs", "sf", "tigris", "rmapshaper", "rmarkdown",
  "glue", "htmltools", "leaflet"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Missing packages: ", paste(missing_packages, collapse = ", "),
    "\nInstall with:\ninstall.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "),
    "))"
  )
}

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(bs4Dash)
  library(bs4Dashkit)
  library(tidyverse)
  library(lubridate)
  library(httr2)
  library(DT)
  library(plotly)
  library(scales)
  library(bsicons)
  library(shinycssloaders)
  library(shinybusy)
  library(shinyjs)
  library(sf)
  library(tigris)
  library(rmapshaper)
  library(rmarkdown)
  library(glue)
  library(htmltools)
  library(leaflet)
})

options(tigris_use_cache      = TRUE)
options(shiny.maxRequestSize  = 50 * 1024^2)

# ------------------------------------------------------------
# File paths and runtime constants
# ------------------------------------------------------------
CDC_API_URL     <- "https://data.cdc.gov/resource/x9gk-5huc.json"
DATA_CACHE_FILE <- "data_cache/cdc_hantavirus_weekly_cache.rds"
DATA_META_FILE  <- "data_cache/cdc_hantavirus_weekly_cache_meta.rds"
MAP_CACHE_FILE  <- "map_cache/us_states_simplified.rds"
REPORT_DIR      <- "reports"
CURRENT_YEAR    <- as.integer(format(Sys.Date(), "%Y"))
YEAR_CHOICES    <- 2020:CURRENT_YEAR

dir.create("data_cache", showWarnings = FALSE)
dir.create("map_cache",  showWarnings = FALSE)
dir.create(REPORT_DIR,   showWarnings = FALSE)

# ------------------------------------------------------------
# Lookup table — built once at load time
# ------------------------------------------------------------
STATE_ABBR_LOOKUP <- bind_rows(
  tibble(area = state.name, state_abbr = state.abb),
  tibble(area = "District of Columbia", state_abbr = "DC")
)

AREA_NAME_LOOKUP <- c(
  stats::setNames(state.name, toupper(state.name)),
  "DISTRICT OF COLUMBIA" = "District of Columbia",
  "US RESIDENTS" = "U.S. Residents"
)

# ------------------------------------------------------------
# Small helpers
# ------------------------------------------------------------

# Coerces CDC flag characters ("-", "N", etc.) to NA_real_.
clean_num <- function(x) {
  if (is.list(x)) {
    x <- vapply(x, function(value) {
      if (length(value) == 0 || is.null(value)) NA_character_ else as.character(value[[1]])
    }, character(1))
  }
  x <- as.character(x)
  x[x %in% c("-", "N", "NC", "U", "", NA)] <- NA_character_
  suppressWarnings(as.numeric(x))
}

sum_num <- function(x) {
  values <- unlist(x, recursive = TRUE, use.names = FALSE)
  sum(suppressWarnings(as.numeric(values)), na.rm = TRUE)
}

max_int <- function(x) {
  values <- unlist(x, recursive = TRUE, use.names = FALSE)
  suppressWarnings(max(as.integer(values), na.rm = TRUE))
}

num_vec <- function(x) {
  if (is.list(x)) {
    return(vapply(x, function(value) {
      value <- unlist(value, recursive = TRUE, use.names = FALSE)
      if (length(value) == 0) NA_real_ else suppressWarnings(as.numeric(value[[1]]))
    }, numeric(1)))
  }
  suppressWarnings(as.numeric(x))
}

int_vec <- function(x) {
  suppressWarnings(as.integer(num_vec(x)))
}

display_col_names <- function(df) {
  names(df) <- names(df) |>
    str_replace_all("_", " ") |>
    str_to_title() |>
    str_replace_all("\\bYtd\\b", "YTD") |>
    str_replace_all("\\bMmwr\\b", "MMWR") |>
    str_replace_all("\\bCum YTD\\b", "Cumulative YTD")
  df
}

is_national_area <- function(x) {
  x %in% c("United States", "U.S. Residents", "US Residents", "Total")
}

# Safe NULL / NA coalescing used in renderUI helpers.
`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x
