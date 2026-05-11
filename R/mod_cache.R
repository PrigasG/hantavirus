# R/mod_cache.R
# Module: cache management (Data Source tab).
# Owns the canonical r_data and r_meta reactiveVals consumed by all other modules.

mod_cache_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-hero",
      h2("Data Source"),
      p("Manage the local CDC data cache and state geometry cache used across the dashboard."),
      tags$a(
        href = "https://data.cdc.gov/resource/x9gk-5huc",
        target = "_blank",
        class = "btn btn-outline-secondary mt-3",
        icon("external-link-alt"), " CDC NNDSS Source Data"
      )
    ),
    fluidRow(
      column(
        width = 5,
        bs4Dash::box(
          width = 12,
          title = "CDC Weekly Data Pull",
          status = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          p(class = "text-muted small", "The app reads from local RDS first and only calls CDC when you refresh or the cache is empty."),
          selectizeInput(
            ns("refresh_years"),
            "Year(s) to refresh",
            choices  = YEAR_CHOICES,
            selected = CURRENT_YEAR,
            multiple = TRUE,
            options = list(plugins = list("remove_button"))
          ),
          selectizeInput(
            ns("refresh_weeks"),
            "MMWR week(s) to refresh",
            choices = 1:53,
            selected = 1:53,
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              placeholder = "Select one or more weeks"
            )
          ),
          selectizeInput(
            ns("refresh_mode"),
            "Refresh mode",
            choices = c(
              "Smart refresh" = "missing_and_current",
              "Full re-pull"  = "full"
            ),
            selected = "missing_and_current",
            multiple = FALSE,
            options = list(create = FALSE)
          ),
          div(
            class = "button-row mt-3",
            actionButton(ns("refresh_cache"), "Refresh CDC Cache", icon = icon("rotate"), class = "btn-primary"),
            actionButton(ns("refresh_map_cache"), "Refresh Map Cache", icon = icon("map"), class = "btn-outline-secondary")
          ),
          tags$hr(),
          uiOutput(ns("cache_status"))
        )
      ),
      column(
        width = 7,
        bs4Dash::box(
          width = 12,
          title = "Cache Design",
          status = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          tags$ul(
            tags$li("Current year is refreshed on smart refresh; existing historical years are kept unless missing."),
            tags$li("Selected MMWR weeks limit the API pull, useful for weekly updates."),
            tags$li("Full re-pull replaces the cache with the selected year/week set."),
            tags$li("CDC API fields are normalized before saving so the app uses stable internal columns."),
            tags$li("Map geometry is simplified, validated, cast to MULTIPOLYGON, and saved separately."),
            tags$li("All charts, maps, tables, reports, and exports use the same in-memory cache object.")
          ),
          tags$hr(),
          div(class = "cache-path", DATA_CACHE_FILE),
          tags$br(),
          div(class = "cache-path", MAP_CACHE_FILE)
        )
      )
    )
  )
}

mod_cache_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    r_meta <- reactiveVal(read_cache_meta())

    # Initial data: read cache from disk; if empty, pull current year once.
    r_data <- reactiveVal({
      df <- read_cached_data()

      if (nrow(df) == 0) {
        shinybusy::show_modal_spinner(
          spin = "fading-circle",
          text = "No local cache found. Pulling current CDC weekly hantavirus data..."
        )

        df <- tryCatch(
          refresh_cached_data(CURRENT_YEAR, weeks = 1:53, mode = "missing_and_current"),
          error = function(e) {
            showNotification(
              paste("CDC pull failed:", e$message),
              type     = "error",
              duration = 10
            )
            tibble()
          }
        )

        shinybusy::remove_modal_spinner()
        r_meta(read_cache_meta())
      }

      df
    })

    observeEvent(input$refresh_cache, {
      req(length(input$refresh_years) > 0)
      req(length(input$refresh_weeks) > 0)

      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        text = paste(
          "Refreshing CDC weekly data cache.",
          "Selected years and MMWR weeks are being pulled, normalized, and saved locally."
        )
      )
      on.exit(shinybusy::remove_modal_spinner(), add = TRUE)

      df <- tryCatch(
        refresh_cached_data(
          as.integer(input$refresh_years),
          weeks = as.integer(input$refresh_weeks),
          mode = input$refresh_mode
        ),
        error = function(e) {
          showNotification(
            paste("CDC refresh failed:", e$message),
            type     = "error",
            duration = 10
          )
          r_data()
        }
      )

      r_data(df)
      r_meta(read_cache_meta())
      showNotification("CDC cache refreshed successfully.", type = "message")
    })

    observeEvent(input$refresh_map_cache, {
      shinybusy::show_modal_spinner(
        spin = "fading-circle",
        text = "Refreshing the local state geometry cache for map rendering."
      )
      on.exit(shinybusy::remove_modal_spinner(), add = TRUE)

      tryCatch(
        {
          get_cached_states_map(force = TRUE)
          showNotification("Map cache refreshed.", type = "message")
        },
        error = function(e) {
          showNotification(
            paste("Map cache rebuild failed:", e$message),
            type     = "error",
            duration = 10
          )
        }
      )

    })

    output$cache_status <- renderUI({
      meta <- r_meta()

      health <- cache_health(meta)
      health_label <- switch(health, fresh = "Fresh", stale = "Stale", empty = "Empty", "Unknown")
      age <- cache_age_hours(meta)
      age_label <- if (is.infinite(age)) "No successful pull" else paste(round(age, 1), "hours old")

      tagList(
        div(class = "filter-summary mb-2", strong("Status: "), health_label, " | ", age_label),
        tags$dl(
          class = "row small mb-0",
          tags$dt(class = "col-sm-6", "Latest data year"),
          tags$dd(class = "col-sm-6 mb-1", meta$latest_year %||% "None"),
          tags$dt(class = "col-sm-6", "Latest MMWR week"),
          tags$dd(class = "col-sm-6 mb-1", meta$latest_week %||% "None"),
          tags$dt(class = "col-sm-6", "Rows cached"),
          tags$dd(class = "col-sm-6 mb-1", scales::comma(meta$rows)),
          tags$dt(class = "col-sm-6", "Last pulled"),
          tags$dd(class = "col-sm-6 mb-1", meta$last_pulled %||% "Never")
        ),
        p(
          class = "text-muted small mt-1 mb-0",
          "Data: ", DATA_CACHE_FILE, tags$br(),
          "Map: ",  MAP_CACHE_FILE
        )
      )
    })

    list(r_data = r_data, r_meta = r_meta)
  })
}
