# R/mod_explorer.R
# Module: full pooled filtered dataset in a searchable, exportable DT table.

mod_explorer_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-hero",
      h2("Data Explorer"),
      p("Inspect, search, and export the filtered CDC weekly dataset.")
    ),
    bs4Dash::box(
      width       = 12,
      title       = tagList(icon("filter"), "Table Filters"),
      status      = NULL,
      solidHeader = FALSE,
      collapsible = TRUE,
      fluidRow(
        column(
          width = 5,
          selectizeInput(
            ns("explorer_areas"),
            "Areas",
            choices  = NULL,
            selected = NULL,
            multiple = TRUE,
            options  = list(
              plugins     = list("remove_button"),
              placeholder = "All areas"
            )
          )
        ),
        column(
          width = 3,
          selectizeInput(
            ns("explorer_years"),
            "Years",
            choices  = NULL,
            selected = NULL,
            multiple = TRUE,
            options  = list(
              plugins     = list("remove_button"),
              placeholder = "All years"
            )
          )
        ),
        column(
          width = 4,
          sliderInput(
            ns("explorer_weeks"),
            "MMWR week range",
            min   = 1,
            max   = 53,
            value = c(1, 53),
            step  = 1,
            ticks = FALSE
          )
        )
      ),
      uiOutput(ns("table_summary"))
    ),
    bs4Dash::box(
      width       = 12,
      title       = "Pooled CDC Weekly Dataset",
      status      = NULL,
      solidHeader = FALSE,
      collapsible = TRUE,
      div(
        class = "load-frame",
        shinycssloaders::withSpinner(DT::DTOutput(ns("data_table")), type = 6)
      )
    )
  )
}

mod_explorer_server <- function(id, r_filtered) {
  moduleServer(id, function(input, output, session) {

    # ── Area choices ──────────────────────────────────────────────
    r_area_choices <- reactive(sort(unique(r_filtered()$area)))

    observeEvent(r_area_choices(), {
      areas    <- r_area_choices()
      selected <- intersect(isolate(input$explorer_areas) %||% character(0), areas)
      updateSelectizeInput(session, "explorer_areas",
                           choices = areas, selected = selected)
    }, ignoreInit = FALSE)

    # ── Year choices ──────────────────────────────────────────────
    r_year_choices <- reactive(sort(unique(r_filtered()$year)))

    observeEvent(r_year_choices(), {
      years    <- r_year_choices()
      selected <- intersect(
        as.integer(isolate(input$explorer_years) %||% character(0)),
        years
      )
      updateSelectizeInput(session, "explorer_years",
                           choices = years, selected = selected)
    }, ignoreInit = FALSE)

    # ── Week slider — clamp to available range ────────────────────
    observeEvent(r_filtered(), {
      df     <- r_filtered()
      wk_min <- suppressWarnings(min(as.numeric(df$week), na.rm = TRUE))
      wk_max <- suppressWarnings(max(as.numeric(df$week), na.rm = TRUE))
      if (!is.finite(wk_min)) { wk_min <- 1; wk_max <- 53 }
      cur <- isolate(input$explorer_weeks) %||% c(wk_min, wk_max)
      cur <- pmax(pmin(cur, wk_max), wk_min)
      updateSliderInput(session, "explorer_weeks",
                        min = wk_min, max = wk_max, value = cur)
    }, ignoreInit = FALSE)

    # ── Filtered table data ───────────────────────────────────────
    r_table <- reactive({
      df <- r_filtered()

      areas <- input$explorer_areas %||% character(0)
      if (length(areas) > 0) df <- filter(df, area %in% areas)

      yrs <- as.integer(input$explorer_years %||% character(0))
      if (length(yrs) > 0) df <- filter(df, year %in% yrs)

      wk <- input$explorer_weeks %||% c(1, 53)
      df <- filter(df, as.numeric(week) >= wk[1], as.numeric(week) <= wk[2])

      df
    })

    # ── Row count badge ───────────────────────────────────────────
    output$table_summary <- renderUI({
      n_rows  <- nrow(r_table())
      n_total <- nrow(r_filtered())
      div(
        class = "filter-summary mt-2",
        scales::comma(n_rows), " of ", scales::comma(n_total),
        " rows shown after local filters"
      )
    })

    # ── DT output ─────────────────────────────────────────────────
    output$data_table <- DT::renderDT({
      DT::datatable(
        display_col_names(r_table()),
        extensions = "Buttons",
        selection  = "single",
        options    = list(
          pageLength = 15,
          scrollX    = TRUE,
          dom        = "Bfrtip",
          buttons    = c("copy", "csv", "excel")
        )
      )
    })
  })
}
