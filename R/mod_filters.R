# R/mod_filters.R
# Module: global filters shared across Graph View, Map, Reports, and Data Explorer.
# Exposes r_filtered and r_latest reactives plus individual filter value accessors.

mod_filters_ui <- function(id) {
  ns <- NS(id)

  bs4Dash::box(
    width = 12,
    title = tagList(icon("sliders"), "Global Filters"),
    status = NULL,
    solidHeader = FALSE,
    collapsible = TRUE,
    collapsed = FALSE,
    div(
      class = "filter-panel",
      fluidRow(
        column(
          width = 3,
          selectizeInput(
            ns("years"),
            "Year(s)",
            choices  = YEAR_CHOICES,
            selected = CURRENT_YEAR,
            multiple = TRUE,
            options  = list(plugins = list("remove_button"))
          )
        ),
        column(
          width = 3,
          selectizeInput(
            ns("condition"),
            "Condition",
            choices = NULL,
            selected = NULL,
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              placeholder = "Select condition(s)"
            )
          )
        ),
        column(
          width = 3,
          selectizeInput(
            ns("geography_scope"),
            "Geography",
            choices = c("States" = "states", "U.S. total" = "national", "All areas" = "all"),
            selected = "states",
            multiple = FALSE,
            options = list(create = FALSE)
          )
        ),
        column(
          width = 3,
          selectizeInput(
            ns("weeks"),
            "MMWR week(s)",
            choices = 1:53,
            selected = 1:53,
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              placeholder = "Select one or more weeks"
            )
          )
        )
      ),
      fluidRow(
        column(
          width = 9,
          selectizeInput(
            ns("area"),
            "Area(s)",
            choices = NULL,
            selected = NULL,
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              placeholder = "Select one or more areas"
            )
          )
        ),
        column(
          width = 3,
          br(),
          actionButton(ns("reset_filters"), "Reset Filters", icon = icon("rotate-left"), class = "btn-outline-secondary w-100")
        )
      ),
      uiOutput(ns("filter_summary"))
    )
  )
}

mod_filters_server <- function(id, r_data) {
  moduleServer(id, function(input, output, session) {

    # Rows for selected years only — used to populate dynamic filter dropdowns.
    r_year_data <- reactive({
      df <- r_data()
      req(nrow(df) > 0, length(input$years) > 0)
      filter(df, year %in% as.integer(input$years))
    })

    r_condition_choices <- reactive({
      sort(unique(r_year_data()$condition))
    })

    r_area_choices <- reactive({
      df <- r_year_data()

      if (identical(input$geography_scope, "states")) df <- filter(df, geography_type == "State")
      if (identical(input$geography_scope, "national")) df <- filter(df, geography_type == "National")

      sort(unique(df$area))
    })

    observeEvent(r_condition_choices(), {
      choices <- r_condition_choices()
      selected <- intersect(isolate(input$condition) %||% choices, choices)
      if (length(selected) == 0) selected <- choices
      updateSelectizeInput(session, "condition", choices = choices, selected = selected)
    }, ignoreInit = FALSE)

    observeEvent(r_area_choices(), {
      areas <- r_area_choices()
      selected <- intersect(isolate(input$area) %||% areas, areas)
      if (length(selected) == 0) selected <- areas
      updateSelectizeInput(session, "area", choices = areas, selected = selected)
    }, ignoreInit = FALSE)

    r_filtered <- reactive({
      df <- r_year_data()
      req(nrow(df) > 0, length(input$condition) > 0, length(input$area) > 0, length(input$weeks) > 0)

      df <- df |>
        filter(
          condition %in% input$condition,
          area      %in% input$area,
          week      %in% as.integer(input$weeks)
        )

      if (identical(input$geography_scope, "national")) {
        df <- filter(df, geography_type == "National")
      } else if (identical(input$geography_scope, "states")) {
        df <- filter(df, geography_type == "State")
      }

      df
    })

    observeEvent(input$reset_filters, {
      updateSelectizeInput(session, "years", selected = CURRENT_YEAR)
      updateSelectizeInput(session, "geography_scope", selected = "states")
      updateSelectizeInput(session, "weeks", selected = 1:53)
    })

    output$filter_summary <- renderUI({
      df <- r_filtered()
      div(
        class = "filter-summary",
        paste(
          scales::comma(nrow(df)), "rows across",
          dplyr::n_distinct(df$area), "areas,",
          dplyr::n_distinct(df$condition), "condition(s), and",
          length(input$weeks), "selected week(s)"
        )
      )
    })

    # Latest available week per year / condition / area combination.
    r_latest <- reactive({
      r_filtered() |>
        group_by(year, condition, area) |>
        filter(week == max(week, na.rm = TRUE)) |>
        ungroup()
    })

    # Expose individual filter values so child modules (e.g. Reports) can read them.
    list(
      r_filtered = r_filtered,
      r_latest   = r_latest,
      years      = reactive(as.integer(input$years)),
      weeks      = reactive(as.integer(input$weeks)),
      week_range = reactive(range(as.integer(input$weeks), na.rm = TRUE)),
      condition  = reactive(input$condition),
      area       = reactive(input$area),
      geography_scope = reactive(input$geography_scope)
    )
  })
}
