# R/mod_dashboard.R
# Module: four KPI stat cards and two interactive trend charts.

mod_dashboard_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-hero",
      h2("Graph View"),
      p("Focused trend charts for the filtered surveillance data. Use chart controls to keep comparisons readable.")
    ),

    # ── Global chart controls ──────────────────────────────────────
    bs4Dash::box(
      width       = 12,
      title       = tagList(icon("filter"), "Chart Controls"),
      status      = NULL,
      solidHeader = FALSE,
      collapsible = TRUE,
      fluidRow(
        column(
          width = 6,
          selectizeInput(
            ns("chart_areas"),
            "Areas to graph",
            choices = NULL,
            selected = NULL,
            multiple = TRUE,
            options = list(
              maxItems    = 6,
              plugins     = list("remove_button"),
              placeholder = "Blank uses top areas by latest YTD"
            )
          )
        ),
        column(
          width = 3,
          selectizeInput(
            ns("max_areas"),
            "Auto-select top areas",
            choices  = 1:12,
            selected = 6,
            multiple = FALSE,
            options  = list(create = FALSE)
          )
        ),
        column(
          width = 3,
          selectizeInput(
            ns("show_legend"),
            "Chart legend",
            choices  = c("Hide legend" = "hide", "Show legend" = "show"),
            selected = "hide",
            multiple = FALSE,
            options  = list(create = FALSE)
          )
        )
      )
    ),

    # ── KPI strip ─────────────────────────────────────────────────
    div(
      class = "metric-strip",
      div(class = "metric-tile", p(class = "metric-title", "Latest Week"),        div(class = "metric-value", textOutput(ns("kpi_latest_week"),   inline = TRUE)), div(class = "metric-note", textOutput(ns("kpi_latest_context"), inline = TRUE))),
      div(class = "metric-tile", p(class = "metric-title", "Latest YTD Cases"),   div(class = "metric-value", textOutput(ns("kpi_latest_ytd"),    inline = TRUE)), div(class = "metric-note", "Sum across latest selected area rows")),
      div(class = "metric-tile", p(class = "metric-title", "Current Week Cases"), div(class = "metric-value", textOutput(ns("kpi_current_week"),  inline = TRUE)), div(class = "metric-note", "Reported for latest available week")),
      div(class = "metric-tile", p(class = "metric-title", "Reporting Areas"),    div(class = "metric-value", textOutput(ns("kpi_area_count"),    inline = TRUE)), div(class = "metric-note", "After current filters"))
    ),

    # ── Cumulative YTD chart ───────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        bs4Dash::box(
          width       = 12,
          title       = "Cumulative YTD Hantavirus Counts",
          status      = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          div(
            class = "load-frame",
            shinycssloaders::withSpinner(plotlyOutput(ns("cum_plot"), height = 430), type = 6)
          )
        )
      )
    ),

    # ── Weekly chart filter — sits above the two weekly plots ──────
    bs4Dash::box(
      width       = 12,
      title       = tagList(icon("calendar-week"), "Weekly Count Filters"),
      status      = NULL,
      solidHeader = FALSE,
      collapsible = TRUE,
      p(class = "text-muted small mb-2",
        "Refine year and week range shown in the weekly count charts below, independently of the global filters."),
      fluidRow(
        column(
          width = 5,
          selectizeInput(
            ns("weekly_years"),
            "Years to display",
            choices  = NULL,
            selected = NULL,
            multiple = TRUE,
            options  = list(
              plugins     = list("remove_button"),
              placeholder = "All available years"
            )
          )
        ),
        column(
          width = 7,
          sliderInput(
            ns("weekly_weeks"),
            "MMWR week range",
            min   = 1,
            max   = 53,
            value = c(1, 53),
            step  = 1,
            ticks = FALSE
          )
        )
      )
    ),

    # ── Weekly count charts ────────────────────────────────────────
    fluidRow(
      column(
        width = 6,
        bs4Dash::box(
          width       = 12,
          title       = "Current Weekly Counts: HPS",
          status      = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          div(
            class = "load-frame",
            shinycssloaders::withSpinner(plotlyOutput(ns("weekly_plot_hps"),     height = 390), type = 6)
          )
        )
      ),
      column(
        width = 6,
        bs4Dash::box(
          width       = 12,
          title       = "Current Weekly Counts: Non-HPS",
          status      = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          div(
            class = "load-frame",
            shinycssloaders::withSpinner(plotlyOutput(ns("weekly_plot_non_hps"), height = 390), type = 6)
          )
        )
      )
    )
  )
}

mod_dashboard_server <- function(id, r_filtered, r_latest) {
  moduleServer(id, function(input, output, session) {

    # ── Area choices for global chart controls ────────────────────
    r_chart_area_choices <- reactive({
      df <- r_filtered()
      sort(unique(df$area))
    })

    observeEvent(r_chart_area_choices(), {
      choices  <- r_chart_area_choices()
      selected <- intersect(isolate(input$chart_areas) %||% character(0), choices)
      updateSelectizeInput(session, "chart_areas", choices = choices, selected = selected)
    }, ignoreInit = FALSE)

    # ── Shared chart data (area-filtered, top-N when blank) ───────
    r_chart_data <- reactive({
      df <- r_filtered()
      req(nrow(df) > 0)

      selected <- input$chart_areas
      if (length(selected) > 0) {
        return(
          df |>
            filter(area %in% selected) |>
            mutate(
              current_week         = num_vec(current_week),
              cum_ytd_current_year = num_vec(cum_ytd_current_year)
            )
        )
      }

      top_areas <- r_latest() |>
        group_by(area) |>
        summarise(ytd_cases = sum_num(cum_ytd_current_year), .groups = "drop") |>
        arrange(desc(ytd_cases)) |>
        slice_head(n = as.integer(input$max_areas %||% 6)) |>
        pull(area)

      df |>
        filter(area %in% top_areas) |>
        mutate(
          current_week         = num_vec(current_week),
          cum_ytd_current_year = num_vec(cum_ytd_current_year)
        )
    })

    # ── Weekly chart local filters ────────────────────────────────

    # Year choices update when chart data changes
    r_weekly_year_choices <- reactive({
      sort(unique(r_chart_data()$year))
    })

    observeEvent(r_weekly_year_choices(), {
      choices  <- r_weekly_year_choices()
      selected <- intersect(
        as.integer(isolate(input$weekly_years) %||% character(0)),
        choices
      )
      updateSelectizeInput(session, "weekly_years",
                           choices  = choices,
                           selected = selected)
    }, ignoreInit = FALSE)

    # Week slider range updates to match available data
    observeEvent(r_chart_data(), {
      df     <- r_chart_data()
      wk_min <- suppressWarnings(min(as.numeric(df$week), na.rm = TRUE))
      wk_max <- suppressWarnings(max(as.numeric(df$week), na.rm = TRUE))
      if (!is.finite(wk_min)) { wk_min <- 1; wk_max <- 53 }
      cur <- isolate(input$weekly_weeks) %||% c(wk_min, wk_max)
      cur <- pmax(pmin(cur, wk_max), wk_min)
      updateSliderInput(session, "weekly_weeks",
                        min   = wk_min,
                        max   = wk_max,
                        value = cur)
    }, ignoreInit = FALSE)

    # Filtered data used by both weekly plots
    r_weekly_df <- reactive({
      df <- r_chart_data()

      yrs <- as.integer(input$weekly_years %||% character(0))
      if (length(yrs) > 0) df <- filter(df, year %in% yrs)

      wk <- input$weekly_weeks %||% c(1, 53)
      df <- filter(df, as.numeric(week) >= wk[1], as.numeric(week) <= wk[2])

      df
    })

    # ── KPI outputs ───────────────────────────────────────────────
    output$kpi_latest_week <- renderText({
      df <- r_filtered()
      if (nrow(df) == 0) return("No data")
      as.character(max(df$week, na.rm = TRUE))
    })

    output$kpi_latest_context <- renderText({
      df <- r_filtered()
      if (nrow(df) == 0) return("")
      paste("MMWR", max(df$year, na.rm = TRUE))
    })

    output$kpi_latest_ytd <- renderText({
      scales::comma(sum_num(r_latest()$cum_ytd_current_year))
    })

    output$kpi_current_week <- renderText({
      scales::comma(sum_num(r_latest()$current_week))
    })

    output$kpi_area_count <- renderText({
      as.character(n_distinct(r_filtered()$area))
    })

    # ── Cumulative YTD chart ──────────────────────────────────────
    output$cum_plot <- renderPlotly({
      df <- r_chart_data()
      req(nrow(df) > 0)

      p <- df |>
        ggplot(aes(
          x        = week,
          y        = cum_ytd_current_year,
          color    = area,
          linetype = condition,
          group    = interaction(condition, area, year),
          text     = paste0(
            "Year: ",      year,                  "<br>",
            "Week: ",      week,                  "<br>",
            "Area: ",      area,                  "<br>",
            "Condition: ", condition,              "<br>",
            "YTD: ",       cum_ytd_current_year
          )
        )) +
        geom_line(linewidth = 1) +
        geom_point(size = 2) +
        facet_wrap(~year, scales = "free_y") +
        scale_y_continuous(labels = scales::comma) +
        labs(
          x        = "MMWR Week",
          y        = "Cumulative YTD cases",
          color    = "Area",
          linetype = "Condition"
        ) +
        theme_minimal(base_size = 13) +
        theme(
          legend.position  = if (identical(input$show_legend, "show")) "bottom" else "none",
          panel.grid.minor = element_blank()
        )

      ggplotly(p, tooltip = "text") |>
        layout(
          showlegend = identical(input$show_legend, "show"),
          legend     = list(orientation = "h", y = -0.2),
          hoverlabel = list(font = list(family = "Arial Black, Arial, sans-serif", size = 13))
        ) |>
        config(displaylogo = FALSE)
    })

    # ── Weekly count charts ───────────────────────────────────────
    # Integer-only y-axis breaks: no 0.5, 1.5, etc. on case counts.
    int_breaks <- function(x) {
      br <- pretty(c(0, max(x, na.rm = TRUE)), n = 5)
      unique(as.integer(br[br >= 0]))
    }

    weekly_plot <- function(condition_type) {
      df <- r_weekly_df()
      if (identical(condition_type, "non_hps")) {
        df <- filter(df, str_detect(condition, regex("non-hantavirus pulmonary syndrome", ignore_case = TRUE)))
      } else {
        df <- filter(
          df,
          str_detect(condition, regex("hantavirus pulmonary syndrome",     ignore_case = TRUE)),
          !str_detect(condition, regex("non-hantavirus pulmonary syndrome", ignore_case = TRUE))
        )
      }
      req(nrow(df) > 0)

      p <- df |>
        ggplot(aes(
          x    = week,
          y    = current_week,
          fill = area,
          text = paste0(
            "Year: ",         year,         "<br>",
            "Week: ",         week,         "<br>",
            "Area: ",         area,         "<br>",
            "Condition: ",    condition,    "<br>",
            "Current week: ", current_week
          )
        )) +
        geom_col(position = "dodge") +
        facet_wrap(~condition, scales = "free_y") +
        scale_y_continuous(
          labels = function(x) scales::comma(as.integer(x)),
          breaks = int_breaks
        ) +
        labs(
          x    = "MMWR Week",
          y    = "Current week cases",
          fill = "Area"
        ) +
        theme_minimal(base_size = 13) +
        theme(
          legend.position  = if (identical(input$show_legend, "show")) "bottom" else "none",
          panel.grid.minor = element_blank()
        )

      ggplotly(p, tooltip = "text") |>
        layout(
          showlegend = identical(input$show_legend, "show"),
          legend     = list(orientation = "h", y = -0.2),
          hoverlabel = list(font = list(family = "Arial Black, Arial, sans-serif", size = 13))
        ) |>
        config(displaylogo = FALSE)
    }

    output$weekly_plot_hps     <- renderPlotly(weekly_plot("hps"))
    output$weekly_plot_non_hps <- renderPlotly(weekly_plot("non_hps"))
  })
}
