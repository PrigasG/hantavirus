# app.R
# ============================================================
# Hantavirus Health Tracker
# Production dashboard entry point.
# ============================================================

source("R/globals.R")
source("R/styles.R")
source("R/data_utils.R")
source("R/map_utils.R")
source("R/report_utils.R")
source("R/mod_cache.R")
source("R/mod_filters.R")
source("R/mod_dashboard.R")
source("R/mod_map.R")
source("R/mod_reports.R")
source("R/mod_explorer.R")

# -- Home tab UI -----------------------------------------------
home_ui <- function() {
  tagList(
    div(
      class = "page-hero",
      h2("Hantavirus Surveillance Workspace"),
      p(
        "CDC NNDSS weekly monitoring dashboard -- trends, state-level signals,",
        "cached source data, exports, and reporting workflows."
      )
    ),

    # KPI strip
    fluidRow(
      column(
        width = 12,
        div(
          class = "metric-strip",
          div(
            class = "metric-tile",
            p(class = "metric-title", "YTD Cases"),
            div(class = "metric-value", textOutput("home_ytd_total", inline = TRUE)),
            div(class = "metric-note", "Cumulative this year across cached state rows")
          ),
          div(
            class = "metric-tile",
            p(class = "metric-title", "Current Week"),
            div(class = "metric-value", textOutput("home_week_total", inline = TRUE)),
            div(class = "metric-note", "New cases in the latest MMWR reporting week")
          ),
          div(
            class = "metric-tile",
            p(class = "metric-title", "States With Data"),
            div(class = "metric-value", textOutput("home_state_count", inline = TRUE)),
            div(class = "metric-note", "States reporting at least one case this year")
          ),
          div(
            class = "metric-tile",
            p(class = "metric-title", "Cached Rows"),
            div(class = "metric-value", textOutput("home_cache_rows", inline = TRUE)),
            div(class = "metric-note", "Total CDC weekly records stored locally")
          )
        )
      )
    ),

    # Disease overview
    fluidRow(
      class = "home-equal-row",
      column(
        width = 7,
        bs4Dash::box(
          width = 12,
          title = "What is Hantavirus?",
          status = NULL,
          solidHeader = FALSE,
          collapsible = FALSE,
          div(
            class = "info-callout callout-overview",
            h6("Overview"),
            p(
              "Hantaviruses are a family of RNA viruses carried primarily by rodents.",
              "In the Americas, the primary clinical syndrome is",
              tags$strong("Hantavirus Pulmonary Syndrome (HPS)"),
              "-- a severe, sometimes fatal respiratory illness caused by inhaling",
              "aerosolized particles from infected rodent urine, droppings, or saliva.",
              "Unlike many infectious diseases, HPS is",
              tags$em("not transmitted person-to-person.")
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-clinical",
            h6("Clinical Course"),
            p(
              "HPS begins 1-8 weeks after exposure with fever, fatigue, and muscle aches,",
              "often accompanied by headache, dizziness, and GI symptoms.",
              "Within days, patients can progress to the",
              tags$strong("cardiopulmonary phase"),
              ": cough, shortness of breath, and fluid accumulation in the lungs.",
              "Deterioration can be rapid. Intensive care and mechanical ventilation are",
              "frequently required. There is no specific antiviral treatment approved for HPS."
            ),
            div(
              class = "disease-stat-row",
              div(
                class = "disease-stat",
                span(class = "disease-stat-value", "~36%"),
                span(class = "disease-stat-label", "Case fatality rate (US, historical)")
              ),
              div(
                class = "disease-stat",
                span(class = "disease-stat-value", "1-8 wk"),
                span(class = "disease-stat-label", "Typical incubation period")
              ),
              div(
                class = "disease-stat",
                span(class = "disease-stat-value", "1993"),
                span(class = "disease-stat-label", "First US HPS outbreak recognised")
              )
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-geography",
            h6("Geographic Distribution"),
            p(
              "Most US HPS cases occur in the western half of the country.",
              "The deer mouse (", tags$em("Peromyscus maniculatus"), ")",
              "is the primary reservoir in North America.",
              "Rural areas -- especially barns, cabins, and construction sites -- carry elevated exposure risk.",
              "The Four Corners area (Colorado, New Mexico, Arizona, Utah) has historically",
              "seen the highest concentrations, though cases are reported across all continental US regions."
            )
          )
        )
      ),
      column(
        width = 5,
        bs4Dash::box(
          width = 12,
          title = "Prevention",
          status = NULL,
          solidHeader = FALSE,
          collapsible = FALSE,
          div(
            class = "info-callout callout-prevention",
            h6("Reduce Exposure Risk"),
            tags$ul(
              tags$li("Seal entry points and close gaps around pipes, doors, and windows."),
              tags$li("Store food -- including pet food -- in sealed metal or heavy plastic containers."),
              tags$li("Remove clutter, woodpiles, and harborage near structures."),
              tags$li("Before entering long-closed spaces (cabins, sheds), air them out for 30 minutes."),
              tags$li("Never sweep or vacuum dry rodent-contaminated material -- this aerosolizes particles."),
              tags$li("Wet droppings with disinfectant (1:10 bleach solution) before carefully wiping up."),
              tags$li("Use gloves and, in heavily infested areas, an N95 respirator during cleanup."),
              tags$li("Follow local public health authority guidance for major infestations.")
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-navigate",
            h6("Navigate This Dashboard"),
            p(
              tags$strong("Graph View"), " -- time-series trend charts for selected areas and MMWR weeks.", tags$br(),
              tags$strong("Map"), " -- state choropleth showing YTD or current-week case counts.", tags$br(),
              tags$strong("Data Explorer"), " -- searchable full dataset table with CSV export.", tags$br(),
              tags$strong("Reports"), " -- generate a PDF surveillance summary or email draft.", tags$br(),
              tags$strong("Data Source"), " -- manage the local CDC data cache."
            )
          ),
          tags$br(),
          div(
            class = "button-row",
            actionButton("go_graph",   "Graph View",  icon = icon("chart-line"),       class = "btn-primary"),
            actionButton("go_map",     "State Map",   icon = icon("map-location-dot"), class = "btn-outline-secondary"),
            actionButton("go_reports", "Reports",     icon = icon("file-pdf"),         class = "btn-outline-secondary"),
            actionButton("go_source",  "Data Source", icon = icon("database"),         class = "btn-outline-secondary")
          )
        )
      )
    ),

    # Resources
    fluidRow(
      column(
        width = 12,
        bs4Dash::box(
          width = 12,
          title = "Public Health Resources",
          status = NULL,
          solidHeader = FALSE,
          collapsible = FALSE,
          div(
            class = "resource-grid",
            tags$a(
              class = "resource-link",
              href = "https://www.cdc.gov/hantavirus/",
              target = "_blank",
              strong("CDC Hantavirus"),
              span("Clinical guidance, prevention strategies, and public health background.")
            ),
            tags$a(
              class = "resource-link",
              href = "https://data.cdc.gov/resource/x9gk-5huc",
              target = "_blank",
              strong("NNDSS Weekly Data"),
              span("The primary source dataset powering this dashboard's local cache.")
            ),
            tags$a(
              class = "resource-link",
              href = "https://www.cdc.gov/nndss/",
              target = "_blank",
              strong("National Notifiable Diseases Surveillance System"),
              span("Program context, reporting timelines, and surveillance documentation.")
            ),
            tags$a(
              class = "resource-link",
              href = "https://ndc.services.cdc.gov/",
              target = "_blank",
              strong("CDC Case Definitions"),
              span("Official library for nationally notifiable condition definitions and surveillance criteria.")
            )
          )
        )
      )
    )
  )
}

# -- About Data tab UI -----------------------------------------
about_ui <- function() {
  tagList(
    div(
      class = "page-hero",
      h2("Data Source and Limitations"),
      p("CDC NNDSS weekly provisional data -- interpretation notes and disease context.")
    ),
    fluidRow(
      column(
        width = 6,
        bs4Dash::box(
          width = 12,
          title = "Source and Data Quality",
          status = NULL,
          solidHeader = FALSE,
          collapsible = FALSE,
          div(
            class = "info-callout callout-overview",
            h6("Data Origin"),
            p(
              "This dashboard reads from the",
              tags$strong("CDC National Notifiable Diseases Surveillance System (NNDSS)"),
              "weekly dataset published at data.cdc.gov (resource x9gk-5huc).",
              "Data are reported by state and territorial health departments",
              "and consolidated by CDC."
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-clinical",
            h6("Provisional Nature"),
            p(
              "NNDSS weekly counts are",
              tags$strong("provisional"),
              "and subject to revision as jurisdictions complete case investigations.",
              "Annual totals are finalised only after formal CDC review.",
              "Counts from the most recent weeks are the most likely to change."
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-geography",
            h6("Flag Characters"),
            p(
              "CDC encodes data-quality flags directly in the numeric fields.",
              "Common flags include", tags$code("N"), "(not reportable),",
              tags$code("NC"), "(not calculated),", tags$code("U"), "(unknown), and",
              tags$code("-"), "(data not available).",
              "This app converts all such flags to", tags$code("NA"),
              "before numeric aggregation -- they do not contribute to any totals."
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-navigate",
            h6("Intended Use"),
            p(
              "This app supports",
              tags$strong("surveillance monitoring and public health planning."),
              "It is not intended for diagnosis, individual risk prediction,",
              "or patient care decisions."
            )
          )
        )
      ),
      column(
        width = 6,
        bs4Dash::box(
          width = 12,
          title = "Hantavirus and HPS -- Clinical Reference",
          status = NULL,
          solidHeader = FALSE,
          collapsible = FALSE,
          div(
            class = "info-callout callout-prevention",
            h6("Case Definition (Simplified)"),
            p("A confirmed HPS case requires:"),
            tags$ul(
              tags$li(
                "Clinically compatible illness: acute febrile illness with bilateral interstitial",
                "pulmonary infiltrates, or unexplained respiratory illness resulting in death with",
                "autopsy findings consistent with non-cardiogenic pulmonary oedema."
              ),
              tags$li(
                "Laboratory confirmation: serology, antigen detection, or PCR for hantavirus,",
                "OR histopathology with immunohistochemical staining."
              )
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-clinical",
            h6("Conditions Tracked by NNDSS"),
            p(
              tags$strong("Hantavirus Pulmonary Syndrome (HPS)"),
              "-- the severe respiratory presentation caused by New World hantaviruses,",
              "predominantly Sin Nombre virus in the US."
            ),
            tags$br(),
            p(
              tags$strong("Non-HPS Hantavirus Disease"),
              "-- haemorrhagic fever with renal syndrome (HFRS) and other presentations",
              "caused by Old World hantaviruses. Cases in the US are typically",
              "travel-associated or from laboratory-confirmed exposures outside the primary HPS endemic area."
            )
          ),
          tags$br(),
          div(
            class = "info-callout callout-overview",
            h6("Reporting Cycle"),
            p(
              "Weekly MMWR data are published approximately one week after the MMWR reporting week closes.",
              "The MMWR week runs Sunday through Saturday.",
              "A smart refresh on the Data Source tab updates the current year",
              "without overwriting historical rows."
            )
          )
        )
      )
    )
  )
}

# -- UI --------------------------------------------------------
ui <- bs4DashPage(
  dark       = NULL,
  help       = NULL,
  title      = "Hantavirus Health Tracker",
  fullscreen = FALSE,
  header = bs4DashNavbar(
    title   = app_titles$brand,
    skin    = "light",
    status  = "white",
    leftUi  = dash_nav_title("Hantavirus Health Tracker", align = "center"),
    rightUi = tags$li(
      class = "nav-item dropdown navbar-status-host",
      uiOutput("nav_header_status")
    )
  ),
  sidebar = bs4DashSidebar(
    skin       = "light",
    status     = "primary",
    elevation  = 2,
    brandColor = "primary",
    bs4SidebarMenu(
      id = "tabs",
      bs4SidebarMenuItem("Home",          tabName = "home",      icon = icon("house")),
      bs4SidebarMenuItem("Graph View",    tabName = "dashboard", icon = icon("chart-line")),
      bs4SidebarMenuItem("Map",           tabName = "map",       icon = icon("map-location-dot")),
      bs4SidebarMenuItem("Reports",       tabName = "reports",   icon = icon("file-pdf")),
      bs4SidebarMenuItem("Data Explorer", tabName = "explorer",  icon = icon("table")),
      bs4SidebarMenuItem("Data Source",   tabName = "cache",     icon = icon("database")),
      bs4SidebarMenuItem("About Data",    tabName = "about",     icon = icon("circle-info"))
    )
  ),
  body = bs4DashBody(
    use_bs4Dashkit_core(app_titles, preset = "professional", collapsed_w = 4.2, expanded_w = 250),
    use_dash_theme(
      bg            = "#f5f5f7",
      surface       = "#ffffff",
      border        = "#e5e5ea",
      text          = "#1c1c28",
      muted         = "#8a8aa0",
      accent        = "#2f6f8f",
      accent_soft   = "#f5f5f7",
      navbar_bg     = "#ffffff",
      navbar_text   = "#1c1c28",
      sidebar_bg    = "#f7fbfe",
      sidebar_text  = "#34546c",
      sidebar_hover = "#eaf4fb",
      radius        = 10
    ),
    shinyjs::useShinyjs(),
    shinybusy::use_busy_spinner(spin = "fading-circle", position = "full-page"),
    tags$head(tags$style(app_css)),
    conditionalPanel(
      condition = "['dashboard','map','reports','explorer'].indexOf(input.tabs) >= 0",
      mod_filters_ui("filters")
    ),
    bs4TabItems(
      bs4TabItem(tabName = "home",      home_ui()),
      bs4TabItem(tabName = "dashboard", mod_dashboard_ui("dashboard")),
      bs4TabItem(tabName = "map",       mod_map_ui("map")),
      bs4TabItem(tabName = "reports",   mod_reports_ui("reports")),
      bs4TabItem(tabName = "explorer",  mod_explorer_ui("explorer")),
      bs4TabItem(tabName = "cache",     mod_cache_ui("cache")),
      bs4TabItem(tabName = "about",     about_ui())
    )
  )
)

# -- Server ----------------------------------------------------
server <- function(input, output, session) {
  cache   <- mod_cache_server("cache")
  filters <- mod_filters_server("filters", r_data = cache$r_data)

  observeEvent(input$go_graph,   updateTabItems(session, "tabs", "dashboard"))
  observeEvent(input$go_map,     updateTabItems(session, "tabs", "map"))
  observeEvent(input$go_reports, updateTabItems(session, "tabs", "reports"))
  observeEvent(input$go_source,  updateTabItems(session, "tabs", "cache"))

  mod_dashboard_server(
    "dashboard",
    r_filtered = filters$r_filtered,
    r_latest   = filters$r_latest
  )

  mod_map_server("map", r_latest = filters$r_latest, r_filters = filters)

  mod_reports_server(
    "reports",
    r_filtered = filters$r_filtered,
    r_latest   = filters$r_latest,
    r_meta     = cache$r_meta
  )

  mod_explorer_server("explorer", r_filtered = filters$r_filtered)

  r_home_latest <- reactive({
    df <- cache$r_data()
    req(nrow(df) > 0)
    current_year <- max(df$year, na.rm = TRUE)
    df |>
      filter(year == current_year, geography_type == "State") |>
      group_by(condition, area, state_abbr) |>
      filter(week == max(week, na.rm = TRUE)) |>
      ungroup()
  })

  output$home_ytd_total <- renderText({
    scales::comma(sum_num(r_home_latest()$cum_ytd_current_year))
  })

  output$home_week_total <- renderText({
    scales::comma(sum_num(r_home_latest()$current_week))
  })

  output$home_state_count <- renderText({
    latest <- r_home_latest() |>
      group_by(area) |>
      summarise(
        ytd  = sum_num(cum_ytd_current_year),
        week = sum_num(current_week),
        .groups = "drop"
      ) |>
      filter(ytd > 0 | week > 0)
    as.character(nrow(latest))
  })

  output$home_cache_rows <- renderText({
    scales::comma(nrow(cache$r_data()))
  })

  output$nav_header_status <- renderUI({
    meta <- cache$r_meta()
    tags$div(
      class = "navbar-status-wrap",
      tags$div(
        class = "navbar-refresh-badge",
        paste("Cache", scales::comma(meta$rows), "rows")
      ),
      tags$div(
        class = "navbar-refresh-badge",
        if (!is.null(meta$latest_week) && !is.na(meta$latest_week))
          paste0("Latest week: ", meta$latest_week, " in ", meta$latest_year %||% "")
        else
          "Latest week: --"
      )
    )
  })
}

shinyApp(ui, server)
