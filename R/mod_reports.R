# R/mod_reports.R
# Module: email-ready summary text, PDF report generation, and CSV download.

mod_reports_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-hero",
      h2("Reports"),
      p("Generate filtered exports, email-ready surveillance summaries, and a PDF report.")
    ),

    # ── Local report filters ───────────────────────────────────────
    bs4Dash::box(
      width       = 12,
      title       = tagList(icon("filter"), "Report Filters"),
      status      = NULL,
      solidHeader = FALSE,
      collapsible = TRUE,
      p(class = "text-muted small mb-3",
        "These filters apply only to this page and refine the global sidebar selection."),
      fluidRow(
        column(
          width = 4,
          selectizeInput(
            ns("report_areas"),
            "Areas",
            choices  = NULL,
            selected = NULL,
            multiple = TRUE,
            options  = list(plugins = list("remove_button"),
                            placeholder = "All areas")
          )
        ),
        column(
          width = 4,
          selectizeInput(
            ns("report_conditions"),
            "Conditions",
            choices  = NULL,
            selected = NULL,
            multiple = TRUE,
            options  = list(plugins = list("remove_button"),
                            placeholder = "All conditions")
          )
        ),
        column(
          width = 4,
          selectizeInput(
            ns("report_years"),
            "Years",
            choices  = NULL,
            selected = NULL,
            multiple = TRUE,
            options  = list(plugins = list("remove_button"),
                            placeholder = "All years")
          )
        )
      ),
      fluidRow(
        column(
          width = 8,
          sliderInput(
            ns("report_weeks"),
            "MMWR week range",
            min   = 1,
            max   = 53,
            value = c(1, 53),
            step  = 1,
            ticks = FALSE
          )
        ),
        column(
          width = 4,
          uiOutput(ns("filter_summary"))
        )
      )
    ),

    # ── Generate output + email preview ───────────────────────────
    fluidRow(
      column(
        width = 4,
        bs4Dash::box(
          width       = 12,
          title       = "Generate Output",
          status      = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          textInput(ns("email_to"),      "Email recipient",
                    placeholder = "name@example.com"),
          textInput(ns("email_subject"), "Email subject",
                    value = "Hantavirus Weekly Surveillance Summary"),
          div(
            class = "button-row",
            actionButton(ns("prepare_email"),    "Prepare Email Summary",
                         icon = icon("envelope"),   class = "btn-outline-secondary"),
            downloadButton(ns("download_report"), "Generate PDF Report",
                           class = "btn-report"),
            downloadButton(ns("download_data"),   "Download Filtered CSV",
                           class = "btn-outline-secondary")
          )
        )
      ),
      column(
        width = 8,
        bs4Dash::box(
          width       = 12,
          title       = "Email-ready Summary",
          status      = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          p(class = "text-muted small",
            "Copy this text into an email, or use the mailto link to open a draft directly."),
          verbatimTextOutput(ns("email_summary")),
          uiOutput(ns("mailto_link"))
        )
      )
    ),

    # ── Report preview table ───────────────────────────────────────
    fluidRow(
      column(
        width = 12,
        bs4Dash::box(
          width       = 12,
          title       = "Report Preview",
          status      = NULL,
          solidHeader = FALSE,
          collapsible = TRUE,
          div(
            class = "load-frame",
            shinycssloaders::withSpinner(DT::DTOutput(ns("report_preview")), type = 6)
          )
        )
      )
    )
  )
}

mod_reports_server <- function(id, r_filtered, r_latest, r_meta) {
  moduleServer(id, function(input, output, session) {

    # ── Area choices ───────────────────────────────────────────────
    r_area_choices <- reactive(sort(unique(r_filtered()$area)))

    observeEvent(r_area_choices(), {
      areas    <- r_area_choices()
      selected <- intersect(isolate(input$report_areas) %||% character(0), areas)
      updateSelectizeInput(session, "report_areas", choices = areas, selected = selected)
    }, ignoreInit = FALSE)

    # ── Condition choices ──────────────────────────────────────────
    r_condition_choices <- reactive(sort(unique(r_filtered()$condition)))

    observeEvent(r_condition_choices(), {
      conds    <- r_condition_choices()
      selected <- intersect(isolate(input$report_conditions) %||% character(0), conds)
      updateSelectizeInput(session, "report_conditions", choices = conds, selected = selected)
    }, ignoreInit = FALSE)

    # ── Year choices ───────────────────────────────────────────────
    r_year_choices <- reactive(sort(unique(r_filtered()$year)))

    observeEvent(r_year_choices(), {
      years    <- r_year_choices()
      selected <- intersect(
        as.integer(isolate(input$report_years) %||% character(0)),
        years
      )
      updateSelectizeInput(session, "report_years", choices = years, selected = selected)
    }, ignoreInit = FALSE)

    # ── Week slider — clamp to available range ─────────────────────
    observeEvent(r_filtered(), {
      df     <- r_filtered()
      wk_min <- suppressWarnings(min(as.numeric(df$week), na.rm = TRUE))
      wk_max <- suppressWarnings(max(as.numeric(df$week), na.rm = TRUE))
      if (!is.finite(wk_min)) { wk_min <- 1; wk_max <- 53 }
      cur <- isolate(input$report_weeks) %||% c(wk_min, wk_max)
      cur <- pmax(pmin(cur, wk_max), wk_min)
      updateSliderInput(session, "report_weeks",
                        min = wk_min, max = wk_max, value = cur)
    }, ignoreInit = FALSE)

    # ── Locally filtered data ──────────────────────────────────────
    r_report_filtered <- reactive({
      df <- r_filtered()

      areas <- input$report_areas %||% character(0)
      if (length(areas) > 0) df <- filter(df, area %in% areas)

      conds <- input$report_conditions %||% character(0)
      if (length(conds) > 0) df <- filter(df, condition %in% conds)

      yrs <- as.integer(input$report_years %||% character(0))
      if (length(yrs) > 0) df <- filter(df, year %in% yrs)

      wk <- input$report_weeks %||% c(1, 53)
      df <- filter(df, as.numeric(week) >= wk[1], as.numeric(week) <= wk[2])

      df
    })

    r_report_latest <- reactive({
      r_report_filtered() |>
        group_by(year, condition, area) |>
        filter(week == max(week, na.rm = TRUE)) |>
        ungroup()
    })

    # ── Filter summary badge ───────────────────────────────────────
    output$filter_summary <- renderUI({
      n_rows  <- nrow(r_report_filtered())
      n_total <- nrow(r_filtered())
      div(
        class = "filter-summary",
        style = "margin-top: 24px;",
        scales::comma(n_rows), " of ", scales::comma(n_total),
        " rows after local filters"
      )
    })

    # ── Email summary text ─────────────────────────────────────────
    r_email_text <- reactive({
      df     <- r_report_filtered()
      latest <- r_report_latest()
      meta   <- r_meta()
      wk     <- input$report_weeks %||% c(1, 53)

      sel_years <- sort(unique(df$year))
      sel_conds <- sort(unique(df$condition))
      sel_areas <- sort(unique(df$area))

      paste0(
        "Hantavirus Weekly Surveillance Summary\n\n",
        "Selected years:      ", paste(sel_years, collapse = ", "),           "\n",
        "MMWR week range:     ", wk[1], " to ", wk[2],                       "\n",
        "Conditions:          ", paste(sel_conds, collapse = "; "),           "\n",
        "Reporting areas:     ", paste(sel_areas, collapse = "; "),           "\n\n",
        "Latest MMWR week:    ", max(df$week,                na.rm = TRUE),   "\n",
        "Latest YTD cases:    ", scales::comma(sum_num(latest$cum_ytd_current_year)), "\n",
        "Current week cases:  ", scales::comma(sum_num(latest$current_week)), "\n",
        "Areas included:      ", n_distinct(df$area),                         "\n\n",
        "CDC cache pulled:    ", meta$last_pulled %||% "Unknown",             "\n",
        "Source: CDC NNDSS weekly data are provisional and subject to revision.\n"
      )
    })

    observeEvent(input$prepare_email, {
      showNotification(
        "Email summary ready. Copy the text below or use the mailto link.",
        type = "message"
      )
    })

    output$email_summary <- renderText(r_email_text())

    output$mailto_link <- renderUI({
      to <- trimws(input$email_to %||% "")
      if (nchar(to) == 0) {
        return(p(class = "text-muted small",
                 "Enter a recipient address to enable the mailto link."))
      }
      subject <- utils::URLencode(input$email_subject, reserved = TRUE)
      body    <- utils::URLencode(r_email_text(),      reserved = TRUE)
      tags$a(
        href  = paste0("mailto:", to, "?subject=", subject, "&body=", body),
        class = "btn btn-outline-primary btn-sm mt-1",
        "Open Email Draft"
      )
    })

    # ── Report preview table ───────────────────────────────────────
    output$report_preview <- DT::renderDT({
      r_report_latest() |>
        mutate(sort_ytd = as.numeric(unlist(cum_ytd_current_year))) |>
        arrange(desc(sort_ytd)) |>
        select(year, week, condition, area,
               current_week, cum_ytd_current_year, cum_ytd_previous_year) |>
        display_col_names() |>
        DT::datatable(
          selection = "single",
          options   = list(pageLength = 10, scrollX = TRUE)
        )
    })

    # ── Downloads ─────────────────────────────────────────────────
    output$download_data <- downloadHandler(
      filename = function() paste0("cdc_hantavirus_filtered_", Sys.Date(), ".csv"),
      content  = function(file) readr::write_csv(r_report_filtered(), file)
    )

    output$download_report <- downloadHandler(
      filename = function() paste0("hantavirus_weekly_summary_", Sys.Date(), ".pdf"),
      content  = function(file) {
        shinybusy::show_modal_spinner(
          spin = "fading-circle",
          text = "Rendering PDF report from filtered data..."
        )
        on.exit(shinybusy::remove_modal_spinner(), add = TRUE)

        wk       <- input$report_weeks %||% c(1, 53)
        template <- ensure_report_template()
        tmp_csv  <- tempfile(fileext = ".csv")
        readr::write_csv(r_report_filtered(), tmp_csv)
        tmp_pdf  <- tempfile(fileext = ".pdf")

        tryCatch(
          {
            rmarkdown::render(
              input       = template,
              output_file = tmp_pdf,
              params = list(
                data_file    = tmp_csv,
                report_title = "Hantavirus Weekly Surveillance Summary",
                week_min     = wk[1],
                week_max     = wk[2],
                years        = paste(sort(unique(r_report_filtered()$year)),      collapse = ", "),
                areas        = paste(sort(unique(r_report_filtered()$area)),      collapse = ", "),
                conditions   = paste(sort(unique(r_report_filtered()$condition)), collapse = ", ")
              ),
              envir = new.env(parent = globalenv()),
              quiet = TRUE
            )
            file.copy(tmp_pdf, file, overwrite = TRUE)
          },
          error = function(e) {
            stop(
              "PDF generation failed. ",
              "Install TinyTeX with: tinytex::install_tinytex()\n",
              "Error: ", e$message
            )
          }
        )
      }
    )
  })
}
