# R/mod_map.R
# Module: US state choropleth built on leaflet + cached sf geometry.

mod_map_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "page-hero",
      h2("State Map"),
      p("A filtered choropleth view of latest selected state-level hantavirus counts.")
    ),
    bs4Dash::box(
      width        = 12,
      title        = "Filtered U.S. State Map",
      status       = NULL,
      solidHeader  = FALSE,
      collapsible  = TRUE,
      div(
        class = "map-canvas-head",
        div(
          p(class = "text-muted small mb-0",
            "Map reflects selected years, weeks, conditions, and areas."),
          uiOutput(ns("map_summary")),
          uiOutput(ns("map_filter_summary"))
        ),
        div(
          class = "map-control-overlay map-control-wide",
          div(
            selectizeInput(
              ns("map_metric"), "Map metric",
              choices  = c("YTD cases" = "ytd_cases", "Current week" = "current_wk_cases"),
              selected = "ytd_cases",
              multiple = FALSE,
              options  = list(create = FALSE)
            ),
            uiOutput(ns("map_metric_note"))
          ),
          div(
            selectizeInput(
              ns("map_states"), "State filter",
              choices  = stats::setNames(STATE_ABBR_LOOKUP$state_abbr, STATE_ABBR_LOOKUP$area),
              selected = character(0),
              multiple = TRUE,
              options  = list(plugins     = list("remove_button"),
                              placeholder = "Select state(s) to zoom")
            ),
            tags$p(
              id    = ns("map_states_note"),
              class = "map-states-note text-muted",
              "Active only in 'Zoom to data states' view"
            )
          ),
          selectizeInput(
            ns("map_scope"), "View",
            choices  = c("Zoom to data states" = "data", "Full US view" = "all"),
            selected = "data",
            multiple = FALSE,
            options  = list(create = FALSE)
          )
        )
      ),
      div(
        class = "load-frame",
        div(
          id    = ns("map_loading"),
          class = "map-proxy-overlay",
          div(class = "map-proxy-spinner")
        ),
        uiOutput(ns("map_legend_ui")),
        shinycssloaders::withSpinner(
          leaflet::leafletOutput(ns("state_map"), height = 600),
          type = 6
        )
      ),
      tags$script(HTML(sprintf(
        "$(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"], a[data-bs-toggle=\"tab\"]', function() {
           setTimeout(function() {
             var widget = HTMLWidgets.find('#%s');
             if (widget && widget.getMap) widget.getMap().invalidateSize(true);
             window.dispatchEvent(new Event('resize'));
           }, 150);
         });",
        ns("state_map")
      )))
    )
  )
}

mod_map_server <- function(id, r_latest, r_filters = NULL) {
  moduleServer(id, function(input, output, session) {

    states_sf <- tryCatch(get_cached_states_map(), error = function(e) NULL)

    # ── Legend state (eager reactiveVal — updated inside the main observe) ──
    # renderUI is lazy and can miss the initial reactive flush; storing the
    # legend in a reactiveVal makes it eager so it fires whenever the observe fires.
    rv_legend <- reactiveVal(NULL)

    # ── Debounced state filter (avoids rapid redraws on multi-select) ─
    r_map_states_debounced <- reactive(input$map_states)

    make_case_scale <- function(values, fill_col) {
      metric_colors <- if (identical(fill_col, "current_wk_cases")) {
        c("#fff7ec", "#fee4b4", "#f89b53", "#c0392b")
      } else {
        c("#eef2f7", "#dbeafe", "#82b7d8", "#2f6f8f")
      }

      bins <- tibble::tibble(
        label = c("0", "1", "2-4", "5+"),
        min   = c(0, 1, 2, 5),
        max   = c(0, 1, 4, Inf),
        color = metric_colors
      )

      values <- suppressWarnings(as.numeric(values))
      present <- bins[vapply(seq_len(nrow(bins)), function(i) {
        any(!is.na(values) & values >= bins$min[i] & values <= bins$max[i])
      }, logical(1)), ]

      pal <- function(x) {
        x <- suppressWarnings(as.numeric(x))
        out <- rep("#dddde6", length(x))
        out[!is.na(x) & x == 0] <- metric_colors[1]
        out[!is.na(x) & x == 1] <- metric_colors[2]
        out[!is.na(x) & x >= 2 & x <= 4] <- metric_colors[3]
        out[!is.na(x) & x >= 5] <- metric_colors[4]
        out
      }

      list(pal = pal, legend = present)
    }

    # ── Enable / disable state filter based on scope ──────────────
    observeEvent(input$map_scope, {
      if (identical(input$map_scope, "all")) {
        updateSelectizeInput(session, "map_states", selected = character(0))
        shinyjs::disable("map_states")
      } else {
        shinyjs::enable("map_states")
      }
    }, ignoreInit = FALSE)

    observeEvent(r_map_df(), {
      choices_df <- r_map_df() |>
        filter(!is.na(state_abbr), !is.na(area)) |>
        distinct(area, state_abbr) |>
        arrange(area)

      choices <- stats::setNames(choices_df$state_abbr, choices_df$area)
      selected <- intersect(isolate(input$map_states) %||% character(0), choices_df$state_abbr)
      updateSelectizeInput(session, "map_states", choices = choices, selected = selected)
    }, ignoreInit = FALSE)

    # ── Data aggregation ──────────────────────────────────────────
    r_map_df <- reactive({
      r_latest() |>
        filter(geography_type == "State") |>
        mutate(
          week                 = int_vec(week),
          current_week         = num_vec(current_week),
          cum_ytd_current_year = num_vec(cum_ytd_current_year)
        ) |>
        group_by(state_abbr, area) |>
        summarise(
          ytd_cases        = if (any(!is.na(cum_ytd_current_year))) sum(cum_ytd_current_year, na.rm = TRUE) else NA_real_,
          current_wk_cases = if (any(!is.na(current_week)))         sum(current_week,         na.rm = TRUE) else NA_real_,
          latest_ytd_week  = if (any(!is.na(cum_ytd_current_year))) max(week[!is.na(cum_ytd_current_year)], na.rm = TRUE) else NA_integer_,
          latest_wk_week   = if (any(!is.na(current_week)))         max(week[!is.na(current_week)],         na.rm = TRUE) else NA_integer_,
          .groups = "drop"
        ) |>
        mutate(
          ytd_cases        = as.numeric(ytd_cases),
          current_wk_cases = as.numeric(current_wk_cases),
          latest_ytd_week  = suppressWarnings(as.integer(latest_ytd_week)),
          latest_wk_week   = suppressWarnings(as.integer(latest_wk_week))
        )
    })

    r_choropleth <- reactive({
      req(!is.null(states_sf))
      fill_col <- input$map_metric %||% "ytd_cases"
      week_col <- if (identical(fill_col, "current_wk_cases")) "latest_wk_week" else "latest_ytd_week"

      states_sf |>
        left_join(r_map_df(), by = c("state_abbr", "area")) |>
        mutate(
          map_value   = as.numeric(.data[[fill_col]]),
          metric_week = .data[[week_col]],
          has_data    = !is.na(map_value)
        )
    })

    build_viewport <- function(sf_data, scope, sel_states) {
      data_sf <- sf_data[sf_data$has_data, ]

      if (identical(scope, "all")) {
        return(list(type = "view", lng = -96, lat = 38, zoom = 4))
      }

      if (length(sel_states) > 0) {
        zoom_sf <- sf_data[sf_data$state_abbr %in% sel_states, ]
        if (nrow(zoom_sf) > 0) {
          bb <- sf::st_bbox(zoom_sf)
          lon_span <- bb[["xmax"]] - bb[["xmin"]]
          pad <- if (lon_span > 45) 1 else if (lon_span > 20) 2 else 3.5
          return(list(
            type = "bounds",
            xmin = bb[["xmin"]] - pad,
            ymin = bb[["ymin"]] - pad,
            xmax = bb[["xmax"]] + pad,
            ymax = bb[["ymax"]] + pad
          ))
        }
      }

      if (nrow(data_sf) > 0) {
        bb <- sf::st_bbox(data_sf)
        if ((bb[["xmax"]] - bb[["xmin"]]) < 55) {
          pad <- 3
          return(list(
            type = "bounds",
            xmin = bb[["xmin"]] - pad,
            ymin = bb[["ymin"]] - pad,
            xmax = bb[["xmax"]] + pad,
            ymax = bb[["ymax"]] + pad
          ))
        }
      }

      list(type = "view", lng = -96, lat = 38, zoom = 4)
    }

    apply_viewport <- function(proxy, viewport) {
      if (identical(viewport$type, "bounds")) {
        leaflet::fitBounds(proxy, viewport$xmin, viewport$ymin, viewport$xmax, viewport$ymax)
      } else {
        leaflet::setView(proxy, lng = viewport$lng, lat = viewport$lat, zoom = viewport$zoom)
      }
    }

    invalidate_map_size <- function(delay = 0) {
      shinyjs::runjs(paste0(
        "setTimeout(function(){",
        "var widget=HTMLWidgets.find('#", session$ns("state_map"), "');",
        "if(widget && widget.getMap) widget.getMap().invalidateSize(true);",
        "},", delay, ");"
      ))
    }

    r_viewport <- reactive({
      sf_data <- r_choropleth()
      scope <- input$map_scope %||% "data"
      sel_states <- if (identical(scope, "data")) {
        s <- r_map_states_debounced() %||% character(0); s[nzchar(s)]
      } else {
        character(0)
      }

      build_viewport(sf_data, scope, sel_states)
    })

    # ── Base map shell (rendered once) ────────────────────────────
    output$state_map <- leaflet::renderLeaflet({
      req(!is.null(states_sf))
      leaflet::leaflet(options = leaflet::leafletOptions(
        scrollWheelZoom    = FALSE,
        zoomControl        = TRUE,
        attributionControl = FALSE
      )) |>
        leaflet::addProviderTiles(
          "CartoDB.PositronNoLabels",
          options = leaflet::providerTileOptions(opacity = 0.40)
        ) |>
        leaflet::setView(lng = -96, lat = 38, zoom = 4)
    })
    outputOptions(output, "state_map", suspendWhenHidden = FALSE)

    # ── Polygon + legend + viewport ───────────────────────────────
    # Architecture: all reactive reads happen in the observe (required).
    # shinyjs::show goes into the CURRENT flush → browser renders overlay.
    # session$onFlushed defers the proxy draw calls to the NEXT flush →
    # browser sees overlay first, then map updates, then hide after 300 ms.
    # This also gives addLegend its own clean flush, fixing legend visibility.
    observe({
      req(!is.null(states_sf))

      # ── Read all reactive values ──────────────────────────────
      sf_data    <- r_choropleth()
      fill_col   <- input$map_metric %||% "ytd_cases"
      metric_lbl <- if (identical(fill_col, "current_wk_cases")) "Current week cases" else "YTD cases"
      viewport   <- isolate(r_viewport())

      # ── Pre-compute everything (outside onFlushed — needs reactive ctx) ──
      data_sf   <- sf_data[sf_data$has_data, ]
      nodata_sf <- sf_data[!sf_data$has_data, ]

      case_scale <- if (nrow(data_sf) > 0) make_case_scale(data_sf$map_value, fill_col) else NULL
      pal <- if (!is.null(case_scale)) case_scale$pal else NULL

      fmt_n     <- function(x) ifelse(is.na(x), "<span style='color:#8a8aa0'>--</span>", scales::comma(x))
      dot_color <- if (identical(fill_col, "current_wk_cases")) "#c0392b" else "#2f6f8f"

      make_tip <- function(area, map_value, ytd, wk, wk_num) {
        htmltools::HTML(paste0(
          "<div style='font-family:-apple-system,BlinkMacSystemFont,\"Segoe UI\",system-ui,sans-serif;",
          "font-size:13px;line-height:1.5;min-width:200px;background:#ffffff'>",
          "<div style='display:flex;align-items:center;gap:8px;",
          "padding-bottom:8px;margin-bottom:8px;border-bottom:1px solid #f0f0f5'>",
          "<span style='width:9px;height:9px;border-radius:50%;background:", dot_color,
          ";flex-shrink:0;display:inline-block'></span>",
          "<b style='font-size:13.5px;color:#1c1c28;font-weight:700'>",
          htmltools::htmlEscape(area), "</b>",
          "</div>",
          "<div style='display:grid;grid-template-columns:1fr auto;gap:4px 18px;align-items:baseline'>",
          "<span style='color:#8a8aa0;font-size:12px'>", metric_lbl, "</span>",
          "<span style='font-weight:700;color:#1c1c28;text-align:right'>", fmt_n(map_value), "</span>",
          "<span style='color:#8a8aa0;font-size:12px'>YTD cases</span>",
          "<span style='font-weight:600;color:#4a4a6a;text-align:right'>", fmt_n(ytd), "</span>",
          "<span style='color:#8a8aa0;font-size:12px'>Current week</span>",
          "<span style='font-weight:600;color:#4a4a6a;text-align:right'>", fmt_n(wk), "</span>",
          "<span style='color:#8a8aa0;font-size:12px'>Latest MMWR wk</span>",
          "<span style='font-weight:600;color:#4a4a6a;text-align:right'>",
          if (is.na(wk_num)) "<span style='color:#8a8aa0'>--</span>" else as.character(wk_num),
          "</span>",
          "</div></div>"
        ))
      }

      make_tip_nodata <- function(area) {
        htmltools::HTML(paste0(
          "<div style='font-family:-apple-system,BlinkMacSystemFont,\"Segoe UI\",system-ui,sans-serif;",
          "font-size:13px;line-height:1.5;background:#ffffff'>",
          "<div style='display:flex;align-items:center;gap:8px;margin-bottom:4px'>",
          "<span style='width:9px;height:9px;border-radius:50%;background:#c8c8d4;",
          "flex-shrink:0;display:inline-block'></span>",
          "<b style='font-size:13.5px;color:#1c1c28;font-weight:700'>",
          htmltools::htmlEscape(area), "</b>",
          "</div>",
          "<span style='color:#8a8aa0;font-size:12px'>No reportable numeric data</span>",
          "</div>"
        ))
      }

      data_labels <- lapply(seq_len(nrow(data_sf)), function(i) {
        make_tip(data_sf$area[i], data_sf$map_value[i],
                 data_sf$ytd_cases[i], data_sf$current_wk_cases[i],
                 data_sf$metric_week[i])
      })

      nodata_labels <- lapply(seq_len(nrow(nodata_sf)), function(i) {
        make_tip_nodata(nodata_sf$area[i])
      })

      label_opts <- leaflet::labelOptions(
        style = list(
          "background"    = "#ffffff",
          "border"        = "1px solid #e5e5ea",
          "border-radius" = "10px",
          "box-shadow"    = "0 6px 24px rgba(0,0,0,0.13)",
          "padding"       = "12px 16px"
        ),
        direction = "auto",
        opacity   = 1
      )

      # ── Build legend eagerly (before onFlushed) ──────────────
      # Computing here (inside the observe, before onFlushed) ensures the
      # legend updates on the very first reactive flush, not lazily later.
      legend_title <- div(
        style = paste0(
          "font-size:10.5px;font-weight:700;text-transform:uppercase;",
          "letter-spacing:0;color:#1c1c28;margin-bottom:7px"
        ),
        metric_lbl
      )
      no_data_key <- div(
        style = "display:flex;align-items:center;gap:7px;margin-top:5px",
        tags$span(
          style = paste0(
            "width:13px;height:13px;border-radius:3px;flex-shrink:0;",
            "background:#dddde6;border:1px solid #c8c8d4;display:inline-block"
          )
        ),
        tags$span(style = "color:#4a4a6a;font-size:11.5px", "No numeric data")
      )

      if (nrow(data_sf) == 0 || all(is.na(data_sf$map_value))) {
        rv_legend(
          div(
            class = "map-legend-overlay",
            legend_title,
            div(
              style = "color:#5c5c72;font-size:11.5px;line-height:1.35;max-width:150px",
              paste("No", tolower(metric_lbl), "for the current filters.")
            ),
            no_data_key
          )
        )
      } else {
        swatches <- mapply(function(col, lbl) {
          div(
            style = "display:flex;align-items:center;gap:7px;margin-bottom:3px",
            tags$span(
              style = paste0(
                "width:13px;height:13px;border-radius:3px;flex-shrink:0;",
                "background:", col, ";opacity:0.9;display:inline-block"
              )
            ),
            tags$span(style = "color:#4a4a6a;font-size:11.5px", lbl)
          )
        }, case_scale$legend$color, case_scale$legend$label, SIMPLIFY = FALSE)

        rv_legend(
          div(
            class = "map-legend-overlay",
            legend_title,
            tagList(swatches),
            no_data_key
          )
        )
      }

      # ── Show overlay in THIS flush ────────────────────────────
      shinyjs::runjs(paste0(
        "var el=document.getElementById('", session$ns("map_loading"), "');",
        "if(el) el.style.display='block';"
      ))

      # ── Draw in the NEXT flush (after browser renders the overlay) ──
      session$onFlushed(function() {

        proxy <- leaflet::leafletProxy("state_map", session) |>
          leaflet::clearShapes() |>
          leaflet::clearControls()

        if (nrow(nodata_sf) > 0) {
          proxy <- leaflet::addPolygons(
            proxy,
            data         = nodata_sf,
            fillColor    = "#dddde6",
            fillOpacity  = 0.72,
            color        = "#ffffff",
            weight       = 1.0,
            smoothFactor = 1.5,
            label        = nodata_labels,
            labelOptions = label_opts
          )
        }

        if (!is.null(pal) && nrow(data_sf) > 0) {
          proxy <- leaflet::addPolygons(
            proxy,
            data             = data_sf,
            fillColor        = ~pal(map_value),
            fillOpacity      = 0.88,
            color            = "#ffffff",
            weight           = 1.2,
            smoothFactor     = 1.5,
            highlightOptions = leaflet::highlightOptions(
              weight       = 2.8,
              color        = "#2f6f8f",
              fillOpacity  = 0.96,
              bringToFront = TRUE
            ),
            label        = data_labels,
            labelOptions = label_opts
          )

        }

        # ── Viewport ────────────────────────────────────────────
        invalidate_map_size()
        proxy <- apply_viewport(proxy, viewport)
        invalidate_map_size(150)

        # Hide overlay after the browser has finished rendering the map.
        # shinyjs::delay is unreliable inside onFlushed (its R→JS conversion
        # uses substitute() which misbehaves outside reactive context).
        # runjs with an explicit setTimeout and the full namespaced ID is safe.
        shinyjs::runjs(paste0(
          "setTimeout(function(){",
          "var el=document.getElementById('", session$ns("map_loading"), "');",
          "if(el) el.style.display='none';",
          "}, 300);"
        ))
      })
    })

    # ── Legend output — reads the eagerly-computed reactiveVal ────────────
    # rv_legend is written inside the main observe (eager), so this renderUI
    # always reflects the latest state without lazy-evaluation timing issues.
    observeEvent(r_viewport(), {
      viewport <- r_viewport()

      session$onFlushed(function() {
        invalidate_map_size()
        leaflet::leafletProxy("state_map", session) |>
          apply_viewport(viewport)
        invalidate_map_size(150)
      })
    }, ignoreInit = TRUE)

    output$map_legend_ui <- renderUI({ rv_legend() })

    output$map_metric_note <- renderUI({
      df <- r_map_df()
      fill_col <- input$map_metric %||% "ytd_cases"
      n_metric <- sum(!is.na(df[[fill_col]]))
      metric_lbl <- if (identical(fill_col, "current_wk_cases")) "current-week" else "YTD"

      if (n_metric > 0) return(NULL)

      tags$p(
        class = "map-states-note map-metric-note",
        paste("No", metric_lbl, "numeric values for the current filters")
      )
    })

    # ── Summary badge ─────────────────────────────────────────────
    output$map_summary <- renderUI({
      df    <- r_map_df()
      n_ytd <- sum(!is.na(df$ytd_cases))
      n_wk  <- sum(!is.na(df$current_wk_cases))
      scope <- input$map_scope %||% "data"
      sel   <- if (identical(scope, "data")) input$map_states %||% character(0) else character(0)

      div(
        class = "map-summary",
        scales::comma(n_ytd), " states with YTD data | ",
        scales::comma(n_wk),  " states with current-week data",
        if (length(sel) > 0) tagList(tags$br(), "Zoomed to: ", paste(sel, collapse = ", "))
      )
    })

    output$map_filter_summary <- renderUI({
      if (is.null(r_filters)) return(NULL)

      years <- r_filters$years()
      weeks <- r_filters$weeks()
      conds <- r_filters$condition()
      areas <- r_filters$area()

      year_text <- if (length(years) > 4) {
        paste0(min(years, na.rm = TRUE), "-", max(years, na.rm = TRUE))
      } else {
        paste(sort(years), collapse = ", ")
      }

      week_text <- if (length(weeks) == 53) {
        "all weeks"
      } else {
        paste0(length(weeks), " week(s), ", min(weeks, na.rm = TRUE), "-", max(weeks, na.rm = TRUE))
      }

      condition_text <- if (length(conds) > 1) paste(length(conds), "conditions") else (conds %||% "--")
      area_text <- if (length(areas) > 6) paste(length(areas), "areas") else paste(areas, collapse = ", ")

      div(
        class = "map-filter-summary",
        strong("Filtered by: "),
        "Year ", year_text, " | ",
        week_text, " | ",
        condition_text, " | ",
        area_text
      )
    })
  })
}
