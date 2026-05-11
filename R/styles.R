app_titles <- dash_titles(
  brand_text           = "Health Tracker",
  app_name             = "Hantavirus Health Tracker",
  icon                 = "virus",
  icon_shape           = "rounded",
  icon_color           = "#1c1c28",
  color                = "#f5f5f7",
  spacing              = "0",
  # collapsed/expanded must be set explicitly — the *_text params are
  # only rendered when the matching mode includes text ("icon-text" or
  # "text-only"). Omitting these leaves the default "icon-only" collapsed
  # mode, which sets TEXT_COLLAPSED = false in the JS and silently
  # discards collapsed_text regardless of its value.
  collapsed            = "text-only",
  expanded             = "icon-text",
  collapsed_text       = "HHT",
  expanded_text        = "Health Tracker",
  expanded_text_weight = 700
)

app_css <- HTML("
  /* ── Typography ───────────────────────────────────────────── */
  body,
  .content-wrapper,
  .main-sidebar,
  .main-header {
    font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', system-ui, sans-serif;
    -webkit-font-smoothing: antialiased;
  }

  /* ── Layout ───────────────────────────────────────────────── */
  .content-wrapper { background: #f5f5f7; }

  /* ── Navbar ───────────────────────────────────────────────── */
  .main-header.navbar {
    background: #ffffff !important;
    border-bottom: 1px solid #e5e5ea !important;
    box-shadow: none !important;
    position: relative;
  }

  /* ── Sidebar ──────────────────────────────────────────────── */
  .main-sidebar {
    background: #f7fbfe !important;
    border-right: 1px solid #dcebf5 !important;
    box-shadow: none !important;
  }
  .brand-link {
    background: #f7fbfe !important;
    border-bottom: 1px solid #dcebf5 !important;
    color: #1c1c28 !important;
  }
  .main-sidebar .nav-link {
    color: #34546c !important;
    border-radius: 7px;
    margin: 2px 8px;
    font-size: 0.875rem;
    font-weight: 500;
    transition: background 0.12s, color 0.12s, transform 0.12s;
  }
  .main-sidebar .nav-link:hover {
    background: #eaf4fb !important;
    color: #1c1c28 !important;
    transform: translateX(2px);
  }
  .main-sidebar .nav-link.active {
    background: #2f6f8f !important;
    color: #ffffff !important;
    font-weight: 600;
  }

  /* ── Cards / Boxes — no colored accents ─────────────────── */
  .card, .box {
    border-radius: 10px !important;
    border: 1px solid #e5e5ea !important;
    box-shadow: 0 1px 4px rgba(0, 0, 0, 0.04) !important;
    background: #ffffff;
    overflow: visible !important;
  }
  /* Card body must also be visible so leaflet legend isn't clipped */
  .card-body { overflow: visible !important; }
  /* Neutralise any bs4Dash status colour left-borders/headers */
  .card.card-primary,  .card.card-info,    .card.card-success,
  .card.card-warning,  .card.card-danger,  .card.card-secondary,
  .card.card-dark,     .card.card-light {
    border-top:   1px solid #e5e5ea !important;
    border-left:  1px solid #e5e5ea !important;
  }
  .card-header {
    background: #ffffff !important;
    border-bottom: 1px solid #f0f0f5 !important;
    padding: 14px 18px !important;
  }
  .card-title {
    font-weight: 600 !important;
    color: #1c1c28 !important;
    font-size: 0.875rem !important;
    letter-spacing: 0.01em;
  }
  .small-note, .text-muted { color: #8a8aa0 !important; }

  /* ── Page hero ────────────────────────────────────────────── */
  .page-hero {
    background: #ffffff;
    border: 1px solid #e5e5ea;
    border-radius: 10px;
    padding: 22px 24px;
    margin-bottom: 16px;
  }
  .page-hero h2 {
    margin: 0 0 4px;
    color: #1c1c28;
    font-weight: 700;
    font-size: 1.25rem;
    letter-spacing: -0.01em;
  }
  .page-hero p {
    margin: 0;
    color: #8a8aa0;
    line-height: 1.5;
    font-size: 0.875rem;
  }

  /* ── Navbar status badges ─────────────────────────────────── */
  .navbar-status-host { list-style: none; margin-bottom: 0; }
  .navbar-status-wrap { display: flex; align-items: center; gap: 8px; padding-right: 12px; }
  .navbar-refresh-badge {
    border: 1px solid #e5e5ea;
    color: #5c5c72;
    background: #f5f5f7;
    padding: 5px 10px;
    border-radius: 6px;
    font-size: 0.75rem;
    font-weight: 500;
  }

  /* ── Page toolbar ─────────────────────────────────────────── */
  .page-toolbar {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 12px;
    flex-wrap: wrap;
    margin-bottom: 14px;
  }

  /* ── Metric strip ─────────────────────────────────────────── */
  .metric-strip {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    gap: 12px;
    margin-bottom: 16px;
  }
  .metric-tile {
    background: #ffffff;
    border: 1px solid #e5e5ea;
    border-radius: 10px;
    padding: 18px 20px;
    min-height: 108px;
    position: relative;
    overflow: hidden;
    transition: border-color 0.14s, box-shadow 0.14s, transform 0.14s;
  }
  .metric-tile:hover {
    border-color: #cddfec;
    box-shadow: 0 6px 18px rgba(47, 111, 143, 0.08) !important;
    transform: translateY(-1px);
  }
  .metric-title {
    margin: 0 0 10px;
    color: #8a8aa0;
    font-size: 0.7rem;
    font-weight: 600;
    text-transform: uppercase;
    letter-spacing: 0.07em;
  }
  .metric-value {
    color: #1c1c28;
    font-size: 1.9rem;
    font-weight: 700;
    line-height: 1.05;
    letter-spacing: -0.03em;
  }
  .metric-tile:nth-child(1) .metric-value { color: #2f6f8f; }
  .metric-tile:nth-child(2) .metric-value { color: #8a5a00; }
  .metric-tile:nth-child(3) .metric-value { color: #2f7d5c; }
  .metric-tile:nth-child(4) .metric-value { color: #5d5d76; }
  .metric-note {
    margin-top: 7px;
    color: #8a8aa0;
    font-size: 0.78rem;
    line-height: 1.4;
  }

  /* ── Filters ─────────────────────────────────────────────── */
  .filter-panel .form-group { margin-bottom: 14px; }
  .filter-panel label { color: #1c1c28; font-weight: 600; font-size: 0.82rem; }
  .selectize-control .selectize-input {
    border: 1px solid #e2e2e8 !important;
    border-radius: 7px !important;
    min-height: 36px;
    background: #ffffff !important;
    color: #1c1c28 !important;
    box-shadow: none !important;
    font-size: 0.875rem;
    transition: border-color 0.12s, box-shadow 0.12s;
  }
  .selectize-control.focus .selectize-input {
    border-color: #8bb8d2 !important;
    box-shadow: 0 0 0 3px rgba(47, 111, 143, 0.10) !important;
  }
  .selectize-control.multi .selectize-input > div {
    background: #f0f0f5 !important;
    border: 1px solid #e2e2e8 !important;
    color: #1c1c28 !important;
    font-weight: 500;
    border-radius: 4px;
  }
  .selectize-dropdown .active {
    background: #f5f5f7 !important;
    color: #1c1c28 !important;
  }
  .filter-summary {
    border: 1px solid #e5e5ea;
    background: #f9f9fb;
    border-radius: 7px;
    padding: 9px 12px;
    color: #5c5c72;
    font-size: 0.82rem;
  }

  /* ── Info callout (educational panels) ───────────────────── */
  .info-callout {
    background: #f9f9fb;
    border: 1px solid #e5e5ea;
    border-radius: 8px;
    padding: 14px 16px;
    margin-bottom: 0;
  }
  .home-equal-row {
    display: flex;
    flex-wrap: wrap;
    align-items: stretch;
  }
  .home-equal-row > [class*='col-'] {
    display: flex;
    align-items: stretch;
  }
  .home-equal-row .card,
  .home-equal-row .box {
    width: 100%;
    display: flex;
    flex-direction: column;
  }
  .home-equal-row .card-body {
    flex: 1 1 auto;
  }
  .callout-overview  { background: #f3f9fc; border-color: #d7ebf5; }
  .callout-clinical  { background: #fff8ec; border-color: #f2dfbd; }
  .callout-geography { background: #f0faf5; border-color: #cfe9dc; }
  .callout-prevention { background: #f4f9ff; border-color: #d8e9fa; }
  .callout-navigate  { background: #f7f6fb; border-color: #e2def0; }
  .info-callout h6 {
    margin: 0 0 6px;
    color: #1c1c28;
    font-weight: 700;
    font-size: 0.72rem;
    text-transform: uppercase;
    letter-spacing: 0.07em;
  }
  .info-callout p, .info-callout li {
    color: #4a4a6a;
    font-size: 0.875rem;
    line-height: 1.65;
    margin-bottom: 0;
  }
  .info-callout ul { margin-bottom: 0; padding-left: 18px; }
  .info-callout li + li { margin-top: 3px; }

  /* ── Stat highlight row inside callout ───────────────────── */
  .disease-stat-row {
    display: grid;
    grid-template-columns: repeat(3, 1fr);
    gap: 10px;
    margin-top: 14px;
  }
  .disease-stat {
    background: #ffffff;
    border: 1px solid #e5e5ea;
    border-radius: 8px;
    padding: 12px 14px;
    text-align: center;
  }
  .disease-stat-value {
    display: block;
    font-size: 1.35rem;
    font-weight: 700;
    color: #1c1c28;
    letter-spacing: -0.02em;
  }
  .disease-stat-label {
    display: block;
    font-size: 0.72rem;
    color: #8a8aa0;
    margin-top: 2px;
    font-weight: 500;
  }

  /* ── Resource grid ───────────────────────────────────────── */
  .resource-grid {
    display: grid;
    grid-template-columns: repeat(2, minmax(0, 1fr));
    gap: 10px;
  }
  .resource-link {
    display: block;
    border: 1px solid #e5e5ea;
    border-radius: 8px;
    padding: 14px 16px;
    background: #ffffff;
    color: #1c1c28 !important;
    text-decoration: none !important;
    transition: border-color 0.13s, box-shadow 0.13s;
  }
  .resource-link:hover {
    border-color: #c8c8d4;
    box-shadow: 0 6px 18px rgba(47, 111, 143, 0.08);
    text-decoration: none !important;
  }
  .resource-link strong { display: block; margin-bottom: 3px; font-size: 0.875rem; font-weight: 600; }
  .resource-link span { color: #8a8aa0; font-size: 0.82rem; }

  /* ── Map layout ─────────────────────────────────────────── */
  .map-canvas-head {
    display: grid;
    grid-template-columns: auto 1fr;
    align-items: start;
    gap: 16px;
    margin-bottom: 12px;
  }
  .map-canvas-head > div:first-child {
    min-width: 0;
    padding-top: 2px;
  }
  .map-control-overlay {
    background: #ffffff;
    border: 1px solid #e5e5ea;
    border-radius: 8px;
    padding: 12px 14px 8px;
    min-width: 0;
  }
  .map-control-wide {
    display: grid;
    grid-template-columns: repeat(3, minmax(140px, 1fr));
    gap: 12px;
    align-items: start;
    width: 100%;
  }
  .map-control-overlay .form-group { margin-bottom: 0; min-width: 0; }
  .map-control-wide .selectize-control { width: 100%; min-width: 0; }
  /* Helper note beneath state filter */
  .map-states-note {
    margin-top: 4px;
    margin-bottom: 0;
    font-size: 0.72rem !important;
    color: #aaaabc !important;
    line-height: 1.3;
  }
  /* Disabled selectize — visual gray-out */
  .selectize-control.disabled .selectize-input,
  .selectize-control.disabled .selectize-input * {
    opacity: 0.45 !important;
    cursor: not-allowed !important;
    pointer-events: none !important;
    background: #f5f5f7 !important;
  }
  .map-summary {
    margin-top: 8px;
    color: #5c5c72;
    font-size: 0.82rem;
    font-weight: 600;
  }
  .map-filter-summary {
    margin-top: 6px;
    color: #6b6b80;
    font-size: 0.76rem;
    line-height: 1.45;
    max-width: 680px;
  }
  .map-metric-note {
    color: #8a5a00 !important;
  }
  .plotly .modebar { opacity: 0.15; }
  .plotly:hover .modebar { opacity: 1; }

  /* ── Map proxy loading overlay ──────────────────────────── */
  .map-proxy-overlay {
    display: none;
    position: absolute;
    inset: 0;
    background: rgba(245, 245, 247, 0.72);
    backdrop-filter: blur(3px);
    -webkit-backdrop-filter: blur(3px);
    z-index: 1200;
    border-radius: 6px;
    padding-top: 270px;
    text-align: center;
    pointer-events: none;
  }
  .map-proxy-spinner {
    display: inline-block;
    width: 34px;
    height: 34px;
    border: 3px solid #e0eaf2;
    border-top-color: #2f6f8f;
    border-radius: 50%;
    animation: map-spin 0.75s linear infinite;
  }
  @keyframes map-spin {
    to { transform: rotate(360deg); }
  }

  /* ── Map legend overlay (uiOutput, not a Leaflet control) ── */
  .map-legend-overlay {
    position: absolute;
    bottom: 30px;
    right: 10px;
    z-index: 900;
    background: #ffffff;
    border: 1px solid #e5e5ea;
    border-radius: 9px;
    box-shadow: 0 2px 12px rgba(0,0,0,0.08);
    padding: 10px 14px;
    min-width: 110px;
    max-width: min(220px, calc(100% - 20px));
    font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', system-ui, sans-serif;
    pointer-events: none;
  }

  /* ── Leaflet map ─────────────────────────────────────────── */
  .leaflet-container {
    background: #eef2f7;
    border-radius: 6px;
    font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', system-ui, sans-serif;
  }
  /* Zoom control */
  .leaflet-control-zoom {
    border: 1px solid #e5e5ea !important;
    border-radius: 8px !important;
    box-shadow: 0 1px 6px rgba(0,0,0,0.07) !important;
  }
  .leaflet-control-zoom a {
    color: #1c1c28 !important;
    background: #ffffff !important;
    border-color: #e5e5ea !important;
    font-size: 15px !important;
    line-height: 28px !important;
    width: 28px !important;
    height: 28px !important;
  }
  .leaflet-control-zoom a:hover {
    background: #f5f5f7 !important;
    color: #2f6f8f !important;
  }
  .leaflet-control-zoom-in  { border-radius: 7px 7px 0 0 !important; }
  .leaflet-control-zoom-out { border-radius: 0 0 7px 7px !important; border-top: 1px solid #e5e5ea !important; }
  /* Legend */
  .leaflet-control.info.legend {
    background: #ffffff !important;
    border: 1px solid #e5e5ea !important;
    border-radius: 8px !important;
    box-shadow: 0 2px 12px rgba(0,0,0,0.08) !important;
    padding: 10px 14px !important;
    font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', system-ui, sans-serif !important;
    font-size: 12px !important;
    color: #4a4a6a !important;
    line-height: 1.7 !important;
    min-width: 100px;
  }
  /* Legend title — leaflet emits the title as the first div child */
  .leaflet-control.info.legend > div:first-child {
    font-weight: 700 !important;
    color: #1c1c28 !important;
    font-size: 11px !important;
    text-transform: uppercase !important;
    letter-spacing: 0.06em !important;
    margin-bottom: 6px !important;
    display: block;
  }
  /* Colour swatches */
  .leaflet-control.info.legend i {
    width: 14px !important;
    height: 14px !important;
    border-radius: 3px !important;
    display: inline-block;
    margin-right: 6px;
    opacity: 0.88;
    vertical-align: middle;
  }
  /* Control container must be visible so the legend is never clipped */
  .leaflet-control-container { overflow: visible !important; }
  /* Tooltip — inline styles from labelOptions() take precedence; no !important overrides here */
  .leaflet-tooltip {
    border-radius: 8px;
  }

  /* ── Cache / code paths ──────────────────────────────────── */
  .cache-path {
    font-family: 'SF Mono', 'Fira Mono', Consolas, 'Courier New', monospace;
    font-size: 0.78rem;
    color: #5c5c72;
    background: #f5f5f7;
    border: 1px solid #e5e5ea;
    border-radius: 6px;
    padding: 7px 10px;
    word-break: break-all;
  }

  /* ── Buttons ─────────────────────────────────────────────── */
  .btn { border-radius: 7px !important; font-weight: 600; font-size: 0.85rem; }
  .btn-primary {
    background: #1c1c28 !important;
    border-color: #1c1c28 !important;
    color: #ffffff !important;
  }
  .btn-primary:hover {
    background: #2e2e42 !important;
    border-color: #2e2e42 !important;
  }
  .btn-outline-secondary {
    border-color: #e2e2e8 !important;
    color: #4a4a6a !important;
    background: #ffffff !important;
  }
  .btn-outline-secondary:hover {
    background: #f5f5f7 !important;
    border-color: #c8c8d4 !important;
    color: #1c1c28 !important;
  }
  .button-row { display: flex; gap: 8px; flex-wrap: wrap; align-items: center; }
  .button-row .btn, .button-row .shiny-download-link { margin-bottom: 8px; }
  .btn-report {
    background: #ffffff !important;
    border: 1px solid #e2e2e8 !important;
    color: #1c1c28 !important;
  }
  .btn-report:hover {
    background: #f5f5f7 !important;
    border-color: #c8c8d4 !important;
  }

  /* ── Load frame — fix overlay glitch ─────────────────────── */
  /*
     .load-message divs are static HTML that stay rendered after the
     plot appears, layering over the chart.  Hide them entirely; the
     shinycssloaders spinner already communicates loading state.
  */
  .load-message { display: none !important; }
  .load-frame   { position: relative; }

  /* ── Spinner z-index alignment ───────────────────────────── */
  .shiny-spinner-output-container { position: relative; }

  /* ── Notifications ───────────────────────────────────────── */
  .shinybusy-modal-text,
  .shiny-notification-message { font-weight: 600; }

  /* ── Responsive ──────────────────────────────────────────── */
  @media (max-width: 1200px) {
    .metric-strip        { grid-template-columns: repeat(2, minmax(0, 1fr)); }
    .resource-grid       { grid-template-columns: 1fr; }
    .disease-stat-row    { grid-template-columns: 1fr; }
  }
  @media (max-width: 900px) {
    .map-canvas-head     { grid-template-columns: 1fr; }
    .map-control-wide    { grid-template-columns: 1fr 1fr; }
    .leaflet-container   { border-radius: 4px; }
  }
  @media (max-width: 700px) {
    .metric-strip        { grid-template-columns: 1fr; }
    .map-control-wide    { grid-template-columns: 1fr; }
  }
")
