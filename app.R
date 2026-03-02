library(httr)
library(jsonlite)
library(data.table)
library(stringr)
library(shiny)
library(bslib)
library(plotly)
library(lubridate)
library(DT)
library(dplyr)
library(tidyr)


# ── Data Pull ────────────────────────────────────────────────────────────────
pull_neso_stage6_skip_rate <- function() {
  url      <- "https://api.neso.energy/api/3/action/package_show"
  response <- GET(url, query = list(id = "skip-rates"))
  stop_for_status(response)
  data     <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
  if (!isTRUE(data$success)) stop("Failed to retrieve dataset metadata.")
  resources <- data$result$resources
  mask      <- str_detect(tolower(resources$name), "stage 6 psa skip rate")
  matched   <- resources[mask, ]
  if (nrow(matched) == 0) stop("No Stage 6 PSA resource found.")
  
  tmp <- tempfile(fileext = ".csv")
  download.file(matched$url[1], destfile = tmp, mode = "wb", quiet = TRUE)
  
  # Only pull the 5 columns the app actually uses
  dt <- data.table::fread(tmp, select = c("date", "fuel", "bm_unit",
                                          "skipped_volume_MWh", "in_merit_volume_MWh"))
  as.data.frame(dt)  # drop data.table overhead
}

stage6_data <- pull_neso_stage6_skip_rate() %>%
  dplyr::filter(!fuel %in% c("LOAD_RESPONSE", "LOAD RESPONSE")) %>%
  mutate(
    date            = as.POSIXct(date, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"),
    percent_skipped = round((skipped_volume_MWh / in_merit_volume_MWh) * 100, 2)
  ) %>%
  filter(is.finite(percent_skipped))

gc()

all_types    <- c("-- All Types --", sort(unique(stage6_data$fuel)))
battery_bmus <- c("-- All BMUs --", sort(unique(stage6_data$bm_unit[stage6_data$fuel == "BATTERY"])))

floor_to_period <- function(dt, period) {
  switch(period,
         "5 min"  = floor_date(dt, "5 minutes"),
         "30 min" = floor_date(dt, "30 minutes"),
         "Hourly" = floor_date(dt, "hour"),
         "Daily"  = floor_date(dt, "day"),
         "Weekly" = floor_date(dt, "week"),
         floor_date(dt, "hour")
  )
}

# ── CSS ───────────────────────────────────────────────────────────────────────
enterprise_css <- "
:root {
  --accent:       #00D4AA;
  --accent-glow:  rgba(0,212,170,0.15);
  --accent-dim:   #00957A;
  --red:          #FF4757;
  --red-glow:     rgba(255,71,87,0.15);
  --blue:         #3D8EF0;
  --blue-glow:    rgba(61,142,240,0.15);
  --yellow:       #FFB800;
  --yellow-glow:  rgba(255,184,0,0.15);
  --bg-root:      #0D1117;
  --bg-card:      #161B22;
  --bg-input:     #1C2333;
  --bg-sidebar:   #0D1117;
  --border:       rgba(255,255,255,0.07);
  --border-hover: rgba(255,255,255,0.14);
  --text-primary: #E6EDF3;
  --text-muted:   #8B949E;
  --text-faint:   #484F58;
  --radius-sm:    6px;
  --radius-md:    10px;
  --radius-lg:    14px;
  --shadow-card:  0 4px 24px rgba(0,0,0,0.5);
}

*, *::before, *::after { box-sizing: border-box; }

body, .bslib-page-sidebar, .bslib-sidebar-layout {
  background: var(--bg-root) !important;
  color: var(--text-primary) !important;
  font-family: 'Manrope', system-ui, sans-serif !important;
}

::-webkit-scrollbar       { width: 5px; height: 5px; }
::-webkit-scrollbar-track { background: transparent; }
::-webkit-scrollbar-thumb { background: #30363D; border-radius: 4px; }
::-webkit-scrollbar-thumb:hover { background: #484F58; }

/* ── Header ─────────────────────────────────────────────────── */
.navbar, .bslib-page-title {
  background: #010409 !important;
  border-bottom: 1px solid var(--border) !important;
  padding: 0 20px !important;
}
.app-header-wrap {
  display: flex; align-items: center; gap: 10px; height: 52px;
}
.app-logo-mark {
  width: 34px; height: 34px; border-radius: var(--radius-sm);
  background: linear-gradient(135deg, var(--accent) 0%, var(--blue) 100%);
  display: flex; align-items: center; justify-content: center;
  font-size: 17px; color: #fff; flex-shrink: 0;
  box-shadow: 0 0 16px rgba(0,212,170,0.35);
}
.app-header-text { line-height: 1.2; }
.app-title-text  { font-size: 14px; font-weight: 700; color: var(--text-primary); letter-spacing: 0.2px; }
.app-sub-text    { font-size: 10px; color: var(--text-muted); text-transform: uppercase; letter-spacing: 1.2px; }
.live-pill {
  margin-left: 12px;
  display: inline-flex; align-items: center; gap: 5px;
  padding: 3px 9px; border-radius: 20px;
  background: rgba(0,212,170,0.08);
  border: 1px solid rgba(0,212,170,0.25);
  font-size: 10px; font-weight: 700; color: var(--accent);
  text-transform: uppercase; letter-spacing: 1px;
}
.live-dot {
  width: 6px; height: 6px; border-radius: 50%;
  background: var(--accent);
  animation: livePulse 2s ease-in-out infinite;
}
@keyframes livePulse {
  0%, 100% { opacity: 1; transform: scale(1); }
  50%       { opacity: 0.3; transform: scale(0.85); }
}

/* ── Sidebar ─────────────────────────────────────────────────── */
.bslib-sidebar-layout > .sidebar {
  background: var(--bg-sidebar) !important;
  border-right: 1px solid var(--border) !important;
}
.sidebar-inner-wrap { padding: 18px 16px 24px; }
.section-label {
  display: flex; align-items: center; gap: 8px;
  font-size: 10px; font-weight: 700; letter-spacing: 2px;
  text-transform: uppercase; color: var(--text-faint);
  margin: 22px 0 10px;
}
.section-label::after { content: ''; flex: 1; height: 1px; background: var(--border); }
.section-label:first-child { margin-top: 0; }

/* ── Labels ──────────────────────────────────────────────────── */
label {
  font-size: 11px !important; font-weight: 600 !important;
  color: var(--text-muted) !important;
  text-transform: uppercase !important; letter-spacing: 0.8px !important;
  margin-bottom: 6px !important;
}

/* ── Aggregation Pills ───────────────────────────────────────── */
#time_agg { display: none !important; }
.agg-pill-group { display: flex; flex-wrap: wrap; gap: 5px; margin-top: 2px; }
.agg-pill {
  padding: 5px 11px; border-radius: 20px;
  font-size: 11px; font-weight: 600; cursor: pointer;
  border: 1px solid var(--border);
  color: var(--text-muted); background: transparent;
  transition: all 0.18s; white-space: nowrap;
  line-height: 1.4; user-select: none;
}
.agg-pill:hover { border-color: var(--accent); color: var(--accent); }
.agg-pill.active {
  background: var(--accent-glow);
  border-color: var(--accent); color: var(--accent);
  box-shadow: 0 0 8px rgba(0,212,170,0.2);
}

/* ── Sidebar Stat Rows ───────────────────────────────────────── */
.stat-row {
  display: flex; justify-content: space-between; align-items: center;
  padding: 7px 0; border-bottom: 1px solid var(--border);
}
.stat-row:last-child { border-bottom: none; }
.stat-label { font-size: 11px; color: var(--text-muted); }
.stat-value { font-size: 12px; font-weight: 700; }

/* ── KPI Cards ───────────────────────────────────────────────── */
.kpi-card {
  background: var(--bg-card); border: 1px solid var(--border);
  border-radius: var(--radius-lg); padding: 18px 20px 16px;
  position: relative; overflow: hidden;
  transition: transform 0.2s, box-shadow 0.2s; cursor: default;
}
.kpi-card:hover {
  transform: translateY(-3px);
  box-shadow: var(--shadow-card);
  border-color: var(--border-hover);
}
.kpi-card::before {
  content: ''; position: absolute; top: 0; left: 0; right: 0; height: 3px;
  border-radius: var(--radius-lg) var(--radius-lg) 0 0;
}
.kpi-card.c-accent::before { background: linear-gradient(90deg, var(--accent), var(--blue)); }
.kpi-card.c-red::before    { background: var(--red); }
.kpi-card.c-blue::before   { background: var(--blue); }
.kpi-card.c-yellow::before { background: var(--yellow); }
.kpi-card::after {
  content: ''; position: absolute; bottom: -30px; right: -15px;
  width: 80px; height: 80px; border-radius: 50%; opacity: 0.04;
}
.kpi-card.c-accent::after { background: var(--accent); }
.kpi-card.c-red::after    { background: var(--red); }
.kpi-card.c-blue::after   { background: var(--blue); }
.kpi-card.c-yellow::after { background: var(--yellow); }
.kpi-label {
  font-size: 10px; font-weight: 700; letter-spacing: 1.5px;
  text-transform: uppercase; color: var(--text-muted); margin-bottom: 10px;
}
.kpi-val {
  font-size: 30px; font-weight: 800; line-height: 1;
  margin-bottom: 5px; letter-spacing: -0.5px;
}
.kpi-val.c-accent { color: var(--accent); }
.kpi-val.c-red    { color: var(--red); }
.kpi-val.c-blue   { color: var(--blue); }
.kpi-val.c-yellow { color: var(--yellow); }
.kpi-sub { font-size: 11px; color: var(--text-muted); }
.kpi-icon-bg { position: absolute; top: 14px; right: 14px; font-size: 22px; opacity: 0.12; }

/* ── Main Card ───────────────────────────────────────────────── */
.card {
  background: var(--bg-card) !important;
  border: 1px solid var(--border) !important;
  border-radius: var(--radius-lg) !important;
  box-shadow: none !important;
}
.card-header {
  background: transparent !important;
  border-bottom: 1px solid var(--border) !important;
  padding: 13px 18px !important;
}

/* ── Chart Type Toggle ───────────────────────────────────────── */
.chart-type-toggle {
  display: flex; gap: 3px;
  background: var(--bg-root);
  border: 1px solid var(--border);
  border-radius: var(--radius-sm); padding: 3px;
}
.ctype-btn {
  padding: 4px 12px; border-radius: 4px;
  font-size: 11px; font-weight: 600; cursor: pointer;
  border: none; color: var(--text-muted); background: transparent;
  text-transform: uppercase; letter-spacing: 0.5px; transition: all 0.15s;
}
.ctype-btn:hover { color: var(--text-primary); }
.ctype-btn.active {
  background: var(--bg-input); color: var(--accent);
  box-shadow: 0 1px 4px rgba(0,0,0,0.3);
}

/* ── Date Range Badge ────────────────────────────────────────── */
.date-range-badge {
  font-size: 11px; color: var(--text-muted);
  background: var(--bg-root); border: 1px solid var(--border);
  border-radius: var(--radius-sm); padding: 4px 10px; white-space: nowrap;
}

/* ── Nav Tabs ────────────────────────────────────────────────── */
.nav-tabs { border-bottom: 1px solid var(--border) !important; padding: 0 6px; }
.nav-tabs .nav-link {
  color: var(--text-muted) !important;
  font-size: 11px !important; font-weight: 600 !important;
  letter-spacing: 0.6px !important; text-transform: uppercase !important;
  padding: 9px 14px !important; border: none !important;
  border-bottom: 2px solid transparent !important;
  background: transparent !important; transition: color 0.15s !important;
}
.nav-tabs .nav-link:hover  { color: var(--text-primary) !important; }
.nav-tabs .nav-link.active {
  color: var(--accent) !important;
  border-bottom-color: var(--accent) !important;
  background: transparent !important;
}
.tab-content { background: transparent !important; }

/* ── DT Table ────────────────────────────────────────────────── */
.dataTables_wrapper { color: var(--text-primary) !important; font-size: 12px !important; }
table.dataTable { background: transparent !important; color: var(--text-primary) !important; }
table.dataTable thead th {
  background: var(--bg-root) !important; color: var(--text-muted) !important;
  border-bottom: 1px solid var(--border) !important;
  font-size: 10px !important; font-weight: 700 !important;
  letter-spacing: 1.2px !important; text-transform: uppercase !important;
  padding: 10px 14px !important;
}
table.dataTable tbody td { border-top: 1px solid var(--border) !important; padding: 9px 14px !important; }
table.dataTable tbody tr:hover td { background: rgba(255,255,255,0.025) !important; }
.dataTables_info, .dataTables_length label, .dataTables_filter label,
.dataTables_paginate { color: var(--text-muted) !important; font-size: 11px !important; }
.paginate_button { color: var(--text-muted) !important; border-radius: var(--radius-sm) !important; }
.paginate_button.current { background: var(--bg-input) !important; color: var(--accent) !important; border-color: var(--border) !important; }
.dataTables_filter input {
  background: var(--bg-input) !important; border: 1px solid var(--border) !important;
  color: var(--text-primary) !important; border-radius: var(--radius-sm) !important;
  padding: 4px 8px !important;
}

/* ── Download Button ─────────────────────────────────────────── */
.dl-btn {
  width: 100%; padding: 8px 12px; border-radius: var(--radius-sm);
  font-size: 11px; font-weight: 600; letter-spacing: 0.6px; text-transform: uppercase;
  border: 1px solid var(--border); color: var(--text-muted);
  background: transparent; cursor: pointer;
  transition: all 0.18s; display: flex; align-items: center; justify-content: center; gap: 7px;
}
.dl-btn:hover { border-color: var(--accent); color: var(--accent); background: var(--accent-glow); }

/* ── Layout Spacing ──────────────────────────────────────────── */
.bslib-page-sidebar > .main { padding: 16px 20px 20px; gap: 14px; display: flex; flex-direction: column; }

/* ── Selectize ───────────────────────────────────────────────── */
.selectize-control { margin-bottom: 0 !important; }
.selectize-input {
  background: var(--bg-input) !important;
  border: 1px solid var(--border) !important;
  border-radius: var(--radius-sm) !important;
  color: var(--text-primary) !important;
  font-family: 'Manrope', sans-serif !important;
  font-size: 13px !important;
  padding: 8px 32px 8px 10px !important;
  min-height: 36px !important;
  box-shadow: none !important;
  cursor: pointer !important;
  display: flex !important;
  align-items: center !important;
  transition: border-color 0.18s, box-shadow 0.18s !important;
}
.selectize-input.focus,
.selectize-input.dropdown-active {
  border-color: var(--accent) !important;
  box-shadow: 0 0 0 3px var(--accent-glow) !important;
}
.selectize-input > .item,
.selectize-input input {
  color: var(--text-primary) !important;
  font-family: 'Manrope', sans-serif !important;
  font-size: 13px !important;
}
.selectize-input input::placeholder { color: var(--text-faint) !important; }
.selectize-control.single .selectize-input::after {
  border-color: var(--text-muted) transparent transparent !important;
  right: 12px !important;
}
.selectize-control.single .selectize-input.dropdown-active::after {
  border-color: transparent transparent var(--accent) !important;
}
.selectize-dropdown {
  background: #1A2030 !important;
  border: 1px solid rgba(255,255,255,0.1) !important;
  border-radius: var(--radius-md) !important;
  box-shadow: 0 12px 40px rgba(0,0,0,0.65) !important;
  margin-top: 4px !important;
  overflow: hidden !important;
}
.selectize-dropdown-content { padding: 6px !important; max-height: 220px !important; }
.selectize-dropdown .option {
  color: var(--text-muted) !important;
  font-size: 12px !important;
  font-family: 'Manrope', sans-serif !important;
  padding: 7px 10px !important;
  border-radius: var(--radius-sm) !important;
  cursor: pointer !important;
  transition: background 0.1s, color 0.1s !important;
}
.selectize-dropdown .option:hover,
.selectize-dropdown .option.active {
  background: var(--accent-glow) !important;
  color: var(--accent) !important;
}
.selectize-dropdown .option.selected {
  background: rgba(0,212,170,0.08) !important;
  color: var(--accent) !important;
  font-weight: 600 !important;
}
.fuel-dot {
  display: inline-block;
  width: 7px; height: 7px; border-radius: 50%;
  margin-right: 8px; flex-shrink: 0;
  position: relative; top: -1px;
}
.sel-option, .sel-item { display: flex; align-items: center; }
.bmu-code {
  font-family: 'Inter', system-ui, sans-serif;
  font-size: 12px;
  letter-spacing: 0.2px;
}
.bmu-all { color: var(--accent) !important; font-weight: 600; }
"

# ── JavaScript ────────────────────────────────────────────────────────────────
enterprise_js <- "
var fuelColors = {
  'BATTERY':            '#00D4AA',
  'BIOMASS':            '#4CAF50',
  'CCGT':               '#FF6B35',
  'GAS':                '#FF9800',
  'HYDRO':              '#3D8EF0',
  'INTERCONNECTOR':     '#9B59B6',
  'NUCLEAR':            '#FFB800',
  'OCGT':               '#FF4757',
  'OIL':                '#795548',
  'PUMP STORAGE HYDRO': '#00BCD4',
  'WIND':               '#64B5F6',
  'SOLAR':              '#FDD835',
  '-- All Types --':    '#8B949E'
};

$(document).ready(function() {

  // ── Aggregation Pills ──────────────────────────────────────
  function syncPills(val) {
    $('.agg-pill').removeClass('active');
    $('.agg-pill[data-val=\"' + val + '\"]').addClass('active');
  }
  syncPills($('input[name=time_agg]:checked').val() || 'Daily');

  $(document).on('click', '.agg-pill', function() {
    var val = $(this).data('val');
    $('input[name=time_agg][value=\"' + val + '\"]').prop('checked', true).trigger('change');
    syncPills(val);
  });

  // ── Chart Type Buttons ─────────────────────────────────────
  $(document).on('click', '.ctype-btn', function() {
    $('.ctype-btn').removeClass('active');
    $(this).addClass('active');
  });

});
"

# ── KPI Card Helper ───────────────────────────────────────────────────────────
kpi_card <- function(label, value, unit, color, icon_cls, sub_text) {
  tags$div(
    class = paste("kpi-card", color),
    tags$div(class = "kpi-icon-bg", icon(icon_cls)),
    tags$div(class = "kpi-label", label),
    tags$div(class = paste("kpi-val", color), paste0(value, unit)),
    tags$div(class = "kpi-sub", sub_text)
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_sidebar(
  theme = bs_theme(
    bootswatch   = "darkly",
    primary      = "#00D4AA",
    bg           = "#0D1117",
    fg           = "#E6EDF3"
    # base_font and heading_font removed — Inter loads via tags$link instead
  ),
  
  title = tags$div(
    class = "app-header-wrap",
    tags$div(class = "app-logo-mark", icon("bolt")),
    tags$div(
      class = "app-header-text",
      tags$div(class = "app-title-text", "NESO Analytics")
    ),
    tags$div(class = "live-pill", tags$div(class = "live-dot"), "Live")
  ),
  
  tags$head(
    tags$style(HTML(enterprise_css)),
    tags$script(HTML(enterprise_js)),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(
      rel  = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Manrope:wght@400;500;600;700;800&display=swap"
    )
  ),
  
  # ── Sidebar ───────────────────────────────────────────────────────────────
  sidebar = sidebar(
    width = 265,
    bg    = "#0D1117",
    tags$div(
      class = "sidebar-inner-wrap",
      
      tags$div(class = "section-label", "Filters"),
      
      # Fuel type — coloured dot per type
      selectizeInput(
        "fuel_choice",
        label    = "Project Type",
        choices  = all_types,
        selected = "BATTERY",
        options  = list(
          placeholder = "Select fuel type...",
          render = I('{
            option: function(item, escape) {
              var c = fuelColors[item.value] || "#8B949E";
              return "<div class=\'sel-option\'>" +
                "<span class=\'fuel-dot\' style=\'background:" + c + ";box-shadow:0 0 6px " + c + "55\'></span>" +
                escape(item.label) + "</div>";
            },
            item: function(item, escape) {
              var c = fuelColors[item.value] || "#8B949E";
              return "<div class=\'sel-item\'>" +
                "<span class=\'fuel-dot\' style=\'background:" + c + ";box-shadow:0 0 6px " + c + "55\'></span>" +
                escape(item.label) + "</div>";
            }
          }')
        )
      ),
      
      # BMU — monospace code style with search
      tags$div(
        style = "margin-top: 14px;",
        selectizeInput(
          "bmu_choice",
          label    = "BMU Selection",
          choices  = battery_bmus,
          selected = "-- All BMUs --",
          options  = list(
            placeholder = "Search BMU ID...",
            maxOptions  = 600,
            render = I('{
              option: function(item, escape) {
                if (item.value === "-- All BMUs --")
                  return "<div class=\'bmu-all\' style=\'padding:7px 10px\'>⊕ All BMUs</div>";
                return "<div class=\'bmu-code\' style=\'padding:7px 10px\'>" + escape(item.value) + "</div>";
              },
              item: function(item, escape) {
                if (item.value === "-- All BMUs --")
                  return "<div class=\'bmu-all\'>⊕ All BMUs</div>";
                return "<div class=\'bmu-code\'>" + escape(item.value) + "</div>";
              }
            }')
          )
        )
      ),
      
      tags$div(class = "section-label", "Aggregation"),
      
      radioButtons("time_agg", label = NULL,
                   choices  = c("5 min", "30 min", "Hourly", "Daily", "Weekly"),
                   selected = "Daily"),
      
      tags$div(
        class = "agg-pill-group",
        lapply(c("5 min", "30 min", "Hourly", "Daily", "Weekly"), function(v) {
          tags$button(
            class      = paste("agg-pill", if (v == "Daily") "active" else ""),
            `data-val` = v,
            v
          )
        })
      ),
      
      tags$div(class = "section-label", "Summary"),
      uiOutput("summary_stats"),
      
      tags$div(
        style = "margin-top: 20px;",
        downloadButton(
          "download_data",
          label = "Export CSV",
          icon  = shiny::icon("download"),
          class = "dl-btn"
        )
      )
    )
  ),
  
  # ── KPI Row ───────────────────────────────────────────────────────────────
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    gap        = "14px",
    uiOutput("kpi_avg"),
    uiOutput("kpi_peak"),
    uiOutput("kpi_min"),
    uiOutput("kpi_vol")
  ),
  
  # ── Main Chart Card ───────────────────────────────────────────────────────
  layout_columns(
    col_widths = 12,
    card(
      full_screen = TRUE,
      card_header(
        class = "d-flex justify-content-between align-items-center",
        uiOutput("chart_title"),
        tags$div(
          class = "d-flex align-items-center gap-3",
          uiOutput("date_range_badge"),
          tags$div(
            class = "chart-type-toggle",
            tags$button(
              class   = "ctype-btn active", id = "ctype_bar",
              onclick = "Shiny.setInputValue('chart_type', 'bar', {priority:'event'})",
              "Bar"
            ),
            tags$button(
              class   = "ctype-btn", id = "ctype_line",
              onclick = "Shiny.setInputValue('chart_type', 'line', {priority:'event'})",
              "Line"
            )
          )
        )
      ),
      navset_tab(
        nav_panel("Chart",
                  card_body(padding = 0, plotlyOutput("skip_plot", height = "430px"))
        ),
        nav_panel("Data Table",
                  card_body(padding = "16px", DTOutput("data_table"))
        )
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  chart_type <- reactiveVal("bar")
  observeEvent(input$chart_type, { chart_type(input$chart_type) })
  
  # ── Sync BMU list with fuel choice ──────────────────────────────────────
  observe({
    df <- stage6_data
    if (!is.null(input$fuel_choice) && input$fuel_choice != "-- All Types --")
      df <- df %>% filter(fuel == input$fuel_choice)
    updateSelectizeInput(session, "bmu_choice",
                         choices  = c("-- All BMUs --", sort(unique(df$bm_unit))),
                         selected = "-- All BMUs --")
  })
  
  # ── Aggregated base ────────────────────────────────────────────────────
  aggregated_data <- reactive({
    df <- stage6_data
    if (!is.null(input$fuel_choice) && input$fuel_choice != "-- All Types --")
      df <- df %>% filter(fuel == input$fuel_choice)
    df %>% mutate(period = floor_to_period(date, input$time_agg))
  })
  
  # ── Plot data ──────────────────────────────────────────────────────────
  plot_data <- reactive({
    agg <- aggregated_data()
    
    if (is.null(input$bmu_choice) || input$bmu_choice == "-- All BMUs --") {
      df <- agg %>%
        group_by(period) %>%
        summarise(
          avg_pct_skipped   = mean(percent_skipped,   na.rm = TRUE),
          total_skipped_MWh = sum(skipped_volume_MWh, na.rm = TRUE),
          .groups = "drop"
        ) %>% arrange(period)
      
      fuel_label <- if (input$fuel_choice == "-- All Types --") "All Fuels" else input$fuel_choice
      list(df = df,
           title    = paste0(fuel_label, " — Market Overview"),
           subtitle = input$time_agg)
    } else {
      df <- agg %>%
        filter(bm_unit == input$bmu_choice) %>%
        group_by(period) %>%
        summarise(
          avg_pct_skipped   = mean(percent_skipped,   na.rm = TRUE),
          total_skipped_MWh = sum(skipped_volume_MWh, na.rm = TRUE),
          .groups = "drop"
        ) %>% arrange(period)
      
      list(df = df,
           title    = input$bmu_choice,
           subtitle = paste0("Skip Rate · ", input$time_agg))
    }
  })
  
  # ── KPI Cards ──────────────────────────────────────────────────────────
  output$kpi_avg <- renderUI({
    v <- round(mean(plot_data()$df$avg_pct_skipped, na.rm = TRUE), 1)
    kpi_card("Avg Skip Rate", v, "%", "c-accent", "gauge-high", "Mean across period")
  })
  output$kpi_peak <- renderUI({
    v <- round(max(plot_data()$df$avg_pct_skipped, na.rm = TRUE), 1)
    kpi_card("Peak Skip Rate", v, "%", "c-red", "arrow-trend-up", "Highest recorded")
  })
  output$kpi_min <- renderUI({
    v <- round(min(plot_data()$df$avg_pct_skipped, na.rm = TRUE), 1)
    kpi_card("Min Skip Rate", v, "%", "c-blue", "arrow-trend-down", "Lowest recorded")
  })
  output$kpi_vol <- renderUI({
    v <- round(sum(plot_data()$df$total_skipped_MWh, na.rm = TRUE) / 1e3, 1)
    kpi_card("Total Skipped", v, " GWh", "c-yellow", "database", "Cumulative volume")
  })
  
  # ── Chart Header ───────────────────────────────────────────────────────
  output$chart_title <- renderUI({
    pd <- plot_data()
    tags$div(
      tags$span(pd$title, style = "font-weight:700; font-size:14px; color:#E6EDF3;"),
      tags$span(paste0(" · ", pd$subtitle), style = "font-size:12px; color:#8B949E; margin-left:4px;")
    )
  })
  
  output$date_range_badge <- renderUI({
    df   <- plot_data()$df
    from <- format(min(df$period), "%d %b %Y")
    to   <- format(max(df$period), "%d %b %Y")
    tags$span(class = "date-range-badge", paste(from, "→", to))
  })
  
  # ── Sidebar Summary ────────────────────────────────────────────────────
  output$summary_stats <- renderUI({
    df  <- plot_data()$df
    avg <- round(mean(df$avg_pct_skipped, na.rm = TRUE), 1)
    mx  <- round(max(df$avg_pct_skipped,  na.rm = TRUE), 1)
    mn  <- round(min(df$avg_pct_skipped,  na.rm = TRUE), 1)
    n   <- format(nrow(df), big.mark = ",")
    
    make_row <- function(lbl, val, col) {
      tags$div(class = "stat-row",
               tags$span(class = "stat-label", lbl),
               tags$span(class = "stat-value", style = paste0("color:", col), val))
    }
    tags$div(
      make_row("Avg Skip Rate",  paste0(avg, "%"), "#00D4AA"),
      make_row("Peak Skip Rate", paste0(mx,  "%"), "#FF4757"),
      make_row("Min Skip Rate",  paste0(mn,  "%"), "#3D8EF0"),
      make_row("Data Points",    n,               "#FFB800")
    )
  })
  
  # ── Plotly Chart ────────────────────────────────────────────────────────
  output$skip_plot <- renderPlotly({
    df   <- plot_data()$df
    type <- chart_type()
    
    base_layout <- list(
      xaxis = list(
        title = "", showgrid = FALSE, zeroline = FALSE,
        color = "#8B949E", tickfont = list(size = 11, family = "Manrope")
      ),
      yaxis = list(
        title = "% Skipped", ticksuffix = "%", range = c(0, 100),
        zeroline = FALSE, gridcolor = "rgba(255,255,255,0.045)",
        color = "#8B949E", tickfont = list(size = 11, family = "Manrope")
      ),
      paper_bgcolor = "#161B22",
      plot_bgcolor  = "#161B22",
      font          = list(color = "#8B949E", family = "Manrope"),
      hovermode     = "x unified",
      margin        = list(l = 55, r = 20, t = 12, b = 40),
      hoverlabel    = list(
        bgcolor     = "#1C2333",
        bordercolor = "#00D4AA",
        font        = list(color = "#E6EDF3", size = 12, family = "Manrope")
      )
    )
    
    hover_tmpl <- paste0(
      "<b>%{x|%d %b %Y %H:%M}</b><br>",
      "Avg Skip Rate: <b>%{y:.1f}%</b><br>",
      "Skipped Vol: <b>%{customdata:,.0f} MWh</b>",
      "<extra></extra>"
    )
    
    if (type == "bar") {
      p <- plot_ly(
        data = df, x = ~period, y = ~avg_pct_skipped,
        customdata = ~round(total_skipped_MWh, 0),
        type   = "bar",
        marker = list(color = "#00D4AA", opacity = 0.80,
                      line  = list(color = "transparent", width = 0)),
        hovertemplate = hover_tmpl
      ) %>% layout(bargap = 0.18)
    } else {
      p <- plot_ly(
        data = df, x = ~period, y = ~avg_pct_skipped,
        customdata = ~round(total_skipped_MWh, 0),
        type = "scatter", mode = "lines+markers",
        line      = list(color = "#00D4AA", width = 2.5, shape = "spline"),
        marker    = list(color = "#00D4AA", size = 4, opacity = 0.75),
        fill      = "tozeroy",
        fillcolor = "rgba(0,212,170,0.07)",
        hovertemplate = hover_tmpl
      )
    }
    
    do.call(plotly::layout, c(list(p), base_layout)) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Data Table ──────────────────────────────────────────────────────────
  output$data_table <- renderDT({
    df <- plot_data()$df %>%
      mutate(
        Period                = format(period, "%Y-%m-%d %H:%M"),
        `Avg Skip Rate (%)`   = round(avg_pct_skipped,   2),
        `Total Skipped (MWh)` = round(total_skipped_MWh, 1)
      ) %>%
      select(Period, `Avg Skip Rate (%)`, `Total Skipped (MWh)`)
    
    datatable(
      df, rownames = FALSE, class = "display compact",
      options = list(
        pageLength = 15, dom = "frtip", scrollX = TRUE,
        columnDefs = list(list(className = "dt-right", targets = 1:2))
      )
    ) %>%
      formatStyle("Avg Skip Rate (%)",
                  color      = styleInterval(c(25, 75), c("#3D8EF0", "#FFB800", "#FF4757")),
                  fontWeight = "bold") %>%
      formatStyle(columns = 0:2, color = "#E6EDF3")
  })
  
  # ── Export CSV ──────────────────────────────────────────────────────────
  output$download_data <- downloadHandler(
    filename = function() paste0("neso_skip_rates_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) write.csv(plot_data()$df, file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)
