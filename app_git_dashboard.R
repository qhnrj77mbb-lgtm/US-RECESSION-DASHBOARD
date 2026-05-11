# ============================================================
#  U.S. RECESSION INDICATOR DASHBOARD
#  R Shiny App | Full Page Outline
#  Tab 1: Yield Curve Spreads (10Y-2Y & 10Y-3M)
# ============================================================

library(shiny)
library(shinydashboard)
library(fredr)
library(ggplot2)
library(dplyr)
library(tidyr)
library(plotly)
library(lubridate)
library(scales)
library(DT)

# ── FRED API Key ─────────────────────────────────────────────
fredr_set_key("FRED-KEY-HERE")

# ── NBER Recession Bands (manually maintained) ───────────────
recession_bands <- data.frame(
  start = as.Date(c(
    "1960-04-01", "1969-12-01", "1973-11-01", "1980-01-01",
    "1981-07-01", "1990-07-01", "2001-03-01", "2007-12-01",
    "2020-02-01"
  )),
  end = as.Date(c(
    "1961-02-01", "1970-11-01", "1975-03-01", "1980-07-01",
    "1982-11-01", "1991-03-01", "2001-11-01", "2009-06-01",
    "2020-04-01"
  ))
)

# ── Load Pre-Computed Model Results ───────────────────────────
# These files should be in the same directory as app.R
# Generate them by running precompute_recession_models.R locally
precomputed_3m  <- readRDS("recession_models_3m.rds")
precomputed_6m  <- readRDS("recession_models_6m.rds")
precomputed_12m <- readRDS("recession_models_12m.rds")

# ── Data Fetch Function ───────────────────────────────────────
fetch_data <- function() {
  ten_year    <- fredr(series_id = "DGS10")
  two_year    <- fredr(series_id = "DGS2")
  three_month <- fredr(series_id = "TB3MS")
  
  data <- merge(
    ten_year[, c("date", "value")],
    two_year[, c("date", "value")],
    by = "date"
  )
  colnames(data) <- c("date", "ten_year", "two_year")
  
  data <- merge(
    data,
    three_month[, c("date", "value")],
    by = "date"
  )
  colnames(data)[4] <- "three_month"
  
  data$spread_10y_2y <- data$ten_year - data$two_year
  data$spread_10y_3m <- data$ten_year - data$three_month
  data$signal_10y_2y <- ifelse(data$spread_10y_2y < 0, 1, 0)
  data$signal_10y_3m <- ifelse(data$spread_10y_3m < 0, 1, 0)
  na.omit(data)
}

# ── Custom CSS ────────────────────────────────────────────────
custom_css <- "
  /* ── Base & Fonts ── */
  @import url('https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:wght@300;400;600&family=IBM+Plex+Sans:wght@300;400;600;700&display=swap');

  body, .content-wrapper, .main-sidebar, .sidebar {
    background-color: #0a0e17 !important;
    font-family: 'IBM Plex Sans', sans-serif;
    color: #c9d1e0;
  }

  /* ── Header ── */
  .main-header .logo, .main-header .navbar {
    background-color: #0d1220 !important;
    border-bottom: 1px solid #1e2d45 !important;
    font-family: 'IBM Plex Mono', monospace;
    font-size: 14px;
    letter-spacing: 0.08em;
    color: #4fc3f7 !important;
  }
  .main-header .logo { font-weight: 600; color: #4fc3f7 !important; }
  .main-header .navbar-nav > li > a { color: #8899aa !important; }

  /* ── Sidebar ── */
  .sidebar-menu > li > a {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 12px;
    letter-spacing: 0.06em;
    color: #7a8fa6 !important;
    border-left: 3px solid transparent;
    transition: all 0.2s ease;
  }
  .sidebar-menu > li.active > a,
  .sidebar-menu > li > a:hover {
    color: #4fc3f7 !important;
    background-color: #0f1a2e !important;
    border-left: 3px solid #4fc3f7 !important;
  }
  .sidebar { background-color: #0d1220 !important; border-right: 1px solid #1e2d45; }

  /* ── Boxes ── */
  .box {
    background: #0f1825 !important;
    border: 1px solid #1e2d45 !important;
    border-top: 2px solid #4fc3f7 !important;
    border-radius: 4px !important;
    box-shadow: 0 4px 24px rgba(0,0,0,0.4) !important;
  }
  .box-header { border-bottom: 1px solid #1e2d45 !important; }
  .box-title {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 11px;
    letter-spacing: 0.12em;
    text-transform: uppercase;
    color: #4fc3f7 !important;
  }

  /* ── Value Boxes ── */
  .small-box {
    border-radius: 4px !important;
    border: 1px solid #1e2d45 !important;
    background: #0f1825 !important;
  }
  .small-box h3 {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 28px;
    font-weight: 600;
    color: #ffffff;
  }
  .small-box p {
    font-family: 'IBM Plex Sans', sans-serif;
    font-size: 11px;
    letter-spacing: 0.1em;
    text-transform: uppercase;
    color: #7a8fa6;
  }
  .small-box .icon { opacity: 0.15; }
  .bg-red-custom    { background: linear-gradient(135deg, #1a0f0f, #2d1515) !important; border-top: 2px solid #e05252 !important; }
  .bg-green-custom  { background: linear-gradient(135deg, #0a1a0f, #0d2b14) !important; border-top: 2px solid #52c97a !important; }
  .bg-yellow-custom { background: linear-gradient(135deg, #1a160a, #2b2310) !important; border-top: 2px solid #f0c040 !important; }
  .bg-blue-custom   { background: linear-gradient(135deg, #0a1020, #0d1a35) !important; border-top: 2px solid #4fc3f7 !important; }

  /* ── Literature / Callout Box ── */
  .lit-callout {
    background: #080f1c;
    border-left: 3px solid #4fc3f7;
    padding: 14px 18px;
    margin: 10px 0;
    border-radius: 0 4px 4px 0;
    font-size: 13px;
    line-height: 1.7;
    color: #9aafc8;
  }
  .lit-callout .cite-tag {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 10px;
    color: #4fc3f7;
    letter-spacing: 0.08em;
    display: block;
    margin-bottom: 6px;
  }
  .lit-callout strong { color: #dce8f5; }

  /* ── Tabs ── */
  .nav-tabs { border-bottom: 1px solid #1e2d45 !important; }
  .nav-tabs > li > a {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 11px;
    letter-spacing: 0.1em;
    text-transform: uppercase;
    color: #5a7a99 !important;
    background: transparent !important;
    border: none !important;
    border-bottom: 2px solid transparent !important;
    transition: all 0.2s;
  }
  .nav-tabs > li.active > a, .nav-tabs > li > a:hover {
    color: #4fc3f7 !important;
    border-bottom: 2px solid #4fc3f7 !important;
    background: transparent !important;
  }

  /* ── Status badge ── */
  .status-badge {
    display: inline-block;
    padding: 4px 12px;
    border-radius: 2px;
    font-family: 'IBM Plex Mono', monospace;
    font-size: 11px;
    font-weight: 600;
    letter-spacing: 0.12em;
    text-transform: uppercase;
  }
  .status-inverted { background: rgba(224,82,82,0.15); color: #e05252; border: 1px solid #e05252; }
  .status-normal   { background: rgba(82,201,122,0.15); color: #52c97a; border: 1px solid #52c97a; }
  .status-watch    { background: rgba(240,192,64,0.15);  color: #f0c040; border: 1px solid #f0c040; }

  /* ── Section divider ── */
  .section-title {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 10px;
    letter-spacing: 0.18em;
    text-transform: uppercase;
    color: #3a5570;
    border-bottom: 1px solid #1e2d45;
    padding-bottom: 6px;
    margin: 16px 0 12px 0;
  }

  /* ── DataTable overrides ── */
  .dataTables_wrapper, table.dataTable {
    color: #9aafc8 !important;
    font-family: 'IBM Plex Mono', monospace;
    font-size: 12px;
  }
  table.dataTable thead th {
    background: #080f1c !important;
    color: #4fc3f7 !important;
    border-bottom: 1px solid #1e2d45 !important;
  }
  table.dataTable tbody tr { background: #0f1825 !important; }
  table.dataTable tbody tr:hover { background: #0d1a30 !important; }

  /* ── Footer ── */
  .app-footer {
    font-family: 'IBM Plex Mono', monospace;
    font-size: 10px;
    color: #2a3d55;
    text-align: center;
    padding: 10px;
    letter-spacing: 0.08em;
  }
"

# ═══════════════════════════════════════════════════════════════
#  UI
# ═══════════════════════════════════════════════════════════════
ui <- dashboardPage(
  skin = "black",
  
  # ── Header ──────────────────────────────────────────────────
  dashboardHeader(
    title = span(
      style = "font-family:'IBM Plex Mono',monospace; letter-spacing:0.1em; color:#4fc3f7;",
      "█ US RECESSION MONITOR"
    )
  ),
  
  # ── Sidebar ─────────────────────────────────────────────────
  dashboardSidebar(
    tags$style(custom_css),
    sidebarMenu(
      id = "sidebar",
      menuItem("YIELD CURVE",          tabName = "yield_curve",   icon = icon("chart-line")),
      menuItem("INDICATOR EXPLORER",   tabName = "leading",       icon = icon("sliders")),
      menuItem("RECESSION MODELS",     tabName = "composite",     icon = icon("brain")),
      hr(style = "border-color:#1e2d45; margin: 10px 0;"),
      tags$li(
        style = "padding: 8px 15px; font-family:'IBM Plex Mono',monospace; font-size:10px; color:#2a3d55; letter-spacing:0.08em;",
        paste0("LAST UPDATE: ", format(Sys.Date(), "%Y-%m-%d"))
      ),
      tags$li(
        style = "padding: 4px 15px; font-family:'IBM Plex Mono',monospace; font-size:10px; color:#2a3d55;",
        "SOURCE: FRED / NBER"
      )
    )
  ),
  
  # ── Body ─────────────────────────────────────────────────────
  dashboardBody(
    tags$style(custom_css),
    tabItems(
      
      # ══════════════════════════════════════════════════════════
      #  TAB 1 ── YIELD CURVE
      # ══════════════════════════════════════════════════════════
      tabItem(
        tabName = "yield_curve",
        
        # KPI Row
        fluidRow(
          column(3, uiOutput("kpi_spread_10y2y")),
          column(3, uiOutput("kpi_spread_10y3m")),
          column(3, uiOutput("kpi_signal_10y2y")),
          column(3, uiOutput("kpi_signal_10y3m"))
        ),
        
        # ── Charts row ──
        fluidRow(
          box(
            width = 6,
            title = "10-YEAR MINUS 2-YEAR TREASURY SPREAD",
            plotlyOutput("plot_10y2y", height = "380px"),
            footer = tags$span(
              style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
              "FRED: DGS10 − DGS2  |  Daily  |  NBER recessions shaded"
            )
          ),
          box(
            width = 6,
            title = "10-YEAR MINUS 3-MONTH TREASURY SPREAD",
            plotlyOutput("plot_10y3m", height = "380px"),
            footer = tags$span(
              style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
              "FRED: DGS10 − TB3MS  |  Daily/Monthly  |  NBER recessions shaded"
            )
          )
        ),
        
        # ── Combined overlay ──
        fluidRow(
          box(
            width = 12,
            title = "BOTH SPREADS — COMBINED VIEW",
            plotlyOutput("plot_combined", height = "320px"),
            footer = tags$span(
              style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
              "Blue = 10Y−2Y  |  Amber = 10Y−3M  |  Dashed red line = inversion threshold (0%)"
            )
          )
        ),
        
        # ── Literature box (below graphs) ──
        fluidRow(
          box(
            width = 12,
            title = "RESEARCH & THEORETICAL BASIS",
            collapsible = TRUE, collapsed = FALSE,
            solidHeader = FALSE,
            
            div(class = "section-title", "WHY THE YIELD CURVE PREDICTS RECESSIONS"),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ CAMPBELL R. HARVEY (1988) — PREDICTING REAL GROWTH USING THE TERM STRUCTURE — DUKE / NBER"),
                HTML("<strong>The yield curve was first formally identified as a recession predictor by Campbell R. Harvey</strong>
              in his 1988 PhD dissertation. Harvey showed an inverted 10Y–3M spread preceded every U.S. recession
              since 1955 with zero false negatives at publication. The mechanism: long-term yields embed expectations
              of future short-term rates — if markets expect the Fed to cut sharply in the future (anticipating a
              slowdown), long rates fall below short rates. Inversion reflects market consensus that current policy
              is too tight relative to future growth.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ ESTRELLA & MISHKIN (1996) — THE YIELD CURVE AS A PREDICTOR OF U.S. RECESSIONS — NY FED"),
                HTML("Estrella and Mishkin ran probit regressions showing <strong>the 10Y–3M spread outperforms
              virtually all other financial and macroeconomic variables</strong> in predicting recessions 4–6 quarters
              ahead. A spread of −1.5% historically corresponds to a recession probability exceeding 90%.
              Crucially, they found the yield curve beats stock prices, money supply growth, and leading
              indicator indices at these horizons.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ BAUER & MERTENS (2018) — INFORMATION IN THE YIELD CURVE ABOUT FUTURE RECESSIONS — SF FED"),
                HTML("Bauer and Mertens pushed back against arguments that QE-induced term premium compression had
              broken the yield curve signal. <strong>Their key finding: the expectations component — not the term premium —
              drives recession prediction.</strong> Even accounting for unconventional monetary policy, inversions
              remained reliable leading indicators. The paper found the 10Y–2Y spread had predicted each of
              the last seven recessions.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ RUDEBUSCH & WILLIAMS (2009) — FORECASTING RECESSIONS: THE PUZZLE OF THE ENDURING POWER OF THE YIELD CURVE — SF FED"),
                HTML("Rudebusch and Williams examined why the yield curve remains such a robust predictor despite
              decades of economists trying to explain it away. <strong>They conclude its predictive power is structural</strong>,
              rooted in how the Fed operates: tightening cycles compress the curve, and the resulting credit tightening
              is the actual recessionary mechanism. The indicator works precisely because it measures monetary policy
              stance relative to future growth expectations.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ INTERPRETATION GUIDANCE & CAVEATS"),
                HTML("Gray shading marks <strong>NBER-dated recession periods</strong>.
              A <em>sustained</em> inversion (below 0) for 1–3+ months has preceded recessions by 6–24 months —
              lead time varies considerably. The signal indicates <strong>elevated risk</strong>, not guaranteed contraction.
              The 1966 credit crunch is the most cited near-miss. The post-2022 inversion was the deepest since 1981.")
            )
          )
        ),
        
        div(class = "app-footer",
            "Data sourced from FRED (Federal Reserve Bank of St. Louis) · NBER recession dates · For informational purposes only"
        )
      ),
      
      # ══════════════════════════════════════════════════════════
      # ══════════════════════════════════════════════════════════
      #  TAB 2 ── INDICATOR EXPLORER
      # ══════════════════════════════════════════════════════════
      tabItem(
        tabName = "leading",
        
        # ── Selector controls ──
        fluidRow(
          box(
            width = 12,
            title = "INDICATOR EXPLORER — SELECT & CONFIGURE",
            solidHeader = FALSE,
            
            fluidRow(
              # Left: checkboxes for multi-series
              column(5,
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Select Indicators (one or more)"
                     ),
                     tags$div(
                       style = "
                    background:#080f1c;
                    border:1px solid #1e2d45;
                    border-radius:4px;
                    padding:10px 14px;
                    margin-top:4px;
                  ",
                       checkboxGroupInput(
                         "ind_series", label = NULL,
                         choiceNames = list(
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "Unemployment Rate",        tags$span(style="color:#3a5570;margin-left:6px;","UNRATE")),
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "Sahm Rule Real-Time",       tags$span(style="color:#3a5570;margin-left:6px;","SAHMREALTIME")),
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "Initial Jobless Claims",    tags$span(style="color:#3a5570;margin-left:6px;","ICSA")),
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "Federal Funds Rate",        tags$span(style="color:#3a5570;margin-left:6px;","FEDFUNDS")),
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "St. Louis Fin. Stress Idx", tags$span(style="color:#3a5570;margin-left:6px;","STLFSI4")),
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "CPI Inflation YoY",         tags$span(style="color:#3a5570;margin-left:6px;","CPIAUCSL")),
                           tags$span(style="font-family:'IBM Plex Mono',monospace;font-size:11px;color:#c9d1e0;", "Core PCE Inflation YoY",    tags$span(style="color:#3a5570;margin-left:6px;","PCEPILFE"))
                         ),
                         choiceValues = c("UNRATE","SAHMREALTIME","ICSA","FEDFUNDS","STLFSI4","CPIAUCSL","PCEPILFE"),
                         selected = "UNRATE"
                       )
                     )
              ),
              column(3,
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Date Range"
                     ),
                     dateRangeInput(
                       "ind_dates", label = NULL,
                       start = "1970-01-01", end = Sys.Date(),
                       min   = "1950-01-01", max = Sys.Date(),
                       width = "100%"
                     ),
                     tags$br(),
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Chart Type"
                     ),
                     selectInput(
                       "ind_chart_type", label = NULL,
                       choices = c("Line" = "line", "Area" = "area"),
                       selected = "line",
                       width = "100%"
                     )
              ),
              column(2,
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Options"
                     ),
                     tags$br(),
                     checkboxInput("ind_recessions",   label = "Show NBER recession bands", value = TRUE),
                     checkboxInput("ind_dualaxis",      label = "Dual Y-axis (when mixing units)", value = TRUE),
                     checkboxInput("ind_normalize",     label = "Normalize to Z-score (overlay mode)", value = FALSE)
              ),
              column(2,
                     tags$label(style = "visibility:hidden;", "x"),
                     tags$br(),
                     actionButton(
                       "ind_fetch", "▶  LOAD DATA",
                       style = "
                    font-family:'IBM Plex Mono',monospace;
                    font-size:11px;
                    letter-spacing:0.1em;
                    background:#0d1a30;
                    color:#4fc3f7;
                    border:1px solid #4fc3f7;
                    border-radius:3px;
                    padding:8px 16px;
                    width:100%;
                    margin-bottom:8px;
                  "
                     ),
                     tags$div(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:9px; color:#2a3d55; line-height:1.5;",
                       "Tip: select multiple indicators to overlay them on one chart.",
                       tags$br(),
                       "Mixed units auto-split to dual Y-axis unless normalize is on."
                     )
              )
            )
          )
        ),
        
        # ── KPI strip (first selected series) ──
        fluidRow(
          column(3, uiOutput("ind_kpi_current")),
          column(3, uiOutput("ind_kpi_chg1y")),
          column(3, uiOutput("ind_kpi_min")),
          column(3, uiOutput("ind_kpi_max"))
        ),
        
        # ── Main chart ──
        fluidRow(
          box(
            width = 12,
            title = uiOutput("ind_chart_title"),
            plotlyOutput("ind_plot", height = "440px"),
            footer = tags$span(
              style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
              uiOutput("ind_chart_footer")
            )
          )
        ),
        
        # ── Literature panel — shows notes for every selected series ──
        fluidRow(
          box(
            width = 12,
            title = "INDICATOR NOTES & RESEARCH",
            collapsible = TRUE, collapsed = FALSE,
            uiOutput("ind_literature")
          )
        ),
        
        div(class = "app-footer",
            "Data: FRED (Federal Reserve Bank of St. Louis) · NBER recession dates · For informational purposes only"
        )
      ),
      
      # ══════════════════════════════════════════════════════════
      #  TAB 4 ── CREDIT & SPREADS  (placeholder)
      # ══════════════════════════════════════════════════════════
      # ══════════════════════════════════════════════════════════
      #  TAB 3 ── RECESSION PROBABILITY MODELS
      # ══════════════════════════════════════════════════════════
      tabItem(
        tabName = "composite",
        
        # ── Model selector & controls ──
        fluidRow(
          box(
            width = 12,
            title = "RECESSION PROBABILITY MODELS — CONFIGURATION",
            solidHeader = FALSE,
            
            fluidRow(
              column(3,
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Forecast Horizon"
                     ),
                     selectInput(
                       "prob_horizon", label = NULL,
                       choices = c(
                         "3 months ahead"  = "3m",
                         "6 months ahead"  = "6m",
                         "12 months ahead" = "12m"
                       ),
                       selected = "6m",
                       width = "100%"
                     )
              ),
              column(3,
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Model"
                     ),
                     selectInput(
                       "prob_model", label = NULL,
                       choices = c(
                         "Logit"         = "logit",
                         "Probit"        = "probit",
                         "Random Forest" = "rf",
                         "XGBoost"       = "xgb"
                       ),
                       selected = "xgb",
                       width = "100%"
                     )
              ),
              column(3,
                     tags$label(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.12em; color:#4fc3f7; text-transform:uppercase;",
                       "Options"
                     ),
                     tags$br(),
                     checkboxInput("prob_recessions", label = "Show NBER recession bands", value = TRUE),
                     checkboxInput("prob_show_actual", label = "Highlight actual recession periods", value = TRUE)
              ),
              column(3,
                     tags$label(style = "visibility:hidden;", "x"),
                     tags$br(),
                     actionButton(
                       "prob_run", "▶  RUN MODELS",
                       style = "
                    font-family:'IBM Plex Mono',monospace;
                    font-size:11px;
                    letter-spacing:0.1em;
                    background:#0d1a30;
                    color:#4fc3f7;
                    border:1px solid #4fc3f7;
                    border-radius:3px;
                    padding:8px 16px;
                    width:100%;
                    margin-bottom:8px;
                  "
                     ),
                     tags$div(
                       style = "font-family:'IBM Plex Mono',monospace; font-size:9px; color:#2a3d55; line-height:1.5;",
                       "Predictors: 10Y-2Y, 10Y-3M, UNRATE, FEDFUNDS, Inflation, Ind. Production.",
                       tags$br(),
                       "Expanding-window validation from 1990."
                     )
              )
            )
          )
        ),
        
        # ── Latest forecast KPI strip (single model selected) ──
        fluidRow(
          column(4, uiOutput("prob_kpi_current")),
          column(4, uiOutput("prob_kpi_info_month")),
          column(4, uiOutput("prob_kpi_target_month"))
        ),
        
        # ── Main probability chart ──
        fluidRow(
          box(
            width = 12,
            title = uiOutput("prob_chart_title"),
            plotlyOutput("prob_plot", height = "440px"),
            footer = tags$span(
              style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
              uiOutput("prob_chart_footer")
            )
          )
        ),
        
        # ── Model performance metrics ──
        fluidRow(
          box(
            width = 12,
            title = "MODEL PERFORMANCE METRICS — OUT-OF-SAMPLE (1990–PRESENT)",
            collapsible = TRUE, collapsed = FALSE,
            DTOutput("prob_metrics_table")
          )
        ),
        
        # ── Literature / methodology ──
        fluidRow(
          box(
            width = 12,
            title = "METHODOLOGY & RESEARCH",
            collapsible = TRUE, collapsed = TRUE,
            
            div(class = "section-title", "ECONOMETRIC RECESSION FORECASTING"),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ ESTRELLA & MISHKIN (1998) — PREDICTING U.S. RECESSIONS: FINANCIAL VARIABLES AS LEADING INDICATORS"),
                HTML("Probit models using the yield curve and other financial variables have been the <strong>workhorse
              of recession forecasting</strong> since the late 1990s. Estrella and Mishkin showed that a simple probit
              specification outperforms more complex time-series models and other leading indicators. The appeal:
              interpretable coefficients, well-understood statistical properties, and transparent probability estimates.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ KAUPPI & SAIKKONEN (2008) — PREDICTING U.S. RECESSIONS WITH DYNAMIC BINARY RESPONSE MODELS"),
                HTML("Dynamic probit and logit models that incorporate lagged recession states improve fit and forecasting
              performance. The <strong>key insight: recession risk exhibits persistence</strong> — economies don't toggle
              between expansion and contraction randomly. This dashboard uses static models (no lagged dependent variable)
              for simplicity, but dynamic extensions can raise AUC by 3–5 percentage points.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ MACHINE LEARNING — RANDOM FOREST & XGBOOST"),
                HTML("<strong>Random forests (Breiman 2001) and gradient boosting (Friedman 2001; Chen & Guestrin 2016)</strong>
              often outperform logit/probit by capturing nonlinearities and interactions without manual feature engineering.
              The tradeoff: less interpretability. In recession forecasting, RF and XGBoost typically achieve 2–8pp higher AUC
              than linear models on held-out data. These models excel when predictor relationships are complex or
              regime-dependent (e.g., yield curve inversions matter more at certain unemployment levels).")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ VALIDATION METHODOLOGY — EXPANDING WINDOW"),
                HTML("All models use <strong>expanding-window out-of-sample validation</strong> starting in 1990.
              At each forecast date, the model is trained only on data available up to that point, then generates a
              single-step-ahead probability. This mimics real-world usage: you never know the future when making predictions.
              Static backtests that train on the full sample are misleading — they leak future information and overstate
              performance. AUC (Area Under ROC Curve) measures discrimination: the probability that a randomly chosen
              recession month scores higher than a randomly chosen expansion month. AUC > 0.85 is excellent; > 0.90 is exceptional.")
            ),
            
            div(class = "lit-callout",
                span(class = "cite-tag", "▸ PREDICTOR SET"),
                HTML("This dashboard uses six macro variables: <strong>10Y–2Y spread, 10Y–3M spread, unemployment rate,
              federal funds rate, CPI inflation (YoY), and industrial production growth (YoY)</strong>. These are chosen
              for availability, interpretability, and empirical track record. The target is NBER-dated recession indicator
              (USREC) shifted forward 3, 6, or 12 months. Short horizons (3m) favor contemporaneous indicators like unemployment;
              longer horizons (12m) favor forward-looking signals like the yield curve.")
            )
          )
        ),
        
        div(class = "app-footer",
            "Data: FRED (Federal Reserve Bank of St. Louis) · NBER recession dates · For informational purposes only"
        )
      )
    )
  )
)

# ═══════════════════════════════════════════════════════════════
#  SERVER
# ═══════════════════════════════════════════════════════════════
server <- function(input, output, session) {
  
  # ── Load data once ────────────────────────────────────────
  data <- reactive({
    withProgress(message = "Fetching FRED data...", fetch_data())
  })
  
  # ── Helper: build recession band shapes for plotly ───────
  recession_shapes <- function(y_min = -5, y_max = 5) {
    lapply(seq_len(nrow(recession_bands)), function(i) {
      list(
        type      = "rect",
        fillcolor = "rgba(160,80,80,0.12)",
        line      = list(width = 0),
        x0        = as.character(recession_bands$start[i]),
        x1        = as.character(recession_bands$end[i]),
        xref      = "x", y0 = y_min, y1 = y_max, yref = "y",
        layer     = "below"
      )
    })
  }
  
  # ── Plotly theme helper ───────────────────────────────────
  dark_layout <- function(p, title_text = "", y_min = -4, y_max = 4) {
    p |>
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        font          = list(family = "IBM Plex Mono, monospace", color = "#6a8aaa", size = 11),
        title         = list(text = "", font = list(size = 0)),
        xaxis = list(
          showgrid     = TRUE,
          gridcolor    = "#121e30",
          gridwidth    = 1,
          zeroline     = FALSE,
          tickfont     = list(size = 10, color = "#4a6a88"),
          tickformat   = "%Y",
          showspikes   = TRUE,
          spikecolor   = "#4fc3f7",
          spikethickness = 1,
          spikedash    = "dot"
        ),
        yaxis = list(
          showgrid   = TRUE,
          gridcolor  = "#121e30",
          gridwidth  = 1,
          zeroline   = TRUE,
          zerolinecolor = "#e05252",
          zerolinewidth = 1.5,
          tickfont   = list(size = 10, color = "#4a6a88"),
          ticksuffix = "%",
          range      = c(y_min, y_max)
        ),
        shapes  = recession_shapes(y_min, y_max),
        hovermode   = "x unified",
        hoverlabel  = list(
          bgcolor   = "#0d1a30",
          bordercolor = "#4fc3f7",
          font      = list(family = "IBM Plex Mono", size = 11, color = "#c9d1e0")
        ),
        legend = list(
          bgcolor     = "rgba(0,0,0,0)",
          bordercolor = "rgba(0,0,0,0)",
          font        = list(size = 10, color = "#6a8aaa")
        ),
        margin = list(l = 40, r = 20, t = 20, b = 40)
      )
  }
  
  # ── KPI Boxes ────────────────────────────────────────────
  output$kpi_spread_10y2y <- renderUI({
    d   <- data()
    val <- round(tail(d$spread_10y_2y, 1), 2)
    col <- if (val < 0) "red" else "green"
    tags$div(
      class = paste0("small-box bg-", col, "-custom"),
      style = "padding: 16px 20px; margin: 0 10px 15px 0; border-radius:4px;",
      tags$h3(style = paste0("font-family:'IBM Plex Mono',monospace; color:", if(val<0) "#e05252" else "#52c97a", ";"),
              paste0(sprintf("%+.2f", val), "%")),
      tags$p("10Y − 2Y SPREAD"),
      tags$span(class = paste0("status-badge ", if(val<0) "status-inverted" else "status-normal"),
                if(val<0) "INVERTED" else "NORMAL")
    )
  })
  
  output$kpi_spread_10y3m <- renderUI({
    d   <- data()
    val <- round(tail(d$spread_10y_3m, 1), 2)
    col <- if (val < 0) "red" else "green"
    tags$div(
      class = paste0("small-box bg-", col, "-custom"),
      style = "padding: 16px 20px; margin: 0 10px 15px 0; border-radius:4px;",
      tags$h3(style = paste0("font-family:'IBM Plex Mono',monospace; color:", if(val<0) "#e05252" else "#52c97a", ";"),
              paste0(sprintf("%+.2f", val), "%")),
      tags$p("10Y − 3M SPREAD"),
      tags$span(class = paste0("status-badge ", if(val<0) "status-inverted" else "status-normal"),
                if(val<0) "INVERTED" else "NORMAL")
    )
  })
  
  output$kpi_signal_10y2y <- renderUI({
    d    <- data()
    days <- sum(tail(d$signal_10y_2y, 90))
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding: 16px 20px; margin: 0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#4fc3f7;",
              paste0(days, " days")),
      tags$p("10Y−2Y INVERTED (90-DAY)"),
      tags$span(class = paste0("status-badge ", if(days > 30) "status-watch" else "status-normal"),
                if(days > 30) "ELEVATED RISK" else "LOW RISK")
    )
  })
  
  output$kpi_signal_10y3m <- renderUI({
    d    <- data()
    days <- sum(tail(d$signal_10y_3m, 90))
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding: 16px 20px; margin: 0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#4fc3f7;",
              paste0(days, " days")),
      tags$p("10Y−3M INVERTED (90-DAY)"),
      tags$span(class = paste0("status-badge ", if(days > 30) "status-watch" else "status-normal"),
                if(days > 30) "ELEVATED RISK" else "LOW RISK")
    )
  })
  
  # ── 10Y – 2Y Chart ───────────────────────────────────────
  output$plot_10y2y <- renderPlotly({
    d    <- data()
    ymin <- min(d$spread_10y_2y, na.rm = TRUE) - 0.3
    ymax <- max(d$spread_10y_2y, na.rm = TRUE) + 0.3
    
    p <- plot_ly(d, x = ~date) |>
      add_lines(
        y           = ~spread_10y_2y,
        name        = "10Y−2Y",
        line        = list(color = "#4fc3f7", width = 1.4),
        fill        = "tozeroy",
        fillcolor   = "rgba(79,195,247,0.06)",
        hovertemplate = "<b>%{x|%b %d %Y}</b><br>Spread: %{y:.2f}%<extra></extra>"
      ) |>
      add_lines(
        y    = rep(0, nrow(d)),
        name = "Zero",
        line = list(color = "#e05252", width = 1.2, dash = "dash"),
        showlegend = FALSE,
        hoverinfo  = "skip"
      )
    
    dark_layout(p, y_min = ymin, y_max = ymax)
  })
  
  # ── 10Y – 3M Chart ───────────────────────────────────────
  output$plot_10y3m <- renderPlotly({
    d    <- data()
    ymin <- min(d$spread_10y_3m, na.rm = TRUE) - 0.3
    ymax <- max(d$spread_10y_3m, na.rm = TRUE) + 0.3
    
    p <- plot_ly(d, x = ~date) |>
      add_lines(
        y           = ~spread_10y_3m,
        name        = "10Y−3M",
        line        = list(color = "#f0a040", width = 1.4),
        fill        = "tozeroy",
        fillcolor   = "rgba(240,160,64,0.06)",
        hovertemplate = "<b>%{x|%b %d %Y}</b><br>Spread: %{y:.2f}%<extra></extra>"
      ) |>
      add_lines(
        y    = rep(0, nrow(d)),
        name = "Zero",
        line = list(color = "#e05252", width = 1.2, dash = "dash"),
        showlegend = FALSE,
        hoverinfo  = "skip"
      )
    
    dark_layout(p, y_min = ymin, y_max = ymax)
  })
  
  # ── Combined Chart ────────────────────────────────────────
  output$plot_combined <- renderPlotly({
    d    <- data()
    ymin <- min(c(d$spread_10y_2y, d$spread_10y_3m), na.rm = TRUE) - 0.3
    ymax <- max(c(d$spread_10y_2y, d$spread_10y_3m), na.rm = TRUE) + 0.3
    
    p <- plot_ly(d, x = ~date) |>
      add_lines(
        y           = ~spread_10y_2y,
        name        = "10Y−2Y",
        line        = list(color = "#4fc3f7", width = 1.2),
        hovertemplate = "<b>%{x|%b %d %Y}</b><br>10Y−2Y: %{y:.2f}%<extra></extra>"
      ) |>
      add_lines(
        y           = ~spread_10y_3m,
        name        = "10Y−3M",
        line        = list(color = "#f0a040", width = 1.2),
        hovertemplate = "<b>%{x|%b %d %Y}</b><br>10Y−3M: %{y:.2f}%<extra></extra>"
      ) |>
      add_lines(
        y    = rep(0, nrow(d)),
        name = "Zero",
        line = list(color = "#e05252", width = 1.2, dash = "dash"),
        showlegend = FALSE,
        hoverinfo  = "skip"
      )
    
    dark_layout(p, y_min = ymin, y_max = ymax)
  })
  
  # ══════════════════════════════════════════════════════════
  #  INDICATOR EXPLORER — SERVER  (multi-series)
  # ══════════════════════════════════════════════════════════
  
  # Palette for up to 8 overlaid series
  series_palette <- c("#4fc3f7","#f0a040","#52c97a","#f472b6","#a78bfa","#fb923c","#34d399","#f0c040")
  
  # Metadata lookup table
  ind_meta <- list(
    UNRATE = list(
      label   = "Unemployment Rate",
      units   = "%",
      suffix  = "%",
      color   = "#a78bfa",
      fred_id = "UNRATE",
      transform = "none",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SAHM (2019) — BROOKINGS / FEDERAL RESERVE</span>
          The unemployment rate is the most widely cited labor market indicator.
          <strong>Rising unemployment is a lagging but definitive recession signal.</strong>
          Claudia Sahm (2019) formalized this into the Sahm Rule: when the 3-month average
          unemployment rate rises ≥0.5pp above its prior 12-month low, the U.S. is likely already in recession.
          Every recession since 1970 has been associated with a rise of at least 1.5pp in UNRATE.
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: BLS via FRED — UNRATE — Monthly</span>
          Seasonally adjusted civilian unemployment rate, persons 16 years and over.
        </div>
      ")
    ),
    SAHMREALTIME = list(
      label   = "Sahm Rule Real-Time Indicator",
      units   = "pp above 12M low",
      suffix  = "",
      color   = "#f472b6",
      fred_id = "SAHMREALTIME",
      transform = "none",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SAHM (2019) — 'DIRECT STIMULUS PAYMENTS AND THE BUSINESS CYCLE'</span>
          <strong>The Sahm Rule triggers when this index reaches or exceeds 0.50.</strong>
          It measures the difference between the current 3-month average unemployment rate
          and the minimum 3-month average from the prior 12 months. It was designed as a
          real-time recession indicator that avoids data revisions distorting the signal.
          It has a perfect in-sample track record through 2023.
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: FRED — SAHMREALTIME — Monthly</span>
          Real-time version maintained by FRED using unrevised unemployment figures.
          Threshold: ≥ 0.50 = recession signal (red dashed line shown on chart).
        </div>
      ")
    ),
    ICSA = list(
      label   = "Initial Jobless Claims",
      units   = "Thousands of persons",
      suffix  = "K",
      color   = "#fb923c",
      fred_id = "ICSA",
      transform = "thousands",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ DOL / GORDON & STOCK (1999) — LEADING INDICATOR RESEARCH</span>
          Initial jobless claims are one of the most timely leading indicators available —
          released weekly with only a 5-day lag. <strong>Sustained readings above ~300K–350K
          (or sharp week-over-week spikes) have historically preceded recessions</strong> and
          often turn up before unemployment itself rises. The 4-week moving average is used
          to smooth volatility.
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: DOL via FRED — ICSA — Weekly (seasonally adjusted)</span>
          Number of people filing for unemployment insurance benefits for the first time.
        </div>
      ")
    ),
    FEDFUNDS = list(
      label   = "Federal Funds Rate",
      units   = "%",
      suffix  = "%",
      color   = "#4fc3f7",
      fred_id = "FEDFUNDS",
      transform = "none",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ ROMER & ROMER (1989, 2004) — 'A NEW MEASURE OF MONETARY SHOCKS'</span>
          Rapid Federal Reserve rate hiking cycles have preceded most post-WWII recessions.
          <strong>The transmission mechanism:</strong> higher rates increase borrowing costs,
          compress credit, cool investment, and eventually slow consumption — often with
          a 12–18 month lag (Friedman's 'long and variable lags'). The 2022–2023 hiking
          cycle was the fastest since the Volcker era.
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: FEDERAL RESERVE via FRED — FEDFUNDS — Monthly</span>
          Effective federal funds rate, the overnight interbank lending rate targeted by the FOMC.
        </div>
      ")
    ),
    STLFSI4 = list(
      label   = "St. Louis Financial Stress Index",
      units   = "Standard deviations from mean",
      suffix  = "",
      color   = "#f0c040",
      fred_id = "STLFSI4",
      transform = "none",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ KLIESEN, OWYANG & VERMANN (2012) — ST. LOUIS FED REVIEW</span>
          The STLFSI measures the degree of financial stress in U.S. markets using 18 weekly
          data series including interest rates, yield spreads, and other market indicators.
          <strong>Zero = normal conditions; positive values = elevated stress; negative = below-average stress.</strong>
          Spikes in the FSI often coincide with or slightly precede recessions and are closely
          watched by the Fed as a financial stability monitor.
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: FEDERAL RESERVE BANK OF ST. LOUIS — STLFSI4 — Weekly</span>
          Version 4 (STLFSI4) uses updated methodology with 18 financial stress components.
          Threshold: 0 (mean). Values above 1.0 indicate significant stress.
        </div>
      ")
    ),
    CPIAUCSL = list(
      label   = "CPI Inflation (YoY %)",
      units   = "% year-over-year",
      suffix  = "%",
      color   = "#e05252",
      fred_id = "CPIAUCSL",
      transform = "yoy_pct",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ STOCK & WATSON (1999) — 'FORECASTING INFLATION' / FED MANDATE</span>
          High and accelerating inflation forces the Fed to tighten monetary policy aggressively,
          which historically has triggered recessions. <strong>The 'great moderation' research
          (Bernanke, 2004) identified low inflation as key to macroeconomic stability.</strong>
          CPI spikes above 5–6% have almost always been followed by Fed tightening cycles
          that ultimately caused recessions (1973, 1979, 2022–?).
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: BLS via FRED — CPIAUCSL — Monthly (transformed to YoY %)</span>
          Consumer Price Index for All Urban Consumers, all items. Displayed as 12-month % change.
          Fed target: 2% (shown as dashed line).
        </div>
      ")
    ),
    PCEPILFE = list(
      label   = "Core PCE Inflation (YoY %)",
      units   = "% year-over-year",
      suffix  = "%",
      color   = "#f472b6",
      fred_id = "PCEPILFE",
      transform = "yoy_pct",
      lit = HTML("
        <div class='lit-callout'>
          <span class='cite-tag'>▸ FEDERAL RESERVE — PREFERRED INFLATION GAUGE</span>
          Core PCE (excluding food and energy) is the Federal Reserve's <strong>preferred inflation
          measure</strong> for setting monetary policy. It is considered less volatile than CPI
          and better captures underlying price pressures. Persistent readings above the 2% target
          signal sustained tightening pressure. The gap between CPI and Core PCE helps identify
          whether inflation is broad-based or commodity-driven.
        </div>
        <div class='lit-callout'>
          <span class='cite-tag'>▸ SOURCE: BEA via FRED — PCEPILFE — Monthly (transformed to YoY %)</span>
          Personal Consumption Expenditures Price Index, excluding food and energy. Displayed as 12-month % change.
        </div>
      ")
    )
  )
  
  # Reactive: fetch ALL selected series on button click
  ind_data_list <- eventReactive(input$ind_fetch, {
    req(length(input$ind_series) > 0)
    selected <- input$ind_series
    
    withProgress(message = "Fetching FRED data...", {
      result <- lapply(selected, function(sid) {
        meta <- ind_meta[[sid]]
        raw  <- fredr(series_id = sid,
                      observation_start = as.Date(input$ind_dates[1]),
                      observation_end   = as.Date(input$ind_dates[2]))
        raw  <- na.omit(raw[, c("date","value")])
        
        if (meta$transform == "yoy_pct") {
          raw <- raw |> arrange(date) |> mutate(value = (value / lag(value, 12) - 1) * 100)
          raw <- na.omit(raw)
        } else if (meta$transform == "thousands") {
          raw <- raw |> mutate(value = value / 1000)
        }
        raw$series_id <- sid
        raw
      })
      names(result) <- selected
      result
    })
  }, ignoreNULL = FALSE)
  
  # Convenience: first series data for KPIs
  ind_data_first <- reactive({
    dl <- ind_data_list()
    req(length(dl) > 0)
    dl[[1]]
  })
  
  first_meta <- reactive({
    req(length(input$ind_series) > 0)
    ind_meta[[input$ind_series[1]]]
  })
  
  # ── Chart title ───────────────────────────────────────────
  output$ind_chart_title <- renderUI({
    req(length(input$ind_series) > 0)
    labels <- sapply(input$ind_series, function(s) ind_meta[[s]]$label)
    title_str <- paste(labels, collapse = "  ·  ")
    tags$span(
      style = "font-family:'IBM Plex Mono',monospace; font-size:11px; letter-spacing:0.10em; color:#4fc3f7; text-transform:uppercase;",
      title_str
    )
  })
  
  output$ind_chart_footer <- renderUI({
    req(length(input$ind_series) > 0)
    ids <- paste(input$ind_series, collapse = ", ")
    tags$span(paste0(
      "FRED: ", ids,
      if (input$ind_recessions) "  |  NBER recessions shaded" else "",
      if (input$ind_normalize)  "  |  Z-score normalized" else ""
    ))
  })
  
  # ── KPI cards (first series only) ────────────────────────
  output$ind_kpi_current <- renderUI({
    d    <- ind_data_first(); req(nrow(d) > 0)
    meta <- first_meta()
    val  <- round(tail(d$value, 1), 2)
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#4fc3f7;",
              paste0(val, meta$suffix)),
      tags$p(paste0("LATEST — ", meta$label)),
      tags$span(style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
                format(tail(d$date, 1), "%b %Y"))
    )
  })
  
  output$ind_kpi_chg1y <- renderUI({
    d    <- ind_data_first(); req(nrow(d) > 12)
    meta <- first_meta()
    now  <- tail(d$value, 1)
    ago  <- d$value[max(1, nrow(d) - 12)]
    chg  <- round(now - ago, 2)
    col  <- if (chg > 0) "#e05252" else "#52c97a"
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = paste0("font-family:'IBM Plex Mono',monospace; color:", col, ";"),
              paste0(sprintf("%+.2f", chg), meta$suffix)),
      tags$p("CHANGE (12M)"),
      tags$span(class = paste0("status-badge ", if(chg > 0) "status-watch" else "status-normal"),
                if(chg > 0) "▲ RISING" else "▼ FALLING")
    )
  })
  
  output$ind_kpi_min <- renderUI({
    d    <- ind_data_first(); req(nrow(d) > 0)
    meta <- first_meta()
    val  <- round(min(d$value, na.rm = TRUE), 2)
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#52c97a;",
              paste0(val, meta$suffix)),
      tags$p("SERIES MIN"),
      tags$span(style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
                format(d$date[which.min(d$value)], "%b %Y"))
    )
  })
  
  output$ind_kpi_max <- renderUI({
    d    <- ind_data_first(); req(nrow(d) > 0)
    meta <- first_meta()
    val  <- round(max(d$value, na.rm = TRUE), 2)
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#e05252;",
              paste0(val, meta$suffix)),
      tags$p("SERIES MAX"),
      tags$span(style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
                format(d$date[which.max(d$value)], "%b %Y"))
    )
  })
  
  # ── Multi-Series Chart ────────────────────────────────────
  output$ind_plot <- renderPlotly({
    dl       <- ind_data_list()
    req(length(dl) > 0)
    selected <- names(dl)
    normalize <- isTRUE(input$ind_normalize)
    dual      <- isTRUE(input$ind_dualaxis) && !normalize && length(selected) > 1
    
    # Determine if series share the same unit group
    unit_groups <- sapply(selected, function(s) ind_meta[[s]]$units)
    mixed_units <- length(unique(unit_groups)) > 1
    
    # Global x range for threshold/recession shapes
    all_dates <- do.call(c, lapply(dl, function(d) d$date))
    xmin <- min(all_dates); xmax <- max(all_dates)
    
    # Global y range (for recession bands)
    all_vals <- do.call(c, lapply(seq_along(dl), function(i) {
      d <- dl[[i]]
      if (normalize) scale(d$value) else d$value
    }))
    ymin_g <- min(all_vals, na.rm=TRUE); ymax_g <- max(all_vals, na.rm=TRUE)
    ypad   <- (ymax_g - ymin_g) * 0.08
    ymin_g <- ymin_g - ypad;  ymax_g <- ymax_g + ypad
    
    # Recession shapes (always on y1)
    shapes_list <- if (input$ind_recessions) {
      recs <- recession_bands |> filter(end >= xmin, start <= xmax)
      lapply(seq_len(nrow(recs)), function(i) {
        list(type="rect", fillcolor="rgba(160,80,80,0.12)", line=list(width=0),
             x0=as.character(recs$start[i]), x1=as.character(recs$end[i]),
             xref="x", y0=ymin_g, y1=ymax_g, yref="y", layer="below")
      })
    } else list()
    
    # Threshold lines per series (only when single series or all same)
    threshold_shapes <- list()
    if (length(selected) == 1 && !normalize) {
      sid <- selected[1]
      if (sid == "SAHMREALTIME") threshold_shapes <- list(list(type="line",x0=xmin,x1=xmax,xref="x",y0=0.5,y1=0.5,yref="y",line=list(color="#e05252",width=1.2,dash="dash")))
      else if (sid %in% c("CPIAUCSL","PCEPILFE")) threshold_shapes <- list(list(type="line",x0=xmin,x1=xmax,xref="x",y0=2,y1=2,yref="y",line=list(color="#52c97a",width=1.2,dash="dash")))
      else if (sid == "STLFSI4") threshold_shapes <- list(list(type="line",x0=xmin,x1=xmax,xref="x",y0=0,y1=0,yref="y",line=list(color="#e05252",width=1.2,dash="dash")))
    }
    
    all_shapes <- c(shapes_list, threshold_shapes)
    
    p <- plot_ly()
    
    for (i in seq_along(selected)) {
      sid   <- selected[i]
      d     <- dl[[sid]]
      meta  <- ind_meta[[sid]]
      col   <- series_palette[i]
      vals  <- if (normalize) as.numeric(scale(d$value)) else d$value
      yaxis <- if (dual && mixed_units && i > 1) "y2" else "y"
      htmpl <- paste0("<b>%{x|%b %Y}</b><br>", meta$label, ": %{y:.2f}",
                      if(!normalize) meta$suffix else " (z)", "<extra></extra>")
      
      if (input$ind_chart_type == "area" && yaxis == "y") {
        p <- p |> add_lines(x=d$date, y=vals, name=meta$label, yaxis=yaxis,
                            line=list(color=col,width=1.6),
                            fill="tozeroy", fillcolor=paste0(substr(col,1,7),"18"),
                            hovertemplate=htmpl)
      } else {
        p <- p |> add_lines(x=d$date, y=vals, name=meta$label, yaxis=yaxis,
                            line=list(color=col,width=1.6),
                            hovertemplate=htmpl)
      }
    }
    
    # Build layout args
    ly_args <- list(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font      = list(family="IBM Plex Mono, monospace", color="#6a8aaa", size=11),
      hovermode = "x unified",
      hoverlabel = list(bgcolor="#0d1a30", bordercolor="#4fc3f7",
                        font=list(family="IBM Plex Mono", size=11, color="#c9d1e0")),
      legend = list(bgcolor="rgba(0,0,0,0)", bordercolor="rgba(0,0,0,0)",
                    font=list(size=10,color="#6a8aaa"),
                    orientation="h", y=-0.15),
      margin  = list(l=50,r=50,t=20,b=60),
      shapes  = all_shapes,
      xaxis   = list(showgrid=TRUE,gridcolor="#121e30",gridwidth=1,zeroline=FALSE,
                     tickfont=list(size=10,color="#4a6a88"),tickformat="%Y",
                     showspikes=TRUE,spikecolor="#4fc3f7",spikethickness=1,spikedash="dot"),
      yaxis   = list(showgrid=TRUE,gridcolor="#121e30",gridwidth=1,zeroline=FALSE,
                     tickfont=list(size=10,color="#4a6a88"),
                     ticksuffix=if(normalize) "" else ind_meta[[selected[1]]]$suffix,
                     title=list(text=if(normalize)"Z-score" else ind_meta[[selected[1]]]$units,
                                font=list(size=10,color="#4a6a88")))
    )
    
    # Second Y-axis when dual mode and mixed units
    if (dual && mixed_units && length(selected) > 1) {
      ly_args$yaxis2 <- list(
        overlaying = "y", side = "right",
        showgrid   = FALSE,
        zeroline   = FALSE,
        tickfont   = list(size=10,color="#4a6a88"),
        ticksuffix = ind_meta[[selected[2]]]$suffix,
        title      = list(text=ind_meta[[selected[2]]]$units, font=list(size=10,color="#4a6a88"))
      )
    }
    
    do.call(layout, c(list(p), ly_args))
  })
  
  # ── Literature: show notes for EVERY selected series ─────
  output$ind_literature <- renderUI({
    req(length(input$ind_series) > 0)
    selected <- input$ind_series
    
    tagList(
      lapply(seq_along(selected), function(i) {
        sid  <- selected[i]
        meta <- ind_meta[[sid]]
        col  <- series_palette[i]
        tagList(
          div(
            style = paste0(
              "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:0.18em;",
              "text-transform:uppercase; color:", col, "; border-bottom:1px solid #1e2d45;",
              "padding-bottom:6px; margin:", if(i==1) "8px" else "20px", " 0 12px 0;"
            ),
            paste0("▸ ", toupper(meta$label), "  (", sid, ")")
          ),
          meta$lit
        )
      })
    )
  })
  
  # ══════════════════════════════════════════════════════════
  #  RECESSION PROBABILITY MODELS — SERVER
  # ══════════════════════════════════════════════════════════
  
  # Reactive: run models on button click
  # ══════════════════════════════════════════════════════════
  #  RECESSION PROBABILITY MODELS — SERVER (PRE-COMPUTED)
  # ══════════════════════════════════════════════════════════
  
  # Reactive: load pre-computed models on button click
  prob_results <- eventReactive(input$prob_run, {
    tryCatch({
      horizon <- input$prob_horizon
      
      withProgress(message = paste("Loading", horizon, "forecast data..."), value = 0.5, {
        # Load pre-computed results based on horizon
        res <- switch(horizon,
                      "3m"  = precomputed_3m,
                      "6m"  = precomputed_6m,
                      "12m" = precomputed_12m
        )
        
        if (is.null(res)) {
          showNotification(
            "Pre-computed data not found for this horizon",
            type = "error",
            duration = 10
          )
          return(NULL)
        }
        
        # Ensure month column is Date format for plotting
        if (!inherits(res$rolling_predictions$month, "Date")) {
          res$rolling_predictions$month <- as.Date(res$rolling_predictions$month)
        }
        
        return(res)
      })
      
    }, error = function(e) {
      showNotification(
        paste("Error loading models:", e$message),
        type = "error",
        duration = 10
      )
      return(NULL)
    })
  }, ignoreNULL = FALSE)
  
  # ── Chart title ───────────────────────────────────────────
  output$prob_chart_title <- renderUI({
    req(input$prob_horizon)
    h <- switch(input$prob_horizon, "3m" = "3-Month", "6m" = "6-Month", "12m" = "12-Month")
    tags$span(
      style = "font-family:'IBM Plex Mono',monospace; font-size:11px; letter-spacing:0.10em; color:#4fc3f7; text-transform:uppercase;",
      paste0("RECESSION PROBABILITY — ", h, " AHEAD FORECAST — OUT-OF-SAMPLE (1990–PRESENT)")
    )
  })
  
  output$prob_chart_footer <- renderUI({
    req(input$prob_horizon)
    h <- switch(input$prob_horizon, "3m" = "3 months", "6m" = "6 months", "12m" = "12 months")
    tags$span(paste0(
      "Forecast horizon: ", h, " ahead  |  Expanding-window validation  |  ",
      if (input$prob_recessions) "NBER recessions shaded  |  " else "",
      "Data: FRED"
    ))
  })
  
  # ── KPI cards: latest forecast for selected model ─────────
  output$prob_kpi_current <- renderUI({
    res <- prob_results()
    if (is.null(res) || is.null(res$latest_probs) || nrow(res$latest_probs) == 0) {
      return(tags$div(
        class = "small-box bg-blue-custom",
        style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
        tags$p(style = "color:#e05252;", "No data available. Check error messages above.")
      ))
    }
    req(input$prob_model)
    
    model_name <- switch(input$prob_model,
                         "logit" = "Logit", "probit" = "Probit",
                         "rf" = "Random Forest", "xgb" = "XGBoost")
    
    val <- res$latest_probs |> filter(model == model_name) |> pull(recession_probability)
    if (length(val) == 0 || is.na(val)) {
      return(tags$div(
        class = "small-box bg-blue-custom",
        style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
        tags$p(style = "color:#e05252;", "Model failed to train.")
      ))
    }
    
    val_pct <- round(val * 100, 1)
    col <- if (val_pct > 50) "#e05252" else if (val_pct > 25) "#f0c040" else "#52c97a"
    
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = paste0("font-family:'IBM Plex Mono',monospace; color:", col, ";"),
              paste0(val_pct, "%")),
      tags$p(paste0(toupper(model_name), " — RECESSION PROBABILITY")),
      tags$span(class = paste0("status-badge ", if(val_pct>50) "status-inverted" else if(val_pct>25) "status-watch" else "status-normal"),
                if(val_pct>50) "HIGH RISK" else if(val_pct>25) "ELEVATED" else "LOW RISK")
    )
  })
  
  output$prob_kpi_info_month <- renderUI({
    res <- prob_results()
    if (is.null(res) || is.null(res$latest_probs) || nrow(res$latest_probs) == 0) return(NULL)
    
    info_month <- format(res$latest_probs$information_month[1], "%B %Y")
    
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#4fc3f7;",
              info_month),
      tags$p("INFORMATION MONTH"),
      tags$span(style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
                "Latest available data")
    )
  })
  
  output$prob_kpi_target_month <- renderUI({
    res <- prob_results()
    if (is.null(res) || is.null(res$latest_probs) || nrow(res$latest_probs) == 0) return(NULL)
    
    target_month <- format(res$latest_probs$forecasted_recession_month[1], "%B %Y")
    horizon_text <- switch(input$prob_horizon, "3m" = "3 months", "6m" = "6 months", "12m" = "12 months")
    
    tags$div(
      class = "small-box bg-blue-custom",
      style = "padding:16px 20px; margin:0 10px 15px 0; border-radius:4px;",
      tags$h3(style = "font-family:'IBM Plex Mono',monospace; color:#4fc3f7;",
              target_month),
      tags$p("FORECAST TARGET MONTH"),
      tags$span(style = "font-family:'IBM Plex Mono',monospace; font-size:10px; color:#3a5570;",
                paste0(horizon_text, " ahead"))
    )
  })
  
  # ── Probability chart (single model) ──────────────────────
  output$prob_plot <- renderPlotly({
    res <- prob_results()
    if (is.null(res) || is.null(res$rolling_predictions) || nrow(res$rolling_predictions) == 0) {
      return(plot_ly() |> layout(
        title = list(text = "No data available", font = list(color = "#e05252"))
      ))
    }
    req(input$prob_model)
    
    d <- res$rolling_predictions
    
    # Ensure month is Date format
    if (!inherits(d$month, "Date")) {
      d$month <- as.Date(d$month)
    }
    
    xmin <- min(d$month); xmax <- max(d$month)
    ymin <- 0; ymax <- 1
    
    # Recession shapes
    shapes_list <- if (input$prob_recessions) {
      recs <- recession_bands |> filter(end >= xmin, start <= xmax)
      lapply(seq_len(nrow(recs)), function(i) {
        list(type="rect", fillcolor="rgba(160,80,80,0.12)", line=list(width=0),
             x0=as.character(recs$start[i]), x1=as.character(recs$end[i]),
             xref="x", y0=ymin, y1=ymax, yref="y", layer="below")
      })
    } else list()
    
    # Actual recession highlight as scatter points
    actual_shapes <- if (input$prob_show_actual) {
      d_actual <- d |> filter(actual == 1)
      if (nrow(d_actual) > 0) {
        list(list(
          type = "scatter", mode = "markers",
          x = d_actual$month, y = rep(0.95, nrow(d_actual)),
          marker = list(color = "#e05252", size = 6, symbol = "diamond"),
          name = "Actual Recession", showlegend = TRUE,
          hovertemplate = "<b>%{x|%b %Y}</b><br>Actual recession<extra></extra>"
        ))
      } else list()
    } else list()
    
    p <- plot_ly()
    
    # Single model selected
    model_map <- c(logit = "Logit", probit = "Probit", rf = "Random Forest", xgb = "XGBoost")
    model_cols <- c(logit = "#4fc3f7", probit = "#f0a040", rf = "#52c97a", xgb = "#f472b6")
    
    m <- input$prob_model
    col_name <- paste0("prob_", m)
    
    if (col_name %in% colnames(d)) {
      p <- p |> add_lines(
        data = d, x = ~month, y = d[[col_name]],
        name = model_map[m], line = list(color = model_cols[m], width = 2.0),
        hovertemplate = paste0("<b>%{x|%b %Y}</b><br>", model_map[m], ": %{y:.1%}<extra></extra>")
      )
    }
    
    # Add actual recession markers
    if (length(actual_shapes) > 0) {
      for (shape in actual_shapes) {
        p <- p |> add_trace(
          type = shape$type, mode = shape$mode,
          x = shape$x, y = shape$y, marker = shape$marker,
          name = shape$name, showlegend = shape$showlegend,
          hovertemplate = shape$hovertemplate
        )
      }
    }
    
    p |> layout(
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      font = list(family = "IBM Plex Mono, monospace", color = "#6a8aaa", size = 11),
      hovermode = "x unified",
      hoverlabel = list(bgcolor = "#0d1a30", bordercolor = "#4fc3f7",
                        font = list(family = "IBM Plex Mono", size = 11, color = "#c9d1e0")),
      legend = list(bgcolor = "rgba(0,0,0,0)", bordercolor = "rgba(0,0,0,0)",
                    font = list(size = 10, color = "#6a8aaa"), orientation = "h", y = -0.15),
      margin = list(l = 50, r = 20, t = 20, b = 60),
      shapes = shapes_list,
      xaxis = list(
        type = "date",
        showgrid = TRUE, 
        gridcolor = "#121e30", 
        gridwidth = 1, 
        zeroline = FALSE,
        tickfont = list(size = 10, color = "#4a6a88"),
        tickformat = "%Y",
        tickmode = "auto",
        nticks = 8,
        showspikes = TRUE, 
        spikecolor = "#4fc3f7", 
        spikethickness = 1, 
        spikedash = "dot"
      ),
      yaxis = list(showgrid = TRUE, gridcolor = "#121e30", gridwidth = 1, zeroline = FALSE,
                   tickfont = list(size = 10, color = "#4a6a88"), tickformat = ".0%",
                   title = list(text = "Recession Probability", font = list(size = 10, color = "#4a6a88")),
                   range = c(ymin, ymax))
    )
  })
  
  # ── Metrics table ─────────────────────────────────────────
  output$prob_metrics_table <- renderDT({
    res <- prob_results()
    if (is.null(res) || is.null(res$metrics) || nrow(res$metrics) == 0) {
      return(datatable(
        data.frame(Message = "No metrics available. Check error messages above."),
        options = list(dom = 't'),
        rownames = FALSE
      ))
    }
    
    datatable(
      res$metrics,
      options = list(
        pageLength = 10, dom = "t", scrollX = TRUE,
        initComplete = JS("function(settings, json) {
          $(this.api().table().header()).css({'background-color':'#080f1c','color':'#4fc3f7'});
        }")
      ),
      rownames = FALSE, selection = "none"
    ) |>
      formatStyle(
        "AUC",
        background = styleColorBar(range(res$metrics$AUC), "#4fc3f7"),
        backgroundSize = "98% 70%", backgroundRepeat = "no-repeat",
        backgroundPosition = "center"
      )
  })
  
}

# ── Run ───────────────────────────────────────────────────────
shinyApp(ui = ui, server = server)