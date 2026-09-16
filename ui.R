# ============================================================
# ui.R
# NBA Draft Lottery Simulator — Dashboard UI
# Tabs:  Live Lottery | Animated Simulation | Simulation | Reference
# ============================================================

library(shiny)
library(bslib)
library(DT)
library(ggiraph)

custom_theme <- bslib::bs_theme(
  version       = 5,
  bg            = "#0d1117",
  fg            = "#c9d1d9",
  primary       = "#58a6ff",
  secondary     = "#8b949e",
  success       = "#3fb950",
  danger        = "#f85149",
  base_font     = bslib::font_google("IBM Plex Mono"),
  heading_font  = bslib::font_google("Barlow Condensed", wght = "600"),
  border_color  = "#21262d",
  border_radius = "6px"
) |>
  bslib::bs_add_rules("
    body { background-color: #0d1117; }
    .card { background: #161b22; border: 1px solid #21262d; border-radius: 8px; }
    .card-header {
      background: #1c2128; border-bottom: 1px solid #21262d;
      font-family: 'Barlow Condensed', sans-serif; font-size: 1.05rem;
      letter-spacing: 0.04em; text-transform: uppercase; color: #58a6ff; padding: 0.6rem 1rem;
    }

    /* ---- Animated sim counters ---- */
    .counter-card {
      border: 1px solid #21262d; border-radius: 8px; background: #161b22;
      padding: 14px 20px; text-align: center; height: 100%;
    }
    .counter-val {
      font-family: 'Barlow Condensed', sans-serif; font-size: 2.2rem;
      font-weight: 700; letter-spacing: 0.04em; line-height: 1;
    }
    .counter-lbl {
      font-size: 0.7rem; color: #8b949e; letter-spacing: 0.12em;
      text-transform: uppercase; margin-top: 4px;
    }

    /* ---- Progress bar ---- */
    .anim-progress-wrap {
      background: #21262d; border-radius: 4px; height: 6px; margin-top: 10px; overflow: hidden;
    }
    .anim-progress-fill {
      background: linear-gradient(90deg, #1f6feb, #3fb950);
      height: 6px; border-radius: 4px; transition: width 0.25s ease;
    }

    /* ---- Avg-position table ---- */
    .avg-tbl { width: 100%; border-collapse: collapse; font-family: 'IBM Plex Mono', monospace; font-size: 0.83rem; }
    .avg-tbl thead th {
      color: #8b949e; font-size: 0.7rem; letter-spacing: 0.1em; text-transform: uppercase;
      border-bottom: 1px solid #21262d; padding: 5px 10px; text-align: left;
    }
    .avg-tbl tbody tr { border-bottom: 1px solid #1c2128; }
    .avg-tbl tbody tr:hover { background: #1c2128; }
    .avg-tbl tbody td { padding: 5px 10px; }
    .avg-tbl .td-rank { color: #8b949e; font-size: 0.72rem; }
    .avg-tbl .td-team { font-weight: 700; color: #f0f0f0; }
    .avg-tbl .td-pos  { color: #58a6ff; }
    .pos-bar-bg   { background: #21262d; border-radius: 3px; height: 7px; }
    .pos-bar-fill { background: linear-gradient(90deg,#1f6feb,#58a6ff); border-radius: 3px; height: 7px; transition: width 0.3s; }

    /* ---- Buttons ---- */
    #anim_apply {
      background: linear-gradient(135deg,#1f6feb,#388bfd); border: none;
      font-family: 'Barlow Condensed',sans-serif; font-size: 1rem;
      letter-spacing: 0.06em; text-transform: uppercase;
    }
    #anim_apply:hover { opacity: 0.88; }
    #anim_pause, #reset_lottery, #step_pick {
      font-family: 'Barlow Condensed',sans-serif; font-size: 1rem;
      letter-spacing: 0.06em; text-transform: uppercase;
    }
    #run_sim {
      background: linear-gradient(135deg,#1f6feb,#388bfd); border: none;
      font-family: 'Barlow Condensed',sans-serif; font-size: 1.05rem;
      letter-spacing: 0.06em; text-transform: uppercase;
    }
    #run_sim:hover { opacity: 0.88; }

    /* ---- DT tables ---- */
    .dataTables_wrapper { background: transparent !important; color: #c9d1d9 !important; }
    table.dataTable thead th {
      border-bottom: 1px solid #30363d !important; color: #8b949e !important;
      background: transparent !important; font-size: 0.78rem;
      letter-spacing: 0.05em; text-transform: uppercase;
    }
    table.dataTable tbody tr  { background: transparent !important; color: #c9d1d9; font-size: 0.85rem; }
    table.dataTable tbody tr:hover { background: #1c2128 !important; }
    table.dataTable tbody td { border: none !important; }
    .dataTables_info, .dataTables_paginate { color: #8b949e !important; }

    /* ---- Inputs ---- */
    .form-select, .form-control {
      background-color: #0d1117 !important; border-color: #30363d !important; color: #c9d1d9 !important;
    }
    .form-select:focus, .form-control:focus {
      border-color: #58a6ff !important; box-shadow: 0 0 0 3px rgba(88,166,255,0.15) !important;
    }
    .form-range::-webkit-slider-thumb { background: #58a6ff; }
    .form-range::-moz-range-thumb     { background: #58a6ff; }

    /* ---- Pick chips ---- */
    .pick-chip {
      display: inline-block; background: #1c2128; border: 1px solid #30363d;
      border-radius: 6px; padding: 6px 14px; margin: 4px;
      font-family: 'IBM Plex Mono',monospace; font-size: 0.82rem; color: #c9d1d9;
    }
    .pick-chip.lottery { border-color: #58a6ff; }
    .pick-chip.record  { border-color: #484f58; color: #8b949e; }

    .status-badge { display:inline-block; padding:2px 10px; border-radius:20px; font-size:0.75rem; font-family:'IBM Plex Mono',monospace; }
    .status-lottery { background:#0d2116; color:#3fb950; border:1px solid #3fb950; }
    .status-record  { background:#0d1117; color:#8b949e; border:1px solid #484f58; }
    .status-done    { background:#172030; color:#58a6ff; border:1px solid #58a6ff; }

    .progress { background-color:#21262d; }
    .progress-bar { background-color:#58a6ff; }
    h5.section-heading {
      font-family:'Barlow Condensed',sans-serif; font-size:0.78rem;
      letter-spacing:0.1em; text-transform:uppercase; color:#8b949e; margin-bottom:0.4rem;
    }
    .slider-label { font-size:0.72rem; color:#8b949e; letter-spacing:0.08em; text-transform:uppercase; margin-bottom:2px; }
    .navbar { border-bottom:1px solid #21262d; }

    /* ---- Team profile stats card ---- */
    .stats-card {
      background: #0d1117;
      border: 1px solid #21262d;
      border-radius: 10px;
      padding: 16px;
      margin-top: 4px;
    }
    .stats-team-header {
      display: flex;
      align-items: center;
      gap: 14px;
      margin-bottom: 14px;
      padding-bottom: 12px;
      border-bottom: 1px solid #21262d;
    }
    .team-logo-placeholder {
      width: 48px; height: 48px;
      border-radius: 50%;
      display: flex; align-items: center; justify-content: center;
      font-family: 'Barlow Condensed', sans-serif;
      font-size: 0.85rem; font-weight: 700;
      letter-spacing: 0.04em;
      flex-shrink: 0;
    }
    .stats-team-name {
      font-family: 'Barlow Condensed', sans-serif;
      font-size: 1.15rem; font-weight: 700;
      color: #f0f0f0; line-height: 1.2;
    }
    .stats-team-rank {
      font-family: 'IBM Plex Mono', monospace;
      font-size: 0.72rem; color: #8b949e; margin-top: 2px;
    }
    .stats-grid {
      display: grid;
      grid-template-columns: 1fr 1fr;
      gap: 8px;
    }
    .stat-cell {
      background: #161b22;
      border: 1px solid #21262d;
      border-radius: 6px;
      padding: 8px 10px;
    }
    .stat-cell-label {
      font-family: 'IBM Plex Mono', monospace;
      font-size: 0.65rem; color: #8b949e;
      letter-spacing: 0.08em; text-transform: uppercase;
      margin-bottom: 3px;
    }
    .stat-cell-value {
      font-family: 'Barlow Condensed', sans-serif;
      font-size: 1.3rem; font-weight: 700;
      line-height: 1;
    }
    .stat-cell-sub {
      font-family: 'IBM Plex Mono', monospace;
      font-size: 0.68rem; color: #8b949e; margin-top: 2px;
    }
    .stat-model-tabs {
      display: flex; gap: 4px; flex-wrap: wrap; margin-bottom: 10px;
    }
    .stat-model-btn {
      font-family: 'IBM Plex Mono', monospace;
      font-size: 0.68rem; padding: 3px 8px;
      border-radius: 4px; border: 1px solid #30363d;
      background: #161b22; color: #8b949e; cursor: pointer;
      transition: all 0.15s;
    }
    .stat-model-btn.active {
      border-color: #58a6ff; color: #58a6ff; background: #0d1e30;
    }
  ")

# ============================================================
# UI
# ============================================================

ui <- bslib::page_navbar(
  title = shiny::tags$span(
    shiny::tags$span(
      style = "color:#58a6ff;font-family:'Barlow Condensed',sans-serif;font-size:1.4rem;letter-spacing:0.08em;",
      "NBA DRAFT LOTTERY"
    ),
    shiny::tags$span(
      style = "color:#8b949e;font-family:'IBM Plex Mono',monospace;font-size:0.75rem;margin-left:12px;",
      "SIMULATOR"
    )
  ),
  theme    = custom_theme,
  fillable = TRUE,

  # ── TAB 1: LIVE LOTTERY ──────────────────────────────────
  bslib::nav_panel(
    title = "\u25b6 Live Lottery", value = "live",
    bslib::layout_columns(
      col_widths = c(3, 5, 4), fillable = TRUE,

      bslib::card(
        bslib::card_header("Configuration"),
        bslib::card_body(
          shiny::selectInput("live_model", "Lottery Model",
            choices = stats::setNames(MODEL_DEFINITIONS$model_id, MODEL_DEFINITIONS$label), selected = 1),
          shiny::hr(style = "border-color:#21262d;"),
          shiny::tags$h5("Model Details", class = "section-heading"),
          shiny::uiOutput("live_model_info"),
          shiny::hr(style = "border-color:#21262d;"),
          shiny::fluidRow(
            shiny::column(6, shiny::actionButton("step_pick", "Draw Pick",
              icon = shiny::icon("chevron-right"), class = "btn btn-success w-100")),
            shiny::column(6, shiny::actionButton("reset_lottery", "Reset",
              icon = shiny::icon("rotate-left"), class = "btn btn-outline-secondary w-100"))
          ),
          shiny::br(),
          shiny::tags$h5("Current Draw", class = "section-heading"),
          shiny::uiOutput("pick_counter")
        )
      ),

      bslib::card(
        bslib::card_header("Live Odds \u2014 Updated Each Draw"),
        bslib::card_body(
          shiny::uiOutput("draw_status_badge"), shiny::br(),
          DT::DTOutput("odds_table", height = "100%")
        )
      ),

      bslib::card(
        bslib::card_header("Draft Board"),
        bslib::card_body(shiny::uiOutput("draft_board"))
      )
    )
  ),

  # ── TAB 2: ANIMATED SIMULATION ───────────────────────────
  bslib::nav_panel(
    title = "\u25cf Animated Sim", value = "anim",
    bslib::layout_columns(
      col_widths = c(3, 9), fillable = TRUE,

      # Controls
      bslib::card(
        bslib::card_header("Controls"),
        bslib::card_body(

          shiny::selectInput("anim_model", "Lottery Model",
            choices  = stats::setNames(MODEL_DEFINITIONS$model_id, MODEL_DEFINITIONS$label),
            selected = 1),

          shiny::hr(style = "border-color:#21262d;"),

          shiny::numericInput("anim_n_sims", "Total Simulations",
            value = 1000L, min = 50L, max = 50000L, step = 50L),

          shiny::hr(style = "border-color:#21262d;"),

          shiny::tags$p(class = "slider-label", "Batch size (sims per update)"),
          shiny::sliderInput("anim_batch", label = NULL,
            min = 5L, max = 200L, value = 20L, step = 5L, ticks = FALSE),

          shiny::hr(style = "border-color:#21262d;"),

          shiny::tags$p(class = "slider-label", "Update delay (sec) \u2014 left = faster"),
          shiny::sliderInput("anim_delay", label = NULL,
            min = 0.2, max = 2.0, value = 0.5, step = 0.1, ticks = FALSE),

          shiny::hr(style = "border-color:#21262d;"),

          shiny::actionButton("anim_apply", "Apply & Restart",
            icon = shiny::icon("play"), class = "btn btn-primary w-100"),
          shiny::br(), shiny::br(),

          shiny::actionButton("anim_pause", "Pause",
            icon = shiny::icon("pause"), class = "btn btn-outline-secondary w-100"),

          shiny::br(), shiny::br(),
          shiny::uiOutput("anim_status_ui")
        )
      ),

      # Display panel
      bslib::card(
        bslib::card_header("Average Draft Position \u2014 Live"),
        bslib::card_body(

          # Counter row
          shiny::fluidRow(
            shiny::column(4,
              shiny::tags$div(class = "counter-card",
                shiny::uiOutput("anim_counter_done"),
                shiny::tags$div(class = "counter-lbl", "sims complete")
              )
            ),
            shiny::column(4,
              shiny::tags$div(class = "counter-card",
                shiny::uiOutput("anim_counter_target"),
                shiny::tags$div(class = "counter-lbl", "target sims")
              )
            ),
            shiny::column(4,
              shiny::tags$div(class = "counter-card",
                shiny::uiOutput("anim_counter_pct"),
                shiny::tags$div(class = "counter-lbl", "complete")
              )
            )
          ),

          # Progress bar
          shiny::tags$div(class = "anim-progress-wrap",
            shiny::uiOutput("anim_progress_bar")
          ),

          shiny::br(),

          # Two-column: table left, chart right
          bslib::layout_columns(
            col_widths = c(5, 7),
            shiny::uiOutput("anim_table_ui"),
            shiny::plotOutput("anim_chart", height = "380px")
          )
        )
      )
    )
  ),

  # ── TAB 3: BULK SIMULATION ───────────────────────────────
  bslib::nav_panel(
    title = "\u25a0 Simulation", value = "sim",
    bslib::layout_columns(
      col_widths = c(3, 9), fillable = TRUE,

      bslib::card(
        bslib::card_header("Simulation Settings"),
        bslib::card_body(
          shiny::checkboxGroupInput("sim_models", "Models to Run",
            choices  = stats::setNames(MODEL_DEFINITIONS$model_id, MODEL_DEFINITIONS$short_label),
            selected = 1:4),
          shiny::hr(style = "border-color:#21262d;"),
          shiny::numericInput("n_sims", "Simulations per Model",
            value = 1000L, min = 100L, max = 50000L, step = 500L),
          shiny::numericInput("max_pick_display", "Show Top N Picks (heatmap)",
            value = 5L, min = 1L, max = 14L, step = 1L),
          shiny::hr(style = "border-color:#21262d;"),
          shiny::actionButton("run_sim", "Run Simulation",
            icon = shiny::icon("play"), class = "btn btn-primary w-100"),
          shiny::br(),
          shiny::uiOutput("sim_status")
        )
      ),

      bslib::card(
        bslib::card_header("Results"),
        bslib::card_body(
          bslib::navset_tab(
            bslib::nav_panel("Heatmap",
              shiny::plotOutput("plot_heatmap", height = "520px")),
            bslib::nav_panel("Expected Pick",
              shiny::plotOutput("plot_expected", height = "480px")),
            bslib::nav_panel("Data Table",
              shiny::selectInput("table_model_filter", "Filter Model", choices = NULL),
              DT::DTOutput("sim_table"))
          )
        )
      )
    )
  ),

  # ── TAB 4: TEAM PROFILE ──────────────────────────────────
  bslib::nav_panel(
    title = "\u25c6 Team Profile", value = "profile",

    bslib::layout_columns(
      col_widths = c(3, 9), fillable = TRUE,

      # ---- Selector card ----
      bslib::card(
        bslib::card_header("Select Team"),
        bslib::card_body(

          shiny::uiOutput("profile_sim_required"),

          shiny::selectInput(
            "profile_team",
            label   = "Team",
            choices = NULL
          ),

          shiny::hr(style = "border-color:#21262d;"),

          # Stats card — rendered below selector
          shiny::uiOutput("profile_stats_card")
        )
      ),

      # ---- Right panel: histogram + tooltip instruction ----
      bslib::card(
        bslib::card_header("Pick Distribution \u2014 2\u00d72 Models"),
        bslib::card_body(
          shiny::tags$p(
            style = "font-size:0.75rem; color:#8b949e; margin-bottom:8px;",
            shiny::icon("hand-pointer"),
            " Hover over a bar to see exact frequency."
          ),
          ggiraph::girafeOutput("profile_histogram", height = "480px")
        )
      )
    )
  ),

  # ── TAB 5: REFERENCE ─────────────────────────────────────
  bslib::nav_panel(
    title = "\u2139 Reference", value = "ref",
    bslib::layout_columns(
      col_widths = c(6, 6),

      bslib::card(
        bslib::card_header("Odds Comparison Table"),
        bslib::card_body(DT::DTOutput("ref_odds_table"))
      ),

      bslib::card(
        bslib::card_header("Model Definitions"),
        bslib::card_body(
          shiny::tags$table(
            class = "table table-sm",
            style = "font-size:0.85rem;font-family:'IBM Plex Mono',monospace;",
            shiny::tags$thead(shiny::tags$tr(
              shiny::tags$th("Model"), shiny::tags$th("Odds"),
              shiny::tags$th("Lottery Depth"), shiny::tags$th("Post-Lottery")
            )),
            shiny::tags$tbody(
              shiny::tags$tr(shiny::tags$td("Model 1"), shiny::tags$td("Current (flattened)"),
                shiny::tags$td("Top 4 by lottery"), shiny::tags$td("Record order")),
              shiny::tags$tr(shiny::tags$td("Model 2"), shiny::tags$td("Pre-2019"),
                shiny::tags$td("Top 3 by lottery"), shiny::tags$td("Record order")),
              shiny::tags$tr(shiny::tags$td("Model 3"), shiny::tags$td("Current (flattened)"),
                shiny::tags$td("All 14 by lottery"), shiny::tags$td("N/A")),
              shiny::tags$tr(shiny::tags$td("Model 4"), shiny::tags$td("Pre-2019"),
                shiny::tags$td("All 14 by lottery"), shiny::tags$td("N/A"))
            )
          ),
          shiny::hr(style = "border-color:#21262d;"),
          shiny::tags$p(style = "color:#8b949e;font-size:0.78rem;",
            "Current odds introduced 2019: bottom 3 teams each hold 14%.", shiny::br(),
            "Pre-2019: worst team held 25%, descending combinatorially.", shiny::br(),
            "Models 3 & 4 extend the lottery to cover all 14 picks.")
        )
      )
    )
  ),

  # ── TAB 6: TESTING AUTO-UPDATE ───────────────────────────
  bslib::nav_panel(
    title = "Testing-Auto-Update", value = "testing_auto_update",
    bslib::card(
      bslib::card_header("Testing Auto-Update"),
      bslib::card_body(
        shiny::tags$p("Placeholder tab for testing auto-update behaviour.")
      )
    )
  )
)
