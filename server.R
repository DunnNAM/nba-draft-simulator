# ============================================================
# server.R
# NBA Draft Lottery Simulator — Reactive Logic
#
# Section 1  – Live lottery state machine (step-by-step draw)
# Section 2  – Animated simulation engine (batch accumulator)
# Section 3  – Bulk simulation (static heatmap / expected pick)
# Section 4  – Reference tab
# ============================================================

server <- function(input, output, session) {

  # ==========================================================
  # SECTION 1: LIVE LOTTERY STATE MACHINE
  # ==========================================================

  live <- shiny::reactiveValues(
    remaining    = NBA_TEAMS$team,
    draft_order  = list(),
    current_pick = 1L,
    n_lottery    = 4L,
    odds_type    = "current",
    done         = FALSE
  )

  reset_live_state <- function() {
    def <- MODEL_DEFINITIONS[MODEL_DEFINITIONS$model_id == as.integer(input$live_model), ]
    live$remaining    <- NBA_TEAMS$team
    live$draft_order  <- list()
    live$current_pick <- 1L
    live$n_lottery    <- def$n_lottery
    live$odds_type    <- def$odds_type
    live$done         <- FALSE
  }

  shiny::observeEvent(input$live_model,    { reset_live_state() })
  shiny::observeEvent(input$reset_lottery, { reset_live_state() })

  shiny::observeEvent(input$step_pick, {
    shiny::req(!live$done)
    pick_num  <- live$current_pick
    remaining <- live$remaining

    if (pick_num <= live$n_lottery) {
      result        <- draw_one_pick(remaining, live$odds_type)
      winner        <- result$winner
      method        <- "lottery"
      live$remaining <- result$remaining
    } else {
      winner        <- remaining[1]
      method        <- "record"
      live$remaining <- remaining[-1]
    }

    live$draft_order  <- c(live$draft_order,
                           list(list(pick = pick_num, team = winner, method = method)))
    live$current_pick <- pick_num + 1L
    if (pick_num == N_LOTTERY_TEAMS) live$done <- TRUE
  })

  output$live_model_info <- shiny::renderUI({
    def <- MODEL_DEFINITIONS[MODEL_DEFINITIONS$model_id == as.integer(input$live_model), ]
    odds_label    <- if (def$odds_type == "current") "Current (flattened, 2019+)" else "Pre-2019 (descending)"
    lottery_label <- if (def$n_lottery == 14L) "All 14 picks" else glue::glue("Top {def$n_lottery} picks")
    shiny::tagList(
      shiny::tags$p(style = "font-size:0.8rem;color:#8b949e;margin:0;",
        shiny::tags$span(style = "color:#c9d1d9;", "Odds: "), odds_label),
      shiny::tags$p(style = "font-size:0.8rem;color:#8b949e;margin:0;",
        shiny::tags$span(style = "color:#c9d1d9;", "Lottery depth: "), lottery_label)
    )
  })

  output$pick_counter <- shiny::renderUI({
    if (live$done) {
      shiny::tags$span(class = "status-badge status-done", "ALL PICKS ASSIGNED")
    } else {
      pick       <- live$current_pick
      is_lottery <- pick <= live$n_lottery
      cls  <- if (is_lottery) "status-badge status-lottery" else "status-badge status-record"
      text <- if (is_lottery) glue::glue("PICK {pick} \u2014 LOTTERY") else glue::glue("PICK {pick} \u2014 BY RECORD")
      shiny::tags$span(class = cls, text)
    }
  })

  output$draw_status_badge <- shiny::renderUI({
    if (live$done) {
      shiny::tags$div(style = "margin-bottom:8px;",
        shiny::tags$span(class = "status-badge status-done", "\u2713 Draft Complete"))
    } else {
      pick        <- live$current_pick
      n_remaining <- length(live$remaining)
      is_lottery  <- pick <= live$n_lottery
      shiny::tags$div(style = "margin-bottom:8px;",
        if (is_lottery) {
          shiny::tags$span(class = "status-badge status-lottery",
            glue::glue("{n_remaining} teams in pool \u2022 Drawing pick {pick}"))
        } else {
          shiny::tags$span(class = "status-badge status-record",
            glue::glue("{n_remaining} teams remaining \u2022 Assigning by record"))
        }
      )
    }
  })

  output$odds_table <- DT::renderDT({
    remaining <- live$remaining
    odds_type <- live$odds_type
    pick_num  <- live$current_pick
    n_lottery <- live$n_lottery

    if (length(remaining) == 0 || live$done) {
      return(DT::datatable(data.frame(Message = "All picks assigned."),
                           options = list(dom = "t"), rownames = FALSE))
    }

    if (pick_num > n_lottery) {
      tbl <- NBA_TEAMS |>
        dplyr::filter(team %in% remaining) |>
        dplyr::mutate(Method = "By Record", Combinations = "—", `Win %` = "—") |>
        dplyr::select(`Record Rank` = rank, Team = team, Combinations, `Win %`, Method)
    } else {
      tbl <- build_odds_table(remaining, odds_type)
    }

    DT::datatable(tbl,
      options  = list(dom = "t", pageLength = 14, ordering = FALSE,
                      scrollY = "360px", scrollCollapse = TRUE),
      rownames = FALSE, class = "compact hover"
    ) |>
      DT::formatStyle("Win %",
        color      = DT::styleInterval(10, c("#c9d1d9", "#f0b429")),
        fontWeight = "bold")
  })

  output$draft_board <- shiny::renderUI({
    picks <- live$draft_order
    if (length(picks) == 0) {
      return(shiny::tags$p(style = "color:#8b949e;font-size:0.85rem;margin-top:8px;",
        "Press \u201cDraw Pick\u201d to begin."))
    }
    chips <- purrr::map(picks, function(p) {
      rank_val <- NBA_TEAMS$rank[NBA_TEAMS$team == p$team]
      shiny::tags$div(
        class = glue::glue("pick-chip {p$method}"),
        shiny::tags$span(style = "color:#8b949e;margin-right:6px;font-size:0.72rem;",
          glue::glue("#{p$pick}")),
        shiny::tags$strong(p$team),
        shiny::tags$span(style = "color:#8b949e;margin-left:6px;font-size:0.72rem;",
          glue::glue("(Rank {rank_val})"))
      )
    })
    shiny::tagList(
      shiny::tags$p(style = "font-size:0.72rem;letter-spacing:0.08em;text-transform:uppercase;color:#8b949e;",
        shiny::tags$span(style = "color:#58a6ff;", "\u25a0 "), "Lottery  ",
        shiny::tags$span(style = "color:#484f58;", "\u25a0 "), "Record"),
      shiny::tags$div(style = "margin-top:6px;", chips)
    )
  })

  # ==========================================================
  # SECTION 2: ANIMATED SIMULATION ENGINE
  # ==========================================================
  #
  # State:
  #   anim$acc         – accumulator list (sum_matrix + n_total) or NULL
  #   anim$running     – TRUE while animation is active
  #   anim$paused      – TRUE while paused (timer still ticks but we skip)
  #   anim$target      – total sims requested for this run
  #   anim$odds_type   – locked at Apply time
  #   anim$n_lottery   – locked at Apply time
  # ==========================================================

  anim <- shiny::reactiveValues(
    acc       = NULL,
    running   = FALSE,
    paused    = FALSE,
    target    = 1000L,
    odds_type = "current",
    n_lottery = 4L
  )

  # ---- Apply & Restart ----
  shiny::observeEvent(input$anim_apply, {
    def <- MODEL_DEFINITIONS[MODEL_DEFINITIONS$model_id == as.integer(input$anim_model), ]
    anim$acc       <- NULL
    anim$running   <- TRUE
    anim$paused    <- FALSE
    anim$target    <- as.integer(input$anim_n_sims)
    anim$odds_type <- def$odds_type
    anim$n_lottery <- def$n_lottery
  })

  # ---- Pause / Resume toggle ----
  shiny::observeEvent(input$anim_pause, {
    shiny::req(anim$running)
    anim$paused <- !anim$paused
    label <- if (anim$paused) "Resume" else "Pause"
    icon_ <- if (anim$paused) shiny::icon("play") else shiny::icon("pause")
    shiny::updateActionButton(session, "anim_pause", label = label, icon = icon_)
  })

  # ---- Reactive timer — fires at the user-specified delay ----
  # We create a dynamic timer whose interval tracks the slider in real time.
  # invalidateLater inside an observer is the idiomatic approach.
  shiny::observe({
    shiny::req(anim$running, !anim$paused)

    # Schedule next tick at the current delay setting (ms)
    delay_ms <- round(input$anim_delay * 1000)
    shiny::invalidateLater(delay_ms, session)

    # Run a batch of simulations
    batch_size <- as.integer(input$anim_batch)
    n_done     <- if (is.null(anim$acc)) 0L else anim$acc$n_total
    remaining  <- anim$target - n_done

    if (remaining <= 0L) {
      anim$running <- FALSE
      return()
    }

    this_batch <- min(batch_size, remaining)
    batch      <- run_batch(this_batch, anim$odds_type, anim$n_lottery)
    anim$acc   <- accumulate_batch(anim$acc, batch)
  })

  # ---- Status badge ----
  output$anim_status_ui <- shiny::renderUI({
    if (!anim$running && is.null(anim$acc)) {
      shiny::tags$p(style = "color:#8b949e;font-size:0.8rem;",
        "Press \u201cApply & Restart\u201d to begin.")
    } else if (anim$running && anim$paused) {
      shiny::tags$span(class = "status-badge status-record", "PAUSED")
    } else if (anim$running) {
      shiny::tags$span(class = "status-badge status-lottery", "RUNNING")
    } else {
      shiny::tags$span(class = "status-badge status-done", "\u2713 COMPLETE")
    }
  })

  # ---- Counter: sims done ----
  output$anim_counter_done <- shiny::renderUI({
    n <- if (is.null(anim$acc)) 0L else anim$acc$n_total
    shiny::tags$div(class = "counter-val", style = "color:#58a6ff;",
      scales::comma(n))
  })

  # ---- Counter: target ----
  output$anim_counter_target <- shiny::renderUI({
    shiny::tags$div(class = "counter-val", style = "color:#3fb950;",
      scales::comma(anim$target))
  })

  # ---- Counter: pct complete ----
  output$anim_counter_pct <- shiny::renderUI({
    n      <- if (is.null(anim$acc)) 0L else anim$acc$n_total
    pct    <- if (anim$target > 0) round(100 * n / anim$target) else 0L
    pct    <- min(pct, 100L)
    shiny::tags$div(class = "counter-val", style = "color:#f0b429;",
      glue::glue("{pct}%"))
  })

  # ---- Progress bar fill ----
  output$anim_progress_bar <- shiny::renderUI({
    n   <- if (is.null(anim$acc)) 0L else anim$acc$n_total
    pct <- if (anim$target > 0) min(100, round(100 * n / anim$target)) else 0L
    shiny::tags$div(class = "anim-progress-fill", style = glue::glue("width:{pct}%;"))
  })

  # ---- Average position table ----
  # Sorted ascending by avg_position (best pick first).
  output$anim_table_ui <- shiny::renderUI({
    shiny::req(!is.null(anim$acc))

    tbl <- acc_to_table(anim$acc)   # already sorted by avg_position asc

    # Build HTML table rows
    rows <- purrr::map(seq_len(nrow(tbl)), function(i) {
      row       <- tbl[i, ]
      bar_pct   <- round(100 * (row$avg_position - 1) / (N_LOTTERY_TEAMS - 1))
      shiny::tags$tr(
        shiny::tags$td(class = "td-rank", i),                  # sort rank (1 = best avg)
        shiny::tags$td(class = "td-team", row$team),
        shiny::tags$td(class = "td-pos",  sprintf("%.2f", row$avg_position)),
        shiny::tags$td(class = "td-rank", row$rank),           # record rank
        shiny::tags$td(
          shiny::tags$div(class = "pos-bar-bg",
            shiny::tags$div(class = "pos-bar-fill",
              style = glue::glue("width:{bar_pct}%;")))
        )
      )
    })

    shiny::tags$table(
      class = "avg-tbl",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("#"),
          shiny::tags$th("Team"),
          shiny::tags$th("Avg Pick"),
          shiny::tags$th("Rec.Rank"),
          shiny::tags$th("Bar")
        )
      ),
      shiny::tags$tbody(rows)
    )
  })

  # ---- Animated bar chart ----
  output$anim_chart <- shiny::renderPlot({
    shiny::req(!is.null(anim$acc))

    tbl <- acc_to_table(anim$acc) |>
      dplyr::mutate(
        team_label = glue::glue("#{rank} {team}"),
        team_label = forcats::fct_reorder(team_label, avg_position)
      )

    ggplot2::ggplot(tbl,
      ggplot2::aes(x = avg_position, y = team_label, fill = avg_position)) +
      ggplot2::geom_col(width = 0.7) +
      ggplot2::geom_text(
        ggplot2::aes(label = sprintf("%.2f", avg_position)),
        hjust = -0.15, size = 3, colour = "#c9d1d9",
        fontface = "bold", family = "mono"
      ) +
      ggplot2::scale_fill_gradientn(
        colours = c("#1f6feb", "#58a6ff", "#f0b429", "#f85149"),
        limits  = c(1, N_LOTTERY_TEAMS), guide = "none"
      ) +
      ggplot2::scale_x_continuous(
        limits = c(0, N_LOTTERY_TEAMS + 1.5),
        breaks = c(1, 4, 7, 10, 13),
        name   = "Average Draft Pick (lower = better)"
      ) +
      ggplot2::labs(
        title = glue::glue(
          "Avg Pick Position \u2014 {scales::comma(anim$acc$n_total)} sims"
        ),
        y = NULL
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        plot.background  = ggplot2::element_rect(fill = "#0d1117", colour = NA),
        panel.background = ggplot2::element_rect(fill = "#0d1117", colour = NA),
        panel.grid.major.y = ggplot2::element_blank(),
        panel.grid.major.x = ggplot2::element_line(colour = "#1e2d3d", linewidth = 0.4),
        panel.grid.minor   = ggplot2::element_blank(),
        plot.title   = ggplot2::element_text(colour = "#f0f0f0", face = "bold", size = 12),
        axis.text    = ggplot2::element_text(colour = "#8b949e"),
        axis.title.x = ggplot2::element_text(colour = "#8b949e", size = 9)
      )
  }, bg = "#0d1117")

  # ==========================================================
  # SECTION 3: BULK SIMULATION
  # ==========================================================

  sim_results <- shiny::reactiveVal(NULL)
  sim_running <- shiny::reactiveVal(FALSE)

  shiny::observeEvent(input$run_sim, {
    shiny::req(length(input$sim_models) > 0)
    sim_running(TRUE)

    selected_ids <- as.integer(input$sim_models)
    n_sims       <- max(100L, min(50000L, as.integer(input$n_sims)))
    defs         <- MODEL_DEFINITIONS |> dplyr::filter(model_id %in% selected_ids)

    results <- purrr::map_dfr(seq_len(nrow(defs)), function(i) {
      row <- defs[i, ]
      simulate_model(n_sims      = n_sims,
                     odds_type   = row$odds_type,
                     n_lottery   = row$n_lottery,
                     model_label = row$label)
    })

    sim_results(results)
    sim_running(FALSE)

    shiny::updateSelectInput(session, "table_model_filter",
      choices  = unique(results$model),
      selected = unique(results$model)[1])
  })

  output$sim_status <- shiny::renderUI({
    if (sim_running()) {
      shiny::tagList(shiny::br(),
        shiny::tags$div(class = "progress",
          shiny::tags$div(
            class = "progress-bar progress-bar-striped progress-bar-animated",
            style = "width:100%", "Running...")))
    } else if (!is.null(sim_results())) {
      shiny::tags$p(style = "color:#3fb950;font-size:0.82rem;margin-top:8px;",
        shiny::icon("circle-check"),
        glue::glue(" {scales::comma(input$n_sims)} sims complete"))
    }
  })

  output$plot_heatmap <- shiny::renderPlot({
    shiny::req(sim_results())
    plot_heatmap(sim_results(), max_pick = as.integer(input$max_pick_display))
  }, bg = "#0d1117")

  output$plot_expected <- shiny::renderPlot({
    shiny::req(sim_results())
    plot_expected_pick(sim_results())
  }, bg = "#0d1117")

  output$sim_table <- DT::renderDT({
    shiny::req(sim_results(), input$table_model_filter)

    tbl <- sim_results() |>
      dplyr::filter(model == input$table_model_filter) |>
      dplyr::select(`Record Rank` = rank, Team = team,
                    `Pick Slot` = pick_num, Simulations = n, Probability = proportion) |>
      dplyr::mutate(Probability = round(Probability, 4)) |>
      tidyr::pivot_wider(
        names_from   = `Pick Slot`,
        values_from  = c(Simulations, Probability),
        names_glue   = "Pick {`Pick Slot`} {.value}",
        values_fill  = 0
      ) |>
      dplyr::arrange(`Record Rank`)

    DT::datatable(tbl,
      options  = list(dom = "Bfrtip", scrollX = TRUE, pageLength = 14),
      rownames = FALSE, class = "compact hover")
  })

  # ==========================================================
  # SECTION 4: TEAM PROFILE
  # ==========================================================

  # Populate team selector once bulk sim results are available
  shiny::observe({
    res <- sim_results()
    if (is.null(res)) {
      shiny::updateSelectInput(session, "profile_team", choices = NULL)
    } else {
      team_choices <- NBA_TEAMS |>
        dplyr::arrange(rank) |>
        dplyr::mutate(
          label = glue::glue("#{rank} {team} \u2014 {TEAM_NAMES[team]}")
        )
      shiny::updateSelectInput(session, "profile_team",
        choices  = stats::setNames(team_choices$team, team_choices$label),
        selected = team_choices$team[1]
      )
    }
  })

  # Warning when no sim has been run yet
  output$profile_sim_required <- shiny::renderUI({
    if (is.null(sim_results())) {
      shiny::tags$div(
        style = "background:#1a1400;border:1px solid #f0b429;border-radius:6px;
                 padding:10px 12px;margin-bottom:12px;",
        shiny::tags$p(
          style = "color:#f0b429;font-size:0.78rem;margin:0;",
          shiny::icon("triangle-exclamation"), " ",
          "Run a simulation on the \u2018Simulation\u2019 tab first."
        )
      )
    }
  })

  # Reactive: selected team's stats across all models
  profile_stats <- shiny::reactive({
    shiny::req(sim_results(), input$profile_team)
    team_summary_stats(sim_results(), input$profile_team)
  })

  # Stats card — model tabs rendered with Shiny, stats update on model selection
  output$profile_stats_card <- shiny::renderUI({
    shiny::req(profile_stats(), input$profile_team)

    team  <- input$profile_team
    stats <- profile_stats()
    clr   <- TEAM_COLOURS[[team]]
    tname <- TEAM_NAMES[[team]]
    trank <- NBA_TEAMS$rank[NBA_TEAMS$team == team]

    shiny::tags$div(
      class = "stats-card",

      # Header: logo + name
      shiny::tags$div(
        class = "stats-team-header",
        shiny::tags$div(
          class = "team-logo-placeholder",
          style = glue::glue(
            "background:{clr}22;border:2px solid {clr};color:{clr};"
          ),
          team
        ),
        shiny::tags$div(
          shiny::tags$div(class = "stats-team-name", tname),
          shiny::tags$div(class = "stats-team-rank",
            glue::glue("Record Rank #{trank} \u2022 Worst = #1"))
        )
      ),

      # Model selector — single radioButtons, no duplicate
      shiny::tags$div(
        style = "margin-bottom:10px;",
        shiny::radioButtons(
          "profile_model_tab",
          label    = NULL,
          choices  = stats::setNames(stats$model, paste0("M", seq_len(nrow(stats)))),
          selected = stats$model[1],
          inline   = TRUE
        )
      ),

      # Stats numbers re-render reactively via profile_stats_numbers
      shiny::uiOutput("profile_stats_numbers")
    )
  })

  # Stat numbers — re-renders when model tab or team changes
  output$profile_stats_numbers <- shiny::renderUI({
    shiny::req(profile_stats(), input$profile_model_tab)

    stats <- profile_stats()
    row   <- stats[stats$model == input$profile_model_tab, ]
    if (nrow(row) == 0) row <- stats[1, ]

    # Helper to build one stat cell
    stat_cell <- function(label, value, sub = NULL,
                          colour = "#c9d1d9") {
      shiny::tags$div(
        class = "stat-cell",
        shiny::tags$div(class = "stat-cell-label", label),
        shiny::tags$div(class = "stat-cell-value",
          style = glue::glue("color:{colour};"), value),
        if (!is.null(sub))
          shiny::tags$div(class = "stat-cell-sub", sub)
      )
    }

    shiny::tags$div(
      class = "stats-grid",

      stat_cell("Avg Pick",
        sprintf("%.2f", row$avg_pick),
        sub    = "lower = better",
        colour = "#58a6ff"),

      stat_cell("Pick #1",
        glue::glue("{row$pick1_pct}%"),
        sub    = glue::glue("{scales::comma(row$pick1_n)} sims"),
        colour = "#3fb950"),

      stat_cell("Top 5",
        glue::glue("{row$top5_pct}%"),
        sub    = glue::glue("{scales::comma(row$top5_n)} sims"),
        colour = "#58a6ff"),

      stat_cell("Moved Up 5+",
        glue::glue("{row$up5_pct}%"),
        sub    = glue::glue("{scales::comma(row$up5_n)} sims \u2022 vs record rank"),
        colour = "#3fb950"),

      stat_cell("Moved Down 5+",
        glue::glue("{row$down5_pct}%"),
        sub    = glue::glue("{scales::comma(row$down5_n)} sims \u2022 vs record rank"),
        colour = "#f85149"),

      stat_cell("Sims Run",
        scales::comma(row$n_sims),
        colour = "#8b949e")
    )
  })

  # ggiraph interactive histogram
  output$profile_histogram <- ggiraph::renderGirafe({
    shiny::req(sim_results(), input$profile_team)

    team   <- input$profile_team
    accent <- TEAM_COLOURS[[team]]
    tname  <- TEAM_NAMES[[team]]
    trank  <- NBA_TEAMS$rank[NBA_TEAMS$team == team]

    dist <- team_pick_distribution(sim_results(), team)

    # Fill all pick slots per model
    all_picks <- tidyr::expand_grid(
      model    = unique(dist$model),
      pick_num = 1L:14L
    )
    dist <- all_picks |>
      dplyr::left_join(dist, by = c("model", "pick_num")) |>
      dplyr::mutate(
        proportion = tidyr::replace_na(proportion, 0),
        n          = tidyr::replace_na(n, 0L),
        tooltip    = glue::glue(
          "<b>Pick #{pick_num}</b><br>{scales::percent(proportion, accuracy=0.1)} of sims<br>{scales::comma(n)} times"
        ),
        model_short = dplyr::case_when(
          stringr::str_detect(model, "Model 1") ~ "M1: Current / Top-4",
          stringr::str_detect(model, "Model 2") ~ "M2: Pre-2019 / Top-3",
          stringr::str_detect(model, "Model 3") ~ "M3: Current / Full",
          stringr::str_detect(model, "Model 4") ~ "M4: Pre-2019 / Full",
          TRUE ~ model
        ),
        model_short = factor(model_short, levels = c(
          "M1: Current / Top-4", "M2: Pre-2019 / Top-3",
          "M3: Current / Full",  "M4: Pre-2019 / Full"
        ))
      )

    p <- ggplot2::ggplot(dist,
        ggplot2::aes(x = pick_num, y = proportion)) +

      # Interactive bars via ggiraph
      ggiraph::geom_col_interactive(
        ggplot2::aes(
          tooltip  = tooltip,
          data_id  = paste(model_short, pick_num)
        ),
        fill   = accent,
        alpha  = 0.72,
        width  = 0.85,
        colour = NA
      ) +

      # Record rank reference line
      ggplot2::geom_vline(
        xintercept = trank,
        colour     = "#f0b429",
        linewidth  = 0.6,
        linetype   = "dashed",
        alpha      = 0.85
      ) +

      # Loess smoothed line
      ggplot2::geom_smooth(
        ggplot2::aes(x = pick_num, y = proportion),
        method    = "loess",
        formula   = y ~ x,
        span      = 0.45,
        se        = FALSE,
        colour    = "#ffffff",
        linewidth = 1.1,
        alpha     = 0.9
      ) +

      ggplot2::scale_x_continuous(
        breaks = c(1, 3, 5, 7, 9, 11, 13),
        name   = "Draft Pick"
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::percent_format(accuracy = 0.1),
        name   = "Frequency"
      ) +

      ggplot2::facet_wrap(~ model_short, ncol = 2) +

      ggplot2::labs(
        title    = glue::glue("{tname} \u2014 Pick Distribution"),
        subtitle = glue::glue(
          "Record rank #{trank} \u2022 Dashed = record position \u2022 White = loess"
        )
      ) +

      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background  = ggplot2::element_rect(fill = "#0d1117", colour = NA),
        panel.background = ggplot2::element_rect(fill = "#161b22", colour = NA),
        panel.border     = ggplot2::element_rect(fill = NA, colour = "#21262d", linewidth = 0.4),
        panel.grid.major = ggplot2::element_line(colour = "#1e2d3d", linewidth = 0.35),
        panel.grid.minor = ggplot2::element_blank(),
        strip.background = ggplot2::element_rect(fill = "#1c2128", colour = NA),
        strip.text       = ggplot2::element_text(
          colour = "#c9d1d9", face = "bold", size = 9
        ),
        plot.title    = ggplot2::element_text(colour = "#f0f0f0", face = "bold", size = 13),
        plot.subtitle = ggplot2::element_text(colour = "#8b949e", size = 9),
        axis.text     = ggplot2::element_text(colour = "#8b949e", size = 8),
        axis.title    = ggplot2::element_text(colour = "#8b949e", size = 9),
        plot.margin   = ggplot2::margin(12, 16, 12, 16)
      )

    ggiraph::girafe(
      ggobj  = p,
      width_svg  = 8,
      height_svg = 5,
      options = list(
        ggiraph::opts_hover(
          css = glue::glue("fill:{accent};opacity:1;stroke:#ffffff;stroke-width:1.5px;")
        ),
        ggiraph::opts_tooltip(
          css = "background:#1c2128;color:#c9d1d9;border:1px solid #30363d;
                 border-radius:6px;padding:8px 12px;font-family:'IBM Plex Mono',monospace;
                 font-size:0.78rem;line-height:1.5;",
          use_fill = FALSE
        ),
        ggiraph::opts_toolbar(saveaspng = FALSE),
        ggiraph::opts_sizing(rescale = TRUE)
      )
    )
  })

  # ==========================================================
  # SECTION 5: REFERENCE TAB
  # ==========================================================

  output$ref_odds_table <- DT::renderDT({
    tbl <- NBA_TEAMS |>
      dplyr::mutate(
        `Current Combinations` = ODDS_CURRENT,
        `Current %`            = round(100 * ODDS_CURRENT / ODDS_TOTAL, 1),
        `Pre-2019 Combinations` = ODDS_PRE2019,
        `Pre-2019 %`           = round(100 * ODDS_PRE2019 / ODDS_TOTAL, 1)
      ) |>
      dplyr::select(`Record Rank` = rank, Team = team,
                    `Current Combinations`, `Current %`,
                    `Pre-2019 Combinations`, `Pre-2019 %`)

    DT::datatable(tbl,
      options  = list(dom = "t", pageLength = 14, ordering = FALSE),
      rownames = FALSE, class = "compact hover"
    ) |>
      DT::formatStyle("Current %",
        color = DT::styleInterval(14, c("#c9d1d9", "#f0b429")), fontWeight = "bold") |>
      DT::formatStyle("Pre-2019 %",
        color = DT::styleInterval(14, c("#c9d1d9", "#f0b429")), fontWeight = "bold")
  })

}
