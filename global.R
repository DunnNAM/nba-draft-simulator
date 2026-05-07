# ============================================================
# global.R
# NBA Draft Lottery Simulator
# Static data, odds tables, and pure (non-reactive) functions.
# Loaded once at startup; shared across all sessions.
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(purrr)
library(stringr)
library(tibble)
library(forcats)
library(glue)
library(scales)
library(ggiraph)

# Null-coalescing operator (available in R 4.4+ as base, add here for safety)
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

# ============================================================
# CONSTANTS
# ============================================================

N_LOTTERY_TEAMS  <- 14L
ODDS_TOTAL       <- 1000L   # all weight vectors must sum to this

# Model metadata — used to populate UI selectors and labels
MODEL_DEFINITIONS <- tibble::tibble(
  model_id    = 1:4,
  label       = c(
    "Model 1 – Current Odds, Top-4 Lottery",
    "Model 2 – Pre-2019 Odds, Top-3 Lottery",
    "Model 3 – Current Odds, Full Lottery",
    "Model 4 – Pre-2019 Odds, Full Lottery"
  ),
  odds_type   = c("current", "pre2019", "current", "pre2019"),
  n_lottery   = c(4L, 3L, 14L, 14L),
  short_label = c(
    "Current / Top-4",
    "Pre-2019 / Top-3",
    "Current / Full",
    "Pre-2019 / Full"
  )
)

# ============================================================
# TEAM TABLE
# rank 1 = worst record (highest draft priority)
# ============================================================

NBA_TEAMS <- tibble::tibble(
  rank = 1:14,
  team = c(
    "DET", "WAS", "CHI", "CHA", "POR",
    "NOR", "SAC", "TOR", "UTA", "SAS",
    "OKC", "ORL", "GSW", "MEM"
  )
)

# ============================================================
# ODDS VECTORS  (length 14, sum to 1000)
# ============================================================

# Post-2019 flattened odds: bottom 3 teams share equal 14% weight
ODDS_CURRENT <- c(
  140, 140, 140, 125, 105,
   90,  75,  60,  45,  30,
   20,  15,  10,   5
)

# Pre-2019 odds: worst team had highest odds, descending
ODDS_PRE2019 <- c(
  250, 199, 156, 119,  88,
   63,  43,  28,  17,  11,
    8,   6,   5,   7
)

stopifnot(sum(ODDS_CURRENT) == ODDS_TOTAL)
stopifnot(sum(ODDS_PRE2019) == ODDS_TOTAL)

# Named list for easy lookup by odds_type string
ODDS_LIST <- list(
  current = ODDS_CURRENT,
  pre2019 = ODDS_PRE2019
)

# ============================================================
# ODDS TABLE — human-readable reference, updated per draw
# ============================================================

#' Build a live odds table for the current draw state.
#'
#' @param remaining_teams character vector of team abbreviations still in pool
#' @param odds_type       "current" or "pre2019"
#' @return tibble: team, original_rank, original_weight, current_weight, pct
build_odds_table <- function(remaining_teams, odds_type = "current") {

  base_odds <- ODDS_LIST[[odds_type]]

  NBA_TEAMS |>
    dplyr::filter(team %in% remaining_teams) |>
    dplyr::mutate(
      original_weight = base_odds[rank],
      current_weight  = original_weight,   # proportional re-norm done below
      total           = sum(original_weight),
      pct             = round(100 * current_weight / total, 2)
    ) |>
    dplyr::select(rank, team, current_weight, pct) |>
    dplyr::rename(
      `Record Rank`   = rank,
      Team            = team,
      `Combinations`  = current_weight,
      `Win %`         = pct
    )
}

# ============================================================
# SINGLE LOTTERY DRAW  (one pick)
# ============================================================

#' Draw one pick from the weighted pool of remaining teams.
#'
#' @param remaining character vector of team abbreviations still available
#' @param odds_type "current" or "pre2019"
#' @return named list: winner (chr), updated remaining (chr)
draw_one_pick <- function(remaining, odds_type) {

  base_odds <- ODDS_LIST[[odds_type]]

  # Subset weights to teams still in the pool
  team_indices <- NBA_TEAMS$rank[NBA_TEAMS$team %in% remaining]
  weights      <- base_odds[team_indices]
  pool         <- rep(remaining, times = weights)

  winner    <- sample(pool, size = 1)
  remaining <- remaining[remaining != winner]

  list(winner = winner, remaining = remaining)
}

# ============================================================
# FULL SIMULATION  (N runs, returns tidy summary)
# ============================================================

#' Run a single full lottery for one simulation replicate.
#'
#' @param odds_vec  integer vector of length 14 (weights)
#' @param n_lottery number of picks drawn by lottery
#' @return character vector length 14: draft order
run_single_lottery <- function(odds_vec, n_lottery) {

  teams    <- NBA_TEAMS$team
  pool_all <- rep(teams, times = odds_vec)
  remaining <- teams
  draft_order <- character(N_LOTTERY_TEAMS)

  for (pick in seq_len(min(n_lottery, N_LOTTERY_TEAMS))) {
    eligible_pool <- pool_all[pool_all %in% remaining]
    winner        <- sample(eligible_pool, size = 1)
    draft_order[pick] <- winner
    remaining         <- remaining[remaining != winner]
  }

  if (n_lottery < N_LOTTERY_TEAMS) {
    draft_order[(n_lottery + 1):N_LOTTERY_TEAMS] <- remaining
  }

  draft_order
}

#' Simulate n_sims replicates for one model; return tidy summary tibble.
#'
#' @param n_sims      integer number of simulations
#' @param odds_type   "current" or "pre2019"
#' @param n_lottery   integer picks decided by lottery
#' @param model_label character label
#' @return tibble: team, rank, pick_num, n, proportion, model
simulate_model <- function(n_sims, odds_type, n_lottery, model_label) {

  odds_vec <- ODDS_LIST[[odds_type]]

  results <- purrr::map(
    seq_len(n_sims),
    ~ run_single_lottery(odds_vec, n_lottery)
  )

  result_matrix <- do.call(rbind, results)
  colnames(result_matrix) <- paste0("Pick_", seq_len(ncol(result_matrix)))

  result_matrix |>
    as.data.frame() |>
    tibble::as_tibble() |>
    dplyr::mutate(sim = dplyr::row_number()) |>
    tidyr::pivot_longer(cols = -sim, names_to = "pick", values_to = "team") |>
    dplyr::mutate(pick_num = as.integer(stringr::str_extract(pick, "\\d+"))) |>
    dplyr::count(team, pick_num, name = "n") |>
    dplyr::mutate(
      proportion = n / n_sims,
      model      = model_label
    ) |>
    dplyr::left_join(NBA_TEAMS, by = "team") |>
    dplyr::arrange(pick_num, rank)
}

# ============================================================
# BATCH SIMULATION  (incremental accumulator for animation)
# ============================================================

#' Run a batch of N lotteries and return a result matrix.
#'
#' @param n_batch    integer — sims in this batch
#' @param odds_type  "current" or "pre2019"
#' @param n_lottery  integer picks decided by lottery
#' @return integer matrix (n_batch x 14): pick slot per team, indexed by
#'         column = team rank order, value = draft position assigned
run_batch <- function(n_batch, odds_type, n_lottery) {

  odds_vec <- ODDS_LIST[[odds_type]]

  results <- vector("list", n_batch)
  for (i in seq_len(n_batch)) {
    order_vec <- run_single_lottery(odds_vec, n_lottery)
    # Convert character draft-order vector to pick-number-per-team
    # pick_pos[j] = draft position assigned to team j (by rank order)
    pick_pos <- integer(N_LOTTERY_TEAMS)
    for (pos in seq_along(order_vec)) {
      team_rank <- NBA_TEAMS$rank[NBA_TEAMS$team == order_vec[pos]]
      pick_pos[team_rank] <- pos
    }
    results[[i]] <- pick_pos
  }

  do.call(rbind, results)   # n_batch x 14 integer matrix
}

#' Accumulate a new batch into a running sum matrix.
#'
#' @param acc   existing accumulator: list(sum_matrix, n_total) or NULL
#' @param batch integer matrix from run_batch()
#' @return updated accumulator list
accumulate_batch <- function(acc, batch) {
  if (is.null(acc)) {
    list(sum_matrix = colSums(batch), n_total = nrow(batch))
  } else {
    list(
      sum_matrix = acc$sum_matrix + colSums(batch),
      n_total    = acc$n_total + nrow(batch)
    )
  }
}

#' Convert accumulator to a display tibble sorted by avg position (ascending).
#'
#' @param acc  list(sum_matrix, n_total) from accumulate_batch()
#' @return tibble: rank, team, avg_position — sorted best avg pick first
acc_to_table <- function(acc) {
  tibble::tibble(
    rank         = seq_len(N_LOTTERY_TEAMS),
    team         = NBA_TEAMS$team,
    avg_position = round(acc$sum_matrix / acc$n_total, 3)
  ) |>
    dplyr::arrange(avg_position)
}

# ============================================================
# PLOT HELPERS
# ============================================================

#' Heatmap of pick probabilities (top N picks) for one or more models.
plot_heatmap <- function(sim_results, max_pick = 5L) {

  plot_data <- sim_results |>
    dplyr::filter(pick_num <= max_pick) |>
    dplyr::mutate(
      team_label = glue::glue("#{rank} {team}"),
      team_label = forcats::fct_reorder(team_label, rank)
    )

  n_models <- dplyr::n_distinct(plot_data$model)

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = factor(pick_num), y = team_label, fill = proportion)
  ) +
    ggplot2::geom_tile(colour = "#0d1117", linewidth = 0.5) +
    ggplot2::geom_text(
      ggplot2::aes(label = scales::percent(proportion, accuracy = 0.1)),
      size = 2.6, colour = "white", fontface = "bold"
    ) +
    ggplot2::scale_fill_gradientn(
      colours = c("#0d2137", "#1a5276", "#c0392b", "#f39c12"),
      labels  = scales::percent,
      name    = "Probability"
    ) +
    ggplot2::facet_wrap(~ model, ncol = ifelse(n_models <= 2, 1, 2)) +
    ggplot2::labs(
      title    = "Draft Lottery Pick Probabilities",
      subtitle = glue::glue(
        "Top {max_pick} picks shown \u2022 Teams ordered worst\u2192best record"
      ),
      x = "Draft Pick Slot",
      y = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      panel.grid       = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(
        colour = "#f0f0f0", face = "bold", size = 14
      ),
      plot.subtitle    = ggplot2::element_text(colour = "#8a9ab0", size = 10),
      strip.text       = ggplot2::element_text(colour = "#c0d0e0", face = "bold"),
      axis.text        = ggplot2::element_text(colour = "#8a9ab0"),
      axis.title.x     = ggplot2::element_text(colour = "#8a9ab0"),
      legend.background = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      legend.text      = ggplot2::element_text(colour = "#8a9ab0"),
      legend.title     = ggplot2::element_text(colour = "#8a9ab0"),
      legend.position  = "bottom"
    )
}

# ============================================================
# TEAM PROFILE HELPERS
# ============================================================

# NBA team colours — used as bar fill accent per team
TEAM_COLOURS <- c(
  DET = "#C8102E", WAS = "#002B5C", CHI = "#CE1141", CHA = "#1D1160",
  POR = "#E03A3E", NOR = "#0C2340", SAC = "#5A2D81", TOR = "#CE1141",
  UTA = "#002B5C", SAS = "#C4CED4", OKC = "#007AC1", ORL = "#0077C0",
  GSW = "#1D428A", MEM = "#5D76A9"
)

# NBA team full names for display
TEAM_NAMES <- c(
  DET = "Detroit Pistons",    WAS = "Washington Wizards",
  CHI = "Chicago Bulls",      CHA = "Charlotte Hornets",
  POR = "Portland Trail Blazers", NOR = "New Orleans Pelicans",
  SAC = "Sacramento Kings",   TOR = "Toronto Raptors",
  UTA = "Utah Jazz",          SAS = "San Antonio Spurs",
  OKC = "Oklahoma City Thunder", ORL = "Orlando Magic",
  GSW = "Golden State Warriors", MEM = "Memphis Grizzlies"
)

#' Extract per-sim raw pick positions for one team from sim_results.
#' sim_results contains proportion & n columns; we reconstruct counts.
#'
#' @param sim_results  tidy tibble from simulate_model() / run_all_models()
#' @param team_abbr    3-letter team abbreviation e.g. "DET"
#' @return tibble: model, pick_num, n, proportion
team_pick_distribution <- function(sim_results, team_abbr) {
  sim_results |>
    dplyr::filter(team == team_abbr) |>
    dplyr::select(model, pick_num, n, proportion) |>
    dplyr::arrange(model, pick_num)
}

#' Compute summary stats for the team stats card.
#'
#' @param sim_results  full tidy sim tibble
#' @param team_abbr    team abbreviation
#' @param n_sims       number of sims run (needed to reconstruct counts)
#' @return named list of stats, one entry per model (plus pooled)
team_summary_stats <- function(sim_results, team_abbr) {

  team_rank <- NBA_TEAMS$rank[NBA_TEAMS$team == team_abbr]

  sim_results |>
    dplyr::filter(team == team_abbr) |>
    dplyr::group_by(model) |>
    dplyr::summarise(
      n_sims      = sum(n),   # total sims for this model (all pick slots sum)
      # Actually n sums to n_sims because each sim gives exactly one pick per team
      pick1_n     = sum(dplyr::if_else(pick_num == 1L,  n, 0L)),
      top5_n      = sum(dplyr::if_else(pick_num <= 5L,  n, 0L)),
      # moved up = landed at a lower-numbered pick than their record rank
      # (pick_num < team_rank  means they jumped up the board)
      up5_n       = sum(dplyr::if_else(pick_num <= team_rank - 5L, n, 0L)),
      # moved down = landed at a higher-numbered pick than their record rank
      down5_n     = sum(dplyr::if_else(pick_num >= team_rank + 5L, n, 0L)),
      avg_pick    = sum(pick_num * proportion),
      .groups     = "drop"
    ) |>
    dplyr::mutate(
      team_rank   = team_rank,
      pick1_pct   = round(100 * pick1_n  / n_sims, 1),
      top5_pct    = round(100 * top5_n   / n_sims, 1),
      up5_pct     = round(100 * up5_n    / n_sims, 1),
      down5_pct   = round(100 * down5_n  / n_sims, 1),
      avg_pick    = round(avg_pick, 2)
    )
}

#' Build the 2x2 faceted histogram with loess overlay for one team.
#'
#' @param sim_results  full tidy sim tibble
#' @param team_abbr    team abbreviation
#' @return ggplot object (intended for plotOutput, NOT ggiraph — hover handled in JS)
plot_team_histogram <- function(sim_results, team_abbr) {

  accent <- TEAM_COLOURS[[team_abbr]]
  tname  <- TEAM_NAMES[[team_abbr]]
  trank  <- NBA_TEAMS$rank[NBA_TEAMS$team == team_abbr]

  dist <- team_pick_distribution(sim_results, team_abbr)

  # Ensure all 14 pick slots exist per model (fill 0 for missing)
  all_picks <- tidyr::expand_grid(
    model    = unique(dist$model),
    pick_num = 1L:14L
  )
  dist <- all_picks |>
    dplyr::left_join(dist, by = c("model", "pick_num")) |>
    dplyr::mutate(
      proportion = tidyr::replace_na(proportion, 0),
      n          = tidyr::replace_na(n, 0L)
    )

  # Shorten model label for facet strips
  dist <- dist |>
    dplyr::mutate(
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

  ggplot2::ggplot(dist,
    ggplot2::aes(x = pick_num, y = proportion)) +

    # Bars
    ggplot2::geom_col(
      fill  = accent,
      alpha = 0.72,
      width = 0.85,
      colour = NA
    ) +

    # Record-rank reference line
    ggplot2::geom_vline(
      xintercept = trank,
      colour     = "#f0b429",
      linewidth  = 0.6,
      linetype   = "dashed",
      alpha      = 0.8
    ) +

    # Loess smoothed curve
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
      labels = c("1", "3", "5", "7", "9", "11", "13"),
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
        "Record rank: #{trank} \u2022 Dashed line = record position \u2022 White curve = loess"
      )
    ) +

    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.background   = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      panel.background  = ggplot2::element_rect(fill = "#161b22", colour = NA),
      panel.border      = ggplot2::element_rect(fill = NA, colour = "#21262d", linewidth = 0.5),
      panel.grid.major  = ggplot2::element_line(colour = "#1e2d3d", linewidth = 0.35),
      panel.grid.minor  = ggplot2::element_blank(),
      strip.background  = ggplot2::element_rect(fill = "#1c2128", colour = NA),
      strip.text        = ggplot2::element_text(
        colour = "#c9d1d9", face = "bold", size = 9, family = "mono"
      ),
      plot.title        = ggplot2::element_text(colour = "#f0f0f0", face = "bold", size = 14),
      plot.subtitle     = ggplot2::element_text(colour = "#8b949e", size = 9),
      axis.text         = ggplot2::element_text(colour = "#8b949e", size = 8),
      axis.title        = ggplot2::element_text(colour = "#8b949e", size = 9),
      plot.margin       = ggplot2::margin(12, 16, 12, 16)
    )
}

#' Build tooltip data for the interactive bar layer (used by ggiraph or plotly).
#' Returns the dist tibble annotated with tooltip strings.
team_histogram_tooltip_data <- function(sim_results, team_abbr) {
  team_pick_distribution(sim_results, team_abbr) |>
    dplyr::mutate(
      tooltip = glue::glue(
        "Pick #{pick_num}\n{scales::percent(proportion, accuracy = 0.1)} of sims\n({scales::comma(n)} times)"
      )
    )
}

#' Expected draft position line chart across models.
plot_expected_pick <- function(sim_results) {

  exp_data <- sim_results |>
    dplyr::group_by(model, team, rank) |>
    dplyr::summarise(
      expected_pick = sum(pick_num * proportion),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      team_label = glue::glue("#{rank} {team}"),
      team_label = forcats::fct_reorder(team_label, rank)
    )

  ggplot2::ggplot(
    exp_data,
    ggplot2::aes(x = team_label, y = expected_pick, colour = model, group = model)
  ) +
    ggplot2::geom_line(linewidth = 1, alpha = 0.85) +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_y_reverse(
      name   = "Expected Draft Position",
      breaks = 1:14
    ) +
    ggplot2::scale_colour_manual(
      values = c("#3498db", "#e74c3c", "#2ecc71", "#f39c12"),
      name   = NULL
    ) +
    ggplot2::labs(
      title    = "Expected Draft Pick Position by Team & Model",
      subtitle = "Lower = better draft position \u2022 Teams left\u2192right: worst\u2192best record",
      x        = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      panel.grid.major = ggplot2::element_line(colour = "#1e2d3d", linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(
        colour = "#f0f0f0", face = "bold", size = 14
      ),
      plot.subtitle    = ggplot2::element_text(colour = "#8a9ab0", size = 10),
      axis.text.x      = ggplot2::element_text(
        colour = "#8a9ab0", angle = 45, hjust = 1, size = 8
      ),
      axis.text.y      = ggplot2::element_text(colour = "#8a9ab0"),
      axis.title.y     = ggplot2::element_text(colour = "#8a9ab0"),
      legend.background = ggplot2::element_rect(fill = "#0d1117", colour = NA),
      legend.text      = ggplot2::element_text(colour = "#8a9ab0", size = 8),
      legend.position  = "bottom"
    )
}
