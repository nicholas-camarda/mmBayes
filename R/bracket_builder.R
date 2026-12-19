#' Data for the interactive bracket builder (#14, #18)
#'
#' The dashboard lets the user override any pick and refills the rest of the
#' bracket with the best remaining picks. Because each team's probability of
#' winning each round does not depend on the user's picks, the browser can
#' recompute expected scores exactly from the round-by-round probabilities and
#' the bracket structure shipped here.

#' Every pairing that can meet, with posterior summaries
#'
#' @param tree An annotated tree from [annotate_win_probabilities()].
#' @param teams_by_name Named list of one-row team tibbles.
#' @param model_results A fitted matchup-model bundle.
#' @param draws Number of posterior draws.
#'
#' @return A tibble with `a`, `b`, `round`, `p` (mean P(a beats b)), `lo` and
#'   `hi` (5th and 95th percentiles over draws) and `gap` (Barthag logit
#'   difference, a minus b).
#' @keywords internal
collect_possible_pairings <- function(tree, teams_by_name, model_results, draws) {
    pairs <- list()
    walk <- function(node) {
        if (identical(node$type, "slot")) {
            if (length(node$teams) == 2L) {
                pairs[[length(pairs) + 1L]] <<- tibble::tibble(a = node$teams[[1]], b = node$teams[[2]], round = "First Four")
            }
            return(invisible())
        }
        walk(node$left)
        walk(node$right)
        grid <- expand.grid(a = colnames(node$left$win_draws), b = colnames(node$right$win_draws), stringsAsFactors = FALSE)
        pairs[[length(pairs) + 1L]] <<- tibble::tibble(a = grid$a, b = grid$b, round = node$round)
    }
    walk(tree)
    pairs <- dplyr::bind_rows(pairs)
    rounds <- split(seq_len(nrow(pairs)), pairs$round)
    summaries <- purrr::map_dfr(names(rounds), function(round_name) {
        index <- rounds[[round_name]]
        draws_matrix <- pairwise_win_draws(pairs$a[index], pairs$b[index], round_name, teams_by_name, model_results, draws)
        gap <- purrr::map2_dbl(pairs$a[index], pairs$b[index], function(a, b) {
            prepare_prediction_row(teams_by_name[[a]], teams_by_name[[b]], round_name)$barthag_logit_diff
        })
        tibble::tibble(
            row = index,
            p = colMeans(draws_matrix),
            lo = apply(draws_matrix, 2, stats::quantile, 0.05),
            hi = apply(draws_matrix, 2, stats::quantile, 0.95),
            gap = gap
        )
    })
    pairs %>%
        dplyr::mutate(row = dplyr::row_number()) %>%
        dplyr::left_join(summaries, by = "row") %>%
        dplyr::select(-row)
}

#' Predict totals for every possible championship matchup once
#'
#' @param current_teams The tournament field with one row per team.
#' @param total_points_model A fitted total-points model bundle.
#' @param draws Number of posterior predictive draws.
#' @param historical_results Optional previous tournaments used for the representative score split.
#'
#' @return A table of finalist pairs and their numeric predictive draws.
#' @keywords internal
predict_championship_totals <- function(current_teams, total_points_model, draws, historical_results = NULL) {
    year <- current_teams$Year[[1]]
    teams_by_name <- split(current_teams, current_teams$Team)
    field <- current_teams %>%
        dplyr::arrange(match(Seed, standard_bracket_order()))
    pairing <- final_four_pairing(year, current_teams)
    finalists <- lapply(pairing, function(regions) {
        unlist(lapply(regions, function(region) field$Team[field$Region == region]), use.names = FALSE)
    })
    grid <- expand.grid(a = finalists[[1]], b = finalists[[2]], stringsAsFactors = FALSE)
    rows <- purrr::map2_dfr(grid$a, grid$b, function(a, b) {
        build_total_points_feature_row(
            team_a = teams_by_name[[a]],
            team_b = teams_by_name[[b]],
            round_name = "Championship",
            metadata = list(Year = teams_by_name[[a]]$Year[[1]], region = "National", game_index = 1L, teamA = a, teamB = b)
        )
    })
    totals <- withr::with_seed(bracket_posterior_seed, predict_total_points_rows(rows, total_points_model, draws = draws))
    predictions <- tibble::tibble(a = grid$a, b = grid$b, draws = asplit(totals, 2L))
    if (is.null(historical_results)) return(predictions)
    combined <- as.integer(round(apply(totals, 2L, stats::median)))
    dplyr::bind_cols(predictions, split_championship_total(combined, historical_results, year))
}

#' Split a combined championship forecast using the historical median winning margin
#' @param total Rounded combined points forecasts.
#' @param historical_results Prior-year score-bearing tournament results.
#' @param year Forecast year, excluded from the margin calculation.
#' @return Higher and lower integer scores with the same combined totals.
#'   A zero total has no winning score and yields missing score fields.
#' @keywords internal
split_championship_total <- function(total, historical_results, year) {
    finals <- historical_results %>%
        dplyr::filter(as.integer(Year) < as.integer(year), round == "Championship",
            is.finite(teamA_score), is.finite(teamB_score))
    if (nrow(finals) == 0L || any(!is.finite(total) | total < 0 | total != floor(total))) {
        stop_with_message("Championship entry scores require whole-point totals and scored historical finals")
    }
    margin <- stats::median(abs(finals$teamA_score - finals$teamB_score))
    loser <- as.integer(pmax(0, pmin(floor((total - 1) / 2), floor((total - margin + 1) / 2))))
    loser[total == 0] <- NA_integer_
    tibble::tibble(winner_score = as.integer(total - loser), runner_up_score = loser)
}

#' Model views for the dashboard: fitted curve, calibration and seed history
#'
#' @param model_results A fitted matchup-model bundle.
#' @param current_teams Current-year team rows (used for a template row).
#' @param historical_matchups Historical matchup rows with `barthag_logit_diff`,
#'   `actual_outcome` and `round`.
#' @param historical_results Historical game results with seeds and winners.
#' @param draws Number of posterior draws.
#'
#' @return A list with `curve` (rating gap to win chance, holding every other
#'   difference feature at zero), `calibration` (past main-bracket games in ten
#'   equal-size bins of rating gap) and `seed_rates` (share of each seed line
#'   reaching each round).
#' @keywords internal
build_model_views <- function(model_results, current_teams, historical_matchups, historical_results, draws) {
    template <- prepare_prediction_row(current_teams[1, , drop = FALSE], current_teams[2, , drop = FALSE], "Round of 64")
    gaps <- seq(0, 4, by = 0.1)
    curve_rows <- template[rep(1, length(gaps)), ]
    for (column in grep("_diff$", names(curve_rows), value = TRUE)) {
        curve_rows[[column]] <- 0
    }
    curve_rows$barthag_logit_diff <- gaps
    curve_draws <- withr::with_seed(bracket_posterior_seed, predict_matchup_rows(curve_rows, model_results, draws = draws))
    curve <- tibble::tibble(
        gap = gaps,
        p = colMeans(curve_draws),
        lo = apply(curve_draws, 2, stats::quantile, 0.05),
        hi = apply(curve_draws, 2, stats::quantile, 0.95)
    )

    calibration <- historical_matchups %>%
        dplyr::filter(as.character(round) != "First Four") %>%
        dplyr::transmute(
            gap = abs(barthag_logit_diff),
            stronger_won = ifelse(barthag_logit_diff >= 0, actual_outcome, 1 - actual_outcome)
        ) %>%
        dplyr::mutate(bin = dplyr::ntile(gap, 10L)) %>%
        dplyr::group_by(bin) %>%
        dplyr::summarise(gap = mean(gap), win_rate = mean(stronger_won), games = dplyr::n(), .groups = "drop")

    n_years <- dplyr::n_distinct(historical_results$Year)
    rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
    seed_rates <- historical_results %>%
        dplyr::filter(as.character(round) %in% rounds) %>%
        dplyr::mutate(seed = ifelse(winner == teamA, teamA_seed, teamB_seed), round = as.character(round)) %>%
        dplyr::count(seed, round, name = "wins") %>%
        dplyr::mutate(rate = wins / (4 * n_years))

    list(curve = curve, calibration = calibration, seed_rates = seed_rates, history_years = n_years)
}

#' Completed current-year games for the dashboard results view
#'
#' @param completed_results Current-year game results with a winner and both
#'   scores (`data$current_completed_results`).
#'
#' @return A data frame with `round`, `teamA`, `teamB` and `winner`, or NULL
#'   before any game is played (the results view stays hidden).
#' @keywords internal
builder_results_rows <- function(completed_results) {
    if (is.null(completed_results) || nrow(completed_results) == 0) {
        return(NULL)
    }
    completed_results %>%
        dplyr::transmute(round = as.character(round), teamA, teamB, winner) %>%
        as.data.frame()
}

#' Assemble the bracket-builder bundle for the dashboard payload
#'
#' @param candidates Pool entries from [generate_pool_entries()] (carrying the
#'   annotated tree as the `tree` attribute).
#' @param current_teams Current-year team rows.
#' @param model_results A fitted matchup-model bundle.
#' @param total_points_model A fitted total-points model bundle.
#' @param data The loaded tournament data bundle.
#' @param pool_settings Settings from [resolve_pool_settings()].
#' @param draws Number of posterior draws.
#' @param championship_totals Shared draws from [predict_championship_totals()].
#'
#' @return A list serialized into the bracket payload as `builder`. Once
#'   current-year games are played it carries `results`, one row per completed
#'   game (`round`, `teamA`, `teamB`, `winner`), for the results view.
#' @export
build_bracket_builder <- function(candidates, current_teams, model_results, total_points_model, data, pool_settings, draws,
                                  championship_totals = predict_championship_totals(current_teams, total_points_model, draws,
                                      data$historical_actual_results)) {
    tree <- attr(candidates, "tree")
    if (is.null(tree)) {
        stop_with_message("Pool entries are missing their bracket tree; build them with generate_pool_entries()")
    }
    year <- current_teams$Year[[1]]
    teams_by_name <- lapply(split(current_teams, current_teams$Team), function(team) team[1, , drop = FALSE])
    regions <- lapply(stats::setNames(bracket_region_levels(), bracket_region_levels()), function(region) {
        region_teams <- current_teams %>% dplyr::filter(Region == region)
        lapply(standard_bracket_order(), function(seed) I(region_teams$Team[region_teams$Seed == seed]))
    })
    play_in <- data$current_play_in_results
    builder <- list(
        year = as.integer(year),
        round_points = as.list(pool_settings$round_points),
        champion_margin_points = pool_settings$champion_margin_points,
        final_four_pairing = lapply(final_four_pairing(year, current_teams), I),
        regions = regions,
        teams = current_teams %>%
            dplyr::transmute(
                team = Team, seed = as.integer(Seed), region = Region, conf = Conf,
                barthag = Barthag, adj_oe = AdjOE, adj_de = AdjDE, tempo = `Adj T.`, wab = WAB,
                turnover_rate = TOR, forced_turnover_rate = TORD, off_rebound = ORB, def_rebound = DRB,
                three_pct = `3P%`, three_pct_allowed = `3P%D`
            ) %>%
            as.data.frame(),
        advancement = as.data.frame(collect_advancement_probabilities(tree)),
        pairings = as.data.frame(collect_possible_pairings(tree, teams_by_name, model_results, draws)),
        title_tiebreakers = championship_totals %>%
            dplyr::transmute(a, b, tiebreaker = as.integer(round(vapply(.data$draws, stats::median, numeric(1)))),
                dplyr::across(dplyr::any_of(c("winner_score", "runner_up_score")))) %>%
            as.data.frame(),
        play_in_winners = if (!is.null(play_in) && nrow(play_in) > 0) as.data.frame(play_in %>% dplyr::select(teamA, teamB, winner)) else NULL,
        results = builder_results_rows(data$current_completed_results),
        entries = lapply(candidates, function(candidate) list(id = as.integer(candidate$candidate_id), champion = candidate$champion, expected_score = candidate$expected_score)),
        model_views = build_model_views(model_results, current_teams, data$historical_matchups, data$historical_actual_results, draws)
    )
    # Only present when the entries were chosen together (#100); older payloads omit it.
    if (!is.null(attr(candidates, "entry_sets"))) {
        builder$entry_sets <- attr(candidates, "entry_sets")
    }
    builder
}
