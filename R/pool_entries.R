#' Pool entries chosen by expected score (#13)
#'
#' Each team's probability of winning each round is computed exactly from the
#' model's pairwise posterior draws, averaging over draws so parameter
#' uncertainty is carried through. A bracket's expected pool score is the sum,
#' over its picks, of the round's points times the probability that the picked
#' team wins its game in that round. The best bracket for each possible
#' champion is found by dynamic programming over the bracket tree. Entry 1 takes
#' the best champion, preferring a less popular champion among contenders within
#' a small margin of expected points; each later entry takes the best bracket
#' whose champion differs from earlier entries.

#' Build the bracket tree for the current field
#'
#' @param current_teams Current-year team rows with `Team`, `Seed`, `Region`.
#' @param year Bracket year, used for the Final Four pairing.
#'
#' @return A nested list of nodes. Leaves (`type = "slot"`) hold one team, or two
#'   for a play-in slot; games (`type = "game"`) have `round`, `left`, `right`.
#' @keywords internal
build_bracket_tree <- function(current_teams, year) {
    regional_rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8")
    region_tree <- function(region_name) {
        region_teams <- current_teams %>% dplyr::filter(Region == region_name)
        slots <- lapply(standard_bracket_order(), function(seed) {
            list(type = "slot", teams = region_teams$Team[region_teams$Seed == seed])
        })
        if (any(vapply(slots, function(slot) length(slot$teams) == 0L, logical(1)))) {
            stop_with_message(sprintf("Region %s is missing a seed line", region_name))
        }
        nodes <- slots
        for (round_name in regional_rounds) {
            nodes <- lapply(seq(1L, length(nodes), by = 2L), function(i) {
                list(type = "game", round = round_name, region = region_name, index = (i + 1L) %/% 2L,
                    left = nodes[[i]], right = nodes[[i + 1L]])
            })
        }
        nodes[[1]]
    }
    pairing <- final_four_pairing(year, current_teams)
    semifinals <- lapply(seq_along(pairing), function(i) {
        list(type = "game", round = "Final Four", region = "National", index = i,
            left = region_tree(pairing[[i]][[1]]), right = region_tree(pairing[[i]][[2]]))
    })
    list(type = "game", round = "Championship", region = "National", index = 1L, left = semifinals[[1]], right = semifinals[[2]])
}

#' Feature rows for named pairings
#'
#' @param team_a,team_b Character vectors of team names (same length).
#' @param round_name Round label.
#' @param teams_by_name Named list of one-row team tibbles.
#'
#' @return One matchup feature row per pairing.
#' @keywords internal
pairwise_prediction_rows <- function(team_a, team_b, round_name, teams_by_name) {
    wanted <- unique(c(team_a, team_b))
    teams <- teams_by_name[wanted]
    if (length(team_a) != length(team_b) || !all(vapply(teams, function(team) is.data.frame(team) && nrow(team) == 1L, logical(1)))) {
        stop_with_message("Every pairing needs exactly one feature row for each team")
    }
    teams <- dplyr::bind_rows(teams)
    build_matchup_feature_rows(teams[match(team_a, wanted), ], teams[match(team_b, wanted), ], round_name)
}

#' Posterior draws of P(team A beats team B) for many pairs at once
#'
#' @param team_a,team_b Character vectors of team names (same length).
#' @param round_name Round label used for any round-specific model terms.
#' @param teams_by_name Named list of one-row team tibbles.
#' @param model_results A fitted matchup-model bundle.
#' @param draws Number of posterior draws.
#' @param seed Seed for the posterior subsample. The default is shared by every
#'   v1.0 call.
#'
#' Every call uses the same posterior draws (a fixed seed for the draw
#' subsample), so draw `d` means the same parameter values in every game and
#' products across games stay coherent within a draw.
#'
#' @return A draws x pairs matrix of win probabilities for `team_a`.
#' @keywords internal
pairwise_win_draws <- function(team_a, team_b, round_name, teams_by_name, model_results, draws, seed = bracket_posterior_seed) {
    rows <- pairwise_prediction_rows(team_a, team_b, round_name, teams_by_name)
    probabilities <- withr::with_seed(seed, predict_matchup_rows(rows, model_results, draws = draws))
    if (!identical(dim(probabilities), c(as.integer(draws), nrow(rows)))) {
        stop_with_message("Pool advancement received unexpected posterior draw dimensions")
    }
    probabilities
}

#' Probability that each team wins each node of the bracket
#'
#' @param node A node from [build_bracket_tree()].
#' @param teams_by_name Named list of one-row team tibbles.
#' @param model_results A fitted matchup-model bundle.
#' @param draws Number of posterior draws.
#' @param play_in_winners Named character vector of known play-in winners,
#'   keyed by either team in the game.
#'
#' @return The node, annotated with `teams` and `win_draws` (draws x teams:
#'   probability of winning this node) and, for games, `win_prob` (the mean over
#'   draws), recursively.
#' @keywords internal
annotate_win_probabilities <- function(node, teams_by_name, model_results, draws, play_in_winners = character()) {
    if (identical(node$type, "slot")) {
        if (length(node$teams) == 1L) {
            node$win_draws <- matrix(1, nrow = draws, ncol = 1L)
        } else if (length(node$teams) == 2L) {
            known <- unname(play_in_winners[node$teams[[1]]] %||% NA_character_)
            if (!is.na(known)) {
                node$resolved_winner <- known
                node$win_draws <- matrix(as.numeric(node$teams == known), nrow = draws, ncol = 2L, byrow = TRUE)
            } else {
                p <- pairwise_win_draws(node$teams[[1]], node$teams[[2]], "First Four", teams_by_name, model_results, draws)[, 1]
                node$win_draws <- cbind(p, 1 - p)
            }
            node$round <- "First Four"
        } else {
            stop_with_message(sprintf("A bracket slot holds %d teams", length(node$teams)))
        }
        colnames(node$win_draws) <- node$teams
        if (length(node$teams) == 2L) {
            node$win_prob <- colMeans(node$win_draws)
        }
        return(node)
    }

    node$left <- annotate_win_probabilities(node$left, teams_by_name, model_results, draws, play_in_winners)
    node$right <- annotate_win_probabilities(node$right, teams_by_name, model_results, draws, play_in_winners)
    left_teams <- colnames(node$left$win_draws)
    right_teams <- colnames(node$right$win_draws)
    grid <- expand.grid(a = seq_along(left_teams), b = seq_along(right_teams))
    p <- pairwise_win_draws(left_teams[grid$a], right_teams[grid$b], node$round, teams_by_name, model_results, draws)
    left_win <- matrix(0, nrow = draws, ncol = length(left_teams))
    right_win <- matrix(0, nrow = draws, ncol = length(right_teams))
    for (k in seq_len(nrow(grid))) {
        a <- grid$a[[k]]
        b <- grid$b[[k]]
        meet <- node$left$win_draws[, a] * node$right$win_draws[, b]
        left_win[, a] <- left_win[, a] + meet * p[, k]
        right_win[, b] <- right_win[, b] + meet * (1 - p[, k])
    }
    node$win_draws <- cbind(left_win, right_win)
    colnames(node$win_draws) <- c(left_teams, right_teams)
    node$win_prob <- colMeans(node$win_draws)
    node
}

#' Best expected score below a node for every possible winner of that node
#'
#' @param node An annotated node from [annotate_win_probabilities()].
#' @param round_weights Named points per round.
#'
#' @return The node with `best_value` (named numeric: best expected points from
#'   games in this subtree when the named team wins the node), recursively.
#' @keywords internal
annotate_best_values <- function(node, round_weights) {
    if (identical(node$type, "slot")) {
        weight <- if (length(node$teams) == 2L) round_weights[["First Four"]] %||% 0 else 0
        node$best_value <- stats::setNames(weight * colMeans(node$win_draws), node$teams)
        if (!is.null(node$resolved_winner)) {
            node$best_value <- node$best_value[node$resolved_winner]
        }
        return(node)
    }
    node$left <- annotate_best_values(node$left, round_weights)
    node$right <- annotate_best_values(node$right, round_weights)
    weight <- round_weights[[node$round]]
    best_left <- max(node$left$best_value)
    best_right <- max(node$right$best_value)
    teams <- c(names(node$left$best_value), names(node$right$best_value))
    node$best_value <- stats::setNames(vapply(teams, function(team) {
        if (team %in% names(node$left$best_value)) {
            weight * node$win_prob[[team]] + node$left$best_value[[team]] + best_right
        } else {
            weight * node$win_prob[[team]] + node$right$best_value[[team]] + best_left
        }
    }, numeric(1)), teams)
    node
}

#' Picks of the best bracket in which a given team wins a node
#'
#' @param node An annotated node.
#' @param winner Team that wins `node`.
#'
#' @return A tibble of picks (`round`, `winner`, `win_prob`), one per game.
#' @keywords internal
collect_best_picks <- function(node, winner) {
    if (identical(node$type, "slot")) {
        if (length(node$teams) == 2L) {
            return(tibble::tibble(round = "First Four", winner = winner, win_prob = node$win_prob[[winner]]))
        }
        return(tibble::tibble(round = character(), winner = character(), win_prob = numeric()))
    }
    winner_left <- winner %in% names(node$left$best_value)
    winning_child <- if (winner_left) node$left else node$right
    other_child <- if (winner_left) node$right else node$left
    other_winner <- names(which.max(other_child$best_value))
    dplyr::bind_rows(
        tibble::tibble(round = node$round, winner = winner, win_prob = node$win_prob[[winner]]),
        collect_best_picks(winning_child, winner),
        collect_best_picks(other_child, other_winner)
    )
}

#' Seed-based estimate of how popular a team is as a public champion pick
#'
#' Public title picks concentrate on top seeds, so a lower seed number means a
#' more popular pick. Only the ordering is used, to break near-ties between
#' champion contenders.
#'
#' @param seed Seed numbers.
#'
#' @return A numeric popularity rank (higher = more popular).
#' @keywords internal
public_champion_popularity <- function(seed) {
    -as.numeric(seed)
}

#' Choose K pool entries by expected score
#'
#' @param tree An annotated bracket tree (win probabilities and best values).
#' @param current_teams Current-year team rows (for seeds).
#' @param n_entries Number of entries.
#' @param champion_margin Contenders within this many expected points of the
#'   best remaining champion are treated as tied, and the less popular one is
#'   chosen.
#'
#' @return A tibble with one row per entry: `entry`, `champion`,
#'   `expected_score`, `cost_vs_best`, and a `picks` list column.
#' @keywords internal
choose_pool_entries <- function(tree, current_teams, n_entries = 2L, champion_margin = 1) {
    values <- tree$best_value
    seeds <- stats::setNames(current_teams$Seed, current_teams$Team)
    best_overall <- max(values)
    used <- character()
    entries <- list()
    for (entry in seq_len(n_entries)) {
        remaining <- values[!names(values) %in% used]
        if (length(remaining) == 0L) {
            break
        }
        contenders <- remaining[remaining >= max(remaining) - champion_margin]
        popularity <- public_champion_popularity(seeds[names(contenders)])
        ordered <- names(contenders)[order(popularity, -contenders)]
        champion <- ordered[[1]]
        used <- c(used, champion)
        entries[[entry]] <- tibble::tibble(
            entry = entry,
            champion = champion,
            expected_score = values[[champion]],
            cost_vs_best = best_overall - values[[champion]],
            picks = list(collect_best_picks(tree, champion))
        )
    }
    dplyr::bind_rows(entries)
}

#' Team advancement probabilities from an annotated tree
#'
#' @param tree An annotated bracket tree.
#'
#' @return A tibble with `Team`, `round` and `win_prob` (probability of winning
#'   that round's game).
#' @keywords internal
collect_advancement_probabilities <- function(tree) {
    walk <- function(node) {
        own <- if (!is.null(node$round)) {
            tibble::tibble(Team = names(node$win_prob), round = node$round, win_prob = unname(node$win_prob))
        } else {
            tibble::tibble(Team = character(), round = character(), win_prob = numeric())
        }
        if (identical(node$type, "slot")) {
            return(own)
        }
        dplyr::bind_rows(own, walk(node$left), walk(node$right))
    }
    walk(tree)
}

#' Annotated bracket tree for the current field
#'
#' @param all_teams A current-year team feature table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws requested.
#' @param actual_play_in_results Optional completed current-year play-in games.
#' @param round_weights Named points per round.
#'
#' @return A list with the annotated `tree`, the `draws` actually used and
#'   `teams_by_name`.
#' @keywords internal
prepare_pool_tree <- function(all_teams, model_results, draws, actual_play_in_results, round_weights) {
    if (!is.numeric(draws) || length(draws) != 1L || !is.finite(draws) || draws < 1L || draws != floor(draws)) {
        stop_with_message("The pool draw count must be a positive whole number")
    }
    capacity <- if (inherits(model_results$model, "stanreg")) {
        nrow(as.matrix(model_results$model))
    } else {
        model_results$bart_config$n_post %||% draws
    }
    draws <- min(draws, capacity)
    year <- all_teams$Year[[1]]
    teams_by_name <- split(all_teams, all_teams$Team)
    teams_by_name <- lapply(teams_by_name, function(team) team[1, , drop = FALSE])
    play_in_winners <- character()
    if (!is.null(actual_play_in_results) && nrow(actual_play_in_results) > 0) {
        winners <- actual_play_in_results$winner
        play_in_winners <- c(
            stats::setNames(winners, actual_play_in_results$teamA),
            stats::setNames(winners, actual_play_in_results$teamB)
        )
    }
    tree <- build_bracket_tree(all_teams, year) %>%
        annotate_win_probabilities(teams_by_name, model_results, draws, play_in_winners) %>%
        annotate_best_values(round_weights)
    list(tree = tree, draws = draws, teams_by_name = teams_by_name)
}

#' Generate pool entries for the current field
#'
#' @param all_teams A current-year team feature table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws.
#' @param actual_play_in_results Optional completed current-year play-in games.
#' @param n_entries Number of entries.
#' @param round_weights Named points per round.
#' @param champion_margin See [choose_pool_entries()].
#'
#' @return A list of candidate bundles (one per entry) in the shape the decision
#'   sheet and dashboards read, each with `expected_score` and `cost_vs_best`.
#'   The annotated bracket tree is attached as the `tree` attribute.
#' @export
generate_pool_entries <- function(all_teams, model_results, draws = 1000, actual_play_in_results = NULL, n_entries = 2L, round_weights = default_round_weights(), champion_margin = 1) {
    prepared <- prepare_pool_tree(all_teams, model_results, draws, actual_play_in_results, round_weights)
    tree <- prepared$tree
    draws <- prepared$draws
    entries <- choose_pool_entries(tree, all_teams, n_entries = n_entries, champion_margin = champion_margin)
    candidates <- build_pool_candidate_brackets(entries, all_teams, model_results, draws, actual_play_in_results)
    attr(candidates, "tree") <- tree
    candidates
}

#' Materialize selected entries from a prepared bracket tree
#' @param entries Selection returned by [choose_pool_entries()].
#' @param all_teams Current tournament team rows.
#' @param model_results Fitted matchup model.
#' @param draws Number of posterior draws to use.
#' @param actual_play_in_results Opening Round winners known before lock.
#' @return Full candidate brackets sharing the supplied selection.
#' @keywords internal
build_pool_candidate_brackets <- function(entries, all_teams, model_results, draws, actual_play_in_results) {
    purrr::map(seq_len(nrow(entries)), function(i) {
        picks <- entries$picks[[i]]
        pick_sets <- split(picks$winner, picks$round)
        bracket <- simulate_full_bracket(
            all_teams = all_teams,
            model_results = model_results,
            draws = draws,
            actual_play_in_results = actual_play_in_results,
            deterministic = TRUE,
            log_matchups = FALSE,
            log_stage_progress = FALSE,
            picks = pick_sets
        )
        flat <- augment_matchup_decisions(flatten_matchup_results(bracket))
        summary <- summarize_bracket_probability(flat)
        path <- summarize_candidate_path(flat)
        final_four <- paste(vapply(bracket$final_four$semifinalists, function(team) team$Team[[1]], character(1)), collapse = ", ")
        list(
            candidate_id = as.integer(i),
            bracket_key = build_bracket_key(flat),
            type = if (i == 1L) "expected_score" else "different_champion",
            champion = entries$champion[[i]],
            final_four = final_four,
            frequency = NA_integer_,
            expected_score = entries$expected_score[[i]],
            cost_vs_best = entries$cost_vs_best[[i]],
            bracket_log_prob = summary$bracket_log_prob[[1]],
            mean_game_prob = summary$mean_game_prob[[1]],
            title_path_mean_prob = path$title_path_mean_prob[[1]],
            title_path_min_prob = path$title_path_min_prob[[1]],
            diff_summary = if (i == 1L) {
                sprintf("Highest expected pool score (%.1f points).", entries$expected_score[[i]])
            } else {
                sprintf("Best bracket with a different champion (%.1f expected points, %.1f below entry 1).", entries$expected_score[[i]], entries$cost_vs_best[[i]])
            },
            path_support_label = "Chosen by expected pool score.",
            simulation = bracket,
            matchups = flat
        )
    })
}

#' Pool settings from the project configuration
#'
#' @param config A project configuration list.
#'
#' @return A list with `entries` (integer), `selection` (`expected_score` for the
#'   v1.0 rule or `best_of_set`, #100), `simulations` (tournaments shared with the
#'   dashboard when `best_of_set`), `champion_margin_points` and
#'   `round_points` (named numeric in [round_levels()] order).
#' @keywords internal
resolve_pool_settings <- function(config) {
    pool <- config$pool %||% list()
    round_points <- default_round_weights()
    if (!is.null(pool$round_points)) {
        supplied <- unlist(pool$round_points)
        unknown <- setdiff(names(supplied), names(round_points))
        if (length(unknown) > 0) {
            stop_with_message(sprintf("Unknown rounds in pool.round_points: %s", paste(unknown, collapse = ", ")))
        }
        round_points[names(supplied)] <- as.numeric(supplied)
    }
    entries <- as.integer(pool$entries %||% 2L)
    if (is.na(entries) || entries < 1L) {
        stop_with_message("pool.entries must be a positive integer")
    }
    selection <- as.character(pool$selection %||% "best_of_set")
    if (length(selection) != 1L || !selection %in% c("expected_score", "best_of_set")) {
        stop_with_message("pool.selection must be expected_score or best_of_set")
    }
    simulations <- as.integer(pool$simulations %||% 4000L)
    if (is.na(simulations) || simulations < 100L) {
        stop_with_message("pool.simulations must be a whole number of at least 100")
    }
    list(
        entries = entries,
        selection = selection,
        simulations = simulations,
        champion_margin_points = as.numeric(pool$champion_margin_points %||% 1),
        round_points = round_points
    )
}
