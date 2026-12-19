#' Two entries chosen together for the better score (#91)
#'
#' The v1.0 rule in [choose_pool_entries()] picks each entry by its own expected
#' points. This optional strategy instead maximizes the expected value of the
#' higher of the two entries' scores, `E[max(S_A, S_B)]`, where both entries are
#' scored on the same simulated tournament. It uses the same bracket tree, so the
#' eligible teams, verified Opening Round results, seeds, bracket paths and round
#' weights match v1.0, and the two champions must differ. The game model is
#' unchanged.
#'
#' Tournaments are simulated from the posterior: each simulation takes one
#' posterior draw and plays every game with that draw's win probabilities. Pairs
#' are chosen on one set of simulations and evaluated on an independent set
#' (different outcome randomness and, when the posterior has more draws than
#' requested, a different posterior subsample).
#'
#' The search is steepest ascent over single-entry moves. A move advances one
#' eligible team to win one game, which also sets its earlier games on that path
#' and replaces the displaced winner in later games it was picked to win. Each
#' step takes the best improving move of either entry, with the other entry held
#' fixed, until no move improves or the move budget is spent. Starts are the v1.0 pair and the expected-points-best brackets for
#' pairs of the leading champions, so the result is never worse than the v1.0
#' pair on the selection simulations. Converged starts reach a local optimum. Global
#' optimality is not proven for the 63-game bracket; the tests check it
#' exhaustively on small brackets.

#' Flatten an annotated bracket tree into games
#'
#' @param tree A tree from [annotate_win_probabilities()].
#' @param round_weights Named points per round.
#'
#' @return A list with `teams` (all team names), and per game (post-order, the
#'   championship last): `round`, `weight`, `left`, `right` (child game index or
#'   0), `left_team`, `right_team` (team id when the child is a team, else 0),
#'   `resolved` (known winner id or 0), `eligible` (team ids that can win),
#'   `win_prob` (probability each eligible team wins, aligned with `eligible`),
#'   `parent` (0 for the championship), `id` (`region|round|index`, the
#'   dashboard's game id; `NA` for Opening Round games), `leaf_game` (for each team, the lowest
#'   game it plays in) and `node` (the tree node, for pairwise probabilities).
#' @keywords internal
flatten_bracket_games <- function(tree, round_weights) {
    teams <- character()
    games <- list()
    team_id <- function(name) {
        index <- match(name, teams)
        if (is.na(index)) {
            teams <<- c(teams, name)
            index <- length(teams)
        }
        index
    }
    visit <- function(node) {
        if (identical(node$type, "slot") && length(node$teams) == 1L) {
            return(list(game = 0L, team = team_id(node$teams[[1]])))
        }
        if (identical(node$type, "slot")) {
            ids <- vapply(node$teams, team_id, integer(1))
            resolved <- if (is.null(node$resolved_winner)) 0L else team_id(node$resolved_winner)
            eligible <- if (resolved > 0L) resolved else ids
            games[[length(games) + 1L]] <<- list(round = "First Four", left = 0L, right = 0L,
                left_team = ids[[1]], right_team = ids[[2]], resolved = resolved, eligible = eligible,
                win_prob = unname(node$win_prob[teams[eligible]]), node = node)
            return(list(game = length(games), team = 0L))
        }
        left <- visit(node$left)
        right <- visit(node$right)
        side_teams <- function(side) if (side$game > 0L) games[[side$game]]$eligible else side$team
        eligible <- c(side_teams(left), side_teams(right))
        games[[length(games) + 1L]] <<- list(round = node$round, left = left$game, right = right$game,
            left_team = left$team, right_team = right$team, resolved = 0L, eligible = eligible,
            win_prob = unname(node$win_prob[teams[eligible]]), node = node)
        list(game = length(games), team = 0L)
    }
    visit(tree)
    n <- length(games)
    parent <- integer(n)
    for (g in seq_len(n)) {
        for (child in c(games[[g]]$left, games[[g]]$right)) {
            if (child > 0L) parent[[child]] <- g
        }
    }
    leaf_game <- integer(length(teams))
    for (g in seq_len(n)) {
        for (team in c(games[[g]]$left_team, games[[g]]$right_team)) {
            if (team > 0L) leaf_game[[team]] <- g
        }
    }
    weight <- vapply(games, function(game) unname(round_weights[game$round] %||% 0), numeric(1))
    if (anyNA(weight)) {
        stop_with_message("Every bracket round needs a point value")
    }
    list(
        teams = teams,
        round = vapply(games, `[[`, character(1), "round"),
        weight = weight,
        left = vapply(games, `[[`, integer(1), "left"),
        right = vapply(games, `[[`, integer(1), "right"),
        left_team = vapply(games, `[[`, integer(1), "left_team"),
        right_team = vapply(games, `[[`, integer(1), "right_team"),
        resolved = vapply(games, `[[`, integer(1), "resolved"),
        eligible = lapply(games, `[[`, "eligible"),
        win_prob = lapply(games, `[[`, "win_prob"),
        parent = parent,
        id = vapply(games, function(game) {
            node <- game$node
            if (is.null(node$region)) NA_character_ else paste(node$region, node$round, node$index, sep = "|")
        }, character(1)),
        leaf_game = leaf_game,
        node = lapply(games, `[[`, "node")
    )
}

#' Simulate complete tournaments from the posterior
#'
#' @param games Games from [flatten_bracket_games()].
#' @param teams_by_name Named list of one-row team tibbles.
#' @param model_results A fitted matchup-model bundle.
#' @param draws Number of posterior draws.
#' @param n_sims Number of tournaments to simulate.
#' @param seed Seed for the posterior draw assigned to each tournament and for
#'   game outcomes.
#' @param posterior_seed Seed for the posterior subsample; see
#'   [pairwise_win_draws()].
#'
#' @return An integer matrix, tournaments x games, of winning team ids.
#' @keywords internal
simulate_tournament_outcomes <- function(games, teams_by_name, model_results, draws, n_sims, seed,
                                         posterior_seed = bracket_posterior_seed) {
    n_games <- length(games$round)
    probability_draws <- lapply(seq_len(n_games), function(g) {
        if (games$resolved[[g]] > 0L) return(NULL)
        left <- side_eligible(games, g, "left")
        right <- side_eligible(games, g, "right")
        grid <- expand.grid(a = left, b = right)
        p <- pairwise_win_draws(games$teams[grid$a], games$teams[grid$b], games$round[[g]], teams_by_name,
            model_results, draws, seed = posterior_seed)
        list(left = left, right = right, p = p)
    })
    withr::with_seed(seed, {
        draw <- sample.int(draws, n_sims, replace = TRUE)
        winners <- matrix(0L, nrow = n_sims, ncol = n_games)
        for (g in seq_len(n_games)) {
            if (games$resolved[[g]] > 0L) {
                winners[, g] <- games$resolved[[g]]
                next
            }
            a <- if (games$left[[g]] > 0L) winners[, games$left[[g]]] else rep(games$left_team[[g]], n_sims)
            b <- if (games$right[[g]] > 0L) winners[, games$right[[g]]] else rep(games$right_team[[g]], n_sims)
            spec <- probability_draws[[g]]
            column <- match(a, spec$left) + (match(b, spec$right) - 1L) * length(spec$left)
            p <- spec$p[cbind(draw, column)]
            winners[, g] <- ifelse(stats::runif(n_sims) < p, a, b)
        }
    })
    winners
}

#' Teams that can arrive from one side of a game
#' @param games Games from [flatten_bracket_games()].
#' @param g Game index.
#' @param side `"left"` or `"right"`.
#' @return Team ids.
#' @keywords internal
side_eligible <- function(games, g, side) {
    child <- games[[side]][[g]]
    if (child > 0L) games$eligible[[child]] else games[[paste0(side, "_team")]][[g]]
}

#' Check that a pick vector is a legal bracket
#'
#' @param games Games from [flatten_bracket_games()].
#' @param pick Integer team id picked to win each game.
#'
#' @return `TRUE` when every pick is an eligible team arriving from a child.
#' @keywords internal
bracket_is_legal <- function(games, pick) {
    if (length(pick) != length(games$round) || anyNA(pick)) return(FALSE)
    for (g in seq_along(pick)) {
        from_left <- if (games$left[[g]] > 0L) pick[[games$left[[g]]]] else games$left_team[[g]]
        from_right <- if (games$right[[g]] > 0L) pick[[games$right[[g]]]] else games$right_team[[g]]
        if (!pick[[g]] %in% c(from_left, from_right) || !pick[[g]] %in% games$eligible[[g]]) return(FALSE)
    }
    TRUE
}

#' Advance a team to win a game in a bracket
#'
#' @param games Games from [flatten_bracket_games()].
#' @param pick Current pick vector.
#' @param g Game the team should win.
#' @param team Team id; must be eligible for `g`.
#'
#' @return The new pick vector. The team also wins its earlier games on the way
#'   to `g`, and replaces the previous winner of `g` in any later games that
#'   winner was picked to win.
#' @keywords internal
advance_pick <- function(games, pick, g, team) {
    previous <- pick[[g]]
    node <- games$leaf_game[[team]]
    repeat {
        pick[[node]] <- team
        if (node == g) break
        node <- games$parent[[node]]
        if (node == 0L) stop_with_message("The team cannot reach that game")
    }
    node <- games$parent[[g]]
    while (node > 0L && pick[[node]] == previous) {
        pick[[node]] <- team
        node <- games$parent[[node]]
    }
    pick
}

#' Score pick vectors on simulated tournaments
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Tournaments x games matrix of winner ids.
#' @param pick Pick vector.
#'
#' @return Points earned in each tournament.
#' @keywords internal
score_picks_on_outcomes <- function(games, outcomes, pick) {
    score <- numeric(nrow(outcomes))
    for (g in which(games$weight != 0)) {
        score <- score + games$weight[[g]] * (outcomes[, g] == pick[[g]])
    }
    score
}

#' Expected value of the better of two entries' scores
#'
#' @param score_a,score_b Points per tournament for each entry, on the same
#'   tournaments.
#' @param weights Optional tournament weights (default equal).
#'
#' @return The weighted mean of `pmax(score_a, score_b)`.
#' @keywords internal
expected_best_score <- function(score_a, score_b, weights = NULL) {
    if (length(score_a) != length(score_b)) {
        stop_with_message("Both entries must be scored on the same tournaments")
    }
    best <- pmax(score_a, score_b)
    if (is.null(weights)) mean(best) else sum(weights * best) / sum(weights)
}

#' Expected points of a pick vector from exact advancement probabilities
#' @param games Games from [flatten_bracket_games()].
#' @param pick Pick vector.
#' @return Expected points, matching the v1.0 definition.
#' @keywords internal
expected_points_of_picks <- function(games, pick) {
    sum(vapply(seq_along(pick), function(g) {
        games$weight[[g]] * games$win_prob[[g]][match(pick[[g]], games$eligible[[g]])]
    }, numeric(1)))
}

#' Convert v1.0 picks (round, winner) into a pick vector
#' @param games Games from [flatten_bracket_games()].
#' @param picks A tibble with `round` and `winner`.
#' @return Integer pick vector.
#' @keywords internal
picks_to_vector <- function(games, picks) {
    pick <- vapply(seq_along(games$round), function(g) {
        candidates <- games$teams[games$eligible[[g]]]
        chosen <- intersect(picks$winner[picks$round == games$round[[g]]], candidates)
        if (length(chosen) != 1L) {
            stop_with_message(sprintf("Picks do not name one winner for a %s game", games$round[[g]]))
        }
        match(chosen, games$teams)
    }, integer(1))
    if (!bracket_is_legal(games, pick)) {
        stop_with_message("Picks do not form a legal bracket")
    }
    pick
}

#' Convert a pick vector into v1.0 picks
#' @param games Games from [flatten_bracket_games()].
#' @param pick Pick vector.
#' @return A tibble of `round`, `winner`, `win_prob`, championship first.
#' @keywords internal
vector_to_picks <- function(games, pick) {
    order <- rev(seq_along(pick))
    tibble::tibble(
        round = games$round[order],
        winner = games$teams[pick[order]],
        win_prob = vapply(order, function(g) games$win_prob[[g]][match(pick[[g]], games$eligible[[g]])], numeric(1))
    )
}

#' Best single move for one entry while the other is fixed
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Tournaments x games winner matrix.
#' @param pick Entry to move.
#' @param score Points of `pick` in each tournament.
#' @param partner_score Points of the fixed entry in each tournament.
#' @param partner_champion Champion id of the fixed entry, which this entry may
#'   not share.
#' @param weights Optional tournament weights.
#'
#' @return A list with `gain` in expected better score (0 when no move helps)
#'   and, when positive, the moved `pick` and its `score`. Ties keep the first
#'   move in game and team order.
#' @keywords internal
best_entry_move <- function(games, outcomes, pick, score, partner_score, partner_champion, weights = NULL) {
    root <- length(pick)
    current <- expected_best_score(score, partner_score, weights)
    best <- list(gain = 0)
    for (g in seq_along(pick)) {
        for (team in games$eligible[[g]]) {
            if (team == pick[[g]]) next
            candidate <- advance_pick(games, pick, g, team)
            if (candidate[[root]] == partner_champion) next
            changed <- which(candidate != pick & games$weight != 0)
            if (length(changed) == 0L) next
            new_score <- score
            for (k in changed) {
                new_score <- new_score + games$weight[[k]] *
                    ((outcomes[, k] == candidate[[k]]) - (outcomes[, k] == pick[[k]]))
            }
            gain <- expected_best_score(new_score, partner_score, weights) - current
            if (gain > best$gain) {
                best <- list(gain = gain, pick = candidate, score = new_score)
            }
        }
    }
    best
}

#' Search for the pair of entries with the highest expected better score
#'
#' Each start is put in a fixed order, so swapping its entries gives the same
#' result. Each step takes the best single move of either entry; gains below
#' `tolerance` do not count.
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Selection tournaments x games winner matrix.
#' @param starts List of starting pairs, each a list of two pick vectors with
#'   different champions.
#' @param weights Optional tournament weights.
#' @param max_moves Move budget per start, across both entries.
#' @param tolerance Smallest gain that counts as an improvement.
#'
#' @return A list with the best `pair` (two pick vectors), its `value` on the
#'   selection tournaments, and `starts`, a tibble with each start's initial
#'   and final value, moves and whether it converged (no improving move left).
#' @keywords internal
search_joint_entries <- function(games, outcomes, starts, weights = NULL, max_moves = 400L, tolerance = 1e-9) {
    root <- length(games$round)
    runs <- lapply(seq_along(starts), function(index) {
        pair <- canonical_pair(starts[[index]])
        if (pair[[1]][[root]] == pair[[2]][[root]]) {
            stop_with_message("Starting entries must have different champions")
        }
        scores <- lapply(pair, function(pick) score_picks_on_outcomes(games, outcomes, pick))
        initial <- expected_best_score(scores[[1]], scores[[2]], weights)
        moves <- 0L
        converged <- FALSE
        repeat {
            steps <- lapply(1:2, function(side) best_entry_move(games, outcomes, pair[[side]], scores[[side]],
                scores[[3L - side]], pair[[3L - side]][[root]], weights))
            gains <- vapply(steps, `[[`, numeric(1), "gain")
            if (max(gains) < tolerance) {
                converged <- TRUE
                break
            }
            if (moves >= max_moves) break
            side <- which.max(gains)
            pair[[side]] <- steps[[side]]$pick
            scores[[side]] <- steps[[side]]$score
            moves <- moves + 1L
        }
        list(pair = pair, value = expected_best_score(scores[[1]], scores[[2]], weights),
            initial = initial, moves = moves, converged = converged)
    })
    values <- vapply(runs, `[[`, numeric(1), "value")
    best <- which(values == max(values))[[1]]
    list(
        pair = runs[[best]]$pair,
        value = values[[best]],
        starts = tibble::tibble(
            start = seq_along(runs),
            initial_value = vapply(runs, `[[`, numeric(1), "initial"),
            final_value = values,
            moves = vapply(runs, `[[`, integer(1), "moves"),
            converged = vapply(runs, `[[`, logical(1), "converged")
        )
    )
}

#' Put a pair of pick vectors in a fixed order
#' @param pair List of two pick vectors.
#' @return The pair, ordered by its picks from the championship down.
#' @keywords internal
canonical_pair <- function(pair) {
    key <- vapply(pair, function(pick) paste(sprintf("%04d", rev(pick)), collapse = ""), character(1))
    pair[order(key)]
}

#' Starting pairs: the v1.0 pair, then best brackets for leading champions
#'
#' @param tree Annotated tree with best values.
#' @param games Games from the same tree.
#' @param baseline_picks List of two v1.0 pick tibbles.
#' @param n_champions Leading champions (by best expected points) to pair.
#'
#' @return A list of pairs of pick vectors, the v1.0 pair first.
#' @keywords internal
joint_entry_starts <- function(tree, games, baseline_picks, n_champions = 4L) {
    starts <- list(lapply(baseline_picks, function(picks) picks_to_vector(games, picks)))
    leaders <- names(sort(tree$best_value, decreasing = TRUE))[seq_len(min(n_champions, length(tree$best_value)))]
    if (length(leaders) >= 2L) {
        brackets <- lapply(leaders, function(champion) picks_to_vector(games, collect_best_picks(tree, champion)))
        for (pair in utils::combn(length(leaders), 2L, simplify = FALSE)) {
            starts[[length(starts) + 1L]] <- brackets[pair]
        }
    }
    keys <- vapply(starts, function(pair) paste(sort(c(paste(pair[[1]], collapse = "."), paste(pair[[2]], collapse = "."))), collapse = "|"), character(1))
    starts[!duplicated(keys)]
}

#' Match the two entries to distinct baseline entries for reporting changes
#'
#' Keep a shared champion together. If both champions change, pair entries
#' by team id so that swapping either input cannot change the correspondence.
#' @param champions,baseline Two distinct champion ids in each pair.
#' @return The baseline index corresponding to each proposed entry.
#' @keywords internal
match_entry_champions <- function(champions, baseline) {
    index <- match(champions, baseline)
    if (all(is.na(index))) {
        index[order(champions)] <- order(baseline)
    } else if (anyNA(index)) {
        index[is.na(index)] <- setdiff(1:2, index)
    }
    index
}

#' Compare two sets of entries on shared evaluation tournaments
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Evaluation tournaments x games winner matrix.
#' @param proposed,baseline Lists of pick vectors (a pair, or sets of any size).
#'
#' @return A one-row tibble with each pair's expected better score, the paired
#'   difference and its Monte Carlo standard error and 95% interval, each
#'   entry's simulated mean, and the probability the proposed pair scores
#'   higher, lower or the same.
#' @keywords internal
compare_entry_pairs <- function(games, outcomes, proposed, baseline) {
    score <- function(pair) lapply(pair, function(pick) score_picks_on_outcomes(games, outcomes, pick))
    proposed_scores <- score(proposed)
    baseline_scores <- score(baseline)
    proposed_best <- do.call(pmax, unname(proposed_scores))
    baseline_best <- do.call(pmax, unname(baseline_scores))
    gain <- proposed_best - baseline_best
    se <- stats::sd(gain) / sqrt(length(gain))
    tibble::tibble(
        tournaments = length(gain),
        proposed_best = mean(proposed_best),
        baseline_best = mean(baseline_best),
        difference = mean(gain),
        difference_se = se,
        difference_lower = mean(gain) - 1.96 * se,
        difference_upper = mean(gain) + 1.96 * se,
        proposed_entry_means = list(vapply(proposed_scores, mean, numeric(1))),
        baseline_entry_means = list(vapply(baseline_scores, mean, numeric(1))),
        p_proposed_higher = mean(gain > 0),
        p_proposed_lower = mean(gain < 0),
        p_same = mean(gain == 0)
    )
}

#' Choose two entries together for the better score
#'
#' @param tree Annotated tree with best values (the `tree` attribute of
#'   [generate_pool_entries()]).
#' @param baseline_picks List of the two v1.0 pick tibbles, used as a start
#'   and as the comparison pair.
#' @param teams_by_name Named list of one-row team tibbles.
#' @param model_results A fitted matchup-model bundle.
#' @param draws Number of posterior draws (as used for the tree).
#' @param round_weights Named points per round.
#' @param selection_sims,evaluation_sims Tournaments simulated for choosing and
#'   for evaluating the pair.
#' @param selection_seed,evaluation_seed Seeds for the two simulation sets.
#' @param evaluation_posterior_seed Posterior subsample seed for evaluation.
#' @param n_champions Leading champions paired as extra starts.
#' @param max_moves Move budget per start.
#'
#' @return A list with `entries` (two rows in the [choose_pool_entries()]
#'   shape, ordered by expected points), `comparison` (from
#'   [compare_entry_pairs()] on the evaluation tournaments, proposed against
#'   v1.0), `search` (per-start diagnostics), `selection_value`, `budget`, and
#'   `games` and the pick vectors for further comparisons.
#' @keywords internal
choose_joint_pool_entries <- function(tree, baseline_picks, teams_by_name, model_results, draws,
                                      round_weights = default_round_weights(), selection_sims = 20000L,
                                      evaluation_sims = 20000L, selection_seed = 9101L, evaluation_seed = 9102L,
                                      evaluation_posterior_seed = bracket_posterior_seed + 1L,
                                      n_champions = 4L, max_moves = 400L) {
    if (length(baseline_picks) != 2L) {
        stop_with_message("Joint entry selection needs exactly two baseline entries")
    }
    games <- flatten_bracket_games(tree, round_weights)
    started <- Sys.time()
    selection <- simulate_tournament_outcomes(games, teams_by_name, model_results, draws, selection_sims, selection_seed)
    evaluation <- simulate_tournament_outcomes(games, teams_by_name, model_results, draws, evaluation_sims,
        evaluation_seed, posterior_seed = evaluation_posterior_seed)
    starts <- joint_entry_starts(tree, games, baseline_picks, n_champions)
    search <- search_joint_entries(games, selection, starts, max_moves = max_moves)
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    baseline <- starts[[1]]
    points <- vapply(search$pair, function(pick) expected_points_of_picks(games, pick), numeric(1))
    pair <- search$pair[order(-points)]
    points <- sort(points, decreasing = TRUE)
    best_overall <- max(tree$best_value)
    entries <- tibble::tibble(
        entry = 1:2,
        champion = games$teams[vapply(pair, function(pick) pick[[length(pick)]], integer(1))],
        expected_score = points,
        cost_vs_best = best_overall - points,
        picks = lapply(pair, function(pick) vector_to_picks(games, pick))
    )
    list(
        entries = entries,
        comparison = compare_entry_pairs(games, evaluation, pair, baseline),
        search = search$starts,
        selection_value = search$value,
        budget = list(selection_sims = selection_sims, evaluation_sims = evaluation_sims, draws = draws,
            starts = length(starts), n_champions = n_champions, max_moves = max_moves, seconds = elapsed,
            proven_optimal = FALSE),
        games = games,
        pair = pair,
        baseline = baseline,
        evaluation_outcomes = evaluation
    )
}
