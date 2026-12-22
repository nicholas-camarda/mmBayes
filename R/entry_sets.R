#' A requested number of entries chosen together for the best score (#100)
#'
#' For any positive count K, choose K complete brackets that maximize
#' `E[max_k S_k]`: in each simulated tournament take the best ESPN score among
#' the K entries, then average over tournaments. All entries are scored on the
#' same simulated tournaments, as in [choose_joint_pool_entries()]. For K = 1
#' this is the v1.0 rule, the bracket with the highest expected score.
#'
#' Entries must differ in their scored picks (every game after the Opening
#' Round). Champions may repeat, so K can exceed the number of possible
#' champions. A request for more brackets than exist is an error, never a
#' shorter list.
#'
#' The search is round-robin ascent. Each entry in turn takes its best single
#' move (see [advance_pick()]) with the others fixed, until a full pass finds no
#' improvement or the move budget is spent. Starts are the v1.0 entries plus
#' distinct fillers, and for K > 2 the previous count's optimum plus a filler.
#' For K = 2 the starts also include the [joint_entry_starts()] pairs, so the
#' result is never worse on the selection tournaments than the pair that
#' requires different champions. Global optimality is not proven; tests check
#' small brackets exhaustively.

#' Key that identifies a bracket by its scored picks
#' @param games Games from [flatten_bracket_games()].
#' @param pick Pick vector.
#' @return A string; equal keys mean the same picks in every game after the
#'   Opening Round.
#' @keywords internal
entry_key <- function(games, pick) {
    paste(pick[games$round != "First Four"], collapse = ".")
}

#' Number of distinct brackets that exist
#'
#' Counts legal pick vectors by their scored picks. An unresolved Opening Round
#' game counts each winner once, so the count can be slightly too high there;
#' the search still refuses to return duplicates.
#' @param games Games from [flatten_bracket_games()].
#' @return The count as a number (may exceed what an integer holds).
#' @keywords internal
count_distinct_brackets <- function(games) {
    ways <- vector("list", length(games$round))
    side <- function(child, team) if (child > 0L) ways[[child]] else stats::setNames(1, team)
    for (g in seq_along(ways)) {
        left <- side(games$left[[g]], games$left_team[[g]])
        right <- side(games$right[[g]], games$right_team[[g]])
        if (games$round[[g]] == "First Four") {
            ways[[g]] <- stats::setNames(rep(1, length(games$eligible[[g]])), games$eligible[[g]])
        } else {
            ways[[g]] <- c(left * sum(right), right * sum(left))
        }
    }
    sum(ways[[length(ways)]])
}

#' Cached indicator that a team won a game in each simulated tournament
#' @param outcomes Tournaments x games winner matrix.
#' @return A function of game and team returning a logical vector.
#' @keywords internal
outcome_hits <- function(outcomes) {
    cache <- new.env(parent = emptyenv())
    function(g, team) {
        key <- paste(g, team)
        if (is.null(cache[[key]])) assign(key, outcomes[, g] == team, envir = cache)
        cache[[key]]
    }
}

#' Weighted mean of the better score
#' @param best Best score per tournament.
#' @param weights Optional tournament weights.
#' @return The mean.
#' @keywords internal
mean_best <- function(best, weights = NULL) {
    if (is.null(weights)) mean(best) else sum(weights * best) / sum(weights)
}

#' Expected value of the best of several entries' scores
#' @param scores List of score vectors on the same tournaments.
#' @param weights Optional tournament weights.
#' @return `E[max]` over the entries.
#' @keywords internal
expected_set_best <- function(scores, weights = NULL) {
    if (length(unique(lengths(scores))) != 1L) {
        stop_with_message("All entries must be scored on the same tournaments")
    }
    mean_best(do.call(pmax, unname(scores)), weights)
}

#' Best single move for one entry while the others are fixed
#'
#' @param games Games from [flatten_bracket_games()].
#' @param hits Function from [outcome_hits()].
#' @param pick Entry to move.
#' @param score Points of `pick` in each tournament.
#' @param others_max Best score among the other entries in each tournament.
#' @param weights Optional tournament weights.
#'
#' @return A list with `gain` (0 when no move helps) and, when positive, the
#'   moved `pick` and its `score`. Ties keep the first move in game and team
#'   order. A move onto another entry's picks never gains (the better of two
#'   equal entries is that entry), so entries stay distinct; the caller checks.
#' @keywords internal
best_set_move <- function(games, hits, pick, score, others_max, weights = NULL) {
    current <- mean_best(pmax(score, others_max), weights)
    best <- list(gain = 0)
    for (g in seq_along(pick)) {
        for (team in games$eligible[[g]]) {
            if (team == pick[[g]]) next
            candidate <- advance_pick(games, pick, g, team)
            changed <- which(candidate != pick & games$weight != 0)
            if (length(changed) == 0L) next
            new_score <- score
            for (k in changed) {
                new_score <- new_score + games$weight[[k]] * (hits(k, candidate[[k]]) - hits(k, pick[[k]]))
            }
            gain <- mean_best(pmax(new_score, others_max), weights) - current
            if (gain > best$gain + 1e-12) best <- list(gain = gain, pick = candidate, score = new_score)
        }
    }
    best
}

#' Put a set of pick vectors in a fixed order
#' @param games Games from [flatten_bracket_games()].
#' @param set List of pick vectors.
#' @return The set ordered by its scored picks from the championship down.
#' @keywords internal
canonical_set <- function(games, set) {
    scored <- which(games$round != "First Four")
    key <- vapply(set, function(pick) paste(sprintf("%04d", rev(pick[scored])), collapse = ""), character(1))
    set[order(key)]
}

#' Add the most valuable distinct brackets to a set
#'
#' Each addition is the best-expected-points bracket one move away from a member
#' that is not already in the set.
#'
#' @param games Games from [flatten_bracket_games()].
#' @param set List of pick vectors.
#' @param n_total Size to reach.
#'
#' @return A list of `n_total` pick vectors with distinct [entry_key()]s.
#' @keywords internal
extend_entry_set <- function(games, set, n_total) {
    while (length(set) < n_total) {
        used <- vapply(set, function(pick) entry_key(games, pick), character(1))
        best <- NULL
        best_value <- -Inf
        for (pick in set) {
            for (g in seq_along(pick)) {
                for (team in games$eligible[[g]]) {
                    if (team == pick[[g]]) next
                    candidate <- advance_pick(games, pick, g, team)
                    if (entry_key(games, candidate) %in% used) next
                    value <- expected_points_of_picks(games, candidate)
                    if (value > best_value) {
                        best <- candidate
                        best_value <- value
                    }
                }
            }
        }
        if (is.null(best)) {
            stop_with_message(sprintf("Only %d distinct brackets could be built; %d were requested", length(set), n_total))
        }
        set[[length(set) + 1L]] <- best
    }
    set
}

#' Search for the set of entries with the highest expected best score
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Selection tournaments x games winner matrix.
#' @param starts List of starting sets, each a list of pick vectors with
#'   distinct [entry_key()]s and the same size.
#' @param weights Optional tournament weights.
#' @param moves_per_entry Move budget per entry and start.
#' @param tolerance Smallest gain that counts as an improvement.
#'
#' @return A list with the best `set` (canonical order), its `value` on the
#'   selection tournaments, and `starts`, a tibble with each start's initial and
#'   final value, moves and whether it converged.
#' @keywords internal
search_entry_set <- function(games, outcomes, starts, weights = NULL, moves_per_entry = 200L, tolerance = 1e-9) {
    hits <- outcome_hits(outcomes)
    runs <- lapply(starts, function(start) {
        set <- canonical_set(games, start)
        keys <- vapply(set, function(pick) entry_key(games, pick), character(1))
        if (anyDuplicated(keys)) stop_with_message("Starting entries must have different picks")
        scores <- lapply(set, function(pick) score_picks_on_outcomes(games, outcomes, pick))
        initial <- expected_set_best(scores, weights)
        moves <- 0L
        budget <- moves_per_entry * length(set)
        converged <- FALSE
        repeat {
            improved <- FALSE
            exhausted <- FALSE
            for (i in seq_along(set)) {
                others <- scores[-i]
                others_max <- if (length(others)) do.call(pmax, unname(others)) else numeric(nrow(outcomes))
                step <- best_set_move(games, hits, set[[i]], scores[[i]], others_max, weights)
                if (step$gain < tolerance) next
                if (moves >= budget) {
                    exhausted <- TRUE
                    break
                }
                set[[i]] <- step$pick
                scores[[i]] <- step$score
                moves <- moves + 1L
                improved <- TRUE
            }
            if (exhausted) break
            if (!improved) {
                converged <- TRUE
                break
            }
        }
        list(set = canonical_set(games, set), value = expected_set_best(scores, weights), initial = initial,
            moves = moves, converged = converged)
    })
    values <- vapply(runs, `[[`, numeric(1), "value")
    best <- which(values == max(values))[[1]]
    list(
        set = runs[[best]]$set,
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

#' Starting sets for a count
#'
#' The v1.0 entries followed by distinct fillers. For two entries without
#' fixed ones, also the best brackets for pairs of the leading champions, as in
#' [joint_entry_starts()].
#'
#' @param tree Annotated tree with best values.
#' @param games Games from the same tree.
#' @param baseline List of v1.0 pick vectors in entry order.
#' @param count Number of entries to choose.
#' @return A list of starting sets (lists of `count` pick vectors).
#' @keywords internal
entry_set_starts <- function(tree, games, baseline, count) {
    starts <- list(extend_entry_set(games, baseline[seq_len(min(count, length(baseline)))], count))
    if (count == 2L && length(baseline) >= 2L) {
        pairs <- joint_entry_starts(tree, games, lapply(baseline[1:2], function(pick) vector_to_picks(games, pick)))
        starts <- c(starts, pairs)
    }
    keys <- vapply(starts, function(set) paste(sort(vapply(set, function(p) entry_key(games, p), character(1))), collapse = "|"), character(1))
    starts[!duplicated(keys)]
}

#' Choose a requested number of entries together
#'
#' For one entry this is the bracket with the highest expected points, with no
#' champion margin or popularity tie-break. For more it searches for the set
#' with the highest expected best score on shared simulated tournaments.
#'
#' @param tree Annotated tree with best values (the `tree` attribute of
#'   [generate_pool_entries()]).
#' @param baseline_picks List of v1.0 pick tibbles in entry order (the best
#'   bracket for each leading champion), at least one.
#' @param teams_by_name Named list of one-row team tibbles.
#' @param model_results A fitted matchup-model bundle.
#' @param draws Number of posterior draws (as used for the tree).
#' @param round_weights Named points per round.
#' @param count Number of entries, a positive whole number.
#' @param selection_sims,evaluation_sims Tournaments simulated for choosing and
#'   for evaluating the set.
#' @param selection_seed,evaluation_seed Seeds for the two simulation sets.
#' @param evaluation_posterior_seed Posterior subsample seed for evaluation.
#' @param moves_per_entry Move budget per entry and start.
#'
#' @return A list with `entries` (`count` rows in the [choose_pool_entries()]
#'   shape, ordered by expected points), `comparison` (on the evaluation
#'   tournaments against the v1.0 entries extended with distinct fillers),
#'   `search`, `selection_value`, `selection` (the selection tournaments), the
#'   pick `vectors`, `games` and `budget`.
#' @keywords internal
choose_entry_set <- function(tree, baseline_picks, teams_by_name, model_results, draws,
                             round_weights = default_round_weights(), count = 2L,
                             selection_sims = 4000L, evaluation_sims = 20000L,
                             selection_seed = 9101L, evaluation_seed = 9102L,
                             evaluation_posterior_seed = bracket_posterior_seed + 1L,
                             moves_per_entry = 200L) {
    if (!is.numeric(count) || length(count) != 1L || is.na(count) || count < 1L || count != floor(count)) {
        stop_with_message("The entry count must be a positive whole number")
    }
    if (length(baseline_picks) < 1L) stop_with_message("Entry sets need at least one v1.0 entry")
    games <- flatten_bracket_games(tree, round_weights)
    possible <- count_distinct_brackets(games)
    if (count > possible) {
        stop_with_message(sprintf("%d entries were requested but only %.0f distinct brackets exist", count, possible))
    }
    started <- Sys.time()
    selection <- simulate_tournament_outcomes(games, teams_by_name, model_results, draws, selection_sims, selection_seed)
    evaluation <- simulate_tournament_outcomes(games, teams_by_name, model_results, draws, evaluation_sims,
        evaluation_seed, posterior_seed = evaluation_posterior_seed)
    baseline <- lapply(baseline_picks, function(picks) picks_to_vector(games, picks))
    v1 <- extend_entry_set(games, baseline[seq_len(min(count, length(baseline)))], count)
    if (count == 1L) {
        best <- picks_to_vector(games, collect_best_picks(tree, names(which.max(tree$best_value))))
        found <- list(set = list(best), value = mean(score_picks_on_outcomes(games, selection, best)),
            starts = tibble::tibble(start = 1L, initial_value = NA_real_, final_value = NA_real_, moves = 0L, converged = TRUE))
    } else {
        found <- search_entry_set(games, selection, entry_set_starts(tree, games, baseline, count), moves_per_entry = moves_per_entry)
    }
    if (anyDuplicated(vapply(found$set, function(pick) entry_key(games, pick), character(1))) || length(found$set) != count) {
        stop_with_message("The search returned fewer distinct brackets than requested")
    }
    points <- vapply(found$set, function(pick) expected_points_of_picks(games, pick), numeric(1))
    ordered <- order(-points)
    pick_set <- found$set[ordered]
    points <- points[ordered]
    list(
        entries = tibble::tibble(
            entry = seq_len(count),
            champion = games$teams[vapply(pick_set, function(pick) pick[[length(pick)]], integer(1))],
            expected_score = points,
            cost_vs_best = max(tree$best_value) - points,
            picks = lapply(pick_set, function(pick) vector_to_picks(games, pick))
        ),
        vectors = pick_set,
        comparison = compare_entry_pairs(games, evaluation, pick_set, v1),
        search = found$starts,
        selection_value = found$value,
        selection = selection,
        games = games,
        budget = list(selection_sims = selection_sims, evaluation_sims = evaluation_sims, draws = draws,
            count = count, moves_per_entry = moves_per_entry,
            seconds = as.numeric(difftime(Sys.time(), started, units = "secs")), proven_optimal = FALSE)
    )
}

#' Dashboard payload for the entry set
#'
#' The app chooses any count itself from the shared simulated tournaments, so the
#' payload carries those tournaments and the default set.
#'
#' @param chosen Result of [choose_entry_set()].
#'
#' @return A list with `games` (the 63 scored game ids), `teams` (names, indexed
#'   from 1 as in `simulations`), `simulations` (`n`, and `winners`: base64 of one
#'   byte per scored game per tournament, tournament by tournament, holding the
#'   index of the winning team) and the default `entries` (`champion`,
#'   `expected_score`, `picks` aligned with `games`), plus `expected_best` and
#'   `v1_expected_best` on independent evaluation tournaments.
#' @keywords internal
build_entry_sets_payload <- function(chosen) {
    games <- chosen$games
    scored <- which(games$round != "First Four")
    ids <- games$id[scored]
    if (anyNA(ids)) stop_with_message("Every scored game needs a dashboard id")
    if (length(games$teams) > 255L) stop_with_message("The simulated tournaments hold at most 255 teams")
    winners <- chosen$selection[, scored, drop = FALSE]
    list(
        default_count = nrow(chosen$entries),
        games = I(ids),
        teams = I(games$teams),
        simulations = list(n = nrow(winners), winners = jsonlite::base64_enc(as.raw(t(winners)))),
        expected_best = chosen$comparison$proposed_best,
        v1_expected_best = chosen$comparison$baseline_best,
        entries = lapply(seq_len(nrow(chosen$entries)), function(i) {
            list(
                champion = chosen$entries$champion[[i]],
                expected_score = chosen$entries$expected_score[[i]],
                picks = I(games$teams[chosen$vectors[[i]]][scored])
            )
        })
    )
}

#' Generate the configured pool entries
#'
#' With `selection = "expected_score"` this is [generate_pool_entries()]. With
#' `"best_of_set"` it chooses the configured count together and attaches the
#' `entry_sets` payload that lets the dashboard choose any other count.
#'
#' @param all_teams A current-year team feature table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws.
#' @param actual_play_in_results Optional completed current-year play-in games.
#' @param pool_settings Settings from [resolve_pool_settings()].
#' @param ... Passed to `choose_entry_set()` (simulation counts and seeds).
#'
#' @return Candidate bundles as from [generate_pool_entries()].
#' @export
generate_configured_entries <- function(all_teams, model_results, draws = 1000, actual_play_in_results = NULL,
                                        pool_settings = resolve_pool_settings(list()), ...) {
    snapshot <- pool_settings$public_snapshot
    if (!is.null(snapshot) && !(identical(pool_settings$selection, "best_of_set") &&
        pool_settings$entries == 2L && pool_settings$champion_margin_points == 1 &&
        isTRUE(all.equal(pool_settings$round_points, default_round_weights())))) {
        stop_with_message("Pool options require two best-of-set entries, standard scoring and margin 1")
    }
    if (identical(pool_settings$selection, "expected_score")) {
        return(generate_pool_entries(all_teams, model_results, draws, actual_play_in_results,
            n_entries = pool_settings$entries, round_weights = pool_settings$round_points,
            champion_margin = pool_settings$champion_margin_points))
    }
    prepared <- prepare_pool_tree(all_teams, model_results, draws, actual_play_in_results, pool_settings$round_points)
    # Enough v1.0 entries to start from, as many as there are champions.
    baseline <- choose_pool_entries(prepared$tree, all_teams, n_entries = pool_settings$entries,
        champion_margin = pool_settings$champion_margin_points)
    chosen <- choose_entry_set(prepared$tree, baseline$picks, prepared$teams_by_name, model_results, prepared$draws,
        pool_settings$round_points, count = pool_settings$entries, selection_sims = pool_settings$simulations, ...)
    candidates <- build_pool_candidate_brackets(chosen$entries, all_teams, model_results, prepared$draws, actual_play_in_results)
    for (i in seq_along(candidates)) {
        candidates[[i]]$type <- "best_of_set"
        candidates[[i]]$diff_summary <- if (length(candidates) == 1L) {
            sprintf("Highest expected pool score (%.1f points).", chosen$entries$expected_score[[i]])
        } else {
            sprintf("One of %d brackets chosen together for the best score (%.1f expected points).",
                length(candidates), chosen$entries$expected_score[[i]])
        }
        candidates[[i]]$path_support_label <- "Chosen by expected pool score."
    }
    attr(candidates, "tree") <- prepared$tree
    sets <- build_entry_sets_payload(chosen)
    if (!is.null(snapshot)) {
        options <- build_pool_options(snapshot, as.integer(unique(as.character(all_teams$Year))),
            chosen$games, chosen$vectors, baseline$picks, prepared$teams_by_name, model_results, prepared$draws)
        sets[names(options)] <- options
    }
    attr(candidates, "entry_sets") <- sets
    attr(candidates, "entry_set_search") <- list(budget = chosen$budget, search = chosen$search)
    candidates
}
