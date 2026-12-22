#' Paired pool-size simulation for #96
#'
#' Shared by the research study and optional dashboard pool selection.
#'
#' Opponents are people with two brackets each. Every opponent's two brackets
#' come from team-by-round pick shares through [draw_public_brackets()], driven
#' by uniform draws:
#'
#' - **Within a person:** each game's draw for the second bracket reuses the
#'   first bracket's draw with probability `reuse` (owner choice 0.5; 0, 0.8 and
#'   1 as checks). Reuse is the chance of sharing a draw, not the share of
#'   matching picks: independent draws can still pick the same team. Actual
#'   champion and pick agreement are reported separately by [entry_overlap()].
#' - **Within a pool (herding stress):** each person's first-bracket draw for a
#'   game is replaced by one draw common to the whole pool with probability
#'   `herd`. Each bracket keeps every share on average over pools, but within one
#'   pool people lean toward the same teams. The second bracket's fresh draws
#'   are herded the same way.
#' - **Forced different champions (stress):** a second bracket that repeats the
#'   first bracket's champion is redrawn with fresh draws until it differs.
#' - **Competitor mix (stress):** each person is one of several types, each with
#'   its own share set, assigned with probabilities `mix`.
#'
#' Opponent fields for pools of 10, 50 and 500 people are nested: the first 9
#' opponents of the 500-person pool form the 10-person pool. Every strategy and
#' pool size is scored on the same tournaments and the same fields. Pairs are
#' chosen on selection tournaments and fields and scored on separate evaluation
#' tournaments and fields drawn with different seeds.

#' A seed for one random stream, checked
#' @param seed A single whole number within the integer range; `1`, `1L` and
#'   `1.0` are the same seed.
#' @return The seed as an integer.
#' @keywords internal
check_stream_seed <- function(seed) {
    if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed != round(seed) ||
        abs(seed) > .Machine$integer.max) {
        stop_with_message("Each seed must be one whole number within the integer range")
    }
    as.integer(seed)
}

#' Fingerprint of an R object, attributes included
#' @param x Any object.
#' @return An MD5 string of its uncompressed serialization.
#' @keywords internal
object_fingerprint <- function(x) {
    file <- tempfile()
    on.exit(unlink(file))
    saveRDS(x, file, compress = FALSE)
    unname(tools::md5sum(file))
}

#' Simulate tournaments for the pool study and record their stream
#'
#' Wraps [simulate_tournament_outcomes()] and attaches a `pool_stream`
#' attribute with the outcome seed, the posterior subsample seed, the row count
#' and a fingerprint of the matrix. Editing, extending or subsetting the matrix
#' afterwards removes or invalidates the record (see [outcome_stream()]).
#' @inheritParams simulate_tournament_outcomes
#' @return The tournaments x games winner matrix with its stream record.
#' @keywords internal
simulate_study_outcomes <- function(games, teams_by_name, model_results, draws, n_sims, seed,
                                    posterior_seed = bracket_posterior_seed) {
    seed <- check_stream_seed(seed)
    posterior_seed <- check_stream_seed(posterior_seed)
    outcomes <- simulate_tournament_outcomes(games, teams_by_name, model_results, draws, n_sims, seed,
        posterior_seed = posterior_seed)
    attr(outcomes, "pool_stream") <- list(seed = seed, posterior_seed = posterior_seed, rows = nrow(outcomes),
        field = object_fingerprint(games),
        fingerprint = object_fingerprint(unclass(outcomes)))
    outcomes
}

#' The verified stream record of a study outcome matrix
#' @param outcomes A matrix, ideally from [simulate_study_outcomes()].
#' @return The stream record, or `NULL` when it is missing or no longer matches
#'   the matrix.
#' @keywords internal
outcome_stream <- function(outcomes) {
    stream <- attr(outcomes, "pool_stream")
    if (is.null(stream)) return(NULL)
    bare <- outcomes
    attr(bare, "pool_stream") <- NULL
    if (!identical(stream$rows, nrow(outcomes)) || !identical(stream$fingerprint, object_fingerprint(unclass(bare)))) {
        return(NULL)
    }
    stream
}

#' Two-sided empirical Bernstein interval for a mean
#'
#' Maurer and Pontil (2009), Theorem 4: for n >= 2 independent, identically
#' distributed values in [0, 1], with probability at least 1 - delta the mean
#' exceeds the sample mean minus sqrt(2 V ln(2 / delta) / n) +
#' 7 ln(2 / delta) / (3 (n - 1)), where V is the sample variance (denominator
#' n - 1). Rescaling values in [a, b] by the width w = b - a multiplies the
#' radius by w, so for paired credit differences in [-1, 1] the radius is
#' sqrt(2 V ln(2 / delta) / n) + 14 ln(2 / delta) / (3 (n - 1)). Each tail
#' holds with probability at least 1 - delta; the endpoints are clipped to the
#' range.
#'
#' @param x Values in `range`, from independent draws with a fixed n.
#' @param delta Error probability for each tail.
#' @param range Known bounds of the values.
#' @return A named vector: `lower`, `upper` and `radius`.
#' @keywords internal
empirical_bernstein_interval <- function(x, delta, range = c(-1, 1)) {
    n <- length(x)
    if (n < 2L || anyNA(x) || any(x < range[[1]] | x > range[[2]])) {
        stop_with_message("The bound needs at least two values inside the known range")
    }
    if (!is.numeric(delta) || length(delta) != 1L || !(delta > 0 && delta < 1)) {
        stop_with_message("The error probability must be between 0 and 1")
    }
    log_term <- log(2 / delta)
    width <- range[[2]] - range[[1]]
    radius <- sqrt(2 * stats::var(x) * log_term / n) + 7 * width * log_term / (3 * (n - 1))
    c(lower = max(range[[1]], mean(x) - radius), upper = min(range[[2]], mean(x) + radius), radius = radius)
}

#' Per-tail error for the agreed decision: 5% split over three sizes and two tails
#' @return 0.05 / 6.
#' @keywords internal
pool_decision_delta <- function() 0.05 / 6

#' Opponent shares for the agreed person types, checked
#' @param games Games from [flatten_bracket_games()].
#' @param types Named list of share sets (see [check_pick_shares()]).
#' @param mix Probability of each type, named like `types`; `NULL` for one type.
#' @return A list with `types` and `mix` (summing to one).
#' @keywords internal
check_person_types <- function(games, types, mix = NULL) {
    if (!is.list(types) || !length(types) || is.null(names(types)) || any(names(types) == "") ||
        anyDuplicated(names(types))) {
        stop_with_message("Person types need unique names")
    }
    for (shares in types) check_pick_shares(games, shares)
    if (is.null(mix)) {
        if (length(types) != 1L) stop_with_message("A mix is needed for more than one person type")
        mix <- stats::setNames(1, names(types))
    }
    if (!setequal(names(mix), names(types)) || anyNA(mix) || any(mix < 0) || abs(sum(mix) - 1) > 1e-9) {
        stop_with_message("The type mix needs one nonnegative probability per type, summing to one")
    }
    list(types = types, mix = mix[names(types)])
}

#' How often a person's two brackets agree
#'
#' @param games Games from [flatten_bracket_games()].
#' @param first,second People x games pick matrices.
#' @return A one-row tibble: `champion`, the share of people whose two brackets
#'   name the same champion, and `picks`, the share of scored games (after the
#'   Opening Round) where the two brackets pick the same team.
#' @keywords internal
entry_overlap <- function(games, first, second) {
    if (!identical(dim(first), dim(second)) || ncol(first) != length(games$round)) {
        stop_with_message("Both brackets need one row per person and one column per game")
    }
    scored <- games$round != "First Four"
    root <- length(games$round)
    tibble::tibble(people = nrow(first), champion = mean(first[, root] == second[, root]),
        picks = mean(first[, scored] == second[, scored]))
}

#' A person's two brackets from given uniform draws
#'
#' @param games,shares As in [check_pick_shares()].
#' @param first People x games uniforms for the first bracket.
#' @param fresh People x games uniforms used by the second bracket where it does
#'   not reuse the first bracket's draw.
#' @param shared People x games logical: reuse the first bracket's draw.
#' @param distinct_champions Redraw a second bracket that repeats the first
#'   bracket's champion, using `redraw()` for fresh uniforms, until it differs.
#' @param redraw Function of a row count returning that many rows of uniforms.
#' @param max_tries Redraw limit before refusing.
#' @param plan [public_draw_plan()] for these games and shares.
#' @return A list with `first` and `second` pick matrices.
#' @keywords internal
entry_pair_from_uniforms <- function(games, shares, first, fresh, shared, distinct_champions = FALSE,
                                     redraw = NULL, max_tries = 200L,
                                     plan = public_draw_plan(games, shares)) {
    picks_first <- draw_public_brackets(games, shares, first, plan)
    fresh[shared] <- first[shared]
    picks_second <- draw_public_brackets(games, shares, fresh, plan)
    if (distinct_champions) {
        root <- length(games$round)
        tries <- 0L
        repeat {
            same <- which(picks_second[, root] == picks_first[, root])
            if (!length(same)) break
            tries <- tries + 1L
            if (tries > max_tries) {
                stop_with_message("Could not draw a different champion; check the championship shares")
            }
            picks_second[same, ] <- draw_public_brackets(games, shares, redraw(length(same)), plan)
        }
    }
    list(first = picks_first, second = picks_second)
}

#' Simulate opponents' scores in nested pools on given tournaments
#'
#' One opponent per replicate at a time: each opponent slot holds a different
#' simulated person in every tournament replicate, so the field changes with
#' the tournament. Only scores are kept.
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Tournaments x games winner matrix.
#' @param types,mix See [check_person_types()].
#' @param opponents Opponent people per pool (the largest pool size minus us).
#' @param reuse Chance that a game's draw is shared by a person's two brackets.
#' @param herd Chance that a person's draw for a game is the pool's common draw.
#' @param distinct_champions Force each person's two champions to differ.
#' @param seed Random seed.
#' @return A list with `scores` (tournaments x 2 * opponents integer matrix,
#'   each person's two brackets in adjacent columns), `owners`, `overlap`
#'   (from [entry_overlap()] over all simulated people) and `rates` (simulated
#'   team-by-round rates across both brackets of every person, by type, next to
#'   the share), `settings` (the values this call used, including the
#'   checked mix and type shares and the seed) and `realized` (the share of
#'   draws actually reused within a person and taken from the pool's common
#'   draw, and the number of draws per bracket position).
#' @keywords internal
simulate_opponent_scores <- function(games, outcomes, types, mix = NULL, opponents, reuse, herd = 0,
                                     distinct_champions = FALSE, seed) {
    checked <- check_person_types(games, types, mix)
    seed <- check_stream_seed(seed)
    for (value in c(reuse, herd)) {
        if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0 || value > 1) {
            stop_with_message("Draw-sharing probabilities must be between 0 and 1")
        }
    }
    if (!is.matrix(outcomes) || ncol(outcomes) != length(games$round) || !nrow(outcomes)) {
        stop_with_message("Outcomes need one row per tournament and one column per game")
    }
    n <- nrow(outcomes)
    n_games <- length(games$round)
    type_names <- names(checked$types)
    hits <- array(0, c(length(type_names), n_games, length(games$teams)))
    people_by_type <- stats::setNames(numeric(length(type_names)), type_names)
    agree_champion <- 0
    agree_picks <- 0
    scored <- games$round != "First Four"
    root <- n_games
    scores <- matrix(0L, n, 2L * opponents)
    pooled_cells <- 0
    shared_cells <- 0
    uniform <- function(rows) matrix(stats::runif(rows * n_games), rows, n_games)
    plans <- lapply(checked$types, function(shares) public_draw_plan(games, shares))
    withr::with_seed(seed, {
        common <- uniform(n)
        for (j in seq_len(opponents)) {
            type <- sample(type_names, n, replace = TRUE, prob = checked$mix)
            first <- uniform(n)
            pooled <- matrix(stats::runif(n * n_games) < herd, n, n_games)
            first[pooled] <- common[pooled]
            pooled_cells <- pooled_cells + sum(pooled)
            fresh <- uniform(n)
            pooled <- matrix(stats::runif(n * n_games) < herd, n, n_games)
            fresh[pooled] <- common[pooled]
            pooled_cells <- pooled_cells + sum(pooled)
            shared <- matrix(stats::runif(n * n_games) < reuse, n, n_games)
            shared_cells <- shared_cells + sum(shared)
            pair <- list(first = matrix(0L, n, n_games), second = matrix(0L, n, n_games))
            for (t in seq_along(type_names)) {
                rows <- which(type == type_names[[t]])
                if (!length(rows)) next
                drawn <- entry_pair_from_uniforms(games, checked$types[[t]], first[rows, , drop = FALSE],
                    fresh[rows, , drop = FALSE], shared[rows, , drop = FALSE], distinct_champions, uniform,
                    plan = plans[[t]])
                pair$first[rows, ] <- drawn$first
                pair$second[rows, ] <- drawn$second
                people_by_type[[t]] <- people_by_type[[t]] + length(rows)
                for (g in seq_len(n_games)) {
                    counts <- tabulate(c(drawn$first[, g], drawn$second[, g]), length(games$teams))
                    hits[t, g, ] <- hits[t, g, ] + counts
                }
            }
            agree_champion <- agree_champion + sum(pair$first[, root] == pair$second[, root])
            agree_picks <- agree_picks + sum(pair$first[, scored] == pair$second[, scored])
            scores[, 2L * j - 1L] <- as.integer(round((pair$first == outcomes) %*% games$weight))
            scores[, 2L * j] <- as.integer(round((pair$second == outcomes) %*% games$weight))
        }
    })
    rates <- do.call(rbind, lapply(seq_along(type_names), function(t) {
        do.call(rbind, lapply(seq_len(n_games), function(g) {
            teams <- games$eligible[[g]]
            tibble::tibble(type = type_names[[t]], game = g, round = games$round[[g]], team = games$teams[teams],
                share = checked$types[[t]][[g]], brackets = 2 * people_by_type[[t]],
                rate = hits[t, g, teams] / pmax(2 * people_by_type[[t]], 1))
        }))
    }))
    total <- n * opponents
    list(scores = scores, owners = rep(paste0("p", seq_len(opponents)), each = 2L),
        overlap = tibble::tibble(people = total, champion = agree_champion / total,
            picks = agree_picks / (total * sum(scored))),
        rates = rates,
        settings = list(reuse = reuse, herd = herd, distinct_champions = isTRUE(distinct_champions),
            mix = checked$mix, types = checked$types, seed = seed),
        realized = c(reuse = shared_cells / (total * n_games), herd = pooled_cells / (2 * total * n_games),
            draws = total * n_games))
}

#' Opponent summaries for each nested pool size
#' @param opponent Result of [simulate_opponent_scores()].
#' @param people Pool sizes in people, including us.
#' @return A named list of [pool_field_summary()] results, one per pool size,
#'   each also holding the opponents' `scores`.
#' @keywords internal
nested_pool_fields <- function(opponent, people) {
    needed <- 2L * (people - 1L)
    if (any(people < 2L) || any(needed > ncol(opponent$scores))) {
        stop_with_message("Each pool needs at least one and at most the simulated number of opponents")
    }
    fields <- lapply(needed, function(k) {
        field <- pool_field_summary(opponent$scores[, seq_len(k), drop = FALSE], opponent$owners[seq_len(k)])
        field$scores <- opponent$scores[, seq_len(k), drop = FALSE]
        field
    })
    stats::setNames(fields, names(people) %||% as.character(people))
}

#' Our credit per tournament from our two score vectors (unchecked, for search)
#' @param a,b Our two brackets' points per tournament.
#' @param field A [pool_field_summary()] result.
#' @return Credit per tournament, as in [summary_credit()].
#' @keywords internal
pair_credit <- function(a, b, field) {
    best <- pmax(a, b)
    at_best <- (a == best) + (b == best)
    ifelse(best > field$top, 1, ifelse(best == field$top, at_best / (at_best + field$count), 0))
}

#' Search for the pair with the highest expected first-place credit
#'
#' Steepest ascent over single-bracket moves ([advance_pick()]), as in
#' [search_joint_entries()], but the objective is mean [summary_credit()]
#' against one opponent field. Our two brackets may share a champion but must
#' differ in their scored picks ([entry_key()]). Credit is a step function, so
#' many moves tie; ties keep the current pair.
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Selection tournaments x games winner matrix.
#' @param field Opponent summary on the same tournaments.
#' @param starts List of starting pairs (two pick vectors each).
#' @param weights Optional tournament weights.
#' @param max_moves Move budget per start.
#' @param tolerance Smallest gain that counts.
#' @return A list with `pair`, its `value` and per-start diagnostics `starts`.
#' @keywords internal
search_credit_pair <- function(games, outcomes, field, starts, weights = NULL, max_moves = 200L,
                               tolerance = 1e-9) {
    hits <- outcome_hits(outcomes)
    value_of <- function(a, b) mean_best(pair_credit(a, b, field), weights)
    runs <- lapply(starts, function(pair) {
        pair <- canonical_pair(pair)
        if (identical(entry_key(games, pair[[1]]), entry_key(games, pair[[2]]))) {
            stop_with_message("Starting brackets must differ")
        }
        scores <- lapply(pair, function(pick) score_picks_on_outcomes(games, outcomes, pick))
        current <- initial <- value_of(scores[[1]], scores[[2]])
        moves <- 0L
        converged <- FALSE
        repeat {
            best <- list(gain = tolerance)
            for (side in 1:2) {
                pick <- pair[[side]]
                other_key <- entry_key(games, pair[[3L - side]])
                for (g in seq_along(pick)) {
                    for (team in games$eligible[[g]]) {
                        if (team == pick[[g]]) next
                        candidate <- advance_pick(games, pick, g, team)
                        changed <- which(candidate != pick & games$weight != 0)
                        if (!length(changed) || identical(entry_key(games, candidate), other_key)) next
                        new_score <- scores[[side]]
                        for (k in changed) {
                            new_score <- new_score + games$weight[[k]] * (hits(k, candidate[[k]]) - hits(k, pick[[k]]))
                        }
                        value <- if (side == 1L) value_of(new_score, scores[[2]]) else value_of(scores[[1]], new_score)
                        if (value - current > best$gain) {
                            best <- list(gain = value - current, side = side, pick = candidate, score = new_score)
                        }
                    }
                }
            }
            if (is.null(best$side)) {
                converged <- TRUE
                break
            }
            if (moves >= max_moves) break
            pair[[best$side]] <- best$pick
            scores[[best$side]] <- best$score
            current <- current + best$gain
            moves <- moves + 1L
        }
        list(pair = pair, value = value_of(scores[[1]], scores[[2]]), initial = initial, moves = moves,
            converged = converged)
    })
    values <- vapply(runs, `[[`, numeric(1), "value")
    best <- which(values == max(values))[[1]]
    list(pair = runs[[best]]$pair, value = values[[best]],
        starts = tibble::tibble(start = names(starts) %||% as.character(seq_along(starts)),
            initial_value = vapply(runs, `[[`, numeric(1), "initial"), final_value = values,
            moves = vapply(runs, `[[`, integer(1), "moves"), converged = vapply(runs, `[[`, logical(1), "converged")))
}

#' The most popular bracket for each of the two most popular champions
#'
#' The champion comes from the championship shares, then in each game the side
#' the winner did not come from takes its most likely team under
#' [other_side_probabilities()]. Ties (to 12 decimal places) go to the lower team id.
#'
#' @param games,shares As in [check_pick_shares()].
#' @return A list of two pick vectors with different champions.
#' @keywords internal
public_favorite_pair <- function(games, shares) {
    check_pick_shares(games, shares)
    root <- length(games$round)
    champions <- games$eligible[[root]][order(-round(shares[[root]], 12), games$eligible[[root]])][1:2]
    lapply(champions, function(champion) {
        pick <- integer(root)
        pick[[root]] <- champion
        for (g in rev(seq_len(root))) {
            for (child in c(games$left[[g]], games$right[[g]])) {
                if (child == 0L) next
                if (pick[[g]] %in% games$eligible[[child]]) {
                    pick[[child]] <- pick[[g]]
                } else {
                    q <- other_side_probabilities(games, shares, g, child)
                    pick[[child]] <- games$eligible[[child]][order(-round(q, 12), games$eligible[[child]])][[1]]
                }
            }
        }
        pick
    })
}

#' Compare strategies' first-place credit on shared tournaments and fields
#'
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Evaluation tournaments x games winner matrix.
#' @param fields Named list of opponent summaries by pool size, from
#'   [nested_pool_fields()] on the same tournaments.
#' @param strategies Named list of pairs; a pair may instead be a named list of
#'   pairs by pool size (the proposed pair is chosen per pool size).
#' @param baseline Strategy name used for paired differences.
#' @return A tibble per pool size and strategy: people, mean credit and its
#'   Monte Carlo standard error, the even share 1 / people, mean better score,
#'   mean percentile of the better bracket among opponents' brackets (ties count
#'   half), the paired difference in credit against the baseline with its
#'   normal-approximation 95% interval (descriptive), and `bound_lower` and
#'   `bound_upper`, the empirical Bernstein interval used for the decision
#'   ([empirical_bernstein_interval()] with [pool_decision_delta()] per tail).
#' @keywords internal
compare_pool_strategies <- function(games, outcomes, fields, strategies, baseline) {
    if (!baseline %in% names(strategies)) stop_with_message("The baseline strategy is missing")
    pair_for <- function(strategy, size) if (is.list(strategy[[1]])) strategy[[size]] else strategy
    rows <- lapply(names(fields), function(size) {
        field <- fields[[size]]
        people <- ncol(field$scores) / 2L + 1L
        per <- lapply(strategies, function(strategy) {
            pair <- pair_for(strategy, size)
            if (is.null(pair)) stop_with_message(sprintf("A strategy has no pair for pool size %s", size))
            ours <- pool_entry_scores(games, outcomes, pair)
            best <- pmax(ours[, 1], ours[, 2])
            list(credit = summary_credit(ours, field), best = best,
                percentile = (rowSums(field$scores < best) + 0.5 * rowSums(field$scores == best)) / ncol(field$scores))
        })
        reference <- per[[baseline]]$credit
        n <- length(reference)
        bound <- function(d) {
            if (n < 2L) return(c(lower = NA_real_, upper = NA_real_))
            empirical_bernstein_interval(d, pool_decision_delta())
        }
        tibble::tibble(
            pool = size, people = people, strategy = names(strategies), tournaments = n,
            credit = unname(vapply(per, function(x) mean(x$credit), numeric(1))),
            credit_se = unname(vapply(per, function(x) stats::sd(x$credit) / sqrt(n), numeric(1))),
            even_share = 1 / people,
            best_score = unname(vapply(per, function(x) mean(x$best), numeric(1))),
            percentile = unname(vapply(per, function(x) mean(x$percentile), numeric(1))),
            difference = unname(vapply(per, function(x) mean(x$credit - reference), numeric(1))),
            difference_se = unname(vapply(per, function(x) stats::sd(x$credit - reference) / sqrt(n), numeric(1))),
            bound_lower = unname(vapply(per, function(x) bound(x$credit - reference)[["lower"]], numeric(1))),
            bound_upper = unname(vapply(per, function(x) bound(x$credit - reference)[["upper"]], numeric(1)))
        ) %>%
            dplyr::mutate(difference_lower = difference - 1.96 * difference_se,
                difference_upper = difference + 1.96 * difference_se)
    })
    do.call(rbind, rows)
}

#' The agreed decision rule on a results table, without provenance checks
#'
#' At each pool size the rule holds when the decision interval's lower end
#' (`bound_lower`) is above zero in the main scenario and the mean difference is
#' nonnegative in every stress scenario. The rule needs the main row and every
#' required stress row, each with values; otherwise `rule` is `NA` and `missing`
#' names the absent settings. Stress rows beyond the required ones also count.
#' A setting repeated for one pool size and strategy is refused.
#'
#' @param results Rows with `pool`, `people`, `strategy`, `scenario`,
#'   `difference` and `bound_lower`.
#' @param main Name of the main scenario.
#' @param required Stress scenarios that must be present.
#' @return A tibble per pool size and strategy with `main_lower`,
#'   `worst_stress_difference`, `missing` and `rule`.
#' @keywords internal
pool_rule_summary <- function(results, main = "main", required = setdiff(names(approved_pool_scenarios()), "main")) {
    required <- setdiff(required, main)
    if (!length(required)) stop_with_message("A claim needs at least one stress scenario")
    if (anyDuplicated(results[c("pool", "strategy", "scenario")])) {
        stop_with_message("A scenario appears more than once for a pool size and strategy")
    }
    results %>%
        dplyr::group_by(pool, people, strategy) %>%
        dplyr::summarise(
            main_lower = if (any(scenario == main)) bound_lower[scenario == main] else NA_real_,
            worst_stress_difference = if (any(scenario != main)) min(difference[scenario != main]) else NA_real_,
            missing = paste(c(setdiff(c(main, required), scenario),
                scenario[is.na(difference) | (scenario == main & is.na(bound_lower))]), collapse = ","),
            .groups = "drop") %>%
        dplyr::mutate(rule = dplyr::if_else(missing == "", main_lower > 0 & worst_stress_difference >= 0, NA))
}

#' The resolved values of a scenario, for comparing what ran with what was approved
#' @param scenario A scenario list, or the `settings` returned by
#'   [simulate_opponent_scores()].
#' @param type_names Person type names, in order.
#' @return A list of `reuse`, `herd`, `distinct_champions` and `mix`.
#' @keywords internal
resolved_scenario <- function(scenario, type_names) {
    mix <- scenario$mix %||% stats::setNames(as.numeric(type_names == type_names[[1]]), type_names)
    list(reuse = as.numeric(scenario$reuse), herd = as.numeric(scenario$herd %||% 0),
        distinct_champions = isTRUE(scenario$distinct_champions),
        mix = stats::setNames(as.numeric(mix[type_names]), type_names))
}

#' Reasons a study run cannot receive a verdict
#'
#' @param study Result of [run_pool_study()].
#' @param baseline Strategy the decision compares against.
#' @return Character reasons; empty when the run qualifies.
#' @keywords internal
pool_verdict_blockers <- function(study, baseline = "current_app") {
    if (!inherits(study, "pool_study")) return("not a run_pool_study result; exploratory only")
    run <- study$provenance
    results <- study$results
    reasons <- character()
    if (!identical(study$public_input$snapshot_sha256, approved_public_snapshot()) ||
        !identical(run$input_record, pool_input_record(study))) {
        reasons <- c(reasons, "unverified public inputs or reference pair")
    }
    if (!identical(baseline, "current_app")) reasons <- c(reasons, "only current_app is a valid baseline")
    if (!identical(object_fingerprint(results), run$results_fingerprint)) {
        reasons <- c(reasons, "results changed after the run")
    }
    if (any(results$run_id != run$run_id)) reasons <- c(reasons, "rows from another run")
    if (!identical(run$baseline, baseline) || any(results$baseline != baseline)) {
        reasons <- c(reasons, sprintf("baseline is not %s", baseline))
    }
    if (!identical(run$people, pool_credit_plan()$people)) {
        reasons <- c(reasons, "pool sizes differ from 10, 50 and 500 people")
    }
    if (!isTRUE(run$types_approved)) reasons <- c(reasons, "person types differ from the approved generators")
    approved <- approved_pool_scenarios()
    type_names <- names(run$types)
    if (!identical(sort(names(run$settings)), sort(names(approved)))) {
        reasons <- c(reasons, "scenarios differ from the approved set")
    } else {
        wrong <- names(approved)[!vapply(names(approved), function(name) {
            identical(resolved_scenario(run$settings[[name]], type_names), resolved_scenario(approved[[name]], type_names))
        }, logical(1))]
        if (length(wrong)) reasons <- c(reasons, paste("settings differ from the approved values:", paste(wrong, collapse = ",")))
        off <- names(approved)[!vapply(names(approved), function(name) {
            realized <- run$realized[[name]]
            target <- c(reuse = run$settings[[name]]$reuse, herd = run$settings[[name]]$herd)
            n <- c(reuse = realized[["draws"]], herd = 2 * realized[["draws"]])
            all(abs(realized[c("reuse", "herd")] - target) <= 5 * sqrt(target * (1 - target) / n) + 1e-12)
        }, logical(1))]
        if (length(off)) reasons <- c(reasons, paste("realized sharing differs from the setting:", paste(off, collapse = ",")))
    }
    streams <- run$outcome_streams
    if (is.null(streams$selection) || is.null(streams$evaluation)) {
        reasons <- c(reasons, "tournaments lack a generation record from simulate_study_outcomes()")
    } else if (identical(streams$selection$posterior_seed, streams$evaluation$posterior_seed)) {
        reasons <- c(reasons, "selection and evaluation share a posterior subsample seed")
    }
    reasons
}

#' Apply the agreed decision to a study run
#'
#' Only the proposed pair against the current app pair gets a verdict; other
#' strategies are descriptive. At each of the three pool sizes the proposed
#' pair is promising when the empirical Bernstein lower bound on the mean paired
#' difference in first-place credit is above zero in the main scenario (5%
#' error split over three sizes and both tails, so 0.05 / 6 per tail) and the
#' mean difference is nonnegative in all eight approved stress scenarios. The
#' verdict needs a complete, unaltered run of the approved settings and types
#' with recorded, separate tournament streams ([pool_verdict_blockers()]);
#' otherwise `promising` is `NA` and `blocked` says why. Any results table
#' still gets the summary, so exploratory subsets can be read without a claim.
#' The coverage is for the three sizes of one run, not across seasons or other
#' comparisons.
#'
#' @param study Result of [run_pool_study()], or any results table (exploratory).
#' @param decided Strategy that can receive a verdict.
#' @param baseline Strategy it is compared against.
#' @return A tibble per pool size and strategy from [pool_rule_summary()] with
#'   `blocked` and `promising` (`TRUE`, `FALSE` or `NA`).
#' @keywords internal
promising_strategies <- function(study, decided = "proposed", baseline = "current_app") {
    results <- if (inherits(study, "pool_study")) study$results else study
    blocked <- paste(pool_verdict_blockers(study, baseline), collapse = "; ")
    if (!identical(decided, "proposed")) blocked <- "only proposed can receive a verdict"
    summary <- pool_rule_summary(results)
    if (blocked == "" && !setequal(summary$pool[summary$strategy == decided], names(pool_credit_plan()$people))) {
        blocked <- "a pool size is missing for the decided strategy"
    }
    summary %>%
        dplyr::mutate(
            blocked = dplyr::case_when(strategy != decided ~ "descriptive only", missing != "" ~ "incomplete settings",
                TRUE ~ blocked),
            promising = dplyr::if_else(blocked == "", rule, NA))
}

#' Team-by-round shares when every game is a fair coin
#'
#' A team that must win d undecided games to reach and win a game is picked to
#' win it with probability 0.5^d. Decided Opening Round games count as won.
#' @param games Games from [flatten_bracket_games()].
#' @return Shares aligned with `games$eligible`.
#' @keywords internal
coin_flip_shares <- function(games) {
    shares <- vector("list", length(games$round))
    for (g in seq_along(shares)) {
        if (games$resolved[[g]] > 0L) {
            shares[[g]] <- 1
            next
        }
        side <- function(child, team) {
            if (child > 0L) shares[[child]] else rep(1, length(team))
        }
        shares[[g]] <- 0.5 * c(side(games$left[[g]], games$left_team[[g]]),
            side(games$right[[g]], games$right_team[[g]]))
    }
    shares
}

#' The approved competitor types for #96
#'
#' `public` uses the public team-by-round shares. `model` uses the forecast's
#' advancement probabilities (`games$win_prob`), computed before any simulated
#' tournament. `upset_seeker` uses shares halfway between the public shares and
#' [coin_flip_shares()]; an average of two coherent share sets is coherent.
#' @param games Games from [flatten_bracket_games()].
#' @param public Public shares (see [check_pick_shares()]).
#' @return A named list of three share sets.
#' @keywords internal
pool_person_types <- function(games, public) {
    check_pick_shares(games, public)
    coin <- coin_flip_shares(games)
    list(public = public, model = games$win_prob,
        upset_seeker = lapply(seq_along(public), function(g) (public[[g]] + coin[[g]]) / 2))
}

#' The approved scenarios for #96
#'
#' Main: public shares and a 0.5 chance of sharing each draw between a person's
#' two brackets. Stresses, each changing one thing from main: reuse 0, 0.8 and
#' 1; forced different champions; a pool-wide common draw with probability 0.3
#' and, separately, 0.6; and two person mixes without a common draw, half
#' public and half model, and half public and half upset seekers. A person's
#' type holds for both brackets. All settings are hypothetical.
#' @return A named list of scenario settings for [run_pool_study()], with type
#'   names from [pool_person_types()].
#' @keywords internal
approved_pool_scenarios <- function() {
    mix <- function(public, model, upset_seeker) c(public = public, model = model, upset_seeker = upset_seeker)
    list(main = list(reuse = 0.5, mix = mix(1, 0, 0)),
        reuse_0 = list(reuse = 0, mix = mix(1, 0, 0)),
        reuse_0.8 = list(reuse = 0.8, mix = mix(1, 0, 0)),
        reuse_1 = list(reuse = 1, mix = mix(1, 0, 0)),
        different_champions = list(reuse = 0.5, distinct_champions = TRUE, mix = mix(1, 0, 0)),
        herd_0.3 = list(reuse = 0.5, herd = 0.3, mix = mix(1, 0, 0)),
        herd_0.6 = list(reuse = 0.5, herd = 0.6, mix = mix(1, 0, 0)),
        mix_model = list(reuse = 0.5, mix = mix(0.5, 0.5, 0)),
        mix_upset = list(reuse = 0.5, mix = mix(0.5, 0, 0.5)))
}

#' Run the paired pool-size comparison
#'
#' The proposed pair is chosen for each pool size on the selection tournaments
#' against a selection field drawn under the main scenario, starting from every
#' supplied strategy. All strategies, including the proposed pairs, are then
#' scored in every scenario on the same evaluation tournaments and nested
#' evaluation fields.
#'
#' @param games Games from [flatten_bracket_games()].
#' @param selection_outcomes,evaluation_outcomes Tournament matrices, from
#'   [simulate_study_outcomes()] with different seeds for a verdict. Distinct
#'   matrices alone do not establish independence, so matrices without a valid
#'   generation record can run but get no verdict.
#' @param types,mix Person types and the assumed mix (main scenario).
#' @param strategies Named list of fixed pairs, including `baseline`.
#' @param baseline Strategy compared against (the current app pair).
#' @param people Pool sizes in people, including us.
#' @param scenarios Named list of scenario settings: `reuse`, and optionally
#'   `herd`, `distinct_champions` and `mix`. Must include `main`.
#' @param selection_seed,evaluation_seed Seeds for the two opponent fields.
#'   They must differ from each other and from the recorded outcome seeds as
#'   whole numbers (1, 1L and 1.0 are the same seed).
#' @param max_moves Credit-search move budget per start.
#' @return A list with `results` (a [compare_pool_strategies()] tibble with a
#'   `scenario` column), `proposed` (pairs by pool size), `search` diagnostics,
#'   `overlap` (actual agreement by scenario) and `rates` (simulated
#'   team-by-round rates against shares by scenario), with class `pool_study`
#'   and `provenance`: the run id, baseline, pool sizes, seeds, outcome stream
#'   records, the types and whether they match [pool_person_types()], the
#'   settings and realized sharing each simulation actually used, and a
#'   fingerprint of `results`.
#' @keywords internal
run_pool_study <- function(games, selection_outcomes, evaluation_outcomes, types, mix = NULL, strategies,
                           baseline, people = pool_credit_plan()$people, scenarios = approved_pool_scenarios(),
                           selection_seed, evaluation_seed, max_moves = 200L) {
    streams <- list(selection = outcome_stream(selection_outcomes), evaluation = outcome_stream(evaluation_outcomes))
    seeds <- c(selection_field = check_stream_seed(selection_seed), evaluation_field = check_stream_seed(evaluation_seed),
        selection_outcomes = streams$selection$seed, evaluation_outcomes = streams$evaluation$seed)
    if (anyDuplicated(seeds)) {
        stop_with_message("Selection and evaluation need different seeds for every random stream")
    }
    if (!"main" %in% names(scenarios) || anyDuplicated(names(scenarios)) || any(names(scenarios) == "")) {
        stop_with_message("Scenarios need unique names, including main")
    }
    for (scenario in scenarios) {
        # A misspelled or repeated setting would otherwise be ignored silently.
        if (!is.list(scenario) || is.null(scenario$reuse) || anyDuplicated(names(scenario)) ||
            !all(names(scenario) %in% c("reuse", "herd", "distinct_champions", "mix"))) {
            stop_with_message("Each scenario needs reuse and only reuse, herd, distinct_champions or mix, once each")
        }
    }
    if (!baseline %in% names(strategies)) stop_with_message("The baseline strategy is missing")
    names(people) <- names(people) %||% as.character(people)
    opponents <- max(people) - 1L
    field_for <- function(outcomes, scenario, seed) {
        opponent <- simulate_opponent_scores(games, outcomes, types, scenario$mix %||% mix, opponents,
            reuse = scenario$reuse, herd = scenario$herd %||% 0,
            distinct_champions = isTRUE(scenario$distinct_champions), seed = seed)
        list(fields = nested_pool_fields(opponent, people), overlap = opponent$overlap, rates = opponent$rates,
            settings = opponent$settings, realized = opponent$realized)
    }
    selection <- field_for(selection_outcomes, scenarios$main, selection_seed)
    searches <- lapply(selection$fields, function(field) {
        search_credit_pair(games, selection_outcomes, field, strategies, max_moves = max_moves)
    })
    proposed <- lapply(searches, `[[`, "pair")
    all_strategies <- c(strategies, list(proposed = proposed))
    evaluated <- stats::setNames(lapply(names(scenarios), function(name) {
        drawn <- field_for(evaluation_outcomes, scenarios[[name]], evaluation_seed)
        list(results = dplyr::mutate(compare_pool_strategies(games, evaluation_outcomes, drawn$fields,
                all_strategies, baseline), scenario = name, .before = 1L),
            overlap = dplyr::mutate(drawn$overlap, scenario = name, .before = 1L),
            rates = dplyr::mutate(drawn$rates, scenario = name, .before = 1L),
            settings = drawn$settings, realized = drawn$realized)
    }), names(scenarios))
    approved_types <- "public" %in% names(types) &&
        isTRUE(tryCatch(identical(names(types), names(pool_person_types(games, types$public))) &&
            isTRUE(all.equal(unname(types), unname(pool_person_types(games, types$public)), tolerance = 1e-12)),
            error = function(e) FALSE))
    run_id <- object_fingerprint(list(Sys.time(), Sys.getpid(), seeds, names(scenarios)))
    results <- dplyr::mutate(do.call(rbind, lapply(evaluated, `[[`, "results")), run_id = run_id,
        baseline = baseline)
    structure(list(results = results, proposed = proposed,
        search = do.call(rbind, lapply(names(searches), function(size) {
            dplyr::mutate(searches[[size]]$starts, pool = size, .before = 1L)
        })),
        overlap = do.call(rbind, lapply(evaluated, `[[`, "overlap")),
        rates = do.call(rbind, lapply(evaluated, `[[`, "rates")),
        provenance = list(run_id = run_id, baseline = baseline, people = people, seeds = seeds,
            outcome_streams = streams, types = types, types_approved = approved_types,
            settings = lapply(evaluated, `[[`, "settings"), realized = lapply(evaluated, `[[`, "realized"),
            results_fingerprint = object_fingerprint(results))),
        class = c("pool_study", "list"))
}
