#' Classify the confidence tier for a matchup
#'
#' @param favorite_prob Posterior win probability for the favored side.
#' @param ci_lower Lower credible bound for the favored side.
#' @param ci_upper Upper credible bound for the favored side.
#'
#' @return A character scalar describing the confidence tier.
#' @keywords internal
classify_confidence_tier <- function(favorite_prob, ci_lower, ci_upper) {
    interval_width <- safe_numeric(ci_upper) - safe_numeric(ci_lower)

    if (interval_width > 0.35) {
        return("Volatile")
    }
    if (safe_numeric(favorite_prob) >= 0.8 && safe_numeric(ci_lower) >= 0.6) {
        return("Lock")
    }
    if (safe_numeric(favorite_prob) >= 0.65 && interval_width <= 0.3) {
        return("Lean")
    }

    "Toss-up"
}

#' Build a short decision rationale for a matchup
#'
#' @param confidence_tier Confidence tier returned by
#'   [classify_confidence_tier()].
#' @param round_weight Standard scoring weight for the round.
#' @param favorite_prob Posterior win probability for the favored side.
#' @param underdog_prob Posterior win probability for the underdog.
#' @param interval_width Width of the favored-side credible interval.
#'
#' @return A short sentence suitable for dashboards and decision sheets.
#' @keywords internal
build_decision_rationale <- function(confidence_tier, round_weight, favorite_prob, underdog_prob, interval_width) {
    if (identical(confidence_tier, "Lock")) {
        return("Take the favorite. The posterior edge is strong and stable.")
    }
    if (safe_numeric(round_weight) >= 8 && safe_numeric(underdog_prob) >= 0.35) {
        return("Late-round leverage spot. The underdog path is still live.")
    }
    if (identical(confidence_tier, "Volatile")) {
        return("Wide posterior interval. This matchup is unstable enough to swing a bracket.")
    }
    if (safe_numeric(favorite_prob) < 0.6) {
        return("Near coin flip. Either side is defensible in pool play.")
    }
    if (safe_numeric(interval_width) > 0.25) {
        return("The favorite has the edge, but uncertainty is still meaningful.")
    }

    "Lean favorite. The safer side is clear, but it is not a lock."
}

#' Add decision-oriented metadata to matchup predictions
#'
#' @param matchups A flattened matchup table.
#' @param round_weights Optional named round-weight vector.
#'
#' @return The matchup table with favorite, uncertainty, and leverage columns.
#' @export
augment_matchup_decisions <- function(matchups, round_weights = default_round_weights()) {
    if (nrow(matchups) == 0) {
        return(tibble::tibble())
    }

    favorite_prob <- pmax(matchups$win_prob_A, 1 - matchups$win_prob_A)
    underdog_prob <- 1 - favorite_prob
    favorite_ci_lower <- ifelse(matchups$win_prob_A >= 0.5, matchups$ci_lower, 1 - matchups$ci_upper)
    favorite_ci_upper <- ifelse(matchups$win_prob_A >= 0.5, matchups$ci_upper, 1 - matchups$ci_lower)
    interval_width <- pmax(0, favorite_ci_upper - favorite_ci_lower)
    confidence_tier <- vapply(
        seq_len(nrow(matchups)),
        function(index) {
            classify_confidence_tier(
                favorite_prob = favorite_prob[[index]],
                ci_lower = favorite_ci_lower[[index]],
                ci_upper = favorite_ci_upper[[index]]
            )
        },
        character(1)
    )

    augmented <- matchups %>%
        dplyr::mutate(
            slot_key = sprintf("%s|%s|%s", region, round, matchup_number),
            round = factor(round, levels = round_levels()),
            round_weight = unname(round_weights[as.character(round)]),
            round_weight = dplyr::coalesce(round_weight, 0),
            posterior_favorite = ifelse(win_prob_A >= 0.5, teamA, teamB),
            favorite_seed = ifelse(win_prob_A >= 0.5, teamA_seed, teamB_seed),
            underdog = ifelse(win_prob_A >= 0.5, teamB, teamA),
            underdog_seed = ifelse(win_prob_A >= 0.5, teamB_seed, teamA_seed),
            upset = winner == underdog,
            win_prob_favorite = favorite_prob,
            win_prob_underdog = underdog_prob,
            favorite_ci_lower = favorite_ci_lower,
            favorite_ci_upper = favorite_ci_upper,
            interval_width = interval_width,
            posterior_edge = win_prob_favorite - 0.5,
            confidence_tier = confidence_tier,
            decision_score = round_weight * (win_prob_underdog + interval_width),
            upset_leverage = round_weight * win_prob_underdog * (1 + interval_width)
        ) %>%
        dplyr::mutate(
            inspection_level = dplyr::case_when(
                confidence_tier == "Toss-up" ~ "primary",
                confidence_tier == "Volatile" ~ "secondary",
                TRUE ~ "none"
            ),
            inspection_flag = inspection_level != "none",
            rationale_short = purrr::pmap_chr(
                list(confidence_tier, round_weight, win_prob_favorite, win_prob_underdog, interval_width),
                build_decision_rationale
            )
        )

    ranking <- augmented %>%
        dplyr::arrange(dplyr::desc(decision_score), dplyr::desc(interval_width), round, region, matchup_number) %>%
        dplyr::transmute(slot_key, decision_rank = dplyr::row_number())

    augmented %>%
        dplyr::left_join(ranking, by = "slot_key") %>%
        dplyr::mutate(
            region = factor(region, levels = c(bracket_region_levels(), "National")),
            round = factor(round, levels = round_levels())
        ) %>%
        dplyr::arrange(region, round, matchup_number)
}

#' Build a stable key for a full bracket path
#'
#' @param flattened_matchups A flattened matchup table.
#'
#' @return A character scalar uniquely identifying the bracket winners by game.
#' @keywords internal
build_bracket_key <- function(flattened_matchups) {
    flattened_matchups %>%
        dplyr::arrange(factor(round, levels = round_levels()), region, matchup_number) %>%
        dplyr::transmute(key = sprintf("%s|%s|%s|%s", round, region, matchup_number, winner)) %>%
        dplyr::pull(key) %>%
        paste(collapse = " || ")
}

#' Compare two candidate brackets slot by slot
#'
#' @param base_matchups The baseline candidate matchup table.
#' @param alt_matchups The alternate candidate matchup table.
#'
#' @return A joined comparison table keyed by bracket slot.
#' @keywords internal
compare_candidate_matchups <- function(base_matchups, alt_matchups) {
    base_prepped <- if ("slot_key" %in% names(base_matchups)) base_matchups else augment_matchup_decisions(base_matchups)
    alt_prepped <- if ("slot_key" %in% names(alt_matchups)) alt_matchups else augment_matchup_decisions(alt_matchups)

    base_prepped %>%
        dplyr::transmute(
            slot_key,
            region,
            round,
            matchup_number,
            candidate_1_matchup = sprintf("%s vs %s", teamA, teamB),
            candidate_1_pick = winner,
            candidate_1_upset = upset,
            confidence_tier,
            upset_leverage,
            decision_score
        ) %>%
        dplyr::left_join(
            alt_prepped %>%
                dplyr::transmute(
                    slot_key,
                    candidate_2_matchup = sprintf("%s vs %s", teamA, teamB),
                    candidate_2_pick = winner,
                    candidate_2_upset = upset
                ),
            by = "slot_key"
        ) %>%
        dplyr::mutate(
            candidate_2_matchup = dplyr::coalesce(candidate_2_matchup, candidate_1_matchup),
            candidate_2_pick = dplyr::coalesce(candidate_2_pick, candidate_1_pick),
            candidate_2_upset = dplyr::coalesce(candidate_2_upset, candidate_1_upset),
            candidate_diff_flag = candidate_1_pick != candidate_2_pick |
                candidate_1_matchup != candidate_2_matchup
        )
}

#' Build a short rationale for a candidate flip
#'
#' @param comparison_row A one-row comparison tibble from
#'   [compare_candidate_matchups()].
#'
#' @return A short sentence explaining why the alternate pick is plausible.
#' @keywords internal
build_flip_rationale <- function(comparison_row) {
    if (!isTRUE(comparison_row$candidate_diff_flag[[1]])) {
        return("Matches the primary bracket.")
    }

    if (isTRUE(comparison_row$candidate_2_upset[[1]]) && comparison_row$confidence_tier[[1]] %in% c("Toss-up", "Volatile")) {
        return("Live underdog pivot in a volatile matchup.")
    }
    if (comparison_row$round[[1]] %in% c("Sweet 16", "Elite 8", "Final Four", "Championship")) {
        return("High-leverage late-round pivot.")
    }
    if (comparison_row$confidence_tier[[1]] == "Toss-up") {
        return("Near coin flip, so the alternate bracket takes the other side.")
    }

    "Controlled alternate path with a plausible downstream payoff."
}

#' Summarize path-level details for a bracket candidate
#'
#' @param matchups A candidate matchup table.
#'
#' @return A one-row tibble describing the candidate's title path.
#' @keywords internal
summarize_candidate_path <- function(matchups) {
    title_path <- matchups %>%
        dplyr::filter(round %in% c("Final Four", "Championship")) %>%
        dplyr::transmute(
            round = as.character(round),
            chosen_prob = ifelse(winner == teamA, win_prob_A, 1 - win_prob_A)
        )

    tibble::tibble(
        title_path_mean_prob = mean(title_path$chosen_prob, na.rm = TRUE),
        title_path_min_prob = min(title_path$chosen_prob, na.rm = TRUE)
    )
}

#' Build the bracket decision sheet used by the dashboard and CSV export
#'
#' @param candidates A list of bracket candidate result objects.
#' @param round_weights Optional named round-weight vector.
#'
#' @return A sorted decision-sheet tibble.
#' @export
build_decision_sheet <- function(candidates, round_weights = default_round_weights()) {
    if (length(candidates) == 0) {
        return(tibble::tibble())
    }

    primary <- if ("slot_key" %in% names(candidates[[1]]$matchups)) {
        candidates[[1]]$matchups
    } else {
        augment_matchup_decisions(candidates[[1]]$matchups, round_weights = round_weights)
    }
    alternate <- if (length(candidates) >= 2) {
        if ("slot_key" %in% names(candidates[[2]]$matchups)) {
            candidates[[2]]$matchups
        } else {
            augment_matchup_decisions(candidates[[2]]$matchups, round_weights = round_weights)
        }
    } else {
        primary
    }

    comparison <- compare_candidate_matchups(primary, alternate)
    comparison$alternate_rationale <- vapply(
        seq_len(nrow(comparison)),
        function(index) build_flip_rationale(comparison[index, , drop = FALSE]),
        character(1)
    )

    primary %>%
        dplyr::transmute(
            slot_key,
            region,
            round = factor(round, levels = round_levels()),
            matchup_number,
            matchup_label = sprintf("%s vs %s", teamA, teamB),
            teamA,
            teamB,
            teamA_seed,
            teamB_seed,
            posterior_favorite,
            favorite_seed,
            underdog,
            underdog_seed,
            win_prob_A,
            win_prob_favorite,
            win_prob_underdog,
            ci_lower = favorite_ci_lower,
            ci_upper = favorite_ci_upper,
            interval_width,
            prediction_sd,
            confidence_tier,
            inspection_flag,
            inspection_level,
            round_weight = unname(round_weights[as.character(round)]),
            decision_score,
            upset_leverage,
            decision_rank,
            rationale_short,
            candidate_1_pick = winner,
            candidate_1_upset = upset
        ) %>%
        dplyr::left_join(
            comparison %>%
                dplyr::select(
                    slot_key,
                    candidate_2_matchup,
                    candidate_2_pick,
                    candidate_2_upset,
                    candidate_diff_flag,
                    alternate_rationale
                ),
            by = "slot_key"
        ) %>%
        dplyr::mutate(
            candidate_2_matchup = dplyr::coalesce(candidate_2_matchup, matchup_label),
            candidate_2_pick = dplyr::coalesce(candidate_2_pick, candidate_1_pick),
            candidate_2_upset = dplyr::coalesce(candidate_2_upset, candidate_1_upset),
            candidate_diff_flag = dplyr::coalesce(candidate_diff_flag, FALSE),
            upset_flag_if_picked = candidate_1_upset
        ) %>%
        dplyr::mutate(
            region_order = factor(region, levels = bracket_region_levels()),
            round_order = factor(round, levels = round_levels())
        ) %>%
        dplyr::arrange(region_order, round_order, matchup_number) %>%
        dplyr::select(-region_order, -round_order)
}

#' Summarize posterior total-points draws
#'
#' @param draws A numeric vector of posterior predictive total-points draws.
#'
#' @return A one-row tibble of mean, median, spread, and interval summaries.
#' @keywords internal
summarize_total_points_draws <- function(draws) {
    draws <- suppressWarnings(as.numeric(draws))
    draws <- draws[is.finite(draws)]

    if (length(draws) == 0) {
        return(tibble::tibble(
            predicted_total_mean = NA_real_,
            predicted_total_median = NA_real_,
            predicted_total_sd = NA_real_,
            predicted_total_50_lower = NA_real_,
            predicted_total_50_upper = NA_real_,
            predicted_total_80_lower = NA_real_,
            predicted_total_80_upper = NA_real_,
            predicted_total_95_lower = NA_real_,
            predicted_total_95_upper = NA_real_,
            recommended_tiebreaker_points = NA_integer_
        ))
    }

    tibble::tibble(
        predicted_total_mean = mean(draws),
        predicted_total_median = stats::median(draws),
        predicted_total_sd = stats::sd(draws),
        predicted_total_50_lower = as.numeric(stats::quantile(draws, 0.25)),
        predicted_total_50_upper = as.numeric(stats::quantile(draws, 0.75)),
        predicted_total_80_lower = as.numeric(stats::quantile(draws, 0.10)),
        predicted_total_80_upper = as.numeric(stats::quantile(draws, 0.90)),
        predicted_total_95_lower = as.numeric(stats::quantile(draws, 0.025)),
        predicted_total_95_upper = as.numeric(stats::quantile(draws, 0.975)),
        recommended_tiebreaker_points = as.integer(round(stats::median(draws)))
    )
}

#' Build total-points prediction rows for a candidate bracket
#'
#' @param candidate A candidate bracket object with a `matchups` table.
#' @param team_lookup A current-year team feature lookup table keyed by team.
#'
#' @return A matchup-level tibble ready for total-points prediction.
#' @keywords internal
build_candidate_total_points_rows <- function(candidate, team_lookup) {
    if (is.null(candidate$matchups) || nrow(candidate$matchups) == 0) {
        return(tibble::tibble())
    }

    purrr::pmap_dfr(
        candidate$matchups,
        function(...) {
            row <- tibble::as_tibble(list(...))
            team_a <- team_lookup %>%
                dplyr::filter(team_key == normalize_team_key(row$teamA[[1]]))
            team_b <- team_lookup %>%
                dplyr::filter(team_key == normalize_team_key(row$teamB[[1]]))

            if (nrow(team_a) != 1 || nrow(team_b) != 1) {
                stop_with_message(
                    sprintf(
                        "Could not build total-points features for %s vs %s",
                        row$teamA[[1]],
                        row$teamB[[1]]
                    )
                )
            }

            build_total_points_feature_row(
                team_a = team_a,
                team_b = team_b,
                round_name = as.character(row$round[[1]]),
                metadata = list(
                    Year = team_a$Year[[1]],
                    region = as.character(row$region[[1]]),
                    game_index = row$matchup_number[[1]],
                    teamA = row$teamA[[1]],
                    teamB = row$teamB[[1]]
                )
            ) %>%
                dplyr::mutate(
                    candidate_id = candidate$candidate_id,
                    candidate_type = candidate$type,
                    matchup_number = row$matchup_number[[1]],
                    confidence_tier = row$confidence_tier[[1]],
                    inspection_flag = row$inspection_flag[[1]],
                    inspection_level = row$inspection_level[[1]],
                    chosen_winner = row$winner[[1]]
                )
        }
    )
}

#' Predict candidate-level championship and matchup total points
#'
#' @param candidates A list of bracket candidate objects.
#' @param current_teams A current-year team feature table.
#' @param total_points_model A fitted total-points model result bundle.
#' @param draws Number of posterior predictive draws to retain per matchup.
#' @param championship_totals Shared draws from [predict_championship_totals()].
#'
#' @return A list containing candidate summaries, championship distributions,
#'   and full matchup-level total summaries.
#' @export
predict_candidate_total_points <- function(candidates, current_teams, total_points_model, draws = 1000,
                                           championship_totals = predict_championship_totals(current_teams, total_points_model, draws)) {
    if (length(candidates) == 0 || is.null(total_points_model)) {
        return(list(
            candidate_summaries = tibble::tibble(),
            championship_distribution = tibble::tibble(),
            matchup_summaries = tibble::tibble()
        ))
    }

    team_lookup <- current_teams %>%
        dplyr::mutate(team_key = normalize_team_key(Team)) %>%
        dplyr::distinct(team_key, .keep_all = TRUE)

    candidate_rows <- purrr::map(candidates, build_candidate_total_points_rows, team_lookup = team_lookup)

    candidate_draws <- lapply(candidate_rows, function(rows) {
        title <- which(rows$round == "Championship")
        if (length(title) != 1L) {
            stop_with_message("Each bracket entry must have one championship matchup")
        }
        a <- rows$teamA[[title]]
        b <- rows$teamB[[title]]
        pair <- which((championship_totals$a == a & championship_totals$b == b) |
            (championship_totals$a == b & championship_totals$b == a))
        if (length(pair) != 1L) {
            stop_with_message(sprintf("Missing shared championship prediction for %s vs %s", a, b))
        }
        totals <- matrix(NA_real_, nrow = length(championship_totals$draws[[pair]]), ncol = nrow(rows))
        totals[, -title] <- predict_total_points_rows(rows[-title, ], total_points_model, draws = draws)
        totals[, title] <- championship_totals$draws[[pair]]
        totals
    })

    matchup_summaries <- purrr::map2_dfr(candidate_rows, candidate_draws, function(candidate_rows_tbl, draw_matrix) {
        draw_summaries <- purrr::map_dfr(seq_len(ncol(draw_matrix)), function(index) {
            summarize_total_points_draws(draw_matrix[, index])
        })

        dplyr::bind_cols(candidate_rows_tbl, draw_summaries) %>%
            dplyr::transmute(
                candidate_id,
                candidate_type,
                round = as.character(round),
                region = as.character(region),
                matchup_number = as.integer(matchup_number),
                teamA,
                teamB,
                chosen_winner,
                confidence_tier,
                inspection_flag,
                inspection_level,
                predicted_total_mean,
                predicted_total_median,
                predicted_total_sd,
                predicted_total_50_lower,
                predicted_total_50_upper,
                predicted_total_80_lower,
                predicted_total_80_upper,
                predicted_total_95_lower,
                predicted_total_95_upper,
                recommended_tiebreaker_points
            )
    })

    candidate_summaries <- matchup_summaries %>%
        dplyr::filter(round == "Championship") %>%
        dplyr::transmute(
            candidate_id,
            candidate_type,
            championship_matchup = sprintf("%s vs %s", teamA, teamB),
            finalist_a = teamA,
            finalist_b = teamB,
            predicted_champion = chosen_winner,
            predicted_runner_up = ifelse(chosen_winner == teamA, teamB, teamA),
            recommended_tiebreaker_points,
            predicted_total_mean,
            predicted_total_median,
            predicted_total_sd,
            predicted_total_50_lower,
            predicted_total_50_upper,
            predicted_total_80_lower,
            predicted_total_80_upper,
            predicted_total_95_lower,
            predicted_total_95_upper
        )
    score_columns <- c("winner_score", "runner_up_score")
    if (all(score_columns %in% names(championship_totals))) {
        key <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = "|")
        pair <- match(key(candidate_summaries$finalist_a, candidate_summaries$finalist_b),
            key(championship_totals$a, championship_totals$b))
        candidate_summaries <- dplyr::bind_cols(candidate_summaries, championship_totals[pair, score_columns])
    }

    championship_distribution <- purrr::map2_dfr(candidate_rows, candidate_draws, function(candidate_rows_tbl, draw_matrix) {
        championship_index <- which(candidate_rows_tbl$round == "Championship")
        championship_row <- candidate_rows_tbl[championship_index, , drop = FALSE]
        championship_draws <- draw_matrix[, championship_index]
        championship_draws <- pmax(0, round(championship_draws))
        distribution <- as.data.frame(table(championship_draws), stringsAsFactors = FALSE)
        names(distribution) <- c("total_points", "n")

        distribution %>%
            dplyr::as_tibble() %>%
            dplyr::mutate(
                candidate_id = championship_row$candidate_id[[1]],
                candidate_type = championship_row$candidate_type[[1]],
                championship_matchup = sprintf("%s vs %s", championship_row$teamA[[1]], championship_row$teamB[[1]]),
                total_points = as.integer(total_points),
                probability = n / sum(n)
            ) %>%
            dplyr::select(candidate_id, candidate_type, championship_matchup, total_points, probability) %>%
            dplyr::arrange(candidate_id, total_points)
    })

    list(
        candidate_summaries = candidate_summaries,
        championship_distribution = championship_distribution,
        matchup_summaries = matchup_summaries
    )
}
