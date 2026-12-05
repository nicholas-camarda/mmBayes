library(dplyr)
library(logger)
library(tibble)

# Keep the posterior subsample consistent across deterministic bracket views.
bracket_posterior_seed <- 20270314L

#' Build a single prediction row for a matchup
#'
#' @param teamA A one-row team feature data frame for team A.
#' @param teamB A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#'
#' @return A one-row matchup feature table.
#' @keywords internal
prepare_prediction_row <- function(teamA, teamB, round_name) {
    build_matchup_feature_row(
        team_a = teamA,
        team_b = teamB,
        round_name = round_name,
        actual_outcome = NA_real_,
        metadata = list(
            Year = teamA$Year[1],
            region = teamA$Region[1],
            teamA = teamA$Team[1],
            teamB = teamB$Team[1]
        )
    )
}

#' Predict matchup win probabilities
#'
#' @param teamA A one-row team feature data frame for team A.
#' @param teamB A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#'
#' @return A numeric vector of posterior win probabilities for team A.
#' @export
predict_matchup_probabilities <- function(teamA, teamB, round_name, model_results, draws = 1000) {
    prediction_row <- prepare_prediction_row(teamA, teamB, round_name)
    draw_matrix <- predict_matchup_rows(prediction_row, model_results, draws = draws)
    as.numeric(draw_matrix[, 1])
}

#' Summarize matchup win probabilities
#'
#' @param teamA A one-row team feature data frame for team A.
#' @param teamB A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param deterministic Use the same posterior subsample as the bracket optimizer.
#'
#' @return A list containing posterior summary statistics and draws.
#' @export
calculate_win_probabilities <- function(teamA, teamB, round_name, model_results, draws = 1000, deterministic = FALSE) {
    model_draw_probs <- if (isTRUE(deterministic)) {
        withr::with_seed(bracket_posterior_seed, predict_matchup_probabilities(teamA, teamB, round_name, model_results, draws))
    } else {
        predict_matchup_probabilities(teamA, teamB, round_name, model_results, draws)
    }
    model_mean <- mean(model_draw_probs)

    list(
        mean = mean(model_draw_probs),
        ci_lower = as.numeric(stats::quantile(model_draw_probs, 0.025)),
        ci_upper = as.numeric(stats::quantile(model_draw_probs, 0.975)),
        sd = stats::sd(model_draw_probs),
        draws = model_draw_probs,
        model_mean = model_mean,
        line_prob = NA_real_,
        blend_weight = 0,
        used_betting_line = FALSE
    )
}

#' Compute matchup summary statistics
#'
#' @param teamA A one-row team feature data frame for team A.
#' @param teamB A one-row team feature data frame for team B.
#' @param win_probs A win-probability summary list.
#'
#' @return A one-row tibble of matchup summary statistics.
#' @keywords internal
generate_matchup_stats <- function(teamA, teamB, win_probs) {
    tibble::tibble(
        teamA_strength = compute_team_strength(teamA),
        teamB_strength = compute_team_strength(teamB),
        win_prob_A = win_probs$mean,
        win_prob_B = 1 - win_probs$mean
    )
}

#' Create a matchup result row
#'
#' @param teamA A one-row team feature data frame for team A.
#' @param teamB A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#' @param matchup_number The game index within the round.
#' @param win_probs A summarized win-probability list.
#' @param matchup_stats A one-row tibble of derived matchup statistics.
#' @param winner The chosen winner name.
#' @param decision_prob_A The probability used to resolve a stochastic winner.
#' @param posterior_draw_index The posterior draw index reused across the
#'   bracket, if any.
#'
#' @return A one-row tibble describing the simulated matchup result.
#' @keywords internal
create_matchup_result <- function(teamA, teamB, round_name, matchup_number, win_probs, matchup_stats, winner, decision_prob_A = NULL, posterior_draw_index = NA_integer_) {
    team_a_name <- teamA$Team[1]
    team_b_name <- teamB$Team[1]
    team_a_seed <- teamA$Seed[1]
    team_b_seed <- teamB$Seed[1]

    tibble::tibble(
        round = round_name,
        matchup_number = matchup_number,
        teamA = team_a_name,
        teamA_seed = team_a_seed,
        teamA_strength = matchup_stats$teamA_strength,
        teamB = team_b_name,
        teamB_seed = team_b_seed,
        teamB_strength = matchup_stats$teamB_strength,
        win_prob_A = win_probs$mean,
        decision_prob_A = decision_prob_A %||% win_probs$mean,
        posterior_draw_index = posterior_draw_index,
        model_win_prob_A = win_probs$model_mean %||% NA_real_,
        line_prob_A = win_probs$line_prob %||% NA_real_,
        betting_blend_weight = win_probs$blend_weight %||% NA_real_,
        used_betting_line = isTRUE(win_probs$used_betting_line %||% FALSE),
        ci_lower = win_probs$ci_lower,
        ci_upper = win_probs$ci_upper,
        prediction_sd = win_probs$sd,
        winner = winner,
        upset = (win_probs$mean >= 0.5 && winner == team_b_name) ||
            (win_probs$mean < 0.5 && winner == team_a_name)
    )
}

#' Simulate a deterministic matchup outcome
#'
#' @param teamA A one-row team feature data frame for team A.
#' @param teamB A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#' @param matchup_number The game index within the round.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param deterministic Whether to resolve the matchup from the posterior mean
#'   or sample a stochastic winner.
#' @param log_matchup Whether to emit a log line for the matchup.
#' @param posterior_draw_index The posterior draw index reused across the
#'   bracket, if any.
#'
#' @param picks Optional named list of chosen winners by round (team names);
#'   when given, each game's winner is the picked team instead of the model's
#'   favorite.
#' @return A one-row tibble describing the matchup result.
#' @export
simulate_matchup <- function(teamA, teamB, round_name, matchup_number, model_results, draws = 1000, deterministic = TRUE, log_matchup = TRUE, posterior_draw_index = NULL, picks = NULL) {
    if (isTRUE(log_matchup)) {
        logger::log_debug("Evaluating matchup: {teamA$Team[1]} vs {teamB$Team[1]} ({round_name})")
    }

    win_probs <- calculate_win_probabilities(teamA, teamB, round_name, model_results, draws,
        deterministic = deterministic)
    matchup_stats <- generate_matchup_stats(teamA, teamB, win_probs)
    decision_prob_A <- if (isTRUE(deterministic) || is.null(posterior_draw_index)) {
        win_probs$mean
    } else {
        draw_count <- length(win_probs$draws)
        if (draw_count == 0L) {
            stop_with_message("No posterior draws were available for stochastic matchup simulation")
        }
        draw_index <- ((as.integer(posterior_draw_index) - 1L) %% draw_count) + 1L
        win_probs$draws[[draw_index]]
    }
    team_a_wins <- if (!is.null(picks)) {
        picked <- c(teamA$Team[1], teamB$Team[1]) %in% picks[[round_name]]
        if (sum(picked) != 1L) {
            stop_with_message(sprintf("Picks for %s must name exactly one of %s and %s", round_name, teamA$Team[1], teamB$Team[1]))
        }
        picked[[1]]
    } else if (isTRUE(deterministic)) {
        win_probs$mean >= 0.5
    } else {
        stats::rbinom(1L, 1L, prob = decision_prob_A) == 1L
    }
    winner <- if (team_a_wins) teamA$Team[1] else teamB$Team[1]

    create_matchup_result(
        teamA = teamA,
        teamB = teamB,
        round_name = round_name,
        matchup_number = matchup_number,
        win_probs = win_probs,
        matchup_stats = matchup_stats,
        winner = winner,
        decision_prob_A = decision_prob_A,
        posterior_draw_index = posterior_draw_index %||% NA_integer_
    )
}

#' Simulate a tournament round
#'
#' @param teams A data frame of teams ordered into bracket slots.
#' @param round_name The round label to simulate.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param deterministic Whether each matchup is resolved deterministically.
#' @param log_matchups Whether to emit per-matchup log lines.
#' @param posterior_draw_index The posterior draw index reused across the
#'   bracket, if any.
#'
#' @param picks Optional named list of chosen winners by round (team names);
#'   when given, each game's winner is the picked team instead of the model's
#'   favorite.
#' @return A list containing round results and advancing teams.
#' @keywords internal
simulate_round <- function(teams, round_name, model_results, draws, deterministic = TRUE, log_matchups = TRUE, posterior_draw_index = NULL, picks = NULL) {
    if (nrow(teams) %% 2 != 0) {
        stop_with_message(sprintf("%s received an odd number of teams", round_name))
    }

    round_results <- vector("list", nrow(teams) / 2)
    advancing_teams <- vector("list", length(round_results))

    for (i in seq_along(round_results)) {
        team_a_idx <- (i * 2) - 1
        team_b_idx <- i * 2
        team_a <- teams[team_a_idx, , drop = FALSE]
        team_b <- teams[team_b_idx, , drop = FALSE]

        matchup <- simulate_matchup(team_a, team_b, round_name, i, model_results, draws, deterministic = deterministic, log_matchup = log_matchups, posterior_draw_index = posterior_draw_index, picks = picks)
        round_results[[i]] <- matchup
        advancing_teams[[i]] <- if (matchup$winner[1] == team_a$Team[1]) team_a else team_b
    }

    list(
        results = dplyr::bind_rows(round_results),
        winners = dplyr::bind_rows(advancing_teams)
    )
}

#' Resolve duplicate-seed play-in games
#'
#' @param region_teams A region-level team table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param actual_play_in_results Optional normalized current-year First Four
#'   results used to replace simulated duplicate-seed outcomes when an actual
#'   winner is already known.
#' @param deterministic Whether play-in winners are resolved deterministically.
#' @param log_matchups Whether to emit per-matchup log lines.
#' @param posterior_draw_index The posterior draw index reused across the
#'   bracket, if any.
#'
#' @param picks Optional named list of chosen winners by round (team names);
#'   when given, each game's winner is the picked team instead of the model's
#'   favorite.
#' @return A list containing resolved teams and optional First Four results.
#' @keywords internal
resolve_play_in_games <- function(region_teams, model_results, draws, actual_play_in_results = NULL, deterministic = TRUE, log_matchups = TRUE, posterior_draw_index = NULL, picks = NULL) {
    region_name <- unique(region_teams$Region)[1]
    duplicate_counts <- table(region_teams$Seed)
    dup_seeds <- as.integer(names(duplicate_counts[duplicate_counts > 1]))

    if (length(dup_seeds) == 0) {
        region_teams$Assigned_Seed <- region_teams$Seed
        return(list(
            teams = region_teams,
            results = tibble::tibble()
        ))
    }

    play_in_results <- vector("list", length(dup_seeds))
    survivors <- region_teams

    for (i in seq_along(dup_seeds)) {
        seed_value <- dup_seeds[[i]]
        duplicate_rows <- survivors %>%
            dplyr::filter(Seed == seed_value)

        if (nrow(duplicate_rows) != 2) {
            stop_with_message("Play-in simulation expects exactly two teams for each duplicate seed")
        }

        actual_result <- actual_play_in_results %||%
            tibble::tibble(play_in_region = character(), slot_seed = integer(), winner = character())
        actual_result <- actual_result %>%
            dplyr::filter(
                play_in_region == region_name,
                slot_seed == seed_value
            )

        if (nrow(actual_result) > 1) {
            stop_with_message(sprintf("Multiple actual First Four results found for %s %s-seed slot", region_name, seed_value))
        }

        if (nrow(actual_result) == 1) {
            actual_winner <- canonicalize_team_name(actual_result$winner[[1]])
            if (!actual_winner %in% duplicate_rows$Team) {
                stop_with_message(sprintf("Actual First Four winner %s does not match the active %s %s-seed slot", actual_winner, region_name, seed_value))
            }

            win_probs <- calculate_win_probabilities(
                duplicate_rows[1, , drop = FALSE],
                duplicate_rows[2, , drop = FALSE],
                "First Four",
                model_results,
                draws,
                deterministic = deterministic
            )
            matchup_stats <- generate_matchup_stats(
                duplicate_rows[1, , drop = FALSE],
                duplicate_rows[2, , drop = FALSE],
                win_probs
            )
            matchup <- create_matchup_result(
                duplicate_rows[1, , drop = FALSE],
                duplicate_rows[2, , drop = FALSE],
                "First Four",
                i,
                win_probs,
                matchup_stats,
                actual_winner,
                decision_prob_A = win_probs$mean,
                posterior_draw_index = NA_integer_
            )
        } else {
            matchup <- simulate_matchup(
                duplicate_rows[1, , drop = FALSE],
                duplicate_rows[2, , drop = FALSE],
                "First Four",
                i,
                model_results,
                draws,
                deterministic = deterministic,
                log_matchup = log_matchups,
                posterior_draw_index = posterior_draw_index,
                picks = picks
            )
        }
        play_in_results[[i]] <- matchup
        losing_team <- if (matchup$winner[1] == duplicate_rows$Team[1]) duplicate_rows$Team[2] else duplicate_rows$Team[1]
        survivors <- survivors %>%
            dplyr::filter(Team != losing_team)
    }

    survivors$Assigned_Seed <- survivors$Seed

    list(
        teams = survivors,
        results = dplyr::bind_rows(play_in_results)
    )
}

#' Simulate a single regional bracket
#'
#' @param region_teams A region-level team table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param actual_play_in_results Optional normalized current-year First Four
#'   results used to replace simulated duplicate-seed outcomes when available.
#' @param deterministic Whether regional games are resolved deterministically.
#' @param log_matchups Whether to emit per-matchup log lines.
#' @param log_stage_progress Whether to emit region and round progress lines.
#' @param posterior_draw_index The posterior draw index reused across the
#'   bracket, if any.
#'
#' @param picks Optional named list of chosen winners by round (team names);
#'   when given, each game's winner is the picked team instead of the model's
#'   favorite.
#' @return A list containing regional round results and the region champion.
#' @export
simulate_region_bayesian <- function(region_teams, model_results, draws = 1000, actual_play_in_results = NULL, deterministic = TRUE, log_matchups = TRUE, log_stage_progress = NULL, posterior_draw_index = NULL, picks = NULL) {
    region_name <- unique(region_teams$Region)[1]
    if (is.null(log_stage_progress)) {
        log_stage_progress <- !isTRUE(log_matchups)
    }
    if (isTRUE(log_stage_progress)) {
        logger::log_info("Simulating {region_name} region")
    }
    play_in <- resolve_play_in_games(
        region_teams,
        model_results,
        draws,
        actual_play_in_results = actual_play_in_results,
        deterministic = deterministic,
        log_matchups = log_matchups,
        posterior_draw_index = posterior_draw_index,
        picks = picks
    )
    region_teams <- play_in$teams

    if (nrow(region_teams) != 16) {
        stop_with_message(sprintf("Region %s must contain exactly 16 teams after play-in resolution", region_name))
    }

    ordered_teams <- region_teams %>%
        dplyr::arrange(match(Assigned_Seed, standard_bracket_order()))

    round_results <- list()
    if (nrow(play_in$results) > 0) {
        round_results[["First Four"]] <- play_in$results
    }

    rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8")
    remaining <- ordered_teams

    for (round_name in rounds) {
        if (isTRUE(log_stage_progress)) {
            logger::log_info("Simulating {round_name} in {region_name}")
        }
        simulated_round <- simulate_round(remaining, round_name, model_results, draws, deterministic = deterministic, log_matchups = log_matchups, posterior_draw_index = posterior_draw_index, picks = picks)
        round_results[[round_name]] <- simulated_round$results
        remaining <- simulated_round$winners
    }

    list(
        region = region_name,
        results = round_results,
        champion = remaining[1, , drop = FALSE]
    )
}

#' Final Four semifinal pairings by tournament year
#'
#' The NCAA sets which regional champions meet in each semifinal every year.
#' Rows list the regions of semifinal 1 and semifinal 2 in the order the
#' canonical results store them (`game_index`). The official NCAA bracket
#' supplies the pairing for the expanded tournament.
#'
#' @return A tibble with `Year`, `game1_a`, `game1_b`, `game2_a`, `game2_b`.
#' @keywords internal
final_four_pairings <- function() {
    tibble::tribble(
        ~Year, ~game1_a, ~game1_b, ~game2_a, ~game2_b,
        "2008", "East", "Midwest", "South", "West",
        "2009", "East", "South", "Midwest", "West",
        "2010", "East", "South", "Midwest", "West",
        "2011", "East", "West", "Southeast", "Southwest",
        "2012", "East", "Midwest", "South", "West",
        "2013", "East", "South", "Midwest", "West",
        "2014", "East", "South", "Midwest", "West",
        "2015", "East", "South", "Midwest", "West",
        "2016", "East", "Midwest", "South", "West",
        "2017", "East", "West", "Midwest", "South",
        "2018", "East", "Midwest", "South", "West",
        "2019", "East", "West", "Midwest", "South",
        "2021", "East", "West", "Midwest", "South",
        "2022", "East", "West", "Midwest", "South",
        "2023", "East", "South", "Midwest", "West",
        "2024", "East", "West", "Midwest", "South",
        "2025", "East", "Midwest", "South", "West",
        "2026", "East", "South", "Midwest", "West"
    )
}

#' Final Four semifinal pairing for one year
#'
#' @param year Tournament year.
#'
#' @param team_features Team rows carrying the official semifinal entry.
#' @return A list of two character vectors, the regions meeting in semifinal 1
#'   and semifinal 2.
#' @keywords internal
final_four_pairing <- function(year, team_features = NULL) {
    archived <- final_four_pairings() %>% dplyr::filter(Year == as.character(year))
    if (nrow(archived) == 1L) {
        return(list(c(archived$game1_a, archived$game1_b), c(archived$game2_a, archived$game2_b)))
    }

    entries <- c("1-top", "1-bottom", "2-top", "2-bottom")
    if (!"semifinal_entry" %in% names(team_features)) {
        stop_with_message(sprintf("No Final Four pairing for %s in the official field. Refresh the tournament data first.", year))
    }
    region_slots <- team_features %>%
        dplyr::filter(Year == as.character(year)) %>%
        dplyr::distinct(Region, semifinal_entry)
    if (nrow(region_slots) != 4L ||
        !setequal(region_slots$Region, bracket_region_levels()) ||
        !setequal(region_slots$semifinal_entry, entries)) {
        stop_with_message(sprintf("Incomplete or conflicting official Final Four pairings for %s", year))
    }
    regions <- region_slots$Region[match(entries, region_slots$semifinal_entry)]
    list(regions[1:2], regions[3:4])
}

#' Simulate the Final Four and championship
#'
#' @param region_champions A named list of regional champion rows.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param deterministic Whether national games are resolved deterministically.
#' @param log_matchups Whether to emit per-matchup log lines.
#' @param log_stage_progress Whether to emit Final Four progress lines.
#' @param posterior_draw_index Posterior draw index reused across the bracket.
#' @param picks Optional fixed winners by round for the national games.
#' @param pairing Optional semifinal region pairs in bracket order.
#' @return A list containing semifinal, championship, and champion results.
#' @export
simulate_final_four <- function(region_champions, model_results, draws = 1000, deterministic = TRUE,
                                log_matchups = TRUE, log_stage_progress = NULL, posterior_draw_index = NULL,
                                picks = NULL, pairing = NULL) {
    pairing <- pairing %||% final_four_pairing(region_champions[[1]]$Year[[1]], dplyr::bind_rows(region_champions))
    if (is.null(log_stage_progress)) {
        log_stage_progress <- !isTRUE(log_matchups)
    }
    if (isTRUE(log_stage_progress)) {
        logger::log_info("Simulating Final Four and championship")
    }
    semifinal1 <- simulate_matchup(
        region_champions[[pairing[[1]][[1]]]],
        region_champions[[pairing[[1]][[2]]]],
        "Final Four",
        1,
        model_results,
        draws,
        deterministic = deterministic,
        log_matchup = log_matchups,
        posterior_draw_index = posterior_draw_index,
        picks = picks
    )
    semifinal2 <- simulate_matchup(
        region_champions[[pairing[[2]][[1]]]],
        region_champions[[pairing[[2]][[2]]]],
        "Final Four",
        2,
        model_results,
        draws,
        deterministic = deterministic,
        log_matchup = log_matchups,
        posterior_draw_index = posterior_draw_index,
        picks = picks
    )

    championship_team_a <- if (semifinal1$winner[1] == region_champions[[pairing[[1]][[1]]]]$Team[1]) {
        region_champions[[pairing[[1]][[1]]]]
    } else {
        region_champions[[pairing[[1]][[2]]]]
    }
    championship_team_b <- if (semifinal2$winner[1] == region_champions[[pairing[[2]][[1]]]]$Team[1]) {
        region_champions[[pairing[[2]][[1]]]]
    } else {
        region_champions[[pairing[[2]][[2]]]]
    }

    championship <- simulate_matchup(
        championship_team_a,
        championship_team_b,
        "Championship",
        1,
        model_results,
        draws,
        deterministic = deterministic,
        log_matchup = log_matchups,
        posterior_draw_index = posterior_draw_index,
        picks = picks
    )

    champion <- if (championship$winner[1] == championship_team_a$Team[1]) {
        championship_team_a
    } else {
        championship_team_b
    }

    list(
        semifinalists = region_champions,
        semifinals = list(semifinal1, semifinal2),
        championship = championship,
        champion = champion
    )
}

#' Simulate the full tournament bracket
#'
#' @param all_teams A current-year team feature table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws to use.
#' @param actual_play_in_results Optional normalized current-year First Four
#'   results used to replace simulated duplicate-seed outcomes when available.
#' @param deterministic Whether all matchups are resolved deterministically.
#' @param log_matchups Whether to emit per-matchup log lines.
#' @param log_stage_progress Whether to emit region and Final Four progress lines.
#' @param posterior_draw_index The posterior draw index reused across the
#'   bracket, if any.
#'
#' @param picks Optional named list of chosen winners by round (team names);
#'   when given, each game's winner is the picked team instead of the model's
#'   favorite.
#' @return A list containing regional results and Final Four results.
#' @export
simulate_full_bracket <- function(all_teams, model_results, draws = 1000, actual_play_in_results = NULL, deterministic = TRUE, log_matchups = TRUE, log_stage_progress = NULL, posterior_draw_index = NULL, picks = NULL) {
    pairing <- final_four_pairing(all_teams$Year[[1]], all_teams)
    regions <- unlist(pairing)
    region_counts <- table(all_teams$Region)
    if (is.null(log_stage_progress)) {
        log_stage_progress <- !isTRUE(log_matchups)
    }

    for (region in regions) {
        if (region_counts[[region]] %||% 0 == 0) {
            stop_with_message(sprintf("Missing teams for region %s", region))
        }
    }

    region_results <- purrr::map(
        stats::setNames(regions, regions),
        function(region_name) {
            simulate_region_bayesian(
                region_teams = dplyr::filter(all_teams, Region == region_name),
                model_results = model_results,
                draws = draws,
                actual_play_in_results = actual_play_in_results,
                deterministic = deterministic,
                log_matchups = log_matchups,
                log_stage_progress = log_stage_progress,
                posterior_draw_index = posterior_draw_index,
                picks = picks
            )
        }
    )

    champions <- purrr::map(region_results, "champion")
    final_four <- simulate_final_four(
        champions,
        model_results,
        draws,
        deterministic = deterministic,
        log_matchups = log_matchups,
        log_stage_progress = log_stage_progress,
        posterior_draw_index = posterior_draw_index,
        picks = picks,
        pairing = pairing
    )

    list(
        region_results = region_results,
        final_four = final_four
    )
}
