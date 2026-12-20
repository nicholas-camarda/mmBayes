#' Freeze the research comparison separately from the live entry pipeline
#' @param config Normalized project configuration.
#' @return The agreed seasons, scoring and search settings for issue 95.
#' @keywords internal
paired_replay_plan <- function(config) {
    model <- config$model
    pool <- resolve_pool_settings(config)
    if (!isTRUE(model$engine == "stan_glm" && model$random_seed == 42 &&
        model$prior_type == "normal" && history_window_label(model$history_window) == "all" &&
        identical(as.character(unlist(model$required_predictors)), "barthag_logit_diff") &&
        !length(unlist(model$interaction_terms)) && tournament_draw_budget(config) == 1000L &&
        pool$entries == 2L && pool$champion_margin_points == 1 &&
        identical(pool$round_points, default_round_weights()))) {
        stop_with_message("The model or scoring settings differ from the frozen v1.0 comparison")
    }
    list(primary = as.character(c(2016:2019, 2021:2025)), example = "2026", pool = pool,
        draws = 1000L, search = list(selection_sims = 20000L, evaluation_sims = 20000L,
            selection_seed = 9101L, evaluation_seed = 9102L,
            evaluation_posterior_seed = bracket_posterior_seed + 1L, n_champions = 4L, max_moves = 400L))
}

#' Reject missing model inputs before the general loader can impute across years
#' @param raw Unnormalized feature workbook.
#' @param years Seasons in the frozen history and replay.
#' @return Normalized features for the included years.
#' @keywords internal
paired_replay_teams <- function(raw, years) {
    field <- raw[raw$Year %in% years, ]
    validate_input_data(field, metrics_to_use = "Barthag")
    if (any(!is.finite(field$Barthag)) ||
        ("barthag_logit" %in% names(field) && any(!is.finite(field$barthag_logit)))) {
        stop_with_message("Replay requires complete team ratings before imputation")
    }
    normalize_team_features(field)
}

#' Validate a completed field and isolate only games known before scoring began
#' @param year,teams,actual One season, its announced field and final results.
#' @param cutoff Archived evidence for the entry deadline.
#' @return Opening Round winners for use in all three forecasts.
#' @keywords internal
paired_replay_opening <- function(year, teams, actual, cutoff) {
    expected <- expected_completed_round_counts(year)
    counts <- table(factor(actual$round, levels = names(expected)))
    if (!isTRUE(all(teams$Year == year) && all(actual$Year == year) &&
        nrow(actual) == sum(expected) && all(counts == expected)) ||
        anyDuplicated(actual[c("region", "round", "game_index")])) {
        stop_with_message("Replay needs exactly the completed games in unique slots for each season")
    }
    validate_game_results(actual)
    opening <- prepare_current_play_in_results(teams, actual, year)
    times <- actual$completed_at[actual$round == "First Four"]
    known <- times[!is.na(times)]
    parsed <- as.POSIXct(known, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    if (!isTRUE(nrow(cutoff) == 1L && cutoff$Year == year &&
        cutoff$opening_games == nrow(opening) && cutoff$last_opening_tip < cutoff$entry_cutoff &&
        all(format(parsed, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") == known) &&
        all(known < cutoff$entry_cutoff)) || anyDuplicated(opening[c("play_in_region", "slot_seed")])) {
        stop_with_message("Each Opening Round slot needs verified results before the entry cutoff")
    }
    main <- actual[actual$round != "First Four", ]
    indices <- bracket_game_indices(main, teams, year)
    if (!isTRUE(all(indices == main$game_index)) ||
        (year == "2021" && any(main$round == "Round of 64" & main$region == "West" & main$game_index == 7L))) {
        stop_with_message("The played slots do not match the bracket for this season")
    }
    losers <- ifelse(actual$winner == actual$teamA, actual$teamB, actual$teamA)
    if (anyDuplicated(c(losers, main$winner[main$round == "Championship"]))) {
        stop_with_message("A team cannot advance after a loss")
    }
    opening
}

#' Select both strategies and the favorites control without main-bracket results
#' @param teams,opening Field and verified Opening Round results.
#' @param model Winner model fit only on earlier seasons.
#' @param plan Frozen replay settings.
#' @return Joint simulations and pick vectors, plus the v1.0 slot map and favorites.
#' @keywords internal
paired_replay_forecast <- function(teams, opening, model, plan) {
    pool <- plan$pool
    baseline <- generate_pool_entries(teams, model, plan$draws, opening, pool$entries,
        pool$round_points, pool$champion_margin_points)
    tree <- attr(baseline, "tree")
    if (nrow(tree$win_draws) != plan$draws) stop_with_message("Fit cannot supply the frozen draw budget")
    joint <- do.call(choose_joint_pool_entries, c(list(tree = tree,
        baseline_picks = lapply(baseline, `[[`, "matchups"), teams_by_name = split(teams, teams$Team),
        model_results = model, draws = plan$draws, round_weights = pool$round_points), plan$search))
    favorites <- flatten_matchup_results(simulate_full_bracket(teams, model, draws = plan$draws,
        actual_play_in_results = opening, log_matchups = FALSE, log_stage_progress = FALSE))
    joint$favorites <- picks_to_vector(joint$games, favorites)
    joint$slots <- baseline[[1]]$matchups
    joint
}

#' Count newly backed winners once per played game in each tournament
#' @param baseline,pair Two v1.0 pick vectors and two joint pick vectors.
#' @param played Logical mask for the games scored.
#' @param winners Vector of realized winner ids.
#' @param outcomes Shared evaluation tournaments by game.
#' @return Number of new picks, observed successes and predictive probability by count.
#' @keywords internal
paired_new_picks <- function(baseline, pair, played, winners, outcomes) {
    new <- lapply(pair, function(pick) played & pick != baseline[[1]] & pick != baseline[[2]])
    new[[2]] <- new[[2]] & pair[[2]] != pair[[1]]
    count <- sum(unlist(new))
    hits <- numeric(nrow(outcomes))
    observed <- 0L
    for (i in 1:2) {
        for (g in which(new[[i]])) {
            observed <- observed + (winners[g] == pair[[i]][g])
            hits <- hits + (outcomes[, g] == pair[[i]][g])
        }
    }
    list(count = count, correct = observed, pmf = tabulate(hits + 1L, nbins = count + 1L) / nrow(outcomes))
}

#' Score frozen picks on played slots only, including in the evaluation simulations
#' @param forecast Output of paired_replay_forecast().
#' @param actual Validated results for one season.
#' @param pool Frozen scoring settings.
#' @return A season comparison, game ledger, predictive mass and search details.
#' @keywords internal
score_paired_replay <- function(forecast, actual, pool) {
    games <- forecast$games
    baseline <- forecast$baseline
    pair <- forecast$pair
    scored <- games$round != "First Four"
    main <- actual[actual$round != "First Four", ]
    slots <- forecast$slots[forecast$slots$round != "First Four", ]
    reference <- score_bracket_against_results(slots, main, pool$round_points)
    # Match the bracket tree to the standard regional slot keys through the
    # first baseline entry. Each team can win at most one game per round.
    lookup <- reference$comparison
    index <- match(paste(games$round[scored], games$teams[baseline[[1]][scored]]),
        paste(lookup$round, lookup$predicted_winner))
    if (anyNA(index) || anyDuplicated(index) || length(index) != nrow(lookup) ||
        reference$summary$total_games != nrow(main)) {
        stop_with_message("Could not match every scored slot to the forecast")
    }
    lookup <- lookup[index, ]
    winners <- rep(NA_integer_, length(scored))
    winners[scored] <- match(lookup$actual_winner, games$teams)
    played <- !is.na(winners)
    if (sum(played) != nrow(main) ||
        !all(vapply(which(played), function(g) winners[g] %in% games$eligible[[g]], logical(1)))) {
        stop_with_message("Actual winner outside its forecast slot")
    }
    # Apply this mask only after selection. In 2021 one game went unplayed.
    games$weight[!played] <- 0
    result <- matrix(winners, nrow = 1L)
    score <- function(pick) score_picks_on_outcomes(games, result, pick)
    old <- vapply(baseline, score, numeric(1))
    joint <- vapply(pair, score, numeric(1))
    if (old[1] != reference$summary$bracket_score) stop_with_message("Baseline score mismatch")
    outcomes <- forecast$evaluation_outcomes
    comparison <- if (all(played == scored)) forecast$comparison else
        compare_entry_pairs(games, outcomes, pair, baseline)
    new <- paired_new_picks(baseline, pair, played, winners, outcomes)
    overlap <- function(picks) sum(played & picks[[1]] == picks[[2]])
    year <- unique(main$Year)
    scores <- tibble::tibble(Year = year, games = sum(played), favorites = score(forecast$favorites),
        baseline_1 = old[1], baseline_2 = old[2], baseline_best = max(old),
        joint_1 = joint[1], joint_2 = joint[2], joint_best = max(joint), gain = max(joint) - max(old),
        baseline_overlap = overlap(baseline), joint_overlap = overlap(pair),
        expected_baseline_1 = comparison$baseline_entry_means[[1]][1],
        expected_baseline_2 = comparison$baseline_entry_means[[1]][2],
        expected_joint_1 = comparison$proposed_entry_means[[1]][1],
        expected_joint_2 = comparison$proposed_entry_means[[1]][2],
        expected_baseline = comparison$baseline_best, expected_joint = comparison$proposed_best,
        expected_gain = comparison$difference, mc_se = comparison$difference_se,
        new_picks = new$count, new_correct = new$correct)
    names_for <- function(pick) games$teams[pick[scored]]
    ledger <- tibble::tibble(Year = year, region = lookup$region, round = lookup$round,
        game_index = lookup$matchup_number, played = played[scored], winner = lookup$actual_winner,
        points = games$weight[scored], favorites = names_for(forecast$favorites),
        baseline_1 = names_for(baseline[[1]]), baseline_2 = names_for(baseline[[2]]),
        joint_1 = names_for(pair[[1]]), joint_2 = names_for(pair[[2]]))
    list(scores = scores, ledger = ledger, pmf = new$pmf, search = forecast$search)
}

#' Refit the v1.0 winner model and replay one held-out tournament
#' @param year Target season, as a string.
#' @param teams,results Normalized historical inputs.
#' @param config,plan Project configuration and frozen replay settings.
#' @return Season evidence, including training and cutoff provenance.
#' @keywords internal
paired_replay_season <- function(year, teams, results, config, plan) {
    field <- prepare_current_teams(teams, year)
    actual <- results[results$Year == year, ]
    cutoff <- annual_replay_cutoffs(year, config)
    opening <- paired_replay_opening(year, field, actual, cutoff)
    history <- load_tournament_history(config, teams, results, year)
    expected <- as.character(setdiff(2008:(as.integer(year) - 1L), 2020L))
    if (!identical(history$historical_years, expected) ||
        !setequal(as.character(history$historical_matchups$Year), expected)) {
        stop_with_message("Replay must train on all and only completed earlier seasons since 2008")
    }
    model <- fit_tournament_model(history$historical_matchups,
        predictor_columns = core_matchup_predictor_columns(config$model$required_predictors),
        engine = config$model$engine, random_seed = config$model$random_seed,
        prior_type = config$model$prior_type, include_diagnostics = FALSE, use_cache = FALSE)
    forecast <- paired_replay_forecast(field, opening, model, plan)
    evidence <- score_paired_replay(forecast, actual, plan$pool)
    evidence$scores$training_years <- paste(history$historical_years, collapse = ", ")
    evidence$scores$training_games <- nrow(history$historical_matchups)
    evidence$scores$entry_cutoff <- cutoff$entry_cutoff
    evidence$cutoff <- cutoff
    evidence$fit <- summary(model$model)
    evidence
}

#' Evaluate the frozen rule on the complete primary series
#' @param seasons Paired season results including a separate design example.
#' @param plan Frozen replay settings.
#' @return Tournament-level interval, predictive count distribution and decision checks.
#' @keywords internal
summarize_paired_replay <- function(seasons, plan) {
    years <- vapply(seasons, function(s) s$scores$Year, character(1))
    if (anyDuplicated(years) || !setequal(years, c(plan$primary, plan$example))) {
        stop_with_message("Replay needs each planned year exactly once")
    }
    primary <- seasons[match(plan$primary, years)]
    scores <- dplyr::bind_rows(lapply(primary, `[[`, "scores"))
    gains <- scores$gain
    if (any(!is.finite(gains))) stop_with_message("Missing paired score")
    best <- which.max(gains)
    estimate <- mean(gains)
    half_width <- stats::qt(0.975, length(gains) - 1L) * stats::sd(gains) / sqrt(length(gains))
    without_best <- mean(gains[-best])

    # Convolve season counts, never align simulation row numbers across years.
    # The same random seeds are deliberately reused each season.
    mass <- 1
    for (season in primary) {
        p <- season$pmf
        if (!isTRUE(length(p) == season$scores$new_picks + 1L && all(p >= 0) && abs(sum(p) - 1) < 1e-10)) {
            stop_with_message("Invalid new-pick count distribution")
        }
        total <- numeric(length(mass) + length(p) - 1L)
        for (i in seq_along(p)) {
            at <- seq_along(mass) + i - 1L
            total[at] <- total[at] + mass * p[i]
        }
        mass <- total
    }
    quantiles <- vapply(c(0.025, 0.975), function(q) which(cumsum(mass) >= q)[1] - 1L, integer(1))
    observed <- sum(scores$new_correct)
    checks <- c(positive = estimate > 0, robust = without_best >= 0, new_picks = observed >= quantiles[1])
    list(gain = estimate, lower = estimate - half_width, upper = estimate + half_width,
        best_year = scores$Year[best], without_best = without_best,
        new_picks = sum(scores$new_picks), observed = observed,
        predicted = sum((seq_along(mass) - 1) * mass), predictive_range = quantiles,
        pmf = mass, checks = checks, recommend_joint = all(checks))
}

#' Format a single account of the primary comparison and the design example
#' @param scores Season rows with both individual entries and their maxima.
#' @param decision Primary-series summary.
#' @param plan,commit Replay settings and source revision.
#' @return Markdown lines for the private research report.
#' @keywords internal
paired_replay_report <- function(scores, decision, plan, commit) {
    d <- decision
    primary <- scores[scores$Year %in% plan$primary, ]
    rows <- function(s) c(
        "| Season | Games | Favorites | v1.0 A / B | Best | Joint A / B | Best | Gain |",
        "|---|---:|---:|---:|---:|---:|---:|---:|",
        sprintf("| %s | %d | %d | %d / %d | %d | %d / %d | %d | %+d |",
            s$Year, s$games, s$favorites, s$baseline_1, s$baseline_2, s$baseline_best,
            s$joint_1, s$joint_2, s$joint_best, s$gain))
    pass <- ifelse(d$checks, "Pass", "Fail")
    c("# Choosing two ESPN brackets together", "",
        sprintf("**%s** The live strategy stays at v1.0 pending owner review.",
            if (d$recommend_joint) "Recommend the joint pair for review." else "Keep v1.0."),
        "", sprintf("Across %d tournaments and %d scored games, the joint pair gained **%+.2f points** on average (95%% paired t interval %+.2f to %+.2f).",
            nrow(primary), sum(primary$games), d$gain, d$lower, d$upper),
        sprintf("It scored higher in %d seasons, tied in %d and scored lower in %d. Each tournament has equal weight.",
            sum(primary$gain > 0), sum(primary$gain == 0), sum(primary$gain < 0)),
        "", "## Frozen checks", "",
        sprintf("1. **%s** \u2014 Mean gain must be positive.", pass[1]),
        sprintf("2. **%s** \u2014 Removing %s, the largest gain, leaves %+.2f points per season. Zero or better passes.",
            pass[2], d$best_year, d$without_best),
        sprintf("3. **%s** \u2014 %d of %d new picks won. The model expected %.1f successes with a central 95%% predictive range of %d to %d. A count below %d fails.",
            pass[3], d$observed, d$new_picks, d$predicted, d$predictive_range[1],
            d$predictive_range[2], d$predictive_range[1]),
        "", "A new pick backs a winner in a game where neither original entry did. A shared new pick counts once. The third check flags unusually few successes. Passing it alone provides limited evidence about model accuracy.",
        "", "## Realized points", "",
        "Gain is the better joint score minus the better v1.0 score. The two best scores can come from different entries. Favorites always picks the predicted winner in each matchup.",
        "", rows(primary),
        "", "## Overlap and model expectations", "",
        "Overlap counts played games with the same pick on both entries. Simulated points average the better score on each shared evaluation tournament. MC SE measures simulation error in that difference for fixed picks and a fitted model. The interval above measures variation across seasons.",
        "", "| Season | Overlap v1.0 / joint | Expected v1.0 | Expected joint | Difference | MC SE | New picks won |",
        "|---|---:|---:|---:|---:|---:|---:|",
        sprintf("| %s | %d / %d | %.2f | %.2f | %+.2f | %.2f | %d / %d |",
            primary$Year, primary$baseline_overlap, primary$joint_overlap, primary$expected_baseline,
            primary$expected_joint, primary$expected_gain, primary$mc_se, primary$new_correct, primary$new_picks),
        "", "## 2026 design example", "",
        "This tournament informed the strategy and is excluded from all three checks.", "",
        rows(scores[scores$Year == plan$example, ]),
        "", "## Scope and reproducibility", "",
        "2008\u201315 supply training history before the first archived entry cutoff. There was no 2020 tournament. Selection uses only earlier completed tournaments, Selection Sunday ratings and verified Opening Round winners. The archived schedules supply timing evidence where exact finish times are missing. The unplayed 2021 game is excluded only after selection.",
        "", "This retrospective comparison has nine observations. A few decisive later-round wins can dominate the mean. The interval assumes independent season differences and is approximate with so few observations. Pool wins require a separate study.",
        "", sprintf("Source `%s`. Each season uses %d posterior draws and %d selection and %d evaluation tournaments.",
            commit, plan$draws, plan$search$selection_sims, plan$search$evaluation_sims),
        "See `seasons.csv` for training windows, individual expectations and cutoffs, `picks.csv` for game-level scoring and `evidence.rds` for settings, input fingerprints, model summaries, searches and predictive counts.")
}

#' Save a complete replay without exposing an interrupted run as final
#' @param teams,results Validated historical inputs.
#' @param config Project configuration.
#' @param commit Clean source revision.
#' @param run_id Unique directory name for this run.
#' @return Path to the completed output directory.
#' @keywords internal
run_paired_replay <- function(teams, results, config, commit, run_id) {
    plan <- paired_replay_plan(config)
    destination <- file.path(config$output$path, "paired_replay", run_id)
    stage <- paste0(destination, ".partial")
    if (file.exists(destination) || !dir.create(stage, recursive = TRUE, showWarnings = FALSE)) {
        stop_with_message("Cannot create a fresh replay directory")
    }
    # Setters return the prior functions and levels, even for the default logger.
    log_path <- file.path(stage, paste0(run_id, ".log"))
    old_appender <- logger::log_appender(logger::appender_tee(log_path))
    old_threshold <- logger::log_threshold(logger::INFO)
    on.exit({
        logger::log_appender(old_appender)
        logger::log_threshold(old_threshold)
    })
    years <- c(plan$primary, plan$example)
    seasons <- lapply(years, function(year) {
        logger::log_info("Replaying {year} at {commit}")
        season <- paired_replay_season(year, teams, results, config, plan)
        logger::log_info("Finished {year} with {season$scores$games} scored games")
        season
    })
    decision <- summarize_paired_replay(seasons, plan)
    scores <- dplyr::bind_rows(lapply(seasons, `[[`, "scores"))
    ledger <- dplyr::bind_rows(lapply(seasons, `[[`, "ledger"))
    evidence <- list(commit = commit, run_id = run_id, plan = plan, model = config$model,
        input_sha256 = digest::digest(list(teams, results), algo = "sha256"),
        seasons = stats::setNames(seasons, years), decision = decision, session = utils::sessionInfo())
    saveRDS(evidence, file.path(stage, "evidence.rds"))
    readr::write_csv(scores, file.path(stage, "seasons.csv"))
    readr::write_csv(ledger, file.path(stage, "picks.csv"))
    writeLines(paired_replay_report(scores, decision, plan, commit), file.path(stage, "replay.md"))
    if (!file.rename(stage, destination)) stop_with_message("Could not finalize the paired replay")
    destination
}
