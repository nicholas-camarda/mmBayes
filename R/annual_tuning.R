#' Read verified historical entry cutoffs for completed tournaments
#' @param years Completed years eligible for replay.
#' @param config Project configuration.
#' @return A table of cutoff timestamps, completed Opening Round counts and sources.
#' @keywords internal
annual_replay_cutoffs <- function(years, config) {
    archived <- historical_entry_cutoffs()
    current <- lapply(setdiff(years, archived$Year), function(year) {
        path <- file.path(config$runtime$root, "selection-week", year, "status.json")
        if (!file.exists(path)) return(NULL)
        state <- jsonlite::read_json(path)
        if (!identical(state$phase, "ready") || is.null(state$deadline) ||
            is.null(state$release$verified_at) || state$release$verified_at >= state$deadline) return(NULL)
        state <- finish_selection_release(state, config, default_publish_root(), NULL, Sys.time)
        data.frame(Year = year, entry_cutoff = state$deadline, opening_games = state$opening_games_completed,
            last_opening_tip = NA_character_, source = sprintf("Verified release %s", state$release$run_id))
    })
    dplyr::bind_rows(archived, dplyr::bind_rows(current)) %>% dplyr::filter(Year %in% years)
}

#' Score tournament entries at their verified historical entry cutoff
#' @param year Holdout tournament year.
#' @param train_years Seasons used to fit the winner model.
#' @param teams Announced holdout field with Selection Sunday ratings.
#' @param actual Completed holdout results used for scoring.
#' @param model A fit using only earlier tournaments.
#' @param predictions Probabilities for actual main-bracket matchups.
#' @param cutoff Verified entry-time information for the holdout.
#' @param pool Scoring and champion rules used for both strategies.
#' @param draws Number of posterior draws.
#' @return Paired scores and the held-out game probabilities.
#' @keywords internal
replay_tuning_holdout <- function(year, train_years, teams, actual, model, predictions, cutoff, pool, draws) {
    if (any(as.integer(train_years) >= as.integer(year)) || any(teams$Year != year) || any(actual$Year != year)) {
        stop_with_message("The tuning replay can only train on seasons before the held-out tournament")
    }
    opening <- prepare_current_play_in_results(teams, actual, year)
    if (nrow(cutoff) != 1L || nrow(opening) != cutoff$opening_games ||
        nrow(opening) != expected_play_in_games(year)) {
        stop_with_message("The tuning replay requires a verified cutoff and all pre-lock Opening Round results")
    }
    dates <- actual$completed_at[actual$round == "First Four"]
    if (any(dates >= cutoff$entry_cutoff, na.rm = TRUE)) {
        stop_with_message("The tuning replay cannot use Opening Round games after the entry cutoff")
    }
    main <- actual %>% dplyr::filter(round != "First Four")
    probabilities <- predictions %>% dplyr::filter(round != "First Four")
    entries <- generate_pool_entries(teams, model, draws, opening, pool$entries, pool$round_points,
        pool$champion_margin_points)
    tree <- attr(entries, "tree")
    pure <- choose_pool_entries(tree, teams, pool$entries, champion_margin = 0)
    alternatives <- build_pool_candidate_brackets(pure, teams, model, draws, opening)
    favorites <- flatten_matchup_results(simulate_full_bracket(teams, model, draws = draws,
        actual_play_in_results = opening, log_matchups = FALSE, log_stage_progress = FALSE))
    score <- function(picks) {
        scoring <- picks %>% dplyr::filter(round != "First Four")
        result <- score_bracket_against_results(scoring, main, pool$round_points)$summary
        if (result$total_games != nrow(main)) stop_with_message("The tuning replay did not score all completed slots")
        result
    }
    favorite_score <- score(favorites)
    metrics <- holdout_metrics(probabilities$predicted_prob, probabilities$actual_outcome)
    comparisons <- purrr::map_dfr(seq_along(entries), function(index) {
        baseline <- score(entries[[index]]$matchups)
        candidate <- score(alternatives[[index]]$matchups)
        tibble::tibble(Year = year, entry = index, entry_cutoff = cutoff$entry_cutoff,
            cutoff_source = cutoff$source, training_years = paste(train_years, collapse = ", "),
            games = nrow(main), baseline_points = baseline$bracket_score, pure_points = candidate$bracket_score,
            points_difference = candidate$bracket_score - baseline$bracket_score,
            baseline_correct = baseline$correct_picks, pure_correct = candidate$correct_picks,
            correct_difference = candidate$correct_picks - baseline$correct_picks,
            favorite_points = favorite_score$bracket_score, favorite_correct = favorite_score$correct_picks,
            baseline_champion = entries[[index]]$champion, pure_champion = alternatives[[index]]$champion,
            baseline_cost_vs_best = entries[[index]]$cost_vs_best, pure_cost_vs_best = alternatives[[index]]$cost_vs_best,
            log_loss = metrics$log_loss, log_loss_difference = 0, brier = metrics$brier)
    })
    list(comparisons = comparisons, probabilities = probabilities)
}

#' Decide whether the test rule advances using earlier tournaments alone
#' @param comparisons Per-entry tournament comparisons.
#' @param development_through Last season eligible for rule selection.
#' @return Whether pure expected points earned more primary-entry points on average.
#' @keywords internal
advance_tuning_candidate <- function(comparisons, development_through) {
    if (nrow(comparisons) == 0L) return(FALSE)
    development <- dplyr::filter(comparisons, entry == 1L, as.integer(Year) <= development_through)
    nrow(development) > 0L && mean(development$points_difference) > 0
}

#' Identify the historical inputs to the annual comparison
#' @param history Historical tournament inputs.
#' @return The replay data, without an empty semifinal assignment column.
#' @keywords internal
annual_tuning_inputs <- function(history) {
    teams <- history$historical_teams
    # Adding the announced field can add its semifinal column to the workbook.
    # Only historical assignments can change the replay.
    if (all(is.na(teams[["semifinal_entry"]]))) {
        teams$semifinal_entry <- NULL
    }
    list(teams, history$historical_actual_results)
}

#' Run and cache the historical strategy comparison for the next release
#' @param config Normalized project configuration.
#' @param history Historical tournament inputs, ending before the bracket season.
#' @param source_commit Code revision that produced the evidence.
#' @return Yearly comparisons, calibration, provenance and omissions.
#' @keywords internal
prepare_annual_tuning <- function(config, history, source_commit) {
    development_through <- 2021L
    first_year <- 2016L
    years <- as.character(history$historical_years[as.integer(history$historical_years) >= first_year])
    cutoffs <- annual_replay_cutoffs(years, config)
    pool <- resolve_pool_settings(config)
    key <- digest::digest(list(source_commit, annual_tuning_inputs(history),
        config$model, pool, cutoffs, development_through), algo = "sha256")
    cache <- file.path(config$runtime$root, "annual-tuning", as.character(history$bracket_year), paste0(key, ".rds"))
    if (file.exists(cache)) return(readRDS(cache))

    results <- list()
    inspect <- function(year, train_years, teams, actual, model, predictions) {
        cutoff <- cutoffs[cutoffs$Year == year, , drop = FALSE]
        if (nrow(cutoff) == 0L) return(invisible(NULL))
        results[[year]] <<- replay_tuning_holdout(year, train_years, teams, actual, model, predictions,
            cutoff, pool, tournament_draw_budget(config))
    }
    run_rolling_backtest(history$historical_teams, history$historical_actual_results,
        predictor_columns = core_matchup_predictor_columns(config$model$required_predictors),
        engine = config$model$engine %||% "stan_glm", bart_config = config$model$bart,
        random_seed = config$model$random_seed, draws = tournament_draw_budget(config),
        cache_dir = config$output$model_cache_path, use_cache = isTRUE(config$output$use_model_cache %||% TRUE),
        interaction_terms = unlist(config$model$interaction_terms), prior_type = config$model$prior_type %||% "normal",
        inspect_holdout = inspect)
    comparisons <- dplyr::bind_rows(lapply(results, `[[`, "comparisons"))
    calibration <- tibble::tibble()
    if (nrow(comparisons) > 0L) {
        comparisons <- dplyr::mutate(comparisons,
            period = ifelse(as.integer(Year) <= development_through, "development", "later evaluation"),
            .after = Year)
        later <- results[as.integer(names(results)) > development_through]
        predictions <- dplyr::bind_rows(lapply(later, `[[`, "probabilities"))
        if (nrow(predictions) > 0L) {
            calibration <- summarize_calibration(predictions)
        }
    }
    evidence <- list(bracket_year = history$bracket_year, comparisons = comparisons, calibration = calibration,
        skipped_years = setdiff(years, names(results)), cutoffs = cutoffs, development_through = development_through,
        candidate_advanced = advance_tuning_candidate(comparisons, development_through),
        source_commit = source_commit, input_sha256 = key, model = config$model, pool = pool)
    dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
    staged <- tempfile(".annual-tuning-", dirname(cache))
    on.exit(unlink(staged), add = TRUE)
    saveRDS(evidence, staged)
    if (!file.rename(staged, cache)) stop_with_message("Could not save the annual tuning comparison")
    evidence
}

#' Write the annual tuning evidence and the announced-field comparison
#' @param evidence Cached historical comparison.
#' @param config Normalized project configuration.
#' @param forecast Optional finished forecast for the announced field.
#' @return Paths to the report and its machine-readable evidence.
#' @keywords internal
write_annual_tuning <- function(evidence, config, forecast = NULL) {
    comparisons <- evidence$comparisons
    # With best_of_set the delivered entries follow a different rule from the one replayed below.
    together <- identical(evidence$pool$selection %||% "expected_score", "best_of_set")
    reference <- if (together) "v1.0 reference" else "current rule"
    primary <- if (nrow(comparisons) > 0L) {
        dplyr::filter(comparisons, entry == 1L)
    } else {
        comparisons
    }
    early <- primary[which(primary$period == "development"), ]
    later <- primary[which(primary$period == "later evaluation"), ]
    describe <- function(rows, label) {
        if (nrow(rows) == 0L) return(sprintf("- %s. No verified tournaments available.", label))
        sprintf(paste0("- %s (%s). Entry 1 averaged %.1f points with the ", reference, ", %.1f with pure expected ",
            "points, and %.1f for the favorites bracket. Mean correct picks were %.1f, %.1f and %.1f respectively."),
            label, paste(rows$Year, collapse = ", "), mean(rows$baseline_points), mean(rows$pure_points),
            mean(rows$favorite_points), mean(rows$baseline_correct), mean(rows$pure_correct), mean(rows$favorite_correct))
    }
    field <- character()
    if (!is.null(forecast)) {
        tree <- attr(forecast$candidates, "tree")
        data <- forecast$data
        choices <- choose_pool_entries(tree, data$current_teams, evidence$pool$entries, champion_margin = 0)
        alternatives <- build_pool_candidate_brackets(choices, data$current_teams, forecast$model,
            forecast$draws_budget, data$current_play_in_results)
        field <- purrr::map_chr(seq_along(forecast$candidates), function(index) {
            original <- forecast$candidates[[index]]
            candidate <- alternatives[[index]]
            original_picks <- dplyr::filter(original$matchups, round != "First Four")
            candidate_picks <- dplyr::filter(candidate$matchups, round != "First Four")
            different <- original_picks$winner != candidate_picks$winner[match(original_picks$slot_key, candidate_picks$slot_key)]
            if (anyNA(different) || length(different) != 63L) {
                stop_with_message("The announced-field strategies must share the 63 scoring slots")
            }
            order <- match(original_picks$slot_key, candidate_picks$slot_key)
            changed <- sprintf("  - %s, %s game %d. %s to %s.",
                original_picks$region[different], original_picks$round[different], original_picks$matchup_number[different],
                original_picks$winner[different], candidate_picks$winner[order[different]])
            summary <- if (together) {
                sprintf("- Entry %d. Delivered champion %s (%.1f expected points). The zero-margin alternative with distinct champions (the v1.0 rule without its near-tie allowance, so entry %d is the best bracket whose champion differs from the earlier ones) would pick %s (%.1f) and differ in %d of 63 picks. It is neither the delivered optimizer nor the original v1.0 rule, and this is a reference, not a test of the delivered rule.",
                    index, original$champion, original$expected_score, index, candidate$champion, candidate$expected_score,
                    sum(different))
            } else {
                sprintf("- Entry %d. Delivered champion %s (%.1f expected points). Pure expected points would pick %s (%.1f) and change %d of 63 picks.",
                    index, original$champion, original$expected_score, candidate$champion, candidate$expected_score,
                    sum(different))
            }
            paste(c(summary, changed), collapse = "\n")
        })
    }
    second <- if (nrow(comparisons) > 0L) dplyr::filter(comparisons, entry == 2L,
        period == "later evaluation") else comparisons
    note <- if (length(evidence$skipped_years)) {
        sprintf("Missing comparable replay evidence for %s. Those seasons were omitted.", paste(evidence$skipped_years, collapse = ", "))
    }
    short <- if (nrow(primary) > 0L) primary$Year[primary$games != 63L] else character()
    selection <- if (together) {
        "The replay does not test the delivered rule and does not decide whether it is used."
    } else if (isTRUE(evidence$candidate_advanced)) {
        "Pure expected points earned more points for Entry 1 in the earlier tournaments and advanced for later evaluation."
    } else {
        "The earlier tournaments did not favor moving pure expected points into use. The preplanned comparison below still shows how both rules scored."
    }
    rationale <- if (together) {
        "The delivered entries follow the configured rule above. This replay is shown only as a v1.0 reference and supports no claim about it."
    } else if (nrow(later) == 0L) {
        "The release keeps the current rule while later comparison seasons are collected."
    } else if (all(later$points_difference == 0)) {
        "The two rules earned the same Entry 1 score in each later tournament. The release keeps the current rule."
    } else {
        "Each tournament supplies one comparison. The release keeps the current rule while differences are checked on newly completed seasons."
    }
    lines <- c(sprintf("# %s bracket tuning", evidence$bracket_year), "",
        if (together) {
            c(sprintf("**Delivery policy: best of set.** The shipped entries (%d) are chosen together to maximize the expected best score on shared simulated tournaments. Picks must differ between entries; champions may repeat. The historical replay below uses the v1.0 expected-points rule and is a labeled reference only.", evidence$pool$entries), "")
        } else {
            c("The shipped entries use the current model and pick rule. This year's comparison tests choosing the highest expected point total without a near-tie allowance. Both rules use the same win probabilities.", "")
        },
        sprintf("The game model (%s) turns a team rating gap (%s) into a win probability using ratings through Selection Sunday. Bracket scores use configured round weights (%s). Opening Round winners were available at the replay cutoffs.",
            evidence$model$engine %||% "stan_glm", paste(evidence$model$required_predictors, collapse = ", "),
            paste(evidence$pool$round_points, collapse = ", ")), "",
        if (together) "## Historical results (v1.0 reference only)" else "## Historical results", "", describe(early, "Earlier development tournaments"), selection,
        describe(later, "Later retrospective evaluation"),
        if (nrow(later)) sprintf("- Pure expected points changed Entry 1's realized score by %+.1f points per tournament on average. Individual differences ranged from %+g to %+g points. Mean game log loss was %.3f and mean Brier score was %.3f for both strategies.",
            mean(later$points_difference), min(later$points_difference), max(later$points_difference), mean(later$log_loss), mean(later$brier)),
        if (nrow(second)) sprintf(paste0("- ", if (together) "v1.0 reference: " else "", "A second entry with a different champion cost %.2f expected points below the best possible bracket on average under the ", reference, ", and %.2f under pure expected points. ",
            "It scored %.1f and %.1f actual points respectively."), mean(second$baseline_cost_vs_best),
            mean(second$pure_cost_vs_best), mean(second$baseline_points), mean(second$pure_points)), "",
        rationale, "The companion files contain differences by tournament and compare predicted win rates with observed results in the later years.",
        if (length(short)) sprintf("Only played games were scored in %s because part of the main bracket was canceled.", paste(short, collapse = ", ")),
        note, if (length(field)) c("", "## Effect on this year's picks", "", field), "",
        sprintf("Code revision `%s`.", evidence$source_commit))
    root <- config$output$path
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    files <- file.path(root, c("annual_tuning.md", "annual_tuning_comparison.csv", "annual_tuning_evidence.json"))
    writeLines(lines, files[[1]], useBytes = TRUE)
    readr::write_csv(comparisons, files[[2]])
    evidence$comparisons <- NULL
    jsonlite::write_json(evidence, files[[3]], dataframe = "rows", auto_unbox = TRUE, pretty = TRUE)
    files
}
