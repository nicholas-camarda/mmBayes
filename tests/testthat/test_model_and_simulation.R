test_that("fit_tournament_model returns a matchup-model object", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L

    loaded <- load_tournament_data(config)

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    model_results <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123
    )

    expect_true(is.list(model_results))
    expect_true(all(c("engine", "model", "diagnostics", "scaling_reference", "predictor_columns") %in% names(model_results)))
    expect_equal(model_results$engine, "stan_glm")
})

test_that("fit_total_points_model returns a score-total model object", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L

    loaded <- load_tournament_data(config)

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    total_model <- fit_total_points_model(
        historical_total_points = build_total_points_training_rows(loaded$historical_actual_results),
        random_seed = 123
    )

    expect_true(is.list(total_model))
    expect_equal(total_model$outcome, "total_points")
    expect_true(all(c("engine", "model", "scaling_reference", "predictor_columns") %in% names(total_model)))
})

test_that("fit_tournament_model reuses a cached fit when the inputs are unchanged", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L

    loaded <- load_tournament_data(config)
    cache_dir <- tempfile(pattern = "mmBayes-model-cache-")
    dir.create(cache_dir, recursive = TRUE)

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    first_fit <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123,
        include_diagnostics = FALSE,
        cache_dir = cache_dir
    )

    expect_true(file.exists(first_fit$cache_path))

    cached_result <- readRDS(first_fit$cache_path)
    cached_result$cache_marker <- "cached"
    saveRDS(cached_result, first_fit$cache_path)

    second_fit <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123,
        include_diagnostics = FALSE,
        cache_dir = cache_dir
    )

    expect_equal(second_fit$cache_marker, "cached")
    expect_equal(second_fit$cache_path, first_fit$cache_path)
    expect_equal(second_fit$predictor_columns, first_fit$predictor_columns)
})

test_that("matchup predictions are approximately antisymmetric", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L

    loaded <- load_tournament_data(config)

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    model_results <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123
    )

    east_teams <- loaded$current_teams %>%
        dplyr::filter(Region == "East") %>%
        dplyr::arrange(Seed, Team)
    team_a <- east_teams[1, , drop = FALSE]
    team_b <- east_teams[2, , drop = FALSE]

    p_ab <- mean(predict_matchup_probabilities(team_a, team_b, "Round of 64", model_results, draws = 25))
    p_ba <- mean(predict_matchup_probabilities(team_b, team_a, "Round of 64", model_results, draws = 25))

    expect_lt(abs((p_ab + p_ba) - 1), 0.5)
})

test_that("simulate_full_bracket returns region and final four structure", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    loaded <- load_tournament_data(config)
    model_results <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123
    )
    simulation <- simulate_full_bracket(loaded$current_teams, model_results, draws = 25)
    flattened <- flatten_matchup_results(simulation)

    expect_true(all(c("region_results", "final_four") %in% names(simulation)))
    expect_equal(sort(names(simulation$region_results)), sort(c("East", "West", "South", "Midwest")))
    expect_true(any(flattened$round == "First Four"))
    expect_true(all(c("semifinalists", "semifinals", "championship", "champion") %in% names(simulation$final_four)))
})

test_that("stochastic bracket simulation can use one coherent posterior draw index", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    current_teams <- team_data %>%
        dplyr::filter(Year == "2025")

    testthat::local_mocked_bindings(
        calculate_win_probabilities = function(...) {
            list(
                mean = 0.5,
                ci_lower = 0,
                ci_upper = 1,
                sd = 0.5,
                draws = c(0, 1),
                model_mean = 0.5,
                line_prob = NA_real_,
                blend_weight = 0,
                used_betting_line = FALSE
            )
        },
        .package = "mmBayes"
    )

    set.seed(123)
    simulation <- simulate_full_bracket(
        all_teams = current_teams,
        model_results = list(),
        draws = 2L,
        deterministic = FALSE,
        log_matchups = FALSE,
        posterior_draw_index = 2L
    )
    flattened <- flatten_matchup_results(simulation)

    expect_true(all(flattened$posterior_draw_index == 2L))
    expect_true(all(flattened$decision_prob_A == 1))
    expect_true(all(flattened$winner == flattened$teamA))
})

test_that("candidate generation adds decision metadata and an alternate bracket", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    loaded <- load_tournament_data(config)
    model_results <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123,
        include_diagnostics = FALSE
    )
    total_model <- fit_total_points_model(
        historical_total_points = build_total_points_training_rows(loaded$historical_actual_results),
        random_seed = 123,
        include_diagnostics = FALSE
    )

    candidates <- with_fixture_builder(generate_pool_entries(
        all_teams = loaded$current_teams,
        model_results = model_results,
        draws = 25L,
        n_entries = 2L
    ))
    decision_sheet <- build_decision_sheet(candidates)
    total_predictions <- predict_candidate_total_points(
        candidates = candidates,
        current_teams = loaded$current_teams,
        total_points_model = total_model,
        draws = 25L
    )
    play_in_resolution <- summarize_play_in_resolution(
        current_teams = loaded$current_teams,
        actual_play_in_results = loaded$current_play_in_results
    )

    expect_true(length(candidates) >= 1)
    expect_equal(candidates[[1]]$type, "expected_score")
    if (length(candidates) > 1) {
        expect_false(identical(candidates[[1]]$champion, candidates[[2]]$champion))
    }
    expect_true(all(c("decision_rank", "confidence_tier", "upset_leverage", "inspection_flag", "inspection_level") %in% names(candidates[[1]]$matchups)))
    expect_true(all(c("candidate_1_pick", "candidate_2_pick", "candidate_diff_flag", "decision_score", "inspection_flag", "inspection_level") %in% names(decision_sheet)))
    expect_equal(
        as.character(unique(decision_sheet$region)),
        c("East", "South", "Midwest", "West", "National")
    )
    expect_true(all(decision_sheet$confidence_tier %in% c("Lock", "Lean", "Toss-up", "Volatile")))
    expect_true(nrow(total_predictions$candidate_summaries) >= 1)
    expect_true(nrow(total_predictions$championship_distribution) >= 1)
    expect_true(nrow(total_predictions$matchup_summaries) >= nrow(candidates[[1]]$matchups))
    expect_equal(
        total_predictions$candidate_summaries$recommended_tiebreaker_points,
        as.integer(round(total_predictions$candidate_summaries$predicted_total_median))
    )
    expect_equal(
        total_predictions$championship_distribution %>%
            dplyr::group_by(candidate_id) %>%
            dplyr::summarise(probability = sum(probability), .groups = "drop") %>%
            dplyr::pull(probability),
        rep(1, nrow(total_predictions$candidate_summaries)),
        tolerance = 1e-8
    )

    output_dir <- tempfile(pattern = "mmBayes-decision-output-")
    dir.create(output_dir, recursive = TRUE)
    quality_signature <- build_model_quality_signature(list(
        bracket_year = 2026L,
        draws_budget = 25L,
        model = model_results,
        data = list(
            historical_teams = loaded$historical_teams,
            historical_actual_results = loaded$historical_actual_results
        )
    ))
    model_overview <- list(
        matchup = summarize_model_overview(model_results, draws = 25L),
        totals = summarize_model_overview(total_model, draws = 25L)
    )
    fake_quality_backtest <- list(
        summary = tibble::tibble(
            mean_log_loss = 0.401,
            mean_brier = 0.188,
            mean_accuracy = 0.713,
            mean_bracket_score = 85.4,
            mean_correct_picks = 42.7
        ),
        calibration = tibble::tibble(
            mean_predicted = c(0.35, 0.55, 0.75),
            empirical_rate = c(0.30, 0.58, 0.78),
            n_games = c(12L, 16L, 10L)
        )
    )
    quality_artifact <- save_model_quality_artifact(
        fake_quality_backtest,
        output_dir = output_dir,
        quality_signature = quality_signature
    )
    expect_true(file.exists(quality_artifact$latest_path))
    expect_identical(quality_artifact$archive_path, quality_artifact$latest_path)
    expect_equal(length(list.files(file.path(output_dir, "model_quality"), pattern = "^model_quality_.*_pid.*\\.rds$")), 0L)
    resolved_quality <- resolve_model_quality_context(
        backtest = NULL,
        output_dir = output_dir,
        quality_signature = quality_signature,
        allow_fallback = TRUE
    )
    expect_true(isTRUE(resolved_quality$used_cached_quality))
    expect_match(resolved_quality$source_label, "Cached identical validation snapshot")
    resolved_quality$backtest$yearly_metrics <- tibble::tibble(year = c(2018L, 2019L, 2020L))

    live_team_data <- make_fixture_team_features(current_year = 2025, history_years = 2022:2024)
    live_current_results <- make_fixture_current_year_completed_results(live_team_data, current_year = 2025)
    live_performance <- summarize_live_tournament_performance(
        data = list(
            bracket_year = 2025L,
            current_completed_results = live_current_results,
            current_teams = live_team_data %>% dplyr::filter(Year == "2025")
        ),
        model_results = model_results,
        draws = 25L
    )

    decision_outputs <- save_decision_outputs(
        bracket_year = 2026L,
        candidates = candidates,
        output_dir = output_dir,
        current_teams = loaded$current_teams,
        backtest = NULL,
        model_overview = model_overview,
        quality_signature = quality_signature,
        play_in_resolution = play_in_resolution,
        total_points_predictions = total_predictions,
        live_performance = live_performance,
        allow_cached_quality = TRUE
    )
    saved_matchup_totals <- utils::read.csv(decision_outputs$matchup_total_points)

    expect_true(file.exists(decision_outputs$championship_tiebreaker_summary))
    expect_true(file.exists(decision_outputs$championship_tiebreaker_distribution))
    expect_true(file.exists(decision_outputs$matchup_total_points))
    expect_null(decision_outputs$matchup_context)
    expect_true(file.exists(decision_outputs$bracket_payload))
    expect_true(file.exists(decision_outputs$technical_payload))
    expect_true(file.exists(decision_outputs$payload_js))
    expect_null(decision_outputs$dashboard)
    expect_match(live_performance$status, "Monitoring only")
    expect_match(live_performance$status, "Live tournament performance through")
    expect_true(nrow(live_performance$summary) == 1)
    expect_true(nrow(live_performance$main_bracket_summary) == 1)
    expect_true(live_performance$main_bracket_games_played > 0)
    expect_identical(as.character(live_performance$games$round[[1]]), "Round of 32")
    expect_match(live_performance$recent_games_title, "Recent Games")
    expect_true(file.exists(file.path(output_dir, "model_quality", "latest_model_quality.rds")))
    expect_equal(length(list.files(file.path(output_dir, "model_quality"), pattern = "^model_quality_.*_pid.*\\.rds$")), 0L)
    expect_true(isTRUE(decision_outputs$model_quality_used_cached_quality))
    expect_match(decision_outputs$model_quality_source_label, "Cached identical validation snapshot")
    expect_true(all(c("inspection_flag", "inspection_level", "predicted_total_median") %in% names(saved_matchup_totals)))

    first_four_only_results <- live_current_results %>%
        dplyr::filter(round == "First Four")
    first_four_only_performance <- summarize_live_tournament_performance(
        data = list(
            bracket_year = 2025L,
            current_completed_results = first_four_only_results,
            current_teams = live_team_data %>% dplyr::filter(Year == "2025")
        ),
        model_results = model_results,
        draws = 25L
    )
    expect_match(first_four_only_performance$status, "Only First Four games have completed so far")
    expect_equal(first_four_only_performance$main_bracket_games_played, 0L)

    live_without_timestamps <- live_current_results %>%
        dplyr::select(-completed_at)
    no_timestamp_performance <- summarize_live_tournament_performance(
        data = list(
            bracket_year = 2025L,
            current_completed_results = live_without_timestamps,
            current_teams = live_team_data %>% dplyr::filter(Year == "2025")
        ),
        model_results = model_results,
        draws = 25L
    )
    expect_match(no_timestamp_performance$recent_games_title, "Latest Available Games")

    no_game_performance <- summarize_live_tournament_performance(
        data = list(
            bracket_year = 2025L,
            current_completed_results = tibble::tibble(),
            current_teams = live_team_data %>% dplyr::filter(Year == "2025")
        ),
        model_results = model_results,
        draws = 25L
    )
    expect_equal(nrow(no_game_performance$summary), 0L)

    build_metadata <- list(
        rendered_at_label = "April 23, 2026 at 01:15 PM EDT",
        commit_short = "abc1234",
        repo_snapshot_label = "Synced to tracked repo output in this run"
    )
    bracket_payload <- build_bracket_dashboard_payload(
        bracket_year = 2026L,
        candidates = candidates,
        build_metadata = build_metadata
    )
    expect_invisible(validate_dashboard_payload(bracket_payload, "bracket"))
    expect_equal(bracket_payload$build_metadata$commit_short, "abc1234")
    expect_identical(bracket_payload$builder, attr(candidates, "builder"))

    technical_backtest <- list(
        summary = tibble::tibble(
            mean_log_loss = 0.401,
            mean_brier = 0.188,
            mean_accuracy = 0.713,
            mean_bracket_score = 85.4,
            mean_correct_picks = 42.7
        ),
        calibration = tibble::tibble(
            mean_predicted = c(0.35, 0.55, 0.75),
            empirical_rate = c(0.30, 0.58, 0.78),
            n_games = c(12L, 16L, 10L)
        ),
        round_summary = tibble::tibble(
            round = c("Round of 64", "Round of 32"),
            games = c(32L, 16L),
            accuracy = c(0.72, 0.69),
            log_loss = c(0.42, 0.45),
            brier = c(0.18, 0.19),
            empirical_rate = c(0.70, 0.68)
        ),
        yearly_metrics = tibble::tibble(year = c(2018L, 2019L, 2020L))
    )
    technical_payload <- build_technical_dashboard_payload(
        bracket_year = 2026L,
        decision_sheet = decision_sheet,
        candidates = candidates,
        model_quality_context = list(source_label = resolved_quality$source_label, backtest = technical_backtest),
        build_metadata = build_metadata,
        model_overview = model_overview,
        total_points_predictions = total_predictions,
        play_in_resolution = play_in_resolution,
        live_performance = live_performance
    )
    expect_invisible(validate_dashboard_payload(technical_payload, "technical"))
    expect_equal(technical_payload$model_quality$source_label, resolved_quality$source_label)
    expect_true(is.data.frame(technical_payload$ranked_decisions))
    expect_true(is.data.frame(technical_payload$candidate_differences))
    expect_true(is.data.frame(technical_payload$upset_opportunities))
    expect_true(is.data.frame(technical_payload$championship_totals$candidate_summaries))
    expect_equal(technical_payload$backtest$summary$mean_log_loss, 0.401)
    expect_true(is.data.frame(technical_payload$backtest$round_performance))

    same_winner_board <- decision_sheet %>%
        dplyr::slice_head(n = 1) %>%
        dplyr::mutate(
            candidate_diff_flag = TRUE,
            candidate_1_pick = "Duke",
            candidate_2_pick = "Duke"
        )
    expect_identical(same_winner_board$candidate_1_pick, same_winner_board$candidate_2_pick)
})

test_that("posterior favorites are not mislabeled as underdogs when seed order disagrees", {
    matchup <- tibble::tibble(
        region = "East",
        round = "Round of 32",
        matchup_number = 2L,
        teamA = "Saint John's",
        teamA_seed = 5L,
        teamA_strength = 90,
        teamB = "Kansas",
        teamB_seed = 4L,
        teamB_strength = 88,
        win_prob_A = 0.793,
        model_win_prob_A = 0.793,
        line_prob_A = NA_real_,
        betting_blend_weight = NA_real_,
        used_betting_line = FALSE,
        ci_lower = 0.639,
        ci_upper = 0.895,
        prediction_sd = 0.1,
        winner = "Saint John's",
        upset = TRUE
    )

    augmented <- augment_matchup_decisions(matchup)

    expect_identical(augmented$posterior_favorite[[1]], "Saint John's")
    expect_false(augmented$upset[[1]])
})

test_that("actual First Four winners replace stale Round of 64 opponents", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2022:2024) %>%
        dplyr::mutate(
            Team = dplyr::case_when(
                Year == "2025" & Region == "West" & Seed == 6L ~ "BYU",
                Year == "2025" & Region == "West" & Seed == 11L & !stringr::str_detect(Team, "playin") ~ "NC State",
                Year == "2025" & Region == "West" & Seed == 16L & stringr::str_detect(Team, "playin") ~ "Texas",
                TRUE ~ Team
            ),
            Seed = dplyr::if_else(Year == "2025" & Team == "Texas", 11L, Seed)
        )
    results_data <- make_fixture_game_results(team_data, history_years = 2022:2024) %>%
        dplyr::bind_rows(
            tibble::tibble(
                Year = "2025",
                region = "First Four",
                round = "First Four",
                game_index = 1L,
                teamA = "NC State",
                teamB = "Texas",
                teamA_seed = 11L,
                teamB_seed = 11L,
                winner = "Texas"
            )
        )
    fixture_paths <- write_fixture_data_files(team_file, results_file, team_data = team_data, results_data = results_data)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    loaded <- load_tournament_data(config)
    model_results <- fit_tournament_model(
        loaded$historical_matchups,
        config$model$required_predictors,
        random_seed = 123,
        include_diagnostics = FALSE
    )

    simulation <- simulate_full_bracket(
        loaded$current_teams,
        model_results,
        draws = 25L,
        actual_play_in_results = loaded$current_play_in_results
    )
    flattened <- flatten_matchup_results(simulation)
    west_round64 <- flattened %>%
        dplyr::filter(region == "West", round == "Round of 64")

    expect_true(any(flattened$round == "First Four" & flattened$winner == "Texas"))
    expect_true(any(west_round64$teamA == "BYU" & west_round64$teamB == "Texas"))
    expect_false(any(west_round64$teamA == "BYU" & west_round64$teamB == "NC State"))
})

test_that("dashboard warning tracks unresolved versus completed First Four slots", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2022:2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2022:2024)

    current_duplicate_slots <- team_data %>%
        dplyr::filter(Year == "2025") %>%
        dplyr::count(Region, Seed, name = "n") %>%
        dplyr::filter(n > 1L) %>%
        dplyr::inner_join(
            team_data %>%
                dplyr::filter(Year == "2025") %>%
                dplyr::select(Year, Region, Seed, Team),
            by = c("Region", "Seed")
        ) %>%
        dplyr::arrange(Region, Seed, Team) %>%
        dplyr::group_by(Region, Seed) %>%
        dplyr::summarise(
            Year = dplyr::first(Year),
            teamA = dplyr::first(Team),
            teamB = dplyr::last(Team),
            winner = dplyr::first(Team),
            .groups = "drop"
        ) %>%
        dplyr::mutate(
            region = "First Four",
            round = "First Four",
            game_index = 1L,
            teamA_seed = Seed,
            teamB_seed = Seed
        ) %>%
        dplyr::select(Year, region, round, game_index, teamA, teamB, teamA_seed, teamB_seed, winner)

    partial_results <- dplyr::bind_rows(results_data, current_duplicate_slots[1, , drop = FALSE])
    fixture_paths <- write_fixture_data_files(team_file, results_file, team_data = team_data, results_data = partial_results)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    loaded_partial <- load_tournament_data(config)
    model_results <- fit_tournament_model(
        loaded_partial$historical_matchups,
        config$model$required_predictors,
        random_seed = 123,
        include_diagnostics = FALSE
    )
    candidates_partial <- with_fixture_builder(generate_pool_entries(
        all_teams = loaded_partial$current_teams,
        model_results = model_results,
        draws = 25L,
        actual_play_in_results = loaded_partial$current_play_in_results,
        n_entries = 2L
    ))
    fake_quality_backtest <- list(
        summary = tibble::tibble(
            mean_log_loss = 0.401,
            mean_brier = 0.188,
            mean_accuracy = 0.713,
            mean_bracket_score = 85.4,
            mean_correct_picks = 42.7
        ),
        calibration = tibble::tibble(
            mean_predicted = c(0.35, 0.55, 0.75),
            empirical_rate = c(0.30, 0.58, 0.78),
            n_games = c(12L, 16L, 10L)
        )
    )
    decision_sheet_partial <- build_decision_sheet(candidates_partial)
    play_in_resolution_partial <- summarize_play_in_resolution(loaded_partial$current_teams, loaded_partial$current_play_in_results)
    expect_true(isTRUE(play_in_resolution_partial$has_unresolved_slots[[1]]))
    expect_true(any(decision_sheet_partial$round == "First Four"))

    write_fixture_data_files(team_file, results_file, team_data = team_data, results_data = dplyr::bind_rows(results_data, current_duplicate_slots))
    loaded_resolved <- load_tournament_data(config)
    candidates_resolved <- with_fixture_builder(generate_pool_entries(
        all_teams = loaded_resolved$current_teams,
        model_results = model_results,
        draws = 25L,
        actual_play_in_results = loaded_resolved$current_play_in_results,
        n_entries = 2L
    ))
    decision_sheet_resolved <- build_decision_sheet(candidates_resolved)
    play_in_resolution_resolved <- summarize_play_in_resolution(loaded_resolved$current_teams, loaded_resolved$current_play_in_results)
    expect_false(isTRUE(play_in_resolution_resolved$has_unresolved_slots[[1]]))
    known_winners <- loaded_resolved$current_play_in_results$winner
    entry_play_ins <- candidates_resolved[[1]]$matchups %>% dplyr::filter(round == "First Four")
    expect_true(all(entry_play_ins$winner %in% known_winners))
})

test_that("Final Four semifinals follow the year's pairing, not a fixed one", {
    expect_identical(final_four_pairing(2026), list(c("East", "South"), c("Midwest", "West")))
    expect_identical(final_four_pairing(2019), list(c("East", "West"), c("Midwest", "South")))
    expect_error(final_four_pairing(2099), "No Final Four pairing for 2099")

    team <- function(name, region) tibble::tibble(Year = "2026", Team = name, Region = region, Seed = 1L)
    champions <- list(
        East = team("E", "East"), West = team("W", "West"),
        South = team("S", "South"), Midwest = team("M", "Midwest")
    )
    fake_model <- list(engine = "fixed")
    testthat::local_mocked_bindings(
        simulate_matchup = function(teamA, teamB, round_name, matchup_number, model_results, draws = 1000, deterministic = TRUE, log_matchup = TRUE, posterior_draw_index = NULL, picks = NULL) {
            team_a <- teamA$Team[1]
            team_b <- teamB$Team[1]
            tibble::tibble(teamA = team_a, teamB = team_b, round = round_name, matchup_number = matchup_number, winner = team_a)
        }
    )
    result <- simulate_final_four(champions, fake_model, draws = 10, log_matchups = FALSE)
    expect_identical(c(result$semifinals[[1]]$teamA, result$semifinals[[1]]$teamB), c("E", "S"))
    expect_identical(c(result$semifinals[[2]]$teamA, result$semifinals[[2]]$teamB), c("M", "W"))
    expect_identical(c(result$championship$teamA, result$championship$teamB), c("E", "M"))
})

test_that("quality gate rejects Final Four games that contradict the pairing table", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)
    expect_equal(nrow(find_final_four_pairing_issues(team_data, results_data)), 0L)

    swapped <- results_data
    ff <- which(swapped$round == "Final Four")
    tmp <- swapped$teamB[ff[1]]
    swapped$teamB[ff[1]] <- swapped$teamB[ff[2]]
    swapped$teamB[ff[2]] <- tmp
    issues <- find_final_four_pairing_issues(team_data, swapped)
    expect_equal(nrow(issues), 2L)
})
