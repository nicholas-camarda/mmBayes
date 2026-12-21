library(logger)

#' Run the tournament simulation end-to-end
#'
#' @param config Optional project configuration list. Defaults to the loaded
#'   project config and drives paths, engine settings, and
#'   output publishing.
#'
#' @return A result bundle containing loaded data, fitted model, backtests,
#'   simulation outputs, candidate artifacts, and saved
#'   file paths.
#' @export
run_tournament_simulation <- function(config = NULL) {
    config <- config %||% load_project_config()
    if (!isTRUE(config$model$backtest)) {
        stop_with_message("The full pipeline requires model.backtest: true. Use scripts/run_bracket_candidates.R for a candidate-only run.")
    }
    output_dir <- config$output$path %||% default_runtime_output_root()
    draws_budget <- tournament_draw_budget(config)
    log_basename <- basename(config$output$log_path %||% file.path(default_runtime_output_root(), "logs", "tournament_simulation.log"))
    base_log_path <- file.path(output_dir, "logs", log_basename)
    run_log_path <- build_run_log_path(base_log_path)
    initialize_logging(run_log_path)
    engine <- config$model$engine %||% "stan_glm"
    logger::log_info("Pipeline started")
    logger::log_info(
        "Pipeline configuration: engine={engine}, draws={draws_budget}"
    )
    logger::log_info("Runtime output directory: {output_dir}")
    logger::log_info("Run log path: {run_log_path}")
    logger::log_info("Loading tournament data")
    data <- load_tournament_data(config)
    logger::log_info(
        "Loaded tournament data: bracket_year={data$bracket_year}, current_teams={nrow(data$current_teams)}, historical_team_rows={nrow(data$historical_teams)}, historical_game_rows={nrow(data$historical_games)}, matchup_training_rows={nrow(data$historical_matchups)}, completed_current_games={nrow(data$current_completed_results)}"
    )
    history <- fit_tournament_history(config, data)
    model_results <- history$model
    total_points_model <- history$total_points_model
    backtest_results <- history$backtest
    logger::log_info("Backtest summary rows available: {nrow(backtest_results$summary)}")
    logger::log_info("Simulating deterministic reference bracket")
    simulation_results <- simulate_full_bracket(
        all_teams = data$current_teams,
        model_results = model_results,
        draws = draws_budget,
        actual_play_in_results = data$current_play_in_results,
        log_matchups = FALSE,
        log_stage_progress = FALSE
    )
    deterministic_final_four <- paste(vapply(simulation_results$final_four$semifinalists, function(team) team$Team[[1]], character(1)), collapse = ", ")
    logger::log_info(
        "Deterministic simulation complete: champion={simulation_results$final_four$champion$Team[[1]]}; final_four={deterministic_final_four}"
    )
    pool_settings <- resolve_pool_settings(config)
    logger::log_info("Choosing {pool_settings$entries} pool entries ({pool_settings$selection})")
    pool_settings$public_snapshot <- config$pool$public_snapshot
    candidate_results <- generate_configured_entries(
        all_teams = data$current_teams,
        model_results = model_results,
        draws = draws_budget,
        actual_play_in_results = data$current_play_in_results,
        pool_settings = pool_settings
    )
    for (entry in candidate_results) {
        logger::log_info("Entry {entry$candidate_id}: champion={entry$champion}; final_four={entry$final_four}; expected_score={round(entry$expected_score, 1)}; cost_vs_best={round(entry$cost_vs_best, 1)}")
    }
    decision_sheet <- build_decision_sheet(candidate_results, round_weights = pool_settings$round_points)
    logger::log_info("Decision sheet built with {nrow(decision_sheet)} matchup row(s)")
    logger::log_info("Predicting candidate championship tiebreakers and matchup totals")
    championship_totals <- predict_championship_totals(data$current_teams, total_points_model, draws_budget,
        data$historical_actual_results)
    total_points_predictions <- predict_candidate_total_points(
        candidates = candidate_results,
        current_teams = data$current_teams,
        total_points_model = total_points_model,
        draws = draws_budget,
        championship_totals = championship_totals
    )
    if (!is.null(total_points_predictions$candidate_summaries)) {
        logger::log_info("Tiebreaker summaries built for {nrow(total_points_predictions$candidate_summaries)} candidate(s)")
    }
    logger::log_info("Building bracket-builder data for the dashboard")
    attr(candidate_results, "builder") <- build_bracket_builder(
        candidates = candidate_results,
        current_teams = data$current_teams,
        model_results = model_results,
        total_points_model = total_points_model,
        data = data,
        pool_settings = pool_settings,
        draws = draws_budget,
        championship_totals = championship_totals
    )
    model_overview <- summarize_model_overview(model_results, draws = draws_budget, history_summary = data$history_summary)
    total_points_model_overview <- summarize_model_overview(total_points_model, draws = draws_budget)

    result_bundle <- list(
        bracket_year = data$bracket_year,
        data = data,
        model = model_results,
        total_points_model = total_points_model,
        model_overview = model_overview,
        total_points_model_overview = total_points_model_overview,
        draws_budget = draws_budget,
        backtest = backtest_results,
        simulations = simulation_results,
        candidates = candidate_results,
        decision_sheet = decision_sheet,
        total_points_predictions = total_points_predictions,
        final_four = simulation_results$final_four,
        history_summary = data$history_summary,
        configured_history_window = data$configured_history_window,
        effective_historical_years = data$effective_historical_years,
        output = list(log_path = run_log_path)
    )

    result_bundle$output <- c(result_bundle$output, save_results(result_bundle, config$output))
    logger::log_info("Saved results bundle: {result_bundle$output$results}")
    logger::log_info("Saved dashboard payload: {result_bundle$output$bracket_payload}")
    logger::log_info("Pipeline complete; decision sheet at {result_bundle$output$decision_sheet}")

    result_bundle
}

#' Run and assemble a release from a checkout
#'
#' @param config Normalized project configuration with the final runtime paths.
#' @param project_root Checkout containing the built frontend and source commit.
#' @param entry_deadline ESPN entry lock time for the final Selection Week release.
#' @return The completed simulation results.
#' @keywords internal
build_tournament_release <- function(config, project_root, entry_deadline = NULL) {
    # Scheduled jobs copy the prebuilt dashboard. Older bundles ignore entry_sets.
    if (identical(resolve_pool_settings(config)$selection, "best_of_set")) {
        dist <- file.path(project_root, "frontend", "dist")
        stamp <- file.path(dist, ".entry-sets.sha256")
        if (!file.exists(stamp) || !identical(readLines(stamp), release_checksums(dist, "assets/index.js"))) {
            stop_with_message("Rebuild the bracket dashboard in this checkout: cd frontend && npm ci && npm run build")
        }
    }
    source_clean <- release_source_is_clean(project_root)
    dashboard_build_metadata <- build_dashboard_build_metadata(project_root)
    results <- run_tournament_simulation(config)
    if (!is.null(entry_deadline)) {
        attr(results$candidates, "builder")$frozen_entries <- freeze_entry_picks(results, entry_deadline)
        evidence <- prepare_annual_tuning(config, results$data, dashboard_build_metadata$commit_full)
        write_annual_tuning(evidence, config, results)
    }
    runtime_dashboard_dir <- config$output$path
    regenerate_dashboard_outputs_from_results(
        results = results,
        output_dir = runtime_dashboard_dir,
        dashboard_build_metadata = dashboard_build_metadata
    )
    sync_frontend_app(
        project_root = project_root,
        runtime_output_dir = runtime_dashboard_dir
    )

    record_completed_release(
        output_dir = runtime_dashboard_dir,
        prefix = config$output$prefix %||% "tournament_sim",
        entries = length(results$candidates),
        run_id = tools::file_path_sans_ext(basename(results$output$log_path)),
        source_commit = dashboard_build_metadata$commit_full,
        source_clean = source_clean,
        annual_tuning = !is.null(entry_deadline)
    )
    results
}

#' Get the configured posterior draw budget
#'
#' @param config Project configuration.
#' @return Number of posterior draws for the configured engine.
#' @keywords internal
tournament_draw_budget <- function(config) {
    if (identical(config$model$engine, "bart")) {
        as.integer(config$model$bart$n_post %||% 1000L)
    } else {
        as.integer(config$model$n_draws %||% 1000L)
    }
}

#' Fit and validate models using completed tournaments
#'
#' @param config Project configuration.
#' @param data Historical inputs from [load_tournament_history()].
#' @return Fitted winner and total-points models and the rolling backtest.
#' @keywords internal
fit_tournament_history <- function(config, data) {
    if (length(data$historical_years) < 2L) {
        stop_with_message("The full pipeline needs at least two completed historical tournaments for a rolling backtest.")
    }
    output_dir <- config$output$path %||% default_runtime_output_root()
    model_cache_dir <- config$output$model_cache_path %||% file.path(output_dir, "model_cache")
    use_model_cache <- isTRUE(config$output$use_model_cache %||% TRUE)
    engine <- config$model$engine %||% "stan_glm"
    bart_config <- config$model$bart %||% list()
    draws_budget <- tournament_draw_budget(config)
    logger::log_info("Fitting tournament model")
    interaction_terms <- as.character(unlist(config$model$interaction_terms %||% character(0)))
    if (length(interaction_terms) == 0L) interaction_terms <- NULL
    matchup_predictors <- core_matchup_predictor_columns(config$model$required_predictors)
    logger::log_info(
        "Matchup predictors: {length(matchup_predictors)} columns; interaction_terms={if (is.null(interaction_terms)) 'none' else paste(interaction_terms, collapse = ', ')}"
    )
    model_results <- fit_tournament_model(
        historical_matchups = data$historical_matchups,
        predictor_columns = matchup_predictors,
        engine = engine,
        bart_config = bart_config,
        random_seed = config$model$random_seed,
        cache_dir = model_cache_dir,
        use_cache = use_model_cache,
        interaction_terms = interaction_terms,
        prior_type = config$model$prior_type %||% "normal"
    )

    logger::log_info("Tournament model ready: primary_engine={model_results$engine %||% engine}")
    logger::log_info("Fitting total-points model")
    total_points_model <- fit_total_points_model(
        historical_total_points = build_total_points_training_rows(data$historical_actual_results),
        engine = engine,
        bart_config = bart_config,
        random_seed = config$model$random_seed,
        cache_dir = model_cache_dir,
        use_cache = use_model_cache
    )
    logger::log_info("Total-points model ready: engine={total_points_model$engine %||% engine}")
    logger::log_info("Running backtest")
    backtest_results <- run_rolling_backtest(
        historical_teams = data$historical_teams,
        historical_actual_results = data$historical_actual_results,
        predictor_columns = matchup_predictors,
        engine = engine,
        bart_config = bart_config,
        random_seed = config$model$random_seed,
        draws = draws_budget,
        cache_dir = model_cache_dir,
        use_cache = use_model_cache,
        interaction_terms = interaction_terms,
        prior_type = config$model$prior_type %||% "normal"
    )
    list(model = model_results, total_points_model = total_points_model, backtest = backtest_results)
}
