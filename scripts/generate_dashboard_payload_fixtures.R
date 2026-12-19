#!/usr/bin/env Rscript
# Regenerates the checked-in dashboard payload fixtures under tests/fixtures/.
# Run from the repo root: Rscript scripts/generate_dashboard_payload_fixtures.R

suppressPackageStartupMessages(library(pkgload))
pkgload::load_all(".")
source(file.path("tests", "testthat", "helper-fixtures.R"))

scratch_dir <- file.path(tempdir(), "payload_fixture_scratch")
dir.create(scratch_dir, recursive = TRUE, showWarnings = FALSE)
fixture_paths <- write_fixture_data_files(
    file.path(scratch_dir, "fixture_team_features.xlsx"),
    file.path(scratch_dir, "fixture_game_results.xlsx")
)

config <- default_project_config()
config$data$team_features_path <- fixture_paths$team_path
config$data$game_results_path <- fixture_paths$results_path
config$model$history_window <- 3L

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
candidates <- generate_pool_entries(
    all_teams = loaded$current_teams,
    model_results = model_results,
    draws = 25L,
    n_entries = 2L
)
total_points_model <- fit_total_points_model(
    build_total_points_training_rows(loaded$historical_actual_results),
    predictor_columns = c("round", "AdjOE_sum", "AdjDE_sum"),
    random_seed = 123,
    include_diagnostics = FALSE,
    use_cache = FALSE
)
builder <- build_bracket_builder(
    candidates = candidates,
    current_teams = loaded$current_teams,
    model_results = model_results,
    total_points_model = total_points_model,
    data = loaded,
    pool_settings = resolve_pool_settings(config),
    draws = 25L
)
attr(candidates, "builder") <- builder
model_overview <- summarize_model_overview(
    model_results,
    draws = 25L,
    history_summary = loaded$history_summary %||% tibble::tibble()
)
fixture_backtest <- list(
    summary = tibble::tibble(
        mean_log_loss = 0.451,
        mean_brier = 0.192,
        mean_accuracy = 0.708,
        mean_bracket_score = 83.6,
        mean_correct_picks = 41.2
    ),
    calibration = tibble::tibble(
        bin = c("(0.4,0.5]", "(0.5,0.6]", "(0.6,0.7]", "(0.7,0.8]"),
        mean_predicted = c(0.45, 0.55, 0.65, 0.75),
        empirical_rate = c(0.42, 0.58, 0.63, 0.72),
        n_games = c(120L, 180L, 150L, 90L)
    ),
    predictions = tibble::tibble(
        round = c("Round of 64", "Round of 64", "Sweet 16", "Elite 8"),
        predicted_prob = c(0.7, 0.55, 0.62, 0.48),
        actual_outcome = c(1, 0, 1, 0),
        holdout_year = c(2023L, 2023L, 2024L, 2025L)
    ),
    yearly_metrics = tibble::tibble(
        year = c(2023L, 2024L, 2025L),
        log_loss = c(0.52, 0.41, 0.47),
        brier = c(0.18, 0.14, 0.16),
        accuracy = c(0.70, 0.76, 0.73)
    ),
    bracket_scores = tibble::tibble(
        year = c(2023L, 2024L, 2025L),
        correct_picks = c(40L, 45L, 42L),
        total_games = 63L,
        bracket_score = c(74, 112, 90)
    )
)
# A model comparison shaped like scripts/evaluate_model_selection.R output.
fixture_comparison <- list(
    run_info = list(run_at = "2026-01-01T00:00:00+0000", commit = "fixture", working_tree_clean = TRUE, holdout_years = c(2023L, 2024L, 2025L)),
    candidates = data.frame(
        model = c("stan_barthag", "bart", "stan_full"),
        holdout_years = 3L,
        mean_log_loss = c(0.544, 0.549, 0.551),
        se_log_loss = c(0.026, 0.026, 0.029),
        mean_brier = c(0.184, 0.186, 0.187),
        mean_accuracy = c(0.711, 0.719, 0.715),
        mean_bracket_score = c(85.6, 87.2, 86.7),
        se_bracket_score = c(7.0, 10.1, 8.3),
        calibration_intercept = c(-0.09, -0.07, 0.01),
        calibration_slope = c(1.01, 0.96, 0.86)
    ),
    paired_differences = data.frame(
        model = c("bart", "stan_full"),
        versus = "stan_barthag",
        mean_log_loss_difference = c(0.0052, 0.0075),
        se_difference = c(0.0035, 0.0081),
        years_worse = c(2L, 2L),
        years = 3L
    ),
    baselines = data.frame(
        model = c("barthag", "seed", "log5"),
        holdout_years = 3L,
        mean_log_loss = c(0.544, 0.571, 0.552),
        se_log_loss = c(0.026, 0.024, 0.027),
        mean_brier = c(0.184, 0.193, 0.187),
        mean_accuracy = c(0.711, 0.70, 0.711),
        calibration_slope = c(0.97, 1.02, 0.84)
    )
)
model_quality_context <- list(
    backtest = fixture_backtest,
    source_label = "fixture backtest",
    used_cached_quality = FALSE
)

build_metadata <- list(
    git_commit = "fixture",
    render_timestamp = "2026-01-01T00:00:00+0000",
    repo_snapshot_synced = TRUE
)
bracket_payload <- build_bracket_dashboard_payload(
    bracket_year = 2026L,
    candidates = candidates,
    build_metadata = build_metadata
)
technical_payload <- build_technical_dashboard_payload(
    bracket_year = 2026L,
    model_quality_context = model_quality_context,
    build_metadata = build_metadata,
    model_overview = model_overview,
    model_comparison = fixture_comparison
)
# Pin generated_at so fixture regeneration is deterministic.
bracket_payload$generated_at <- "2026-01-01T00:00:00+0000"
technical_payload$generated_at <- "2026-01-01T00:00:00+0000"

validate_dashboard_payload(bracket_payload, "bracket")
validate_dashboard_payload(technical_payload, "technical")

fixture_dir <- file.path("tests", "fixtures")
dir.create(fixture_dir, recursive = TRUE, showWarnings = FALSE)
writeLines(
    dashboard_payload_json(bracket_payload),
    file.path(fixture_dir, "dashboard_payload_bracket.json"),
    useBytes = TRUE
)
writeLines(
    dashboard_payload_json(technical_payload),
    file.path(fixture_dir, "dashboard_payload_technical.json"),
    useBytes = TRUE
)
cat("Wrote tests/fixtures/dashboard_payload_bracket.json\n")
cat("Wrote tests/fixtures/dashboard_payload_technical.json\n")

# Entry sets chosen together for the best score (#100), merged into the bracket
# builder by the frontend tests. `reference` holds the R search for counts 1-5
# on the same tournaments, which the browser search must reproduce.
set_settings <- resolve_pool_settings(list(pool = list(entries = 2L, selection = "best_of_set", simulations = 1000L)))
set_candidates <- generate_configured_entries(
    loaded$current_teams, model_results, draws = 25L, pool_settings = set_settings,
    evaluation_sims = 2000L
)
with_sets <- bracket_payload
with_sets$builder$entry_sets <- attr(set_candidates, "entry_sets")
validate_dashboard_payload(with_sets, "bracket")
prepared <- prepare_pool_tree(loaded$current_teams, model_results, 25L, NULL, default_round_weights())
reference <- lapply(1:5, function(k) {
    baseline <- choose_pool_entries(prepared$tree, loaded$current_teams, n_entries = k)
    chosen <- choose_entry_set(prepared$tree, baseline$picks, prepared$teams_by_name, model_results, prepared$draws,
        count = k, selection_sims = 1000L, evaluation_sims = 1000L)
    scored <- which(chosen$games$round != "First Four")
    list(count = k, selection_value = chosen$selection_value,
        entries = lapply(chosen$vectors, function(pick) I(chosen$games$teams[pick][scored])))
})
writeLines(
    jsonlite::toJSON(list(entry_sets = attr(set_candidates, "entry_sets"), reference = reference),
        auto_unbox = TRUE, digits = NA, pretty = TRUE, null = "null"),
    file.path(fixture_dir, "entry_sets.json"),
    useBytes = TRUE
)
cat("Wrote tests/fixtures/entry_sets.json\n")
