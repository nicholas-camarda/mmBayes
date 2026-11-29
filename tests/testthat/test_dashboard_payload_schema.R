test_that("dashboard schema files exist and declare expected versions", {
    bracket_schema <- jsonlite::fromJSON(dashboard_schema_path("bracket"), simplifyVector = FALSE)
    technical_schema <- jsonlite::fromJSON(dashboard_schema_path("technical"), simplifyVector = FALSE)
    expect_equal(bracket_schema$properties$dashboard_schema_version$const, "1.3.0")
    expect_setequal(
        names(bracket_schema$properties),
        c("dashboard_schema_version", "dashboard", "bracket_year", "generated_at", "build_metadata", "builder")
    )
    expect_equal(technical_schema$properties$dashboard_schema_version$const, "2.0.0")
    expect_setequal(
        names(technical_schema$properties),
        c("dashboard_schema_version", "dashboard", "bracket_year", "generated_at", "build_metadata", "model_overview", "backtest", "model_comparison")
    )
})

test_that("validate_dashboard_payload accepts a minimal valid bracket payload", {
    payload <- list(
        dashboard_schema_version = "1.3.0",
        dashboard = "bracket",
        bracket_year = 2026L,
        generated_at = "2026-06-12T10:00:00-0400",
        build_metadata = list(),
        builder = fixture_builder_bundle()
    )
    expect_invisible(validate_dashboard_payload(payload, "bracket"))
    payload$builder <- NULL
    expect_error(validate_dashboard_payload(payload, "bracket"))
})

test_that("validate_dashboard_payload fails closed on missing required fields", {
    payload <- list(
        dashboard_schema_version = "1.3.0",
        dashboard = "bracket",
        bracket_year = 2026L,
        generated_at = "2026-06-12T10:00:00-0400",
        build_metadata = list()
    )
    expect_error(
        validate_dashboard_payload(payload, "bracket"),
        "missing required field: builder"
    )
})

test_that("validate_dashboard_payload rejects schema version mismatches", {
    payload <- list(
        dashboard_schema_version = "9.0.0",
        dashboard = "technical",
        bracket_year = 2026L,
        generated_at = "2026-06-12T10:00:00-0400",
        build_metadata = list()
    )
    expect_error(validate_dashboard_payload(payload, "technical"), "dashboard_schema_version")
})

test_that("validate_dashboard_payload tolerates absent optional sections", {
    payload <- list(
        dashboard_schema_version = "2.0.0",
        dashboard = "technical",
        bracket_year = 2026L,
        generated_at = "2026-06-12T10:00:00-0400",
        build_metadata = list(render_timestamp = "now")
    )
    expect_invisible(validate_dashboard_payload(payload, "technical"))
})

make_payload_test_candidates <- function() {
    matchups <- tibble::tibble(
        region = "East",
        round = "Round of 64",
        matchup_number = c(1L, 2L),
        teamA = c("Duke", "Kansas"),
        teamB = c("UNC Wilmington", "Vermont"),
        teamA_seed = c(1L, 4L),
        teamB_seed = c(16L, 13L),
        winner = c("Duke", "Kansas"),
        win_prob_A = c(0.97, 0.81),
        ci_lower = c(0.90, 0.68),
        ci_upper = c(0.99, 0.90),
        prediction_sd = c(0.04, 0.08)
    ) %>%
        augment_matchup_decisions()
    list(
        list(
            candidate_id = 1L, type = "primary", champion = "Duke",
            final_four = "Duke, Kansas, Houston, UConn",
            bracket_log_prob = -10.2, mean_game_prob = 0.74,
            title_path_mean_prob = 0.71, frequency = NA_integer_,
            path_support_label = "Deterministic posterior-mean reference bracket.",
            matchups = matchups
        ),
        list(
            candidate_id = 2L, type = "alternate", champion = "Kansas",
            final_four = "Duke, Kansas, Houston, UConn",
            bracket_log_prob = -11.4, mean_game_prob = 0.70,
            title_path_mean_prob = 0.62, frequency = 3L,
            path_support_label = "Supported by coherent posterior-draw simulations.",
            matchups = matchups
        )
    ) %>%
        with_fixture_builder()
}

test_that("the bracket payload refuses candidates without the builder bundle", {
    candidates <- make_payload_test_candidates()
    attr(candidates, "builder") <- NULL
    expect_error(
        build_bracket_dashboard_payload(2026L, candidates),
        "bracket-builder bundle"
    )
})

test_that("build_bracket_dashboard_payload produces a valid versioned payload", {
    candidates <- make_payload_test_candidates()
    payload <- build_bracket_dashboard_payload(
        bracket_year = 2026L,
        candidates = candidates,
        build_metadata = list(git_commit = "abc1234")
    )
    expect_invisible(validate_dashboard_payload(payload, "bracket"))
    expect_equal(payload$dashboard_schema_version, "1.3.0")
    expect_equal(payload$dashboard, "bracket")
    expect_equal(payload$build_metadata$git_commit, "abc1234")
    expect_identical(payload$builder, attr(candidates, "builder"))
    # The bracket page reads only the builder bundle; legacy sections stay out.
    expect_setequal(
        names(payload),
        c("dashboard_schema_version", "dashboard", "bracket_year", "generated_at", "build_metadata", "builder")
    )
})

#' Write a minimal evaluate_model_selection.R output folder for tests
#'
#' @param dir Target `model_selection` directory.
#' @param run_info Whether to write the run record.
#'
#' @return `dir`, invisibly.
write_fixture_model_selection <- function(dir, run_info = TRUE) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(data.frame(
        model = c("stan_barthag", "bart"), holdout_years = 2L,
        mean_log_loss = c(0.54, 0.55), se_log_loss = 0.02, mean_brier = c(0.18, 0.19),
        mean_accuracy = 0.71, mean_bracket_score = c(85, 87), se_bracket_score = 7,
        calibration_intercept = 0, calibration_slope = c(1.0, 0.96)
    ), file.path(dir, "bayesian_candidates_summary.csv"), row.names = FALSE)
    utils::write.csv(data.frame(
        model = "bart", versus = "stan_barthag", mean_log_loss_difference = 0.005,
        se_difference = 0.003, years_worse = 2L, years = 2L
    ), file.path(dir, "bayesian_candidates_paired_differences.csv"), row.names = FALSE)
    utils::write.csv(data.frame(
        model = c("barthag", "barthag", "seed", "seed", "log5"),
        window = c(Inf, 8, Inf, 8, NA), half_life = c(Inf, Inf, Inf, Inf, NA), holdout_years = 2L,
        mean_log_loss = c(0.54, 0.55, 0.57, 0.58, 0.55), se_log_loss = 0.02, mean_brier = 0.18,
        mean_accuracy = 0.71, calibration_intercept = 0, calibration_slope = 1
    ), file.path(dir, "history_grid_summary.csv"), row.names = FALSE)
    if (run_info) {
        jsonlite::write_json(
            list(run_at = "2026-11-29T10:00:00-0700", commit = "abc1234def", working_tree_clean = TRUE, holdout_years = c(2025L, 2026L)),
            file.path(dir, "run_info.json"),
            auto_unbox = TRUE
        )
    }
    invisible(dir)
}

test_that("the technical payload holds only the model evidence", {
    payload <- build_technical_dashboard_payload(
        bracket_year = 2026L,
        model_quality_context = list(source_label = "current run", used_cached_quality = FALSE),
        build_metadata = list(git_commit = "abc1234")
    )
    expect_invisible(validate_dashboard_payload(payload, "technical"))
    expect_equal(payload$dashboard_schema_version, "2.0.0")
    expect_setequal(names(payload), c("dashboard_schema_version", "dashboard", "bracket_year", "generated_at", "build_metadata"))
})

test_that("the technical backtest carries one row per held-out tournament", {
    backtest <- list(
        summary = tibble::tibble(mean_log_loss = 0.401, mean_brier = 0.188, mean_accuracy = 0.713, mean_bracket_score = 85.4, mean_correct_picks = 42.7),
        calibration = tibble::tibble(bin = "(0.5,0.6]", mean_predicted = 0.55, empirical_rate = 0.58, n_games = 120L),
        predictions = tibble::tibble(
            round = c("Round of 64", "Sweet 16"), predicted_prob = c(0.7, 0.55),
            actual_outcome = c(1, 0), holdout_year = c(2024L, 2025L)
        ),
        yearly_metrics = tibble::tibble(year = c(2025L, 2024L), log_loss = c(0.45, 0.41), brier = c(0.17, 0.15), accuracy = c(0.70, 0.75)),
        bracket_scores = tibble::tibble(year = c(2024L, 2025L), correct_picks = c(45L, 40L), total_games = 63L, bracket_score = c(112, 74))
    )
    payload <- build_technical_dashboard_payload(
        bracket_year = 2026L,
        model_quality_context = list(source_label = "fixture backtest", backtest = backtest)
    )
    expect_invisible(validate_dashboard_payload(payload, "technical"))
    expect_equal(payload$backtest$summary$mean_log_loss, 0.401)
    expect_equal(payload$backtest$yearly$year, c(2024L, 2025L))
    expect_equal(payload$backtest$yearly$bracket_score, c(112, 74))
    expect_equal(payload$backtest$backtest_years, "2024, 2025 (2 seasons)")
    expect_gt(nrow(payload$backtest$round_performance), 0L)
})

test_that("the model comparison needs a complete recorded run", {
    dir <- file.path(tempfile("model_selection_"), "model_selection")
    expect_null(load_model_comparison(dir))
    write_fixture_model_selection(dir, run_info = FALSE)
    expect_null(load_model_comparison(dir))
    write_fixture_model_selection(dir, run_info = TRUE)
    comparison <- load_model_comparison(dir)
    expect_equal(comparison$run_info$commit, "abc1234def")
    single <- comparison
    single$run_info$holdout_years <- I(2026L)
    expect_match(dashboard_payload_json(list(run_info = single$run_info)), '"holdout_years":\\[2026\\]')
    expect_equal(comparison$candidates$model, c("stan_barthag", "bart"))
    # Only all-seasons, equal-weight logistic fits and log5 are baselines.
    expect_setequal(comparison$baselines$model, c("barthag", "seed", "log5"))
    expect_equal(nrow(comparison$baselines), 3L)
    file.remove(file.path(dir, "history_grid_summary.csv"))
    expect_error(load_model_comparison(dir), "outputs are missing: history_grid_summary.csv")
})

test_that("dashboard payload JSON round-trips with rows orientation", {
    candidates <- make_payload_test_candidates()
    payload <- build_bracket_dashboard_payload(bracket_year = 2026L, candidates = candidates)
    json <- dashboard_payload_json(payload)
    parsed <- jsonlite::fromJSON(json, simplifyVector = FALSE)
    expect_equal(parsed$dashboard_schema_version, "1.3.0")
    expect_equal(length(parsed$builder$entries), length(attr(candidates, "builder")$entries))
})

test_that("write_dashboard_outputs writes validated React app payload artifacts only", {
    output_dir <- file.path(tempdir(), paste0("payload_test_", as.integer(Sys.time())))
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
    candidates <- make_payload_test_candidates()
    write_fixture_model_selection(file.path(output_dir, "model_selection"))
    result <- write_dashboard_outputs(
        bracket_year = 2026L,
        candidates = candidates,
        output_dir = output_dir,
        backtest = list(
            summary = tibble::tibble(
                mean_log_loss = 0.401,
                mean_brier = 0.188,
                mean_accuracy = 0.713,
                mean_bracket_score = 85.4,
                mean_correct_picks = 42.7
            )
        )
    )
    expect_false(file.exists(file.path(output_dir, "bracket_dashboard.html")))
    expect_false(file.exists(file.path(output_dir, "technical_dashboard.html")))
    expect_true(file.exists(file.path(output_dir, "bracket_dashboard_payload.json")))
    expect_true(file.exists(file.path(output_dir, "technical_dashboard_payload.json")))
    expect_true(file.exists(file.path(output_dir, "dashboard_payloads.js")))
    expect_null(result$dashboard)
    expect_null(result$technical_dashboard)
    expect_equal(result$bracket_payload, file.path(output_dir, "bracket_dashboard_payload.json"))

    parsed <- jsonlite::fromJSON(
        file.path(output_dir, "bracket_dashboard_payload.json"),
        simplifyVector = FALSE
    )
    expect_equal(parsed$dashboard_schema_version, "1.3.0")
    expect_equal(parsed$dashboard, "bracket")
    technical <- jsonlite::fromJSON(file.path(output_dir, "technical_dashboard_payload.json"))
    expect_equal(technical$model_comparison$run_info$commit, "abc1234def")

    js_first_line <- readLines(file.path(output_dir, "dashboard_payloads.js"), n = 1L)
    expect_match(js_first_line, "^window\\.__MMBAYES_PAYLOADS__ = \\{")
})

test_that("tracked output app payload is not the Vitest fixture shim", {
    repo_root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
    payload_js <- file.path(repo_root, "output", "app", "dashboard_payloads.js")
    skip_if_not(file.exists(payload_js), "output/app payload not synced in this checkout")
    payload_line <- readLines(payload_js, n = 1L, warn = FALSE)
    expect_no_match(payload_line, '"git_commit":"fixture"', fixed = TRUE)
    expect_no_match(payload_line, "West_01_2025", fixed = TRUE)
})

test_that("sync_frontend_app fails clearly when dist is missing", {
    project_root <- file.path(tempdir(), paste0("no_dist_", as.integer(Sys.time())))
    runtime_dir <- file.path(project_root, "runtime_output")
    dir.create(runtime_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(project_root, recursive = TRUE), add = TRUE)
    expect_error(
        sync_frontend_app(project_root, runtime_output_dir = runtime_dir),
        "Frontend app build not found"
    )
})

test_that("sync_frontend_app copies the built app and payload shim to both targets", {
    project_root <- file.path(tempdir(), paste0("with_dist_", as.integer(Sys.time())))
    dist_dir <- file.path(project_root, "frontend", "dist", "assets")
    runtime_dir <- file.path(project_root, "runtime_output")
    repo_dir <- file.path(project_root, "repo_output")
    dir.create(dist_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(runtime_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(repo_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(project_root, recursive = TRUE), add = TRUE)
    writeLines(
        '<html><body><script src="./dashboard_payloads.js"></script></body></html>',
        file.path(project_root, "frontend", "dist", "index.html")
    )
    writeLines("console.log(1)", file.path(dist_dir, "index.js"))
    writeLines("window.__MMBAYES_PAYLOADS__ = {\"bracket\":{\"build_metadata\":{\"commit_short\":\"syncfix\"}}};", file.path(runtime_dir, "dashboard_payloads.js"))

    synced <- sync_frontend_app(project_root, runtime_output_dir = runtime_dir, repo_output_dir = repo_dir)

    expect_equal(sort(synced), sort(c(file.path(runtime_dir, "app"), file.path(repo_dir, "app"))))
    for (target in synced) {
        expect_true(file.exists(file.path(target, "index.html")))
        expect_true(file.exists(file.path(target, "assets", "index.js")))
        expect_true(file.exists(file.path(target, "dashboard_payloads.js")))
        index_html <- readLines(file.path(target, "index.html"), warn = FALSE)
        expect_match(paste(index_html, collapse = "\n"), 'dashboard_payloads\\.js\\?v=')
    }
})

test_that("extract_payload_cache_token prefers commit_short then generated_at", {
    payload_js <- tempfile(fileext = ".js")
    on.exit(unlink(payload_js), add = TRUE)
    writeLines(
        'window.__MMBAYES_PAYLOADS__ = {"bracket":{"generated_at":"2026-06-12T17:40:50-0400","build_metadata":{"commit_short":"abc1234"}}};',
        payload_js
    )
    expect_equal(extract_payload_cache_token(payload_js), "abc1234")
})
