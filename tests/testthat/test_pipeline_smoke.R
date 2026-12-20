test_that("run_tournament_simulation writes outputs and backtest summaries", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    fixture_paths <- write_fixture_data_files(team_file, results_file)
    runtime_root <- tempfile(pattern = "mmBayes-runtime-")
    output_dir <- file.path(runtime_root, "output")
    dir.create(output_dir, recursive = TRUE)

    config <- default_project_config()
    config$data$team_features_path <- fixture_paths$team_path
    config$data$game_results_path <- fixture_paths$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L
    config$runtime$root <- runtime_root
    config$output$path <- output_dir
    config <- normalize_project_paths(config)
    config$output$prefix <- "fixture"

    old_options <- options(
        mmBayes.stan_chains = 1L,
        mmBayes.stan_iter = 60L,
        mmBayes.stan_refresh = 0L
    )
    on.exit(options(old_options), add = TRUE)

    results <- run_tournament_simulation(config)

    expect_true(file.exists(file.path(output_dir, "fixture.rds")))
    expect_true(file.exists(file.path(output_dir, "fixture_model_summary.txt")))
    expect_true(file.exists(file.path(output_dir, "fixture_backtest_summary.txt")))
    expect_false(file.exists(file.path(output_dir, "fixture_bracket.png")))
    expect_false(file.exists(file.path(output_dir, "bracket_dashboard.html")))
    expect_false(file.exists(file.path(output_dir, "technical_dashboard.html")))
    expect_false(file.exists(file.path(output_dir, "model_comparison_dashboard.html")))
    expect_true(file.exists(file.path(output_dir, "bracket_dashboard_payload.json")))
    expect_true(file.exists(file.path(output_dir, "technical_dashboard_payload.json")))
    expect_true(file.exists(file.path(output_dir, "dashboard_payloads.js")))
    expect_true(file.exists(file.path(output_dir, "bracket_decision_sheet.csv")))
    expect_true(file.exists(file.path(output_dir, "bracket_candidate_1.csv")))
    bracket_payload <- jsonlite::read_json(file.path(output_dir, "bracket_dashboard_payload.json"), simplifyVector = TRUE)
    dashboard_titles <- bracket_payload$builder$title_tiebreakers
    csv_titles <- utils::read.csv(file.path(output_dir, "championship_tiebreaker_summary.csv"))
    distribution <- utils::read.csv(file.path(output_dir, "championship_tiebreaker_distribution.csv"))
    for (i in seq_len(nrow(csv_titles))) {
        a <- csv_titles$finalist_a[[i]]
        b <- csv_titles$finalist_b[[i]]
        tiebreaker <- csv_titles$recommended_tiebreaker_points[[i]]
        pair <- (dashboard_titles$a == a & dashboard_titles$b == b) |
            (dashboard_titles$a == b & dashboard_titles$b == a)
        expect_equal(dashboard_titles$tiebreaker[pair], tiebreaker)
        draws <- dplyr::filter(distribution, candidate_id == csv_titles$candidate_id[[i]])
        expect_equal(stats::median(rep(draws$total_points, round(draws$probability * config$model$n_draws))), tiebreaker)
    }
    expect_true(file.exists(file.path(output_dir, "model_quality", "latest_model_quality.rds")))
    expect_equal(length(list.files(file.path(output_dir, "model_quality"), pattern = "^model_quality_.*_pid.*\\.rds$")), 0L)
    expect_true(file.exists(results$output$log_path))
    expect_match(basename(results$output$log_path), "^tournament_simulation_.*\\.log$")
    expect_length(list.files(file.path(output_dir, "logs"), pattern = "\\.log$"), 1)
    expect_true(is.list(results$backtest))
    expect_true(nrow(results$backtest$summary) == 1)
    expect_true(file.exists(results$output$model_quality_latest))
    expect_true(file.exists(results$output$model_quality_archive))
    expect_identical(results$output$model_quality_archive, results$output$model_quality_latest)
    expect_null(results$output$model_comparison_dashboard)
    expect_null(results$output$dashboard)
    expect_null(results$output$technical_dashboard)
    expect_false(any(startsWith(results$model$predictor_columns, "betting_")))
    expect_false(any(startsWith(results$total_points_model$predictor_columns, "betting_")))
    expect_null(results$visualization)
    expect_null(results$output$bracket_plot)
    repo_output_dir <- file.path(tempfile(pattern = "mmBayes-repo-output-"))
    dir.create(repo_output_dir, recursive = TRUE, showWarnings = FALSE)

    testthat::local_mocked_bindings(
        run_tournament_simulation = function(...) stop("regeneration should not rerun the full simulation"),
        fit_tournament_model = function(...) stop("regeneration should not fit the matchup model"),
        fit_total_points_model = function(...) stop("regeneration should not fit the total-points model"),
        run_rolling_backtest = function(...) stop("regeneration should not run the rolling backtest"),
        generate_pool_entries = function(...) stop("regeneration should not regenerate candidates")
    )

    dashboard_build_metadata <- build_dashboard_build_metadata(
        project_root = normalizePath(file.path(testthat::test_path(), "..", "..")),
        rendered_at = as.POSIXct("2026-04-23 13:15:00", tz = "America/New_York"),
        repo_snapshot_synced = TRUE
    )
    regenerated <- regenerate_dashboard_outputs_from_results(
        results = results,
        output_dir = output_dir,
        repo_output_dir = repo_output_dir,
        dashboard_build_metadata = dashboard_build_metadata
    )

    expect_null(regenerated$dashboard)
    expect_null(regenerated$technical_dashboard)
    expect_null(regenerated$model_comparison_dashboard)
    expect_true(file.exists(regenerated$bracket_payload))
    expect_true(file.exists(regenerated$technical_payload))
    expect_true(file.exists(regenerated$payload_js))
    expect_equal(regenerated$repo_output_files, character(0))
})


test_that("full pipeline rejects a disabled backtest before fitting or writing files", {
    config <- default_project_config()
    config$model$backtest <- FALSE
    config$output$path <- tempfile("mmBayes-disabled-backtest-")
    testthat::local_mocked_bindings(load_tournament_data = function(...) stop("data loading should not run"))
    expect_error(
        run_tournament_simulation(config),
        "full pipeline requires model.backtest: true.*run_bracket_candidates"
    )
    expect_false(dir.exists(config$output$path))
})

test_that("full pipeline checks for enough historical seasons before fitting", {
    config <- default_project_config()
    config$output$path <- tempfile("mmBayes-short-history-")
    testthat::local_mocked_bindings(
        load_tournament_data = function(...) list(historical_years = "2026"),
        fit_tournament_model = function(...) stop("model fitting should not run")
    )
    expect_error(run_tournament_simulation(config), "at least two completed historical tournaments")
    expect_false(length(list.files(config$output$path, pattern = "[.]rds$")) > 0L)
})


test_that("two full CLI runs preserve a clean checkout until the Pages sync", {
    skip_if(Sys.which("git") == "", "Git is required for the release receipt")
    root <- withr::local_tempdir()
    source <- c(".gitignore", "DESCRIPTION", "NAMESPACE", "R", "inst", "scripts")
    repo <- normalizePath(testthat::test_path("..", ".."))
    expect_true(all(file.copy(file.path(repo, source), root, recursive = TRUE)))
    withr::local_dir(root)
    git <- function(...) {
        result <- system2("git", c(...), stdout = TRUE, stderr = TRUE)
        expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
        result
    }
    git("init", "--quiet")
    git("add", "--", source)
    git("-c", "user.name=Fixture", "-c", "user.email=fixture@example.com",
        "commit", "--quiet", "-m", "fixture")

    runtime <- file.path(root, "runtime")
    dir.create(runtime)
    fixtures <- write_fixture_data_files(file.path(runtime, "teams.xlsx"), file.path(runtime, "games.xlsx"))
    config <- default_project_config()
    config$data$team_features_path <- fixtures$team_path
    config$data$game_results_path <- fixtures$results_path
    config$model$history_window <- 3L
    config$model$n_draws <- 25L
    config$runtime$root <- runtime
    config$output$path <- file.path(runtime, "configured-output")
    config$output$model_cache_path <- file.path(runtime, "fits")
    config_path <- file.path(runtime, "config.yml")
    yaml::write_yaml(config, config_path)
    profile <- file.path(runtime, "profile.R")
    writeLines("options(mmBayes.stan_chains = 1L, mmBayes.stan_iter = 60L, mmBayes.stan_refresh = 0L)", profile)
    withr::local_envvar(c(MMBAYES_CONFIG = config_path, R_PROFILE_USER = profile, MMBAYES_PAGES_SOURCE = NA))

    frontend <- file.path(root, "frontend", "dist")
    dir.create(file.path(frontend, "assets"), recursive = TRUE)
    for (path in c("index.html", "technical.html", "assets/index.js", "assets/index.css",
                   "assets/technical.js", "assets/technical.css")) {
        writeLines("fixture", file.path(frontend, path))
    }
    writeLines(release_checksums(frontend, "assets/index.js"), file.path(frontend, ".entry-sets.sha256"))
    run <- function(script) {
        result <- system2(file.path(R.home("bin"), "Rscript"), file.path("scripts", script),
            stdout = TRUE, stderr = TRUE)
        expect_null(attr(result, "status"), info = paste(tail(result, 20L), collapse = "\n"))
    }

    for (attempt in seq_len(2L)) {
        run("run_simulation.R")
        expect_length(git("status", "--porcelain"), 0L)
        receipt <- jsonlite::read_json(file.path(config$output$path, "release_run.json"))
        expect_true(receipt$source_clean)
    }
    run("publish_github_pages.R")
    expect_identical(git("status", "--porcelain"), "?? output/")
    relative_path <- file.path("app", "dashboard_payloads.js")
    expect_identical(
        readLines(file.path(config$output$path, relative_path)),
        readLines(file.path("output", relative_path))
    )
})
