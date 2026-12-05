test_that("annual replay scores the same bracket from fixed inputs and rejects later information", {
    year <- "2025"
    config <- normalize_project_paths(list(runtime = list(root = withr::local_tempdir()), model = list(required_predictors = "barthag_logit_diff")))
    teams <- normalize_team_features(make_fixture_team_features(as.integer(year), integer()))
    games <- normalize_game_results(make_fixture_game_results(teams, history_years = as.integer(year)))
    predictions <- dplyr::transmute(games, round, actual_outcome = as.integer(winner == teamA), predicted_prob = 0.6)
    cutoff <- annual_replay_cutoffs(year, config)
    pool <- resolve_pool_settings(config)
    model <- list(engine = "fake")
    testthat::local_mocked_bindings(predict_matchup_rows = function(rows, ..., draws) {
        matrix(rep(stats::plogis(rows$barthag_logit_diff), each = draws), nrow = draws)
    })
    replay <- function(training = "2024", actual = games) {
        replay_tuning_holdout(year, training, teams, actual, model, predictions, cutoff, pool, 4L)
    }
    first <- replay()
    expect_identical(replay(), first)
    expect_equal(first$comparisons$games, c(63L, 63L))
    expect_equal(first$comparisons$log_loss_difference, c(0, 0))
    expect_equal(first$comparisons$pure_cost_vs_best[1], 0)
    expect_equal(first$comparisons$points_difference, first$comparisons$pure_points - first$comparisons$baseline_points)
    expect_error(replay(c("2024", "2025")), "before the held-out tournament")
    after_lock <- games
    after_lock$completed_at[which(after_lock$round == "First Four")[1]] <- "2025-03-21T00:00:00Z"
    expect_error(replay(actual = after_lock), "Opening Round games after the entry cutoff")
    different_actual <- games
    title <- which(different_actual$round == "Championship")
    different_actual$winner[title] <- setdiff(c(games$teamA[title], games$teamB[title]), games$winner[title])
    different <- replay(actual = different_actual)$comparisons
    expect_identical(different$baseline_champion, first$comparisons$baseline_champion)
    expect_identical(different$pure_champion, first$comparisons$pure_champion)
    expect_identical(different$pure_cost_vs_best, first$comparisons$pure_cost_vs_best)

    first$comparisons$period <- "later evaluation"
    config$output$path <- withr::local_tempdir()
    files <- write_annual_tuning(list(bracket_year = 2027L, comparisons = first$comparisons, pool = pool,
        model = config$model, skipped_years = "2026", source_commit = strrep("a", 40)), config)
    expect_length(files, 3L)
    expect_match(paste(readLines(files[[1]]), collapse = "\n"), "2025", fixed = TRUE)
    written <- utils::read.csv(files[[2]])
    expect_equal(written$baseline_points, first$comparisons$baseline_points)
    paths <- release_deliverable_manifest(entries = 2L, annual_tuning = TRUE)
    expect_true(all(basename(files) %in% paths))
})

test_that("later tournaments cannot influence whether a rule advances", {
    comparisons <- tibble::tibble(Year = c("2019", "2021", "2024", "2026"), entry = 1L,
        points_difference = c(-1, 1, 32, 32))
    expect_false(advance_tuning_candidate(comparisons, 2021L))
    comparisons$points_difference[2] <- 2
    comparisons$points_difference[3:4] <- -32
    expect_true(advance_tuning_candidate(comparisons, 2021L))
})

test_that("new field columns do not invalidate a reusable historical comparison", {
    teams <- normalize_team_features(make_fixture_team_features(2026L, integer()))
    games <- normalize_game_results(make_fixture_game_results(teams, history_years = 2026L))
    inputs <- function(field) annual_tuning_inputs(list(historical_teams = field,
        historical_actual_results = build_actual_game_reference(field, games)))
    before <- inputs(teams)
    teams$semifinal_entry <- NA_character_
    expect_identical(inputs(teams), before)
    teams$semifinal_entry[1] <- "1-top"
    expect_false(identical(inputs(teams), before))
})

test_that("the historical and live scoreboard requests select the full NCAA tournament group", {
    urls <- character()
    testthat::local_mocked_bindings(fromJSON = function(txt, ...) {
        urls <<- c(urls, txt)
        list(events = list())
    }, .package = "jsonlite")
    teams <- make_fixture_team_features(2025L, integer())
    result <- scrape_espn_tournament_results(2025L, teams, date_values = "20250320")
    expect_equal(nrow(result), 0L)
    expect_match(urls, "dates=20250320&seasontype=3&groups=100&limit=200$", perl = TRUE)
})
