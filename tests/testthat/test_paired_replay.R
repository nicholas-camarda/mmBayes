test_that("an earlier entry date excludes later years before applying the window", {
    seasons <- data.frame(Year = c("2018", "2019", "2020", "2021", "2022", "2023"))
    expect_identical(select_historical_years(seasons, seasons, 2021, "all"), c("2018", "2019"))
    expect_identical(select_historical_years(seasons, seasons, "2021", 1L), "2019")
    summary <- summarize_history_window(seasons, seasons, "2021", 1L)
    expect_equal(summary$available_historical_years, "2018, 2019")
    expect_equal(summary$historical_years, "2019")
    expect_error(select_historical_years(seasons, seasons, 2018), "No completed historical")
    expect_identical(select_historical_years(seasons, seasons, 2024, 2L), c("2022", "2023"))
})

test_that("changing the frozen model or score settings stops the replay", {
    config <- default_project_config()
    plan <- paired_replay_plan(config)
    expect_identical(plan$primary, as.character(c(2016:2019, 2021:2025)))
    expect_identical(plan$example, "2026")
    expect_identical(plan$draws, 1000L)
    expect_identical(unlist(plan$search, use.names = FALSE),
        c(20000L, 20000L, 9101L, 9102L, 20270315L, 4L, 400L))
    changed <- config
    changed$pool$round_points[["Championship"]] <- 20
    expect_error(paired_replay_plan(changed), "frozen")
    config$model$history_window <- 8L
    expect_error(paired_replay_plan(config), "frozen")
})

test_that("shared picks, mutually exclusive winners and correlated paths count correctly", {
    baseline <- list(c(1, 1, 3, 8), c(2, 1, 4, 7))
    proposed <- list(c(2, 2, 5, 9), c(1, 2, 6, 9))
    played <- c(TRUE, TRUE, TRUE, FALSE)
    outcomes <- rbind(c(1, 2, 5, 9), c(2, 2, 6, 9), c(1, 1, 4, 9), c(2, 1, 4, 9))
    count <- function(pair) paired_new_picks(baseline, pair, played, c(2, 2, 6, NA), outcomes)
    new <- count(proposed)
    expect_equal(new$count, 3)
    expect_equal(new$correct, 2)
    expect_equal(new$pmf, c(0.5, 0, 0.5, 0))
    expect_identical(count(rev(proposed)), new)
    expect_equal(count(rev(baseline)), list(count = 0, correct = 0, pmf = 1))
})

test_that("the better bracket can improve while the mean entry score falls", {
    rounds <- rep(c("Round of 64", "Round of 32", "Sweet 16"), c(4, 2, 1))
    pool <- resolve_pool_settings(default_project_config())
    games <- list(teams = LETTERS[1:8], round = rounds, weight = unname(pool$round_points[rounds]),
        eligible = list(1:2, 3:4, 5:6, 7:8, 1:4, 5:8, 1:8))
    actual <- data.frame(Year = "2025", region = "East", round = rounds, game_index = c(1:4, 1:2, 1),
        winner = c("A", "C", "E", "G", "A", "E", "A"))
    baseline <- list(c(1, 3, 5, 7, 3, 5, 5), c(1, 3, 5, 7, 3, 7, 3))
    joint <- list(c(1, 4, 6, 8, 1, 6, 1), c(2, 4, 6, 8, 4, 8, 4))
    slots <- data.frame(round = rounds, region = "East", matchup_number = actual$game_index,
        winner = LETTERS[baseline[[1]]])
    outcomes <- rbind(c(1, 3, 5, 7, 1, 5, 1), c(2, 4, 6, 8, 4, 8, 8))
    evaluate <- function(pair, results = actual) {
        forecast <- list(games = games, baseline = baseline, pair = pair, slots = slots[7:1, ],
            favorites = baseline[[2]], evaluation_outcomes = outcomes,
            comparison = compare_entry_pairs(games, outcomes, pair, baseline))
        score_paired_replay(forecast, results, pool)
    }
    s <- evaluate(joint, actual[7:1, ])$scores
    expect_equal(c(s$baseline_1, s$baseline_2, s$joint_1, s$joint_2), c(6, 4, 7, 0))
    expect_lt(s$joint_1 + s$joint_2, s$baseline_1 + s$baseline_2)
    expect_equal(c(s$baseline_best, s$joint_best, s$gain, s$favorites), c(6, 7, 1, 4))
    expect_equal(c(s$baseline_overlap, s$joint_overlap), c(5, 3))
    expect_equal(evaluate(rev(joint))$scores$gain, 1)
    same <- evaluate(baseline)$scores
    expect_equal(c(same$gain, same$expected_gain, same$mc_se), c(0, 0, 0))
    tied <- evaluate(list(baseline[[1]], joint[[2]]))$scores
    expect_equal(tied$gain, 0)
    missing <- evaluate(joint, actual[-1, ])
    expect_equal(missing$scores$games, 6)
    expect_equal(missing$scores$joint_1, 6)
    expect_equal(missing$scores$baseline_1, 5)
    # The remaining games score six and three points in the two simulations.
    expect_equal(missing$scores$expected_joint_1, (6 + 3) / 2)
    expect_equal(missing$scores$new_picks, s$new_picks - 1)
    expect_equal(missing$ledger$points[1], 0)
    expect_error(evaluate(joint, rbind(actual, actual[1, ])), "duplicate")
})

test_that("the primary estimate uses tournaments, excludes the example and checks all three gates", {
    plan <- paired_replay_plan(default_project_config())
    years <- c(plan$primary, plan$example)
    compare <- function(gains, correct = 1L, pmf = c(0, 1)) {
        seasons <- lapply(seq_along(years), function(i) list(scores = data.frame(Year = years[i],
            gain = c(gains, -9999)[i], new_picks = 1L, new_correct = correct), pmf = pmf))
        summarize_paired_replay(rev(seasons), plan)
    }
    d <- compare(0:8)
    expect_equal(d$gain, 4)
    expect_equal(c(d$lower, d$upper), 4 + c(-1, 1) * 2.306004135 * sqrt(7.5 / 9))
    expect_equal(d$best_year, "2025")
    expect_equal(d$without_best, 3.5)
    expect_equal(d$predictive_range, c(9L, 9L))
    expect_true(d$recommend_joint)
    expect_true(compare(c(1, rep(0, 8)))$recommend_joint)
    expect_false(compare(rep(0, 9))$checks[["positive"]])
    expect_false(compare(c(10, rep(-1, 8)))$checks[["robust"]])
    expect_false(compare(1:9, 0L)$recommend_joint)
    fair <- compare(1:9, pmf = c(.5, .5))
    expect_equal(fair$pmf, c(1, 9, 36, 84, 126, 126, 84, 36, 9, 1) / 512)
    expect_equal(fair$predictive_range, c(2, 7))
    expect_error(compare(1:9, pmf = c(.5, .6)), "distribution")
    expect_error(summarize_paired_replay(list(), plan), "exactly once")
    repeat_year <- list(scores = data.frame(Year = "2016"))
    expect_error(summarize_paired_replay(rep(list(repeat_year), 10), plan), "exactly once")
})
