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

test_that("only the archived 2021 non-game can be missing and pre-lock evidence is required", {
    teams <- current_fixture_teams(2021L)
    games <- normalize_game_results(make_fixture_game_results(teams, 2021L))
    cutoff <- historical_entry_cutoffs() %>% dplyr::filter(Year == "2021")
    omitted <- which(games$round == "Round of 64" & games$region == "West" & games$game_index == 7L)
    played <- games[-omitted, ]
    check <- function(actual, deadline = cutoff) paired_replay_opening("2021", teams, actual, deadline)
    expect_equal(nrow(check(played)), 4L)
    expect_error(check(games), "completed games")
    expect_error(check(played[-1, ]), "completed games")
    expect_error(check(games[-which(games$round == "Round of 64")[1], ]), "played slots")
    repeat_slot <- played
    repeat_slot[2, ] <- repeat_slot[1, ]
    expect_error(check(repeat_slot), "unique slots")
    expect_error(check(played, cutoff[0, ]), "before the entry cutoff")
    late <- played
    late$completed_at[which(late$round == "First Four")[1]] <- cutoff$entry_cutoff
    expect_error(check(late), "before the entry cutoff")
    late$completed_at[which(late$round == "First Four")[1]] <- "2021-02-30T12:00:00Z"
    expect_error(check(late), "before the entry cutoff")
    inconsistent <- played
    i <- which(inconsistent$round == "Final Four")[1]
    inconsistent$winner[i] <- setdiff(c(inconsistent$teamA[i], inconsistent$teamB[i]), inconsistent$winner[i])
    inconsistent[i, c("teamA_score", "teamB_score")] <- NA_integer_
    expect_error(check(inconsistent), "advance after a loss")
    inconsistent <- played
    inconsistent$winner[1] <- "Unrelated"
    expect_error(check(inconsistent), "winner")
})

test_that("2021 forecasts all 63 slots without future information and scores only 62", {
    config <- default_project_config()
    plan <- paired_replay_plan(config)
    plan$draws <- 4L
    plan$search <- list(selection_sims = 120L, evaluation_sims = 80L, n_champions = 2L, max_moves = 2L)
    teams <- normalize_team_features(make_fixture_team_features(2022L, 2021L))
    games <- normalize_game_results(make_fixture_game_results(teams, 2021:2022))
    # Only the 2021 field is played. Reuse the fixture for each training year
    # so the fit receives real matchup rows without fitting Stan.
    history <- function(rows) purrr::map_dfr(2008:2019, function(y) {
        dplyr::mutate(rows[rows$Year == "2021", ], Year = as.character(y))
    })
    teams <- dplyr::bind_rows(teams, history(teams))
    games <- dplyr::bind_rows(games, history(games))
    games <- dplyr::filter(games, !(Year == "2021" & round == "Round of 64" & region == "West" & game_index == 7L))
    trained <- list()
    local_fake_model()
    testthat::local_mocked_bindings(fit_tournament_model = function(historical_matchups, ...) {
        trained[[length(trained) + 1L]] <<- historical_matchups
        list(engine = "fake")
    })
    initial <- paired_replay_season("2021", teams, games, config, plan)
    expect_setequal(trained[[1]]$Year, as.character(2008:2019))
    expect_equal(nrow(initial$ledger), 63L)
    expect_equal(initial$scores$games, 62L)
    expect_equal(sum(initial$ledger$played), 62L)
    absent <- initial$ledger[!initial$ledger$played, ]
    expect_equal(c(absent$region, absent$round, absent$game_index), c("West", "Round of 64", "7"))
    expect_equal(absent$points, 0)
    for (pick in c("baseline_1", "baseline_2", "joint_1", "joint_2", "favorites")) {
        expect_false(anyNA(initial$ledger[[pick]]))
        right <- initial$ledger$played & initial$ledger[[pick]] == initial$ledger$winner
        expect_equal(initial$scores[[pick]], sum(initial$ledger$points[right]))
    }
    teams$Barthag[teams$Year == "2022"] <- 0.0001
    teams$barthag_logit[teams$Year == "2022"] <- -9
    games$winner[games$Year == "2022"] <- "Future"
    final <- which(games$Year == "2021" & games$round == "Championship")
    games$winner[final] <- setdiff(c(games$teamA[final], games$teamB[final]), games$winner[final])
    scores <- games$teamA_score[final]
    games$teamA_score[final] <- games$teamB_score[final]
    games$teamB_score[final] <- scores
    changed <- paired_replay_season("2021", teams, games, config, plan)
    expect_identical(trained[[1]], trained[[2]])
    expect_identical(initial$search, changed$search)
    expect_identical(initial$pmf, changed$pmf)
    picks <- setdiff(names(initial$ledger), "winner")
    expect_identical(initial$ledger[picks], changed$ledger[picks])
    expect_equal(sum(initial$ledger$winner != changed$ledger$winner, na.rm = TRUE), 1)
    expected <- grep("^expected_|^mc_se", names(initial$scores))
    expect_identical(initial$scores[expected], changed$scores[expected])
    expect_error(paired_replay_season("2021", teams, games[games$Year != "2012", ], config, plan),
        "all and only completed earlier")
})

test_that("an interruption cannot publish partial evidence or replace a completed report", {
    config <- default_project_config()
    config$output$path <- withr::local_tempdir()
    root <- file.path(config$output$path, "paired_replay")
    stop_early <- TRUE
    testthat::local_mocked_bindings(paired_replay_season = function(year, ...) {
        if (stop_early && year == "2018") stop("interrupted")
        games <- if (year == "2021") 62L else 63L
        list(scores = data.frame(Year = year, games = games, favorites = 60L,
            baseline_1 = 60L, baseline_2 = 70L, baseline_best = 70L,
            joint_1 = 50L, joint_2 = 76L, joint_best = 76L, gain = 6L,
            baseline_overlap = 61L, joint_overlap = 58L, expected_baseline = 70,
            expected_joint = 72, expected_gain = 2, mc_se = 0.1, new_correct = 1L, new_picks = 2L),
            pmf = c(0.25, 0.5, 0.25), ledger = data.frame(Year = year, game = seq_len(games)))
    })
    run <- function(id) run_paired_replay(NULL, NULL, config, strrep("b", 40), id)
    expect_error(run("first"), "interrupted")
    expect_false(file.exists(file.path(root, "first")))
    expect_false(file.exists(file.path(root, "first.partial", "replay.md")))
    expect_error(run("first"), "fresh replay")
    stop_early <- FALSE
    path <- run("second")
    expect_error(run("second"), "fresh replay")
    expect_false(file.exists(paste0(path, ".partial")))
    expect_equal(nrow(utils::read.csv(file.path(path, "picks.csv"))), 629L)
    expect_equal(nrow(utils::read.csv(file.path(path, "seasons.csv"))), 10L)
    evidence <- readRDS(file.path(path, "evidence.rds"))
    expect_true(evidence$decision$recommend_joint)
    expect_equal(evidence$decision$observed, 9L)
    report <- readLines(file.path(path, "replay.md"))
    expect_true(any(grepl("9 tournaments and 566 scored games", report)))
    expect_equal(sum(grepl("^\\| 2026 ", report)), 1L)
    expect_true(any(grepl("2026 design example", report)))
    expect_true(any(grepl("The live strategy stays at v1.0", report, fixed = TRUE)))
})

test_that("missing inputs cannot borrow a median from later tournaments", {
    raw <- make_fixture_team_features(2022L, 2021L)
    expect_identical(paired_replay_teams(raw, 2021:2022), normalize_team_features(raw))
    missing <- raw
    missing$barthag_logit[1] <- NA_real_
    expect_error(paired_replay_teams(missing, 2021:2022), "before imputation")
    missing$barthag_logit[missing$Year == "2022"] <- -9
    expect_error(paired_replay_teams(missing, 2021:2022), "before imputation")
    raw$Barthag[raw$Year == "2022"] <- NA_real_
    expect_error(paired_replay_teams(raw, 2021:2022), "before imputation")
    expect_equal(nrow(paired_replay_teams(raw, 2021L)), 68L)
    raw$Seed[1] <- NA_integer_
    expect_error(paired_replay_teams(raw, 2021L), "Invalid seed")
})
