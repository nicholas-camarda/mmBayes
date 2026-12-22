# Two teams, one neutral game of 70 possessions unless changed. Shooting matches
# the season average, so there is no luck to remove.
strength_games <- function(margin = 14, date = as.Date("2025-03-01"), location = 0, poss = 70, a = "a", b = "b") {
    one <- function(team, other, points, side) {
        tibble::tibble(game_id = "g", game_date = date, team_id = team, opponent_team_id = other,
            team_score = points, opponent_team_score = 140 - points, location = side, poss = poss,
            three_point_field_goals_made = 6, three_point_field_goals_attempted = 20, opp_3pm = 6, opp_3pa = 20,
            free_throws_made = 14, free_throws_attempted = 20, opp_ftm = 14, opp_fta = 20)
    }
    dplyr::bind_rows(one(a, b, 70 + margin / 2, location), one(b, a, 70 - margin / 2, -location))
}
cutoff <- as.Date("2025-03-16")
plain <- utils::modifyList(team_strength_settings(), list(margin_scale = 1e6))

test_that("a game's margin removes part of the shooting luck and flattens blowouts", {
    games <- strength_games(margin = 14)
    row <- strength_game_rows(games, cutoff, plain)
    expect_equal(nrow(row), 1L)
    expect_equal(row$margin, 20, tolerance = 1e-6)
    # A makes four extra threes, B misses four extra: the average stays 6 of 20.
    lucky <- games
    lucky$three_point_field_goals_made <- c(10, 2)
    lucky$opp_3pm <- c(2, 10)
    # A quarter of the 24 lucky points goes: 14 - 6 = 8 points over 70 possessions.
    expect_equal(strength_game_rows(lucky, cutoff, plain)$margin, 100 * 8 / 70, tolerance = 1e-6)
    lucky <- games
    lucky$free_throws_made <- c(17, 11)
    lucky$opp_ftm <- c(11, 17)
    # Half of the 6 lucky free throws goes.
    expect_equal(strength_game_rows(lucky, cutoff, plain)$margin, 100 * 11 / 70, tolerance = 1e-6)
    expect_equal(strength_game_rows(strength_games(margin = 42), cutoff)$margin, 60 * tanh(1))
    expect_equal(strength_game_rows(strength_games(margin = -42), cutoff)$margin, -60 * tanh(1))
})

test_that("strengths match hand-worked values for the prior, recency and new teams", {
    # The separate c-d home game only identifies the home term, which absorbs its whole margin.
    gap <- function(games, ...) {
        rows <- strength_game_rows(dplyr::bind_rows(games, strength_games(location = 1, a = "c", b = "d")), cutoff, plain)
        strength <- fit_team_strengths(rows, cutoff, settings = plain, ...)
        expect_equal(mean(strength), 0)
        unname(strength[["a"]] - strength[["b"]])
    }
    # One 20-point game against two average games each: 2 * 20 / (2 + 2).
    expect_equal(gap(strength_games()), 10, tolerance = 1e-6)
    # Starting 6 apart: (2 * 20 + 2 * 6) / 4.
    expect_equal(gap(strength_games(), prior = c(d = 0, b = -3, a = 3, c = 0)), 13, tolerance = 1e-6)
    # A game on the cutoff date is one day old, so with a one-day half-life it counts half: 2 * 10 / (2 + 1).
    expect_equal(gap(strength_games(date = cutoff), half_life_days = 1), 20 / 3, tolerance = 1e-6)
    # Team b is new and starts at the 15th percentile of last season, not at zero.
    prior <- c(a = 10, c = 0, d = 0, x = -10)
    start <- stats::quantile(prior, 0.15, names = FALSE)
    expect_lt(start, 0)
    expect_equal(gap(strength_games(), prior = prior), (2 * 20 + 2 * (10 - start)) / 4, tolerance = 1e-6)
})

test_that("known strengths and home court are recovered from an uneven schedule", {
    season <- make_strength_season(2025)
    games <- build_espn_team_games(season$team_box, season$schedule, min_games = 5L)
    # Keep home games only for the first half of the teams, so a reversed home sign cannot cancel.
    strong <- season$team_ids[1:6]
    games <- dplyr::filter(games, !(location == -1 & team_id %in% strong), !(location == 1 & opponent_team_id %in% strong))
    settings <- utils::modifyList(plain, list(prior_games = 1e-8, three_point_luck = 0, free_throw_luck = 0))
    strength <- fit_team_strengths(strength_game_rows(games, cutoff, settings), cutoff, settings = settings)
    truth <- season$offense - season$defense
    expect_equal(strength[names(truth)], truth - mean(truth), tolerance = 1e-4)
})

test_that("later games never count and missing shooting detail is refused", {
    games <- dplyr::bind_rows(strength_games(), strength_games(margin = -60, date = cutoff + 1))
    expect_equal(strength_game_rows(games, cutoff), strength_game_rows(strength_games(), cutoff))
    bare <- strength_games()
    bare$free_throws_made <- NA_real_
    expect_error(strength_game_rows(bare, cutoff), "Shooting detail is missing")
    expect_identical(season_strength_cutoff(2020L), as.Date("2020-03-15"))
    expect_identical(season_strength_cutoff(2026L), ratings_cutoff_date(2026))
})

test_that("season ratings carry last season forward and Barthag restates strength", {
    raw <- withr::local_tempdir()
    save <- function(year, flip) {
        season <- make_strength_season(year, flip)
        utils::write.csv(season$team_box, file.path(raw, espn_release_file_name("team_box", year)), row.names = FALSE)
        utils::write.csv(season$schedule, file.path(raw, espn_release_file_name("schedule", year)), row.names = FALSE)
        season
    }
    rate <- compute_team_ratings
    testthat::local_mocked_bindings(compute_team_ratings = function(...) rate(..., bubble_rank = 6L))
    save(2025, FALSE)
    same <- { save(2024, FALSE); compute_season_team_ratings(2025, raw) }
    reversed <- { save(2024, TRUE); compute_season_team_ratings(2025, raw) }
    expect_equal(same$Barthag, stats::plogis(same$Strength / 8))
    expect_equal(nrow(find_strength_issues(same)), 0L)
    # Reversing last season pulls the best team down, but this season's games still dominate.
    best <- same$espn_team_id[which.max(same$Strength)]
    at <- function(x) x$Strength[x$espn_team_id == best]
    expect_lt(at(reversed), at(same))
    expect_equal(reversed$espn_team_id[which.max(reversed$Strength)], best)
    # Only the winner model's rating uses last season.
    keep <- setdiff(names(same), c("Strength", "Barthag"))
    order_by_team <- function(x) x[order(x$espn_team_id), keep]
    expect_equal(order_by_team(same), order_by_team(reversed))
})

test_that("ratings from the earlier method are refused, never mixed or reused", {
    teams <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results <- make_fixture_game_results(teams, history_years = 2024)
    expect_true(evaluate_canonical_data_quality(teams, results)$passed)
    expect_error(assert_canonical_data_quality(dplyr::select(teams, -Strength), results), "2024, 2025 come from an earlier method")
    mixed <- dplyr::mutate(teams, Strength = dplyr::if_else(Year == "2024", NA_real_, Strength))
    expect_error(assert_canonical_data_quality(normalize_team_features(mixed), results), "for 2024 come from an earlier method")
    old <- dplyr::mutate(teams, Barthag = Barthag * 0.99)
    cached <- assess_historical_year_cache(normalize_team_features(old), normalize_game_results(results), 2024)
    expect_false(cached$reusable)
    expect_match(cached$completeness_issue, "earlier method")
})
