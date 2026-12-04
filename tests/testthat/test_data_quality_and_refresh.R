test_that("team name canonicalization reconciles known source aliases", {
    aliases <- c(
        "UNC",
        "UConn",
        "Pitt",
        "CA Baptist",
        "California Baptist",
        "Long Island",
        "UCSB",
        "Queens (NC)",
        "Tennessee State",
        "St. John's (NY)",
        "St. Peter's",
        "Michigan St",
        "N Dakota St",
        "North Carolina St.",
        "Louisiana Lafayette",
        "LIU Brooklyn",
        "Texas A&M Corpus Chris",
        "Wichita St.",
        "Miami",
        "Miami FL"
    )

    expect_equal(
        canonicalize_team_name(aliases),
        c(
            "North Carolina",
            "Connecticut",
            "Pittsburgh",
            "Cal Baptist",
            "Cal Baptist",
            "LIU",
            "UC Santa Barbara",
            "Queens",
            "Tennessee St.",
            "Saint John's",
            "Saint Peter's",
            "Michigan State",
            "North Dakota State",
            "NC State",
            "Louisiana",
            "LIU",
            "Texas A&M Corpus Christi",
            "Wichita State",
            "Miami (FL)",
            "Miami (FL)"
        )
    )
    expect_equal(normalize_team_key("UNC"), normalize_team_key("North Carolina"))
    expect_equal(normalize_team_key("UConn"), normalize_team_key("Connecticut"))
    expect_equal(normalize_team_key("St. John's (NY)"), normalize_team_key("Saint John's"))
})

test_that("loader succeeds when result teams use aliased source names", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")

    team_data <- make_fixture_team_features()
    team_data <- team_data %>%
        dplyr::mutate(
            Team = dplyr::case_when(
                Region == "East" & Seed == 1L ~ "North Carolina",
                Region == "West" & Seed == 1L ~ "Connecticut",
                Region == "South" & Seed == 1L ~ "Pittsburgh",
                Region == "Midwest" & Seed == 1L ~ "Saint John's",
                TRUE ~ Team
            )
        )
    results_data <- make_fixture_game_results(team_data) %>%
        dplyr::mutate(
            teamA = dplyr::recode(
                teamA,
                "North Carolina" = "UNC",
                "Connecticut" = "UConn",
                "Pittsburgh" = "Pitt",
                "Saint John's" = "St. John's (NY)"
            ),
            teamB = dplyr::recode(
                teamB,
                "North Carolina" = "UNC",
                "Connecticut" = "UConn",
                "Pittsburgh" = "Pitt",
                "Saint John's" = "St. John's (NY)"
            ),
            winner = dplyr::recode(
                winner,
                "North Carolina" = "UNC",
                "Connecticut" = "UConn",
                "Pittsburgh" = "Pitt",
                "Saint John's" = "St. John's (NY)"
            )
        )

    write_fixture_data_files(team_file, results_file, team_data = team_data, results_data = results_data)

    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file
    config$model$history_window <- 3L

    loaded <- load_tournament_data(config)

    expect_gt(nrow(loaded$historical_matchups), 0)
    expect_gt(nrow(loaded$current_teams), 0)
    expect_true(all(c("historical_matchups", "historical_teams", "current_teams") %in% names(loaded)))
})

test_that("quality gates allow current-year completed results without weakening historical checks", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)
    current_play_in_result <- tibble::tibble(
        Year = "2025",
        region = "First Four",
        round = "First Four",
        game_index = 1L,
        teamA = "East_11_2025",
        teamB = "East_11_2025_playin",
        teamA_seed = 11L,
        teamB_seed = 11L,
        teamA_score = 71L,
        teamB_score = 68L,
        total_points = 139L,
        winner = "East_11_2025"
    )
    current_round64_result <- tibble::tibble(
        Year = "2025",
        region = "East",
        round = "Round of 64",
        game_index = 1L,
        teamA = "East_01_2025",
        teamB = "East_16_2025",
        teamA_seed = 1L,
        teamB_seed = 16L,
        teamA_score = 84L,
        teamB_score = 66L,
        total_points = 150L,
        winner = "East_01_2025"
    )

    expect_no_error(
        assert_canonical_data_quality(team_data, dplyr::bind_rows(results_data, current_play_in_result, current_round64_result))
    )
})

test_that("quality gates reject impossible current-year round layouts", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)
    impossible_current_result <- tibble::tibble(
        Year = "2025",
        region = "East",
        round = "Championship",
        game_index = 3L,
        teamA = "East_01_2025",
        teamB = "East_16_2025",
        teamA_seed = 1L,
        teamB_seed = 16L,
        teamA_score = 84L,
        teamB_score = 66L,
        total_points = 150L,
        winner = "East_01_2025"
    )

    expect_error(
        assert_canonical_data_quality(team_data, dplyr::bind_rows(results_data, impossible_current_result)),
        regexp = "impossible region/round combinations|exceed tournament round maxima|impossible game-index assignments"
    )
})

test_that("quality gates still fail on incomplete historical data", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024) %>%
        dplyr::filter(!(Year == "2024" & round == "Championship"))

    expect_error(
        assert_canonical_data_quality(team_data, results_data),
        regexp = "Unexpected per-year round counts"
    )
})

test_that("canonical tournament audit passes on clean fixture data", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)

    report <- evaluate_canonical_tournament_audit(team_data, results_data)

    expect_true(report$passed)
    expect_null(report$roster_validation_issue)
    expect_equal(nrow(report$duplicate_game_keys), 0L)
    expect_equal(nrow(report$historical_team_participation_issues), 0L)
    expect_equal(nrow(report$result_seed_mismatches), 0L)
})

test_that("canonical tournament audit flags historical teams missing from completed results", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024) %>%
        dplyr::mutate(
            teamB = dplyr::if_else(
                Year == "2024" & round == "Round of 64" & region == "East" & game_index == 1L,
                "West_16_2024",
                teamB
            )
        )

    report <- evaluate_canonical_tournament_audit(team_data, results_data)
    expect_false(report$passed)
    expect_true("East_16_2024" %in% report$historical_team_participation_issues$Team)
})

test_that("canonical tournament audit flags duplicate game keys", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)
    duplicate_row <- results_data %>%
        dplyr::filter(Year == "2024", region == "East", round == "Round of 64", game_index == 1L)

    report <- evaluate_canonical_tournament_audit(team_data, dplyr::bind_rows(results_data, duplicate_row))
    expect_false(report$passed)
    expect_gt(nrow(report$duplicate_game_keys), 0L)
})

test_that("canonical tournament audit flags result seed mismatches", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024) %>%
        dplyr::mutate(
            teamA_seed = dplyr::if_else(
                Year == "2024" & round == "Round of 64" & region == "East" & game_index == 1L,
                99L,
                teamA_seed
            )
        )

    report <- evaluate_canonical_tournament_audit(team_data, results_data)
    expect_false(report$passed)
    expect_gt(nrow(report$result_seed_mismatches), 0L)
})

test_that("expected historical unplayed teams documents the 2021 no-contest exception", {
    expect_equal(expected_historical_unplayed_teams(2021), "VCU")
    expect_equal(expected_historical_unplayed_teams(2024), character())
})

test_that("year-wide Bart join preserves the full tournament roster", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    bart_ratings <- make_fixture_bart_ratings(team_data)

    dataset <- build_team_feature_dataset(bart_ratings, conf_assignments)

    expect_equal(dataset %>% dplyr::count(Year) %>% dplyr::pull(n), c(68L, 68L))
    expect_true(all(pre_tournament_feature_columns() %in% names(dataset)))
    expect_equal(
        dataset %>%
            dplyr::count(Year, Region, Seed, name = "n") %>%
            dplyr::filter(n > 1) %>%
            dplyr::count(Year, name = "duplicate_slots") %>%
            dplyr::pull(duplicate_slots),
        c(4L, 4L)
    )
})

test_that("year-wide Bart join fails fast when ratings miss tournament teams", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    bart_ratings <- make_fixture_bart_ratings(team_data) %>%
        dplyr::filter(!(Year == "2024" & Team == "East_01_2024"))

    expect_error(
        build_team_feature_dataset(bart_ratings, conf_assignments),
        regexp = "did not cover every tournament team"
    )
})

test_that("historical roster rows inherit conference labels from Bart ratings", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    historical_roster <- make_fixture_conf_assignments(team_data) %>%
        dplyr::mutate(Conf = NA_character_)
    bart_ratings <- make_fixture_bart_ratings(team_data)

    built <- build_team_feature_dataset(bart_ratings, historical_roster)

    expect_false(any(is.na(built$Conf)))
    expect_equal(
        built %>% dplyr::arrange(Year, Region, Seed, Team) %>% dplyr::pull(Conf),
        team_data %>% dplyr::arrange(Year, Region, Seed, Team) %>% dplyr::pull(Conf)
    )
})

test_that("year-wide Bart join fails fast on duplicate rating rows", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    duplicate_row <- bart_ratings %>%
        dplyr::filter(Year == "2024", Team == "East_01_2024")

    expect_error(
        build_team_feature_dataset(dplyr::bind_rows(bart_ratings, duplicate_row), conf_assignments),
        regexp = "duplicate teams for the same year"
    )
})

test_that("quality gates flag suspicious First Four rows and round-count drift", {
    team_data <- make_fixture_team_features()
    results_data <- make_fixture_game_results(team_data) %>%
        dplyr::mutate(
            region = dplyr::if_else(round == "Championship", "First Four", region),
            round = dplyr::if_else(round == "Championship", "First Four", round),
            game_index = dplyr::if_else(region == "First Four" & round == "First Four" & teamA_seed == 1L & teamB_seed == 1L, 5L, game_index)
        )

    expect_error(
        assert_canonical_data_quality(team_data, results_data),
        regexp = "Suspicious First Four rows|Unexpected per-year round counts"
    )
})

test_that("bracket HTML parser labels rounds and keeps national games out of the First Four", {
    for (year in c(2018L, 2024L, 2025L)) {
        parsed <- parse_tournament_results_lines(make_parser_fixture_html(year), year)
        counts <- parsed %>%
            dplyr::count(round, name = "games")

        expected <- tibble::tibble(
            round = names(expected_completed_round_counts(year)),
            games = unname(expected_completed_round_counts(year))
        )

        expect_equal(
            counts %>% dplyr::arrange(round),
            expected %>% dplyr::arrange(round)
        )
        expect_false(any(parsed$region == "First Four" & parsed$teamA_seed == 1L & parsed$teamB_seed == 1L))
        expect_equal(sum(parsed$region == "National" & parsed$round == "Final Four"), 2)
        expect_equal(sum(parsed$region == "National" & parsed$round == "Championship"), 1)
        expect_true(all(parsed$total_points == parsed$teamA_score + parsed$teamB_score))
        expect_true(all(parsed$winner == ifelse(parsed$teamA_score > parsed$teamB_score, parsed$teamA, parsed$teamB)))
    }
})

test_that("bracket HTML parser matches fixture results game for game", {
    year <- 2025L
    team_data <- make_fixture_team_features(current_year = year, history_years = integer())
    expected <- make_fixture_game_results(team_data, history_years = year) %>%
        dplyr::filter(round != "First Four") %>%
        dplyr::select(region, round, game_index, teamA, teamB, teamA_score, teamB_score, winner) %>%
        dplyr::arrange(region, round, game_index)
    parsed <- parse_tournament_results_lines(make_parser_fixture_html(year), year) %>%
        dplyr::filter(round != "First Four") %>%
        dplyr::select(region, round, game_index, teamA, teamB, teamA_score, teamB_score, winner) %>%
        dplyr::arrange(region, round, game_index)
    expect_equal(parsed, expected, ignore_attr = TRUE)
})


test_that("historical Sports-Reference roster parsing yields canonical 68-team fields", {
    for (year in c(2018L, 2024L, 2025L)) {
        parsed <- parse_tournament_roster_lines(make_parser_fixture_html(year), year)
        duplicate_slots <- parsed %>%
            dplyr::count(Year, Region, Seed, name = "n") %>%
            dplyr::filter(n == 2L)

        expect_equal(nrow(parsed), 68L)
        expect_true(all(parsed$Region %in% c("East", "Midwest", "South", "West")))
        expect_equal(nrow(duplicate_slots), 4L)
        expect_true(all(is.na(parsed$Conf)))
    }
})

test_that("pre-2011 fields have 65 teams and one play-in game", {
    expect_equal(tournament_field_size(c(2008, 2010, 2011, 2026)), c(65L, 65L, 68L, 68L))
    expect_equal(expected_play_in_games(c(2009, 2012)), c(1L, 4L))
    expect_equal(unname(expected_completed_round_counts(2009)["First Four"]), 1L)
    expect_equal(sum(expected_completed_round_counts(2009)), 64L)
    expect_equal(sum(expected_completed_round_counts(2021)), 66L)
})


test_that("tournament scoreboard dates stop at today for the active bracket year", {
    active_dates <- tournament_scoreboard_dates(2026L, today = as.Date("2026-04-08"))
    past_dates <- tournament_scoreboard_dates(2025L, today = as.Date("2026-04-08"))

    expect_identical(active_dates[[1]], "20260315")
    expect_identical(utils::tail(active_dates, 1), "20260408")
    expect_false("20260409" %in% active_dates)

    expect_identical(past_dates[[1]], "20250316")
    expect_identical(tournament_scoreboard_dates(2027L, today = as.Date("2027-03-14")), "20270314")
    expect_identical(tournament_scoreboard_dates(2027L, today = as.Date("2027-03-13")), character())
    expect_identical(utils::tail(past_dates, 1), "20250415")
})

test_that("quality gates reject score rows with inconsistent totals", {
    team_data <- make_fixture_team_features()
    results_data <- make_fixture_game_results(team_data) %>%
        dplyr::mutate(
            total_points = dplyr::if_else(row_number() == 1L, total_points + 1L, total_points)
        )

    expect_error(
        assert_canonical_data_quality(team_data, results_data),
        regexp = "Invalid score-bearing rows"
    )
})

test_that("parser handles no-contest bracket slots without shifting later rounds", {
    year <- 2021L
    parsed <- parse_tournament_results_lines(
        make_parser_fixture_html(year, no_contest_slot = list(region = "West", game_index = 4L)),
        year
    )
    west_r64 <- parsed %>% dplyr::filter(region == "West", round == "Round of 64")
    expect_equal(nrow(west_r64), 7L)
    expect_false(4L %in% west_r64$game_index)
    expect_equal(sort(west_r64$game_index), c(1:3, 5:8))
    expect_equal(sum(parsed$round == "Round of 32" & parsed$region == "West"), 4L)
})


test_that("update_tournament_data returns success when refresh sources complete cleanly", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    historical_results <- make_fixture_game_results(team_data, history_years = 2024)
    current_results <- make_fixture_current_year_completed_results(team_data, current_year = 2025)

    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            bart_ratings %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_roster = function(year) {
            conf_assignments %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_results = function(year) {
            historical_results %>% dplyr::filter(Year == as.character(year))
        },
        scrape_espn_tournament_results = function(...) {
            current_results
        }
    )

    result <- update_tournament_data(
        config = config,
        start_year = 2024L,
        bracket_year = 2025L,
        history_window = 1L
    )

    expect_identical(result$status, "success")
    expect_equal(result$warning_count, 0L)
    expect_equal(nrow(result$refresh_issues), 0L)
    expect_equal(nrow(result$warning_summary), 0L)
    expect_true(file.exists(result$team_features))
    expect_true(file.exists(result$game_results))
})

test_that("update_tournament_data returns degraded success for optional fallback warnings", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    historical_results <- make_fixture_game_results(team_data, history_years = 2024)

    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            bart_ratings %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_roster = function(year) {
            conf_assignments %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_results = function(year) {
            historical_results %>% dplyr::filter(Year == as.character(year))
        },
        scrape_espn_tournament_results = function(...) {
            stop("ESPN scoreboard temporarily unavailable")
        }
    )

    result <- update_tournament_data(
        config = config,
        start_year = 2024L,
        bracket_year = 2025L,
        history_window = 1L
    )

    expect_identical(result$status, "degraded_success")
    expect_gte(result$warning_count, 1L)
    expect_true(file.exists(result$team_features))
    expect_true(file.exists(result$game_results))
    expect_true(any(result$refresh_issues$step == "current_year_scoreboard_fallback"))
    expect_true(any(grepl("ESPN scoreboard temporarily unavailable", result$refresh_issues$message, fixed = TRUE)))
    expect_true(any(result$warning_summary$step == "current_year_scoreboard_fallback"))
})

test_that("update_tournament_data reuses complete historical years, refreshes incomplete years, and aligns the refresh window", {
    team_data <- make_fixture_team_features(current_year = 2019, history_years = 2016:2018)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    historical_results <- make_fixture_game_results(team_data, history_years = 2016:2018)
    current_results <- make_fixture_current_year_completed_results(team_data, current_year = 2019)

    existing_team_data <- team_data
    existing_results <- dplyr::bind_rows(historical_results, current_results) %>%
        dplyr::filter(Year != "2018" | round != "Championship")

    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file
    config$output$refresh_log_path <- tempfile(fileext = ".log")
    config$model$history_window <- 2L

    write_fixture_data_files(
        team_file,
        results_file,
        team_data = existing_team_data,
        results_data = existing_results
    )

    scraped_bart_years <- integer()
    scraped_roster_years <- integer()
    scraped_result_years <- integer()

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            scraped_bart_years <<- c(scraped_bart_years, year)
            bart_ratings %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_roster = function(year) {
            scraped_roster_years <<- c(scraped_roster_years, year)
            conf_assignments %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_results = function(year) {
            scraped_result_years <<- c(scraped_result_years, year)
            historical_results %>% dplyr::filter(Year == as.character(year))
        },
        scrape_espn_tournament_results = function(...) {
            current_results
        }
    )

    result <- update_tournament_data(
        config = config,
        bracket_year = 2019L
    )

    expect_identical(sort(unique(scraped_bart_years)), c(2018L, 2019L))
    expect_identical(sort(unique(scraped_roster_years)), c(2018L, 2019L))
    expect_identical(sort(unique(scraped_result_years)), 2018L)
    expect_true(file.exists(result$team_features))
    expect_true(file.exists(result$game_results))
    expect_identical(result$team_features, team_file)
    expect_identical(result$game_results, results_file)

    cache_decisions <- result$historical_cache_decisions %>%
        dplyr::arrange(Year)
    expect_equal(cache_decisions$Year, c("2017", "2018"))
    expect_equal(cache_decisions$cache_action, c("reuse", "refresh"))
    expect_true(is.na(cache_decisions$completeness_issue[[1]]))
    expect_match(cache_decisions$completeness_issue[[2]], "unexpected completed round counts")

    written_team_data <- readxl::read_excel(team_file)
    written_results <- readxl::read_excel(results_file)
    expect_equal(sort(unique(written_team_data$Year)), c("2017", "2018", "2019"))
    expect_equal(sort(unique(written_results$Year)), c("2017", "2018", "2019"))
    expect_false(any(written_team_data$Year == "2016"))
    expect_false(any(written_results$Year == "2016"))

    summary_lines <- format_refresh_status_summary(result, log_path = NULL)
    expect_true(any(grepl("^- Reused historical years: 2017$", summary_lines)))
    expect_true(any(grepl("^- Refreshed historical years: 2018$", summary_lines)))
    expect_true(any(grepl("^- Refresh-required cache misses: 2018 \\(unexpected completed round counts\\)$", summary_lines)))
})

test_that("update_tournament_data returns blocked without rewrite when a required historical year cannot be refreshed", {
    team_data <- make_fixture_team_features(current_year = 2019, history_years = 2016:2018)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    historical_results <- make_fixture_game_results(team_data, history_years = 2016:2018)
    current_results <- make_fixture_current_year_completed_results(team_data, current_year = 2019)
    existing_team_data <- team_data %>%
        dplyr::filter(Year %in% c("2018", "2019"))
    existing_results <- dplyr::bind_rows(historical_results, current_results) %>%
        dplyr::filter(Year %in% c("2018", "2019"))

    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file
    config$output$refresh_log_path <- tempfile(fileext = ".log")

    write_fixture_data_files(
        team_file,
        results_file,
        team_data = existing_team_data,
        results_data = existing_results
    )

    # Simulate a year where roster scraping only returns a structured warning.
    failed_historical_roster <- function(year) {
        conf_tbl <- conf_assignments %>%
            dplyr::filter(Year == as.character(year)) %>%
            dplyr::slice(0)
        attr(conf_tbl, "refresh_issues") <- append_refresh_issue(
            empty_refresh_issues_table(),
            step = "historical_tournament_roster",
            source = "Sports-Reference postseason page",
            severity = "warning",
            message = sprintf(
                "Skipping historical tournament roster for year %s: Sports-Reference parser failed",
                year
            )
        )
        conf_tbl
    }

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            bart_ratings %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_roster = function(year) {
            if (year %in% c(2016L, 2017L)) {
                return(failed_historical_roster(year))
            }
            conf_assignments %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_results = function(year) {
            historical_results %>% dplyr::filter(Year == as.character(year))
        },
        scrape_espn_tournament_results = function(...) {
            current_results
        }
    )

    original_team_data <- readxl::read_excel(team_file)
    original_results <- readxl::read_excel(results_file)

    result <- update_tournament_data(
        config = config,
        start_year = 2016L,
        bracket_year = 2019L,
        history_window = 3L
    )

    expect_identical(result$status, "blocked")
    expect_true(any(result$warning_summary$step == "required_refresh_years_unavailable"))
    expect_equal(result$blocked_years$Year, c("2016", "2017"))
    expect_equal(result$blocked_years$first_missing_stage, c("historical_tournament_roster", "historical_tournament_roster"))

    summary_lines <- format_refresh_status_summary(result, log_path = NULL)
    expect_true(any(grepl("^Refresh status: Blocked$", summary_lines)))
    expect_true(any(grepl("^- Blocked required years: 2016 \\(historical_tournament_roster\\), 2017 \\(historical_tournament_roster\\)$", summary_lines)))

    written_team_data <- readxl::read_excel(team_file)
    written_results <- readxl::read_excel(results_file)
    expect_equal(written_team_data, original_team_data)
    expect_equal(written_results, original_results)
})

test_that("update_tournament_data writes available years when the configured historical window falls short", {
    team_data <- make_fixture_team_features(current_year = 2019, history_years = 2016:2018)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    historical_results <- make_fixture_game_results(team_data, history_years = 2016:2018)
    current_results <- make_fixture_current_year_completed_results(team_data, current_year = 2019)
    existing_team_data <- team_data %>%
        dplyr::filter(Year %in% c("2017", "2018", "2019"))
    existing_results <- dplyr::bind_rows(historical_results, current_results) %>%
        dplyr::filter(Year %in% c("2017", "2018", "2019"))

    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file
    config$output$refresh_log_path <- tempfile(fileext = ".log")
    config$model$history_window <- 3L

    write_fixture_data_files(
        team_file,
        results_file,
        team_data = existing_team_data,
        results_data = existing_results
    )

    # Simulate a partial-window miss that should degrade rather than block.
    failed_historical_roster <- function(year) {
        conf_tbl <- conf_assignments %>%
            dplyr::filter(Year == as.character(year)) %>%
            dplyr::slice(0)
        attr(conf_tbl, "refresh_issues") <- append_refresh_issue(
            empty_refresh_issues_table(),
            step = "historical_tournament_roster",
            source = "Sports-Reference postseason page",
            severity = "warning",
            message = sprintf(
                "Skipping historical tournament roster for year %s: Sports-Reference parser failed",
                year
            )
        )
        conf_tbl
    }

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            bart_ratings %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_roster = function(year) {
            if (year == 2016L) {
                return(failed_historical_roster(year))
            }
            conf_assignments %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_results = function(year) {
            historical_results %>% dplyr::filter(Year == as.character(year))
        },
        scrape_espn_tournament_results = function(...) {
            current_results
        }
    )

    result <- update_tournament_data(
        config = config,
        bracket_year = 2019L
    )

    expect_identical(result$status, "degraded_success")
    expect_false("blocked_years" %in% names(result) && nrow(result$blocked_years) > 0)
    expect_true(any(result$warning_summary$step == "historical_window_shortfall"))

    written_team_data <- readxl::read_excel(team_file)
    written_results <- readxl::read_excel(results_file)
    expect_equal(sort(unique(written_team_data$Year)), c("2017", "2018", "2019"))
    expect_equal(sort(unique(written_results$Year)), c("2017", "2018", "2019"))

    summary_lines <- format_refresh_status_summary(result, log_path = NULL)
    expect_true(any(grepl("^Refresh status: Degraded success$", summary_lines)))
    expect_true(any(grepl("^- Omitted years: 2016 \\(historical_tournament_roster\\)$", summary_lines)))
    expect_true(any(grepl("historical_window_shortfall", result$warning_summary$step, fixed = TRUE)))
})

test_that("update_tournament_data degrades when current-year fallback is empty but allowed", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    bart_ratings <- make_fixture_bart_ratings(team_data)
    conf_assignments <- make_fixture_conf_assignments(team_data)
    historical_results <- make_fixture_game_results(team_data, history_years = 2024)

    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            bart_ratings %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_roster = function(year) {
            conf_assignments %>% dplyr::filter(Year == as.character(year))
        },
        scrape_tournament_results = function(year) {
            historical_results %>% dplyr::filter(Year == as.character(year))
        },
        scrape_espn_tournament_results = function(...) {
            empty_game_results_table()
        }
    )

    result <- update_tournament_data(
        config = config,
        start_year = 2024L,
        bracket_year = 2025L,
        history_window = 1L
    )

    expect_identical(result$status, "degraded_success")
    expect_true(any(grepl("No completed scoreboard results were available", result$refresh_issues$message, fixed = TRUE)))

    summary_lines <- format_refresh_status_summary(result, log_path = "/tmp/data_refresh.log")
    expect_true(any(grepl("^Refresh status: Degraded success$", summary_lines)))
    expect_true(any(grepl("Warnings: 1", summary_lines, fixed = TRUE)))
    expect_true(any(grepl("/tmp/data_refresh.log", summary_lines, fixed = TRUE)))
})

test_that("update_tournament_data still fails on required source errors", {
    team_file <- tempfile(fileext = ".xlsx")
    results_file <- tempfile(fileext = ".xlsx")
    config <- default_project_config()
    config$data$team_features_path <- team_file
    config$data$game_results_path <- results_file

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) {
            stop(sprintf("Could not pass browser verification for %s", year))
        }
    )

    expect_error(
        update_tournament_data(
            config = config,
            start_year = 2024L,
            bracket_year = 2025L,
            history_window = 1L
        ),
        regexp = "Could not pass browser verification"
    )
})

test_that("Selection Sunday table covers every supported year and only lists Sundays", {
    dates <- selection_sunday_dates()
    # 2007 is only used as the prior season for 2008 ratings (#24).
    expected_years <- as.character(setdiff(2007:2027, 2020))

    expect_setequal(dates$Year, expected_years)
    expect_false(anyNA(dates$selection_sunday))
    expect_true(all(weekdays(dates$selection_sunday) == "Sunday"))
    expect_true(all(format(dates$selection_sunday, "%m") == "03"))
})

test_that("ratings cutoff lookup fails loudly for a year without a Selection Sunday date", {
    expect_error(ratings_cutoff_date(2099), "No Selection Sunday date for 2099")
    expect_error(ratings_cutoff_date(2020), "No Selection Sunday date for 2020")
})

test_that("quality gates reject team features without a Selection Sunday ratings cutoff", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)

    expect_true(evaluate_canonical_data_quality(team_data, results_data)$passed)

    missing_cutoff <- dplyr::select(team_data, -ratings_cutoff)
    missing_report <- evaluate_canonical_data_quality(missing_cutoff, results_data)
    expect_false(missing_report$passed)
    expect_equal(nrow(missing_report$ratings_cutoff_issues), nrow(team_data))
    expect_error(
        assert_canonical_data_quality(missing_cutoff, results_data),
        "not restricted to games through Selection Sunday"
    )

    late_cutoff <- team_data %>%
        dplyr::mutate(ratings_cutoff = dplyr::if_else(Year == "2024", "2024-05-01", ratings_cutoff))
    late_report <- evaluate_canonical_data_quality(late_cutoff, results_data)
    expect_false(late_report$passed)
    expect_true(all(late_report$ratings_cutoff_issues$Year == "2024"))
})

test_that("historical cache is not reused when stored ratings lack the Selection Sunday cutoff", {
    team_data <- make_fixture_team_features(current_year = 2025, history_years = 2024)
    results_data <- make_fixture_game_results(team_data, history_years = 2024)

    clean <- assess_historical_year_cache(normalize_team_features(team_data), normalize_game_results(results_data), 2024)
    expect_true(clean$reusable)

    leaked <- team_data %>% dplyr::mutate(ratings_cutoff = "2024-05-01")
    stale <- assess_historical_year_cache(normalize_team_features(leaked), normalize_game_results(results_data), 2024)
    expect_false(stale$reusable)
    expect_match(stale$completeness_issue, "ratings not cut off at Selection Sunday")
})

test_that("live results keep their bracket slot however the feed is ordered or batched", {
    team_data <- make_fixture_team_features(current_year = 2024, history_years = 2022:2023)
    results_data <- make_fixture_game_results(team_data, history_years = 2022:2024)
    truth <- results_data %>% dplyr::filter(Year == "2024", round != "Championship")
    historical <- results_data %>% dplyr::filter(Year != "2024")
    key <- function(tbl) {
        tbl %>%
            dplyr::filter(Year == "2024") %>%
            dplyr::transmute(round = as.character(round), region = as.character(region), game_index, teamA, teamB) %>%
            dplyr::arrange(round, region, game_index)
    }
    feed <- truth %>% dplyr::mutate(completed_at = format(as.POSIXct("2024-03-20", tz = "UTC") + sample(seq_len(dplyr::n())) * 3600), source = "espn_scoreboard")
    expected <- key(truth)

    set.seed(11)
    shuffled <- merge_current_year_tournament_results(historical, team_data, 2024, fallback_results = feed[sample(nrow(feed)), ])
    expect_equal(key(shuffled), expected)

    # A later slot finishing first must not take slot 1, and adding the rest
    # later must not renumber the first batch.
    late_slot_first <- feed %>% dplyr::filter(round == "Round of 64", region == "East", game_index %in% c(5, 8))
    partial <- merge_current_year_tournament_results(historical, team_data, 2024, fallback_results = late_slot_first)
    expect_equal(sort(key(partial)$game_index), c(5L, 8L))
    full <- merge_current_year_tournament_results(partial, team_data, 2024, fallback_results = feed)
    expect_equal(key(full), expected)
})


test_that("refresh preserves saved slots on partial, repeated and empty responses", {
    teams <- make_fixture_team_features(current_year = 2025L, history_years = 2024L)
    ratings <- make_fixture_bart_ratings(teams)
    rosters <- make_fixture_conf_assignments(teams)
    results <- make_fixture_game_results(teams, history_years = 2024:2025)
    previous <- dplyr::filter(results, Year == "2024" | (region == "East" & round == "Round of 64" & game_index == 8L))
    feed <- dplyr::filter(results, Year == "2025", region == "East", round == "Round of 64", game_index %in% c(2L, 8L))
    feed <- dplyr::mutate(feed[nrow(feed):1, ], source = "espn_scoreboard")
    config <- default_project_config()
    config$data$team_features_path <- tempfile(fileext = ".xlsx")
    config$data$game_results_path <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(teams, config$data$team_features_path)
    writexl::write_xlsx(previous, config$data$game_results_path)

    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) dplyr::filter(ratings, Year == as.character(year)),
        scrape_tournament_roster = function(year) dplyr::filter(rosters, Year == as.character(year)),
        scrape_espn_tournament_results = function(...) feed
    )

    for (batch in list(feed, feed, feed[FALSE, ])) {
        feed <- batch
        result <- update_tournament_data(config = config, bracket_year = 2025L, history_window = 1L)
        saved <- read_table_file(result$game_results)
        active <- dplyr::filter(saved, Year == "2025")
        expect_identical(sort(as.integer(active$game_index)), c(2L, 8L))
        expect_equal(nrow(saved), nrow(previous) + 1L)
    }
    expect_identical(result$status, "degraded_success")
})

test_that("live validation rejects swapped indices and teams from incompatible slots", {
    teams <- make_fixture_team_features(current_year = 2025L, history_years = 2024L)
    historical <- make_fixture_game_results(teams, history_years = 2024L)
    results <- make_fixture_game_results(teams, history_years = 2025L)
    east <- dplyr::filter(results, region == "East", round == "Round of 64", game_index %in% 1:2)
    expect_no_error(assert_canonical_data_quality(teams, dplyr::bind_rows(historical, east)))

    swapped <- dplyr::mutate(east, game_index = rev(game_index))
    expect_error(assert_canonical_data_quality(teams, dplyr::bind_rows(historical, swapped)), "impossible game-index")
    invalid <- dplyr::mutate(east, teamB = rev(teamB), teamB_seed = rev(teamB_seed))
    expect_error(assign_bracket_game_index(invalid, dplyr::filter(teams, Year == "2025"), 2025L), "Could not place")
})

test_that("a conflicting scoreboard result cannot replace a completed game", {
    teams <- make_fixture_team_features(current_year = 2025L, history_years = 2024L)
    saved <- make_fixture_game_results(teams, history_years = 2025L) %>%
        dplyr::filter(region == "East", round == "Round of 64", game_index == 1L)
    conflicting <- saved %>% dplyr::mutate(teamA_score = teamA_score + 1L, total_points = total_points + 1L)
    expect_error(merge_current_year_tournament_results(saved, teams, 2025L, conflicting), "Conflicting completed results")
})

test_that("Excel import retains scoreboard metadata after historical rows", {
    path <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(tibble::tibble(source = c(rep(NA_character_, 1200L), "espn_scoreboard"), score = 1:1201), path)
    expect_identical(tail(read_table_file(path)$source, 1L), "espn_scoreboard")
})


test_that("live validation detects a previously eliminated team in a later game", {
    teams <- make_fixture_team_features(current_year = 2025L, history_years = 2024L)
    historical <- make_fixture_game_results(teams, history_years = 2024L)
    latest <- make_fixture_game_results(teams, history_years = 2025L) %>%
        dplyr::filter(region == "East", round %in% c("Round of 64", "Round of 32"))
    previous <- which(latest$round == "Round of 64" & latest$game_index == 1L)
    expect_no_error(assert_canonical_data_quality(teams, dplyr::bind_rows(historical, latest)))
    latest$winner[previous] <- if (latest$winner[previous] == latest$teamA[previous]) latest$teamB[previous] else latest$teamA[previous]
    scores <- c(latest$teamB_score[previous], latest$teamA_score[previous])
    latest$teamA_score[previous] <- scores[[1]]
    latest$teamB_score[previous] <- scores[[2]]
    expect_error(assert_canonical_data_quality(teams, dplyr::bind_rows(historical, latest)), "impossible game-index assignments or participants")
})
