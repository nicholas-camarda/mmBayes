test_that("field size and play-in counts follow the year's format", {
    expect_identical(tournament_field_size(c(2010, 2011, 2026, 2027, 2030)), c(65L, 68L, 68L, 76L, 76L))
    expect_identical(expected_play_in_games(c(2010, 2026, 2027)), c(1L, 4L, 12L))
    expect_identical(unname(expected_completed_round_counts(2027)[["First Four"]]), 12L)
    expect_identical(ratings_cutoff_date(2027), as.Date("2027-03-14"))
})

test_that("ESPN Opening Round games map to the play-in round", {
    expect_identical(extract_espn_tournament_round("Men's Basketball Championship - Opening Round"), "First Four")
})

test_that("a 76-team field resolves twelve play-in games into a 64-team bracket", {
    team_data <- make_fixture_team_features(current_year = 2027, history_years = 2026)
    current <- team_data %>% dplyr::filter(Year == "2027")
    expect_equal(nrow(current), 76L)
    expect_equal(nrow(current %>% dplyr::count(Region, Seed) %>% dplyr::filter(n == 2L)), 12L)

    testthat::local_mocked_bindings(
        final_four_pairings = function() {
            tibble::tibble(Year = "2027", game1_a = "East", game1_b = "West", game2_a = "South", game2_b = "Midwest")
        },
        simulate_matchup = function(teamA, teamB, round_name, matchup_number, model_results, draws = 1000, deterministic = TRUE, log_matchup = TRUE, posterior_draw_index = NULL, picks = NULL) {
            winner <- if (teamA$Seed[1] <= teamB$Seed[1]) teamA else teamB
            tibble::tibble(teamA = teamA$Team[1], teamB = teamB$Team[1], round = round_name, matchup_number = matchup_number, winner = winner$Team[1])
        }
    )
    bracket <- simulate_full_bracket(normalize_team_features(current), list(engine = "fixed"), draws = 10, log_matchups = FALSE)
    rounds <- dplyr::bind_rows(lapply(bracket$region_results, function(region) dplyr::bind_rows(region$results)))
    play_in <- rounds %>% dplyr::filter(round == "First Four")
    expect_equal(nrow(play_in), 12L)
    expect_equal(nrow(rounds %>% dplyr::filter(round == "Round of 64")), 32L)
})

test_that("2027 refresh persists all twelve Opening Round slots across partial feeds", {
    team_data <- make_fixture_team_features(current_year = 2027, history_years = 2025:2026)
    results <- make_fixture_game_results(team_data, history_years = 2025:2026)
    play_in_teams <- team_data %>%
        dplyr::filter(Year == "2027") %>%
        dplyr::group_by(Region, Seed) %>%
        dplyr::filter(dplyr::n() == 2L) %>%
        dplyr::arrange(Team, .by_group = TRUE) %>%
        dplyr::summarise(teamA = dplyr::first(Team), teamB = dplyr::last(Team), .groups = "drop") %>%
        dplyr::arrange(match(Region, bracket_region_levels()), Seed)
    current_play_in <- play_in_teams %>%
        dplyr::transmute(
            Year = "2027", region = "First Four", round = "First Four", game_index = dplyr::row_number(),
            teamA, teamB, teamA_seed = Seed, teamB_seed = Seed, teamA_score = 70L, teamB_score = 60L,
            total_points = 130L, winner = teamA
        )
    config <- default_project_config()
    config$data$team_features_path <- tempfile(fileext = ".xlsx")
    config$data$game_results_path <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(dplyr::filter(team_data, Year != "2027"), config$data$team_features_path)
    writexl::write_xlsx(results, config$data$game_results_path)
    ratings <- make_fixture_bart_ratings(team_data)
    rosters <- make_fixture_conf_assignments(team_data)
    testthat::local_mocked_bindings(
        compute_season_team_ratings = function(year, ...) dplyr::filter(ratings, Year == as.character(year)),
        scrape_tournament_roster = function(year) dplyr::filter(rosters, Year == as.character(year)),
        scrape_espn_tournament_results = function(...) batch
    )

    for (slots in list(c(12L, 7L, 2L, 9L), c(11L, 1L, 4L, 3L, 8L, 6L, 5L, 10L), integer())) {
        batch <- current_play_in[slots, ] %>% dplyr::mutate(game_index = NA_integer_)
        refresh <- update_tournament_data(config, bracket_year = 2027L, history_window = 2L)
        saved <- read_table_file(refresh$game_results)
        active <- dplyr::filter(saved, Year == "2027") %>% dplyr::arrange(game_index)
        expected <- if (length(slots) == 4L) sort(slots) else seq_len(12L)
        expect_identical(as.integer(active$game_index), expected)
        expect_identical(active$winner, current_play_in$winner[expected])
    }
    expect_identical(refresh$status, "degraded_success")
    expect_identical(get_bracket_year(read_table_file(refresh$team_features)), "2027")
})


test_that("ESPN Opening Round JSON can use homeAway without a competitor order", {
    teams <- make_fixture_team_features(current_year = 2027L, history_years = integer())
    pair <- dplyr::filter(teams, Region == "East", Seed == 16L)
    event <- list(
        events = list(list(
            name = "NCAA Men's Basketball Championship - Opening Round",
            competitions = list(list(
                status = list(type = list(completed = TRUE)),
                notes = list(list(headline = "NCAA Men's Basketball Championship - Opening Round")),
                competitors = list(
                    list(homeAway = "home", score = "67", team = list(shortDisplayName = pair$Team[[1]])),
                    list(homeAway = "away", score = "71", team = list(shortDisplayName = pair$Team[[2]]))
                )
            ))
        ))
    )
    parsed_json <- jsonlite::fromJSON(jsonlite::toJSON(event, auto_unbox = TRUE))
    testthat::local_mocked_bindings(fromJSON = function(...) parsed_json, .package = "jsonlite")
    result <- scrape_espn_tournament_results(2027L, teams, date_values = "20270316")
    expect_equal(nrow(result), 1L)
    expect_identical(result$teamA, pair$Team[[2]])
    expect_identical(result$winner, pair$Team[[2]])
    expect_identical(as.character(result$round), "First Four")
})
