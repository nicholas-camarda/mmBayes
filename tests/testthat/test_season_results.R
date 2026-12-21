test_that("a 76-team season scores frozen picks and preserves partial results and release files", {
    year <- 2027L
    root <- withr::local_tempdir()
    config <- normalize_project_paths(list(
        runtime = list(root = root), output = list(path = file.path(root, "forecast")),
        data = list(team_features_path = file.path(root, "teams.xlsx"), game_results_path = file.path(root, "scores.xlsx"))
    ))
    vault <- file.path(root, "vault")
    history_teams <- make_fixture_team_features(2026L, 2025L)
    history_games <- make_fixture_game_results(history_teams, history_years = 2025:2026)
    entries <- c(East = "1-top", West = "1-bottom", South = "2-top", Midwest = "2-bottom")
    teams <- make_fixture_team_features(year, integer()) %>%
        dplyr::mutate(semifinal_entry = unname(entries[Region]))
    expect_equal(nrow(teams), 76L)
    opening <- teams %>% dplyr::add_count(Region, Seed) %>% dplyr::filter(n == 2L) %>%
        dplyr::summarise(teamA = dplyr::first(Team), teamB = dplyr::last(Team), .by = c(Region, Seed)) %>%
        dplyr::transmute(Year = as.character(year), region = "First Four", round = "First Four",
            teamA, teamB, teamA_seed = Seed, teamB_seed = Seed, teamA_score = 74L, teamB_score = 68L,
            total_points = 142L, winner = teamA)
    opening <- assign_bracket_game_index(opening, teams, year)
    expect_equal(nrow(opening), 12L)
    finalists <- dplyr::filter(teams, !Team %in% opening$teamB)
    pairings <- dplyr::bind_rows(final_four_pairings(), tibble::tibble(
        Year = "2027", game1_a = "East", game1_b = "West", game2_a = "South", game2_b = "Midwest"
    ))
    games <- testthat::with_mocked_bindings(make_fixture_game_results(finalists, history_years = year),
        final_four_pairings = function() pairings, .package = "mmBayes")
    picks <- dplyr::rename(games, matchup_number = game_index)
    alternate <- ifelse(picks$winner == picks$teamA, picks$teamB, picks$teamA)
    first_round_miss <- which(picks$round == "Round of 64" &
        !picks$winner %in% picks$winner[picks$round == "Round of 32"])[1]
    first <- picks
    first$winner[picks$round == "Championship"] <- alternate[picks$round == "Championship"]
    second <- picks
    second$winner[first_round_miss] <- alternate[first_round_miss]
    testthat::local_mocked_bindings(flatten_matchup_results = function(...) picks)
    frozen <- freeze_entry_picks(list(candidates = list(
        list(candidate_id = 1L, matchups = first), list(candidate_id = 2L, matchups = second)
    ), total_points_predictions = list(candidate_summaries = tibble::tibble(
        candidate_id = c(2L, 1L), recommended_tiebreaker_points = c(154L, 148L),
        winner_score = c(82L, 79L), runner_up_score = c(72L, 69L)
    ))), as.POSIXct("2027-03-18 12:15:00", tz = "America/New_York"))
    expect_equal(frozen$entries[[1]]$tiebreaker, 148L)
    expect_equal(frozen$entries[[2]]$tiebreaker, 154L)
    expect_equal(frozen$entries[[1]]$winner_score, 79L)
    expect_equal(frozen$entries[[2]]$runner_up_score, 72L)
    builder <- list(year = year, round_points = as.list(default_round_weights()), frozen_entries = frozen)

    writexl::write_xlsx(dplyr::bind_rows(history_teams, teams), config$data$team_features_path)
    writexl::write_xlsx(dplyr::bind_rows(history_games, opening), config$data$game_results_path)
    paths <- release_deliverable_manifest(entries = 2L)
    for (path in file.path(config$output$path, paths)) {
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        writeLines("test release", path)
    }
    writeLines(sprintf("window.__MMBAYES_PAYLOADS__ = %s;", dashboard_payload_json(list(
        bracket = list(bracket_year = year, builder = builder), technical = list(dashboard = "technical")
    ))), file.path(config$output$path, "app", "dashboard_payloads.js"))
    record_completed_release(config$output$path, "tournament_sim", 2L, "frozen_fixture", strrep("1", 40), TRUE)
    clock <- function() as.POSIXct("2027-04-06 14:00:00", tz = "America/New_York")
    tick <- function() run_season_results(year, config, vault, clock)
    expect_identical(tick()$phase, "waiting_for_release")

    release <- publish_release_bundle(config, "2027-03-18", vault)
    hashes <- release_checksums(release$deliverables_dir, paths)
    run_root <- file.path(root, "selection-week", year)
    write_selection_checkpoint(list(phase = "ready", source_commit = strrep("1", 40), release = list(
        run_id = "frozen_fixture", date = "2027-03-18", paths = as.list(paths), hashes = as.list(hashes)
    )), file.path(run_root, "status.json"))
    incoming <- games[rev(which(games$round == "Round of 64")), ]
    count <- 0L
    testthat::local_mocked_bindings(scrape_espn_tournament_results = function(...) {
        count <<- count + 1L
        incoming
    })
    partial <- tick()
    expect_identical(partial$phase, "scoring")
    expect_equal(partial$games_scored, 32L)
    expect_false(file.exists(file.path(release$release_root, "results", "season_results.md")))
    incoming <- games[0, ]
    expect_identical(tick(), partial)
    incoming <- games[rev(seq_len(nrow(games))), ]
    final <- tick()
    expect_identical(final$phase, "complete")
    expect_equal(final$games_scored, 63L)
    scores <- read_archived_dashboard(dirname(final$bracket))$bracket$builder$season_scores
    expect_equal(scores$favorites$points, 192L)
    expect_equal(vapply(scores$entries, `[[`, numeric(1), "points"), c(160, 191))
    expect_equal(vapply(scores$entries, `[[`, numeric(1), "correct"), c(62, 62))
    expect_match(paste(readLines(final$report), collapse = "\n"), "160 points and 62 correct picks", fixed = TRUE)
    expect_identical(release_checksums(release$deliverables_dir, paths), hashes)
    expect_identical(tick(), final)
    expect_equal(count, 3L)
})
