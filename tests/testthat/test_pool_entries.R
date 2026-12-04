fake_win_draws <- function(matchup_rows, model_results, draws = 1000) {
    # Deterministic stand-in for posterior draws: probability from the Barthag
    # gap, with a small draw-to-draw spread so draws are not identical.
    base <- stats::plogis(2 * matchup_rows$barthag_logit_diff)
    spread <- seq(-0.02, 0.02, length.out = draws)
    pmin(pmax(outer(spread, rep(1, length(base))) + matrix(base, nrow = draws, ncol = length(base), byrow = TRUE), 0.001), 0.999)
}

local_fake_model <- function(env = parent.frame()) {
    testthat::local_mocked_bindings(predict_matchup_rows = fake_win_draws, .env = env)
}

current_fixture_teams <- function(year = 2025) {
    normalize_team_features(make_fixture_team_features(current_year = year, history_years = year - 1L)) %>%
        dplyr::filter(Year == as.character(year))
}

test_that("advancement probabilities sum to the number of games in each round", {
    local_fake_model()
    teams <- current_fixture_teams()
    by_name <- lapply(split(teams, teams$Team), function(team) team[1, , drop = FALSE])
    tree <- annotate_win_probabilities(build_bracket_tree(teams, 2025), by_name, list(engine = "fake"), draws = 20)
    totals <- collect_advancement_probabilities(tree) %>%
        dplyr::group_by(round) %>%
        dplyr::summarise(total = sum(win_prob), .groups = "drop")
    expected <- c("First Four" = 4, "Round of 64" = 32, "Round of 32" = 16, "Sweet 16" = 8, "Elite 8" = 4, "Final Four" = 2, "Championship" = 1)
    expect_equal(stats::setNames(totals$total, totals$round)[names(expected)], expected, tolerance = 1e-8)
})

test_that("the dynamic program finds the best bracket that brute force finds", {
    slot <- function(team) list(type = "slot", teams = team, win_draws = matrix(1, 1, 1, dimnames = list(NULL, team)))
    game <- function(round, left, right, win_prob) list(type = "game", round = round, left = left, right = right, win_prob = win_prob)
    semi1 <- game("Final Four", slot("A"), slot("B"), c(A = 0.55, B = 0.45))
    semi2 <- game("Final Four", slot("C"), slot("D"), c(C = 0.7, D = 0.3))
    final <- game("Championship", semi1, semi2, c(A = 0.2, B = 0.3, C = 0.35, D = 0.15))
    weights <- c("First Four" = 0, "Final Four" = 16, "Championship" = 32)
    annotated <- annotate_best_values(final, weights)

    brackets <- expand.grid(s1 = c("A", "B"), s2 = c("C", "D"), stringsAsFactors = FALSE)
    brute <- do.call(rbind, lapply(seq_len(nrow(brackets)), function(i) {
        s1 <- brackets$s1[[i]]
        s2 <- brackets$s2[[i]]
        do.call(rbind, lapply(c(s1, s2), function(champion) {
            data.frame(champion = champion, value = 16 * semi1$win_prob[[s1]] + 16 * semi2$win_prob[[s2]] + 32 * final$win_prob[[champion]])
        }))
    }))
    best_by_champion <- tapply(brute$value, brute$champion, max)
    expect_equal(annotated$best_value[names(best_by_champion)], c(best_by_champion), tolerance = 1e-12)
    picks <- collect_best_picks(annotated, "C")
    expect_setequal(picks$winner[picks$round == "Final Four"], c("A", "C"))
})

test_that("entries carry consistent expected scores and distinct champions", {
    local_fake_model()
    teams <- current_fixture_teams()
    entries <- generate_pool_entries(teams, list(engine = "fake"), draws = 20, n_entries = 3L)
    expect_length(entries, 3L)
    champions <- vapply(entries, function(entry) entry$champion, character(1))
    expect_equal(length(unique(champions)), 3L)
    costs <- vapply(entries, function(entry) entry$cost_vs_best, numeric(1))
    expect_true(all(costs >= -1e-9))
    expect_lte(costs[[1]], 1)

    advancement <- collect_advancement_probabilities(attr(entries, "tree"))
    weights <- default_round_weights()
    for (entry in entries) {
        picks <- entry$matchups %>% dplyr::filter(round != "First Four")
        recomputed <- sum(vapply(seq_len(nrow(picks)), function(i) {
            weights[[as.character(picks$round[[i]])]] * advancement$win_prob[advancement$Team == picks$winner[[i]] & advancement$round == as.character(picks$round[[i]])]
        }, numeric(1)))
        expect_equal(recomputed, entry$expected_score, tolerance = 1e-8)
        expect_identical(entry$matchups$winner[entry$matchups$round == "Championship"], entry$champion)
    }
})

test_that("a close champion contender with a higher seed number wins the tiebreak", {
    tree <- list(best_value = c(Top = 80, Close = 79.5, Far = 70))
    teams <- tibble::tibble(Team = c("Top", "Close", "Far"), Seed = c(1L, 3L, 2L))
    testthat::local_mocked_bindings(collect_best_picks = function(node, winner) tibble::tibble())
    expect_identical(choose_pool_entries(tree, teams, n_entries = 1L, champion_margin = 1)$champion, "Close")
    expect_identical(choose_pool_entries(tree, teams, n_entries = 1L, champion_margin = 0.1)$champion, "Top")
    two <- choose_pool_entries(tree, teams, n_entries = 2L, champion_margin = 1)
    expect_identical(two$champion, c("Close", "Top"))
})

test_that("pairwise draws use the same posterior draws on every call", {
    calls <- 0
    testthat::local_mocked_bindings(predict_matchup_rows = function(rows, model_results, draws) {
        calls <<- calls + 1
        matrix(stats::runif(draws * nrow(rows)), nrow = draws)
    })
    teams <- current_fixture_teams()
    by_name <- lapply(split(teams, teams$Team), function(team) team[1, , drop = FALSE])
    first <- pairwise_win_draws(teams$Team[1], teams$Team[2], "Round of 64", by_name, list(engine = "fake"), draws = 10)
    second <- pairwise_win_draws(teams$Team[1], teams$Team[2], "Round of 64", by_name, list(engine = "fake"), draws = 10)
    expect_identical(first, second)
})

test_that("picks force each game's winner in the simulated bracket", {
    local_fake_model()
    teams <- current_fixture_teams()
    favorite <- simulate_full_bracket(teams, list(engine = "fake"), draws = 10, log_matchups = FALSE)
    flat <- flatten_matchup_results(favorite)
    underdog_title <- flat %>% dplyr::filter(round == "Championship")
    loser <- setdiff(c(underdog_title$teamA, underdog_title$teamB), underdog_title$winner)
    picks <- split(flat$winner, flat$round)
    picks[["Championship"]] <- loser
    forced <- flatten_matchup_results(simulate_full_bracket(teams, list(engine = "fake"), draws = 10, log_matchups = FALSE, picks = picks))
    expect_identical(forced$winner[forced$round == "Championship"], loser)
    expect_error(
        simulate_full_bracket(teams, list(engine = "fake"), draws = 10, log_matchups = FALSE, picks = list()),
        "Picks for"
    )
})

test_that("augmented brackets keep national games and score like the raw bracket", {
    local_fake_model()
    teams <- current_fixture_teams()
    raw <- flatten_matchup_results(simulate_full_bracket(teams, list(engine = "fake"), draws = 10, log_matchups = FALSE))
    augmented <- augment_matchup_decisions(raw)
    expect_false(anyNA(augmented$region))
    expect_identical(as.character(augmented$region[augmented$round %in% c("Final Four", "Championship")]), rep("National", 3))
    actual <- raw %>% dplyr::transmute(Year = "2025", region, round, game_index = matchup_number, winner)
    expect_equal(
        score_bracket_against_results(augmented, actual)$summary$bracket_score,
        score_bracket_against_results(raw, actual)$summary$bracket_score
    )
    expect_error(score_bracket_against_results(raw %>% dplyr::mutate(region = NA_character_), actual), "cannot be scored")
})

test_that("the builder carries completed games for the results view, and nothing before tip-off", {
    expect_null(builder_results_rows(NULL))
    expect_null(builder_results_rows(tibble::tibble(round = character(), teamA = character(), teamB = character(), winner = character())))
    completed <- tibble::tibble(
        Year = "2026",
        round = factor(c("First Four", "Round of 64"), levels = round_levels()),
        region = c("East", "East"),
        teamA = c("A", "C"),
        teamB = c("B", "A"),
        winner = c("A", "C"),
        teamA_score = c(70, 81),
        teamB_score = c(65, 77)
    )
    rows <- builder_results_rows(completed)
    expect_identical(names(rows), c("round", "teamA", "teamB", "winner"))
    expect_identical(rows$round, c("First Four", "Round of 64"))
    expect_true(is.character(rows$round))
    expect_identical(rows$winner, c("A", "C"))
})


test_that("only 64 champions remain eligible after the 2027 Opening Round", {
    local_fake_model()
    testthat::local_mocked_bindings(final_four_pairings = function() tibble::tibble(
        Year = "2027", game1_a = "East", game1_b = "West", game2_a = "South", game2_b = "Midwest"
    ))
    teams <- current_fixture_teams(2027L)
    pairs <- teams %>%
        dplyr::add_count(Region, Seed) %>%
        dplyr::filter(n == 2L) %>%
        dplyr::summarise(winner = dplyr::last(Team), loser = dplyr::first(Team), .by = c(Region, Seed))
    winners <- c(stats::setNames(pairs$winner, pairs$winner), stats::setNames(pairs$winner, pairs$loser))
    tree <- build_bracket_tree(teams, 2027L) %>%
        annotate_win_probabilities(split(teams, teams$Team), list(engine = "fake"), draws = 10L, play_in_winners = winners) %>%
        annotate_best_values(default_round_weights())

    expect_length(tree$win_prob, 76L)
    expect_identical(unname(tree$win_prob[pairs$loser]), rep(0, 12L))
    entries <- choose_pool_entries(tree, teams, n_entries = 76L)
    expect_length(entries$champion, 64L)
    expect_setequal(entries$champion, setdiff(teams$Team, pairs$loser))
    expect_false(any(vapply(entries$picks, function(picks) any(picks$winner %in% pairs$loser), logical(1))))
})

test_that("pool advancement uses the draws available in a small fitted posterior", {
    withr::local_options(list(mmBayes.stan_chains = 1L, mmBayes.stan_iter = 80L, mmBayes.stan_refresh = 0L))
    teams <- normalize_team_features(make_fixture_team_features(current_year = 2025L, history_years = 2024L))
    results <- make_fixture_game_results(teams, history_years = 2024L)
    model <- fit_tournament_model(
        build_explicit_matchup_history(teams, results),
        predictor_columns = "barthag_logit_diff",
        include_diagnostics = FALSE,
        use_cache = FALSE
    )
    active <- dplyr::filter(teams, Year == "2025")
    available <- nrow(as.matrix(model$model))
    capped <- generate_pool_entries(active, model, draws = available, n_entries = 1L)
    requested <- generate_pool_entries(active, model, draws = available + 1L, n_entries = 1L)
    expect_equal(nrow(attr(requested, "tree")$win_draws), available)
    expect_identical(attr(capped, "tree")$win_draws, attr(requested, "tree")$win_draws)
    expect_identical(capped[[1]]$matchups$winner, requested[[1]]$matchups$winner)
    expect_equal(capped[[1]]$expected_score, requested[[1]]$expected_score)
})
