tiny_slots <- as.list(paste0("T", 1:4))
tiny_weights <- c("First Four" = 0, R1 = 1, R2 = 3)

# Mocks the game model for the calling test and returns a tree and strengths.
tiny_setup <- function(seed, slots = tiny_slots, weights = tiny_weights, strength = NULL, env = parent.frame()) {
    teams <- unlist(slots)
    strength <- strength %||% withr::with_seed(seed, stats::setNames(stats::rnorm(length(teams), sd = 1.3), teams))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength), .env = env)
    list(strength = strength, tree = annotated_tiny_tree(slots, weights))
}

seed_table <- function(games) tibble::tibble(Team = games$teams, Seed = seq_along(games$teams))

baseline_vectors <- function(tree, games, n) {
    picks <- choose_pool_entries(tree, seed_table(games), n_entries = n, champion_margin = 0)$picks
    lapply(picks, function(p) picks_to_vector(games, p))
}

test_that("every count up to and beyond the number of champions matches the exhaustive optimum", {
    for (seed in 1:3) {
        setup <- tiny_setup(seed)
        games <- flatten_bracket_games(setup$tree, tiny_weights)
        enumerated <- enumerate_outcomes(games, setup$strength)
        expect_equal(count_distinct_brackets(games), 8)
        baseline <- baseline_vectors(setup$tree, games, 4L)
        for (k in 2:8) {
            starts <- entry_set_starts(setup$tree, games, baseline, k)
            found <- search_entry_set(games, enumerated$outcomes, starts, weights = enumerated$prob)
            expect_equal(found$value, brute_force_best_set(games, enumerated, k), tolerance = 1e-10, info = paste("seed", seed, "k", k))
            keys <- vapply(found$set, function(pick) entry_key(games, pick), character(1))
            expect_length(unique(keys), k)
            expect_true(all(vapply(found$set, function(pick) bracket_is_legal(games, pick), logical(1))))
        }
    }
})

test_that("more entries than champions repeat champions but never picks", {
    setup <- tiny_setup(4)
    games <- flatten_bracket_games(setup$tree, tiny_weights)
    baseline <- baseline_vectors(setup$tree, games, 4L)
    expect_equal(nrow(choose_pool_entries(setup$tree, seed_table(games), n_entries = 10L, champion_margin = 0)), 4L)
    set <- extend_entry_set(games, baseline, 7L)
    champions <- vapply(set, function(pick) pick[[length(pick)]], integer(1))
    expect_lt(length(unique(champions)), 7L)
    expect_length(unique(vapply(set, function(pick) entry_key(games, pick), character(1))), 7L)
    expect_identical(set[1:4], baseline)
    expect_error(extend_entry_set(games, baseline, 9L), "Only 8 distinct brackets")
})

test_that("any requested count returns exactly that many distinct legal entries, repeatably", {
    strength <- withr::with_seed(11, stats::setNames(stats::rnorm(8, sd = 1.2), paste0("T", 1:8)))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    tree <- annotated_small_tree(as.list(names(strength)), strength)
    games <- flatten_bracket_games(tree, small_weights)
    by_name <- stats::setNames(vector("list", 8), names(strength))
    run <- function(k) {
        baseline <- choose_pool_entries(tree, seed_table(games), n_entries = k, champion_margin = 0)$picks
        choose_entry_set(tree, baseline, by_name, list(engine = "fake"), draws = 20L, round_weights = small_weights,
            count = k, selection_sims = 3000L, evaluation_sims = 3000L)
    }
    for (k in c(1L, 2L, 3L, 5L, 8L, 9L, 12L)) {
        first <- run(k)
        expect_identical(first$vectors, run(k)$vectors)
        expect_equal(nrow(first$entries), k)
        expect_length(unique(vapply(first$vectors, function(pick) entry_key(first$games, pick), character(1))), k)
        expect_true(all(vapply(first$vectors, function(pick) bracket_is_legal(first$games, pick), logical(1))))
        for (i in seq_len(k)) {
            expect_equal(first$entries$expected_score[[i]], expected_points_of_picks(first$games, first$vectors[[i]]))
            expect_identical(first$entries$picks[[i]]$winner[[1]], first$entries$champion[[i]])
        }
        if (k > 8L) expect_lt(length(unique(first$entries$champion)), k)
    }
})

test_that("invalid and infeasible counts are refused", {
    setup <- tiny_setup(5)
    games <- flatten_bracket_games(setup$tree, tiny_weights)
    baseline <- choose_pool_entries(setup$tree, seed_table(games), n_entries = 1L, champion_margin = 0)$picks
    ask <- function(n) choose_entry_set(setup$tree, baseline, list(), list(engine = "fake"), draws = 1L,
        round_weights = tiny_weights, count = n, selection_sims = 200L, evaluation_sims = 200L)
    for (bad in list(0, -1, 1.5, NA_real_, c(1, 2))) {
        expect_error(ask(bad), "positive whole number")
    }
    expect_error(ask(9L), "only 8 distinct brackets exist")
    expect_equal(nrow(ask(8L)$entries), 8L)
})

test_that("one entry maximizes expected points even when the champion margin would give some up", {
    # T1 and T2 are nearly tied; the v1.0 margin rule prefers the less popular T2.
    strength <- c(T1 = 1.00, T2 = 0.97, T3 = -1, T4 = -1.2)
    setup <- tiny_setup(0, strength = strength)
    games <- flatten_bracket_games(setup$tree, tiny_weights)
    v1 <- choose_pool_entries(setup$tree, seed_table(games), n_entries = 1L, champion_margin = 1)
    expect_identical(v1$champion, "T2")
    expect_gt(v1$cost_vs_best, 0)
    expect_lt(v1$cost_vs_best, 1)
    chosen <- choose_entry_set(setup$tree, v1$picks, list(), list(engine = "fake"), draws = 1L,
        round_weights = tiny_weights, count = 1L, selection_sims = 200L, evaluation_sims = 200L)
    expect_identical(chosen$entries$champion, "T1")
    expect_equal(chosen$entries$expected_score, max(setup$tree$best_value))
    expect_equal(chosen$entries$cost_vs_best, 0)
    enumerated <- enumerate_outcomes(games, strength)
    exact <- apply(unique(enumerated$outcomes), 1, function(pick) expected_points_of_picks(games, pick))
    expect_equal(chosen$entries$expected_score, max(exact), tolerance = 1e-12)
})

test_that("two entries are compared with the pair that needs different champions", {
    local_fake_model()
    teams <- current_fixture_teams()
    prepared <- prepare_pool_tree(teams, list(engine = "fake"), 20L, NULL, default_round_weights())
    baseline <- choose_pool_entries(prepared$tree, teams, n_entries = 2L, champion_margin = 1)
    args <- list(tree = prepared$tree, teams_by_name = prepared$teams_by_name, model_results = list(engine = "fake"), draws = prepared$draws)
    legacy <- do.call(choose_joint_pool_entries, c(args, list(baseline_picks = baseline$picks, selection_sims = 3000L, evaluation_sims = 3000L)))
    current <- do.call(choose_entry_set, c(args, list(baseline_picks = baseline$picks, count = 2L, selection_sims = 3000L, evaluation_sims = 3000L)))
    # Both searches use selection seed 9101 and 3000 tournaments, so their values are comparable. The
    # last check below shows the legacy value on these tournaments is the one it reported.
    expect_gte(current$selection_value, legacy$selection_value - 1e-9)
    legacy_value <- expected_set_best(lapply(legacy$pair, function(p) score_picks_on_outcomes(current$games, current$selection, p)))
    expect_equal(legacy_value, legacy$selection_value, tolerance = 1e-12)
})

test_that("the dashboard payload reproduces the tournaments the entries were chosen on", {
    local_fake_model()
    teams <- current_fixture_teams()
    settings <- resolve_pool_settings(list(pool = list(entries = 3L, selection = "best_of_set", simulations = 200L)))
    candidates <- generate_configured_entries(teams, list(engine = "fake"), draws = 20L, pool_settings = settings, evaluation_sims = 200L)
    payload <- attr(candidates, "entry_sets")
    expect_length(candidates, 3L)
    expect_equal(payload$default_count, 3L)
    expect_length(payload$games, 63L)
    expect_identical(payload$simulations$n, 200L)
    raw <- jsonlite::base64_dec(payload$simulations$winners)
    expect_length(raw, 200L * 63L)
    expect_true(all(as.integer(raw) >= 1L & as.integer(raw) <= length(payload$teams)))
    # A pick that matches the simulated winner of its game scores that game.
    expect_true(all(vapply(payload$entries, function(entry) length(entry$picks) == 63L, logical(1))))
    expect_length(unique(vapply(payload$entries, function(entry) paste(entry$picks, collapse = "|"), character(1))), 3L)
    legacy <- generate_configured_entries(teams, list(engine = "fake"), draws = 20L,
        pool_settings = resolve_pool_settings(list(pool = list(selection = "expected_score"))))
    expect_null(attr(legacy, "entry_sets"))
    expect_false(any(vapply(legacy, function(candidate) identical(candidate$type, "best_of_set"), logical(1))))
})

test_that("pool settings validate the selection rule and simulation count", {
    expect_identical(resolve_pool_settings(list())$selection, "best_of_set")
    expect_identical(resolve_pool_settings(list(pool = list(selection = "best_of_set", simulations = 500)))$simulations, 500L)
    expect_error(resolve_pool_settings(list(pool = list(selection = "other"))), "expected_score or best_of_set")
    expect_error(resolve_pool_settings(list(pool = list(simulations = 5))), "at least 100")
})

test_that("a known Opening Round winner never reappears and picks stay distinct", {
    slots <- c(as.list(paste0("T", 1:3)), list(c("T4", "T5")))
    strength <- withr::with_seed(2, stats::setNames(stats::rnorm(5, sd = 1.2), paste0("T", 1:5)))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    tree <- tiny_tree(slots) %>%
        annotate_win_probabilities(list(), list(engine = "fake"), draws = 1L, play_in_winners = c(T4 = "T5", T5 = "T5")) %>%
        annotate_best_values(tiny_weights)
    games <- flatten_bracket_games(tree, tiny_weights)
    set <- extend_entry_set(games, list(picks_to_vector(games, collect_best_picks(tree, "T1"))), 4L)
    expect_length(unique(vapply(set, function(pick) entry_key(games, pick), character(1))), 4L)
    expect_false(any(games$teams[unlist(set)] == "T4"))
})

test_that("the entry_sets payload is documented in the schema and keeps older payloads valid", {
    schema <- jsonlite::fromJSON(dashboard_schema_path("bracket"), simplifyVector = FALSE)
    documented <- schema$properties$builder$properties$entry_sets
    expect_setequal(unlist(documented$required), c("default_count", "games", "teams", "simulations", "expected_best", "v1_expected_best", "entries"))
    fixture <- jsonlite::fromJSON(testthat::test_path("..", "fixtures", "dashboard_payload_bracket.json"), simplifyVector = FALSE)
    sets <- jsonlite::fromJSON(testthat::test_path("..", "fixtures", "entry_sets.json"), simplifyVector = FALSE)$entry_sets
    expect_setequal(names(sets), unlist(documented$required))
    expect_length(sets$games, 63L)
    expect_equal(sets$default_count, length(sets$entries))
    expect_length(jsonlite::base64_dec(sets$simulations$winners), sets$simulations$n * 63L)
    expect_invisible(validate_dashboard_payload(fixture, "bracket"))
    fixture$builder$entry_sets <- sets
    expect_invisible(validate_dashboard_payload(fixture, "bracket"))
})

test_that("two entries with one champion and different picks flow through the decision sheet and exports", {
    local_fake_model()
    teams <- current_fixture_teams()
    prepared <- prepare_pool_tree(teams, list(engine = "fake"), 20L, NULL, default_round_weights())
    games <- flatten_bracket_games(prepared$tree, default_round_weights())
    best <- picks_to_vector(games, collect_best_picks(prepared$tree, names(which.max(prepared$tree$best_value))))
    root <- length(best)
    # Flip the first game whose loser is not the champion.
    g <- which(games$round == "Round of 64" & best != best[[root]])[[1]]
    other <- setdiff(games$eligible[[g]], best[[g]])[[1]]
    changed <- advance_pick(games, best, g, other)
    expect_identical(changed[[root]], best[[root]])
    entries <- tibble::tibble(
        entry = 1:2, champion = games$teams[best[[root]]][c(1, 1)],
        expected_score = vapply(list(best, changed), function(p) expected_points_of_picks(games, p), numeric(1)),
        cost_vs_best = c(0, 1), picks = list(vector_to_picks(games, best), vector_to_picks(games, changed))
    )
    candidates <- build_pool_candidate_brackets(entries, teams, list(engine = "fake"), 20L, NULL)
    expect_identical(candidates[[1]]$champion, candidates[[2]]$champion)
    expect_false(identical(candidates[[1]]$bracket_key, candidates[[2]]$bracket_key))
    sheet <- build_decision_sheet(candidates)
    expect_equal(sum(sheet$candidate_1_pick != sheet$candidate_2_pick, na.rm = TRUE), sum(best != changed & games$round != "First Four"))
    won <- function(candidate) candidate$matchups$winner[candidate$matchups$round != "First Four"]
    expect_equal(sum(won(candidates[[1]]) != won(candidates[[2]])), sum(best != changed & games$round != "First Four"))
})

test_that("every entry point chooses entries through the configured selection rule", {
    root <- testthat::test_path("..", "..")
    for (file in c("R/main.R", "scripts/run_bracket_candidates.R")) {
        source <- paste(readLines(file.path(root, file), warn = FALSE), collapse = "\n")
        expect_match(source, "generate_configured_entries(", fixed = TRUE, info = file)
        expect_no_match(source, "generate_pool_entries(", fixed = TRUE, info = file)
    }
})

test_that("the shipped configuration generates a joint official pair", {
    local_fake_model()
    settings <- resolve_pool_settings(load_project_config(test_path("..", "..", "config.yml")))
    settings$simulations <- 200L
    pair <- generate_configured_entries(current_fixture_teams(), list(engine = "fake"),
        draws = 20L, pool_settings = settings, evaluation_sims = 200L)
    expect_identical(vapply(pair, function(x) x$type, character(1)), rep("best_of_set", 2))
    expect_length(attr(pair, "entry_sets")$entries, 2L)
})

test_that("joint delivery rejects stale bundles before starting the forecast", {
    root <- withr::local_tempdir()
    dist <- file.path(root, "frontend", "dist")
    dir.create(file.path(dist, "assets"), recursive = TRUE)
    bundle <- file.path(dist, "assets", "index.js")
    writeLines("old dashboard", bundle)
    local_mocked_bindings(
        release_source_is_clean = function(...) TRUE,
        build_dashboard_build_metadata = function(...) list(),
        run_tournament_simulation = function(...) stop("forecast started")
    )
    release <- function(rule) build_tournament_release(list(pool = list(selection = rule)), root)
    expect_error(release("best_of_set"), "npm run build")
    expect_error(release("expected_score"), "forecast started")
    writeLines("current dashboard", bundle)
    writeLines(digest::digest(file = bundle, algo = "sha256"), file.path(dist, ".entry-sets.sha256"))
    expect_error(release("best_of_set"), "forecast started")
    writeLines("old dashboard", bundle)
    expect_error(release("best_of_set"), "npm run build")
})
