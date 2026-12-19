small_weights <- c("First Four" = 0, R1 = 1, R2 = 2, R3 = 4)

# Pairwise probabilities from fixed strengths, identical in every draw.
strength_draws <- function(strength) {
    function(team_a, team_b, round_name, teams_by_name, model_results, draws, seed = NULL) {
        p <- stats::plogis(strength[team_a] - strength[team_b])
        matrix(p, nrow = draws, ncol = length(p), byrow = TRUE)
    }
}

# An 8-slot bracket; a slot given as two names is an Opening Round game.
small_tree <- function(slots) {
    nodes <- lapply(slots, function(teams) list(type = "slot", teams = teams))
    for (round in c("R1", "R2", "R3")) {
        nodes <- lapply(seq(1L, length(nodes), by = 2L), function(i) list(type = "game", round = round, left = nodes[[i]], right = nodes[[i + 1L]]))
    }
    nodes[[1]]
}

annotated_small_tree <- function(slots, strength, play_in_winners = character()) {
    small_tree(slots) %>%
        annotate_win_probabilities(list(), list(engine = "fake"), draws = 1L, play_in_winners = play_in_winners) %>%
        annotate_best_values(small_weights)
}

# Every tournament outcome with its exact probability; every outcome is also a
# legal bracket.
enumerate_outcomes <- function(games, strength) {
    rows <- matrix(0L, nrow = 1L, ncol = length(games$round))
    prob <- 1
    for (g in seq_along(games$round)) {
        a <- if (games$left[[g]] > 0L) rows[, games$left[[g]]] else rep(games$left_team[[g]], nrow(rows))
        b <- if (games$right[[g]] > 0L) rows[, games$right[[g]]] else rep(games$right_team[[g]], nrow(rows))
        if (games$resolved[[g]] > 0L) {
            rows[, g] <- games$resolved[[g]]
            next
        }
        p <- stats::plogis(strength[games$teams[a]] - strength[games$teams[b]])
        top <- rows
        top[, g] <- a
        bottom <- rows
        bottom[, g] <- b
        rows <- rbind(top, bottom)
        prob <- c(prob * p, prob * (1 - p))
    }
    list(outcomes = rows, prob = prob)
}

brute_force_best_pair <- function(games, enumerated) {
    brackets <- unique(enumerated$outcomes)
    scores <- apply(brackets, 1, function(pick) score_picks_on_outcomes(games, enumerated$outcomes, pick))
    root <- length(games$round)
    best <- -Inf
    for (i in seq_len(nrow(brackets) - 1L)) {
        for (j in (i + 1L):nrow(brackets)) {
            if (brackets[i, root] == brackets[j, root]) next
            best <- max(best, expected_best_score(scores[, i], scores[, j], enumerated$prob))
        }
    }
    best
}

baseline_pair <- function(tree, games) {
    seeds <- tibble::tibble(Team = games$teams, Seed = seq_along(games$teams))
    chosen <- choose_pool_entries(tree, seeds, n_entries = 2L, champion_margin = 0)
    chosen$picks
}

test_that("the search finds the exhaustive optimum on small brackets", {
    cases <- list(
        list(slots = as.list(paste0("T", 1:8)), seed = 1),
        list(slots = as.list(paste0("T", 1:8)), seed = 2),
        list(slots = as.list(paste0("T", 1:8)), seed = 3),
        list(slots = c(as.list(paste0("T", 1:7)), list(c("T8", "T9"))), seed = 4),
        list(slots = c(as.list(paste0("T", 1:7)), list(c("T8", "T9"))), seed = 5, winners = c(T8 = "T9", T9 = "T9"))
    )
    for (case in cases) {
        teams <- unlist(case$slots)
        strength <- withr::with_seed(case$seed, stats::setNames(stats::rnorm(length(teams), sd = 1.2), teams))
        testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
        tree <- annotated_small_tree(case$slots, strength, case$winners %||% character())
        games <- flatten_bracket_games(tree, small_weights)
        enumerated <- enumerate_outcomes(games, strength)
        expect_equal(sum(enumerated$prob), 1, tolerance = 1e-12)
        starts <- joint_entry_starts(tree, games, baseline_pair(tree, games), n_champions = 4L)
        found <- search_joint_entries(games, enumerated$outcomes, starts, weights = enumerated$prob)
        expect_equal(found$value, brute_force_best_pair(games, enumerated), tolerance = 1e-10, info = paste("case", case$seed))
        expect_true(all(found$starts$converged))
        expect_true(all(vapply(found$pair, function(pick) bracket_is_legal(games, pick), logical(1))))
        expect_false(found$pair[[1]][[length(games$round)]] == found$pair[[2]][[length(games$round)]])
        if (!is.null(case$winners)) {
            expect_false(any(games$teams[unlist(found$pair)] == "T8"))
        }
    }
})

test_that("a joint optimum can trade expected points for a better best score", {
    # Found by enumeration: the best pair has fewer total expected points.
    strength <- withr::with_seed(1, stats::setNames(stats::rnorm(8, sd = 1.2), paste0("T", 1:8)))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    slots <- as.list(names(strength))
    tree <- annotated_small_tree(slots, strength)
    games <- flatten_bracket_games(tree, small_weights)
    enumerated <- enumerate_outcomes(games, strength)
    baseline <- lapply(baseline_pair(tree, games), function(picks) picks_to_vector(games, picks))
    found <- search_joint_entries(games, enumerated$outcomes, list(baseline), weights = enumerated$prob)
    baseline_scores <- lapply(baseline, function(pick) score_picks_on_outcomes(games, enumerated$outcomes, pick))
    baseline_value <- expected_best_score(baseline_scores[[1]], baseline_scores[[2]], enumerated$prob)
    points <- function(pair) sum(vapply(pair, function(pick) expected_points_of_picks(games, pick), numeric(1)))
    expect_gt(found$value, baseline_value + 1e-6)
    expect_lt(points(found$pair), points(baseline))
})

test_that("pair comparisons count tournaments won, lost and tied", {
    games <- list(weight = c(1, 2), round = c("R1", "R2"))
    outcomes <- matrix(c(1L, 2L, 1L, 2L, 1L, 3L, 1L, 1L), ncol = 2)
    compared <- compare_entry_pairs(games, outcomes, list(c(1L, 1L), c(2L, 3L)), list(c(1L, 1L), c(2L, 1L)))
    # Better scores: proposed 3, 3, 3, 2; baseline 3, 1, 3, 3.
    expect_identical(compared$difference, 0.25)
    expect_identical(c(compared$p_proposed_higher, compared$p_proposed_lower, compared$p_same), c(0.25, 0.25, 0.5))
    expect_equal(compared$difference_se, stats::sd(c(0, 2, 0, -1)) / 2)
})

test_that("identical entries, ties and entry order behave as expected", {
    expect_identical(expected_best_score(c(3, 5, 1), c(3, 5, 1)), 3)
    expect_identical(expected_best_score(c(2, 4), c(4, 2)), 4)
    expect_error(expected_best_score(1:3, 1:2), "same tournaments")

    strength <- stats::setNames(c(1, 0.2, 0.8, 0, 1.1, -0.3, 0.6, 0.4), paste0("T", 1:8))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    tree <- annotated_small_tree(as.list(names(strength)), strength)
    games <- flatten_bracket_games(tree, small_weights)
    enumerated <- enumerate_outcomes(games, strength)
    pair <- lapply(baseline_pair(tree, games), function(picks) picks_to_vector(games, picks))
    expect_error(search_joint_entries(games, enumerated$outcomes, list(list(pair[[1]], pair[[1]]))), "different champions")

    forward <- search_joint_entries(games, enumerated$outcomes, list(pair), weights = enumerated$prob)
    reverse <- search_joint_entries(games, enumerated$outcomes, list(rev(pair)), weights = enumerated$prob)
    expect_equal(forward$value, reverse$value, tolerance = 1e-12)
    expect_identical(forward$pair, reverse$pair)

    compared <- compare_entry_pairs(games, enumerated$outcomes, rev(pair), pair)
    expect_identical(compared$difference, 0)
    expect_identical(compared$p_same, 1)

    # A zero-gain move is never taken, so a converged pair is a fixed point.
    again <- search_joint_entries(games, enumerated$outcomes, list(forward$pair), weights = enumerated$prob)
    expect_identical(again$starts$moves, 0L)
    expect_identical(again$pair, forward$pair)
})

test_that("an apparent gain from scoring entries on separate tournaments disappears on shared ones", {
    strength <- stats::setNames(c(1.5, 0, 0.5, 0, 1.4, 0, 0.5, 0), paste0("T", 1:8))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    tree <- annotated_small_tree(as.list(names(strength)), strength)
    games <- flatten_bracket_games(tree, small_weights)
    first <- picks_to_vector(games, collect_best_picks(tree, names(which.max(tree$best_value))))
    # Same bracket, other finalist as champion: the entries differ in one game.
    root <- length(games$round)
    finalists <- c(first[[games$left[[root]]]], first[[games$right[[root]]]])
    second <- first
    second[[root]] <- setdiff(finalists, first[[root]])

    shared <- simulate_tournament_outcomes(games, list(), list(engine = "fake"), draws = 1L, n_sims = 40000L, seed = 1L)
    separate <- simulate_tournament_outcomes(games, list(), list(engine = "fake"), draws = 1L, n_sims = 40000L, seed = 2L)
    a <- score_picks_on_outcomes(games, shared, first)
    b_shared <- score_picks_on_outcomes(games, shared, second)
    b_separate <- score_picks_on_outcomes(games, separate, second)
    on_shared <- expected_best_score(a, b_shared)
    on_separate <- expected_best_score(a, b_separate)
    # On shared tournaments the second entry adds only the title points, in the
    # tournaments its champion wins.
    expect_equal(on_shared - mean(a), games$weight[[root]] * mean(shared[, root] == second[[root]]), tolerance = 1e-12)
    expect_gt(on_separate, on_shared + 0.1)
    compared <- compare_entry_pairs(games, shared, list(first, second), list(first, first))
    expect_equal(compared$proposed_best - compared$baseline_best, on_shared - mean(a), tolerance = 1e-12)
})

test_that("advancing a team keeps the bracket legal and rejects ineligible teams", {
    strength <- stats::setNames(seq(1, -1, length.out = 9), paste0("T", 1:9))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    slots <- c(as.list(paste0("T", 1:7)), list(c("T8", "T9")))
    tree <- annotated_small_tree(slots, strength, c(T8 = "T8", T9 = "T8"))
    games <- flatten_bracket_games(tree, small_weights)
    pick <- picks_to_vector(games, collect_best_picks(tree, "T1"))
    root <- length(games$round)
    moved <- advance_pick(games, pick, root, match("T8", games$teams))
    expect_true(bracket_is_legal(games, moved))
    expect_identical(games$teams[moved[[root]]], "T8")
    expect_false(match("T9", games$teams) %in% games$eligible[[root]])
    expect_false(bracket_is_legal(games, replace(moved, which(moved == match("T8", games$teams)), match("T9", games$teams))))
    expect_error(picks_to_vector(games, tibble::tibble(round = "R1", winner = "T1")), "one winner")
})

test_that("advancing a team below the final replaces the displaced winner in later games", {
    strength <- stats::setNames(seq(1, -1, length.out = 8), paste0("T", 1:8))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    tree <- annotated_small_tree(as.list(names(strength)), strength)
    games <- flatten_bracket_games(tree, small_weights)
    pick <- picks_to_vector(games, collect_best_picks(tree, "T1"))
    root <- length(games$round)
    first_round <- games$leaf_game[[match("T2", games$teams)]]
    expect_identical(games$teams[pick[[first_round]]], "T1")
    moved <- advance_pick(games, pick, first_round, match("T2", games$teams))
    expect_true(bracket_is_legal(games, moved))
    expect_identical(games$teams[moved[[root]]], "T2")
    expect_false(match("T1", games$teams) %in% moved)
})

test_that("simulated tournaments match the tree on both field formats", {
    local_fake_model()
    for (year in c(2025L, 2027L)) {
        if (year == 2027L) {
            testthat::local_mocked_bindings(final_four_pairings = function() tibble::tibble(
                Year = "2027", game1_a = "East", game1_b = "West", game2_a = "South", game2_b = "Midwest"
            ))
        }
        teams <- current_fixture_teams(year)
        by_name <- lapply(split(teams, teams$Team), function(team) team[1, , drop = FALSE])
        winners <- character()
        losers <- character()
        if (year == 2027L) {
            pairs <- teams %>%
                dplyr::add_count(Region, Seed) %>%
                dplyr::filter(n == 2L) %>%
                dplyr::summarise(winner = dplyr::last(Team), loser = dplyr::first(Team), .by = c(Region, Seed))
            winners <- c(stats::setNames(pairs$winner, pairs$winner), stats::setNames(pairs$winner, pairs$loser))
            losers <- pairs$loser
        }
        tree <- build_bracket_tree(teams, year) %>%
            annotate_win_probabilities(by_name, list(engine = "fake"), draws = 20L, play_in_winners = winners) %>%
            annotate_best_values(default_round_weights())
        games <- flatten_bracket_games(tree, default_round_weights())
        expect_identical(sum(games$round != "First Four"), 63L)
        expect_identical(sum(games$round == "First Four"), as.integer(nrow(teams) - 64L))
        outcomes <- simulate_tournament_outcomes(games, by_name, list(engine = "fake"), draws = 20L, n_sims = 4000L, seed = 7L)
        expect_true(all(apply(outcomes[1:50, ], 1, function(pick) bracket_is_legal(games, pick))))
        expect_false(any(games$teams[outcomes] %in% losers))
        root <- length(games$round)
        simulated <- table(factor(games$teams[outcomes[, root]], levels = names(tree$win_prob))) / nrow(outcomes)
        expect_lt(max(abs(c(simulated) - tree$win_prob)), 0.03)

        chosen <- choose_pool_entries(tree, teams, n_entries = 2L, champion_margin = 1)
        for (i in 1:2) {
            pick <- picks_to_vector(games, chosen$picks[[i]])
            expect_equal(expected_points_of_picks(games, pick), chosen$expected_score[[i]], tolerance = 1e-10)
            round_trip <- vector_to_picks(games, pick)
            expect_identical(round_trip$winner, chosen$picks[[i]]$winner[match(paste(round_trip$round, round_trip$winner), paste(chosen$picks[[i]]$round, chosen$picks[[i]]$winner))])
            expect_setequal(paste(round_trip$round, round_trip$winner), paste(chosen$picks[[i]]$round, chosen$picks[[i]]$winner))
        }
    }
})

test_that("joint selection starts from v1.0, never does worse on selection draws, and leaves v1.0 unchanged", {
    local_fake_model()
    teams <- current_fixture_teams()
    by_name <- lapply(split(teams, teams$Team), function(team) team[1, , drop = FALSE])
    entries <- generate_pool_entries(teams, list(engine = "fake"), draws = 20, n_entries = 2L)
    before <- entries
    tree <- attr(entries, "tree")
    chosen <- choose_pool_entries(tree, teams, n_entries = 2L, champion_margin = 1)
    joint <- choose_joint_pool_entries(tree, chosen$picks, by_name, list(engine = "fake"), draws = 20,
        selection_sims = 2000L, evaluation_sims = 2000L, n_champions = 2L, max_moves = 30L)
    expect_identical(entries, before)
    expect_identical(joint$baseline, lapply(chosen$picks, function(picks) picks_to_vector(joint$games, picks)))
    expect_gte(joint$selection_value, joint$search$initial_value[[1]] - 1e-12)
    expect_identical(nrow(joint$entries), 2L)
    expect_false(joint$entries$champion[[1]] == joint$entries$champion[[2]])
    expect_true(all(diff(joint$entries$expected_score) <= 0))
    expect_true(all(joint$entries$cost_vs_best >= -1e-9))
    for (i in 1:2) {
        expect_identical(joint$entries$picks[[i]]$winner[[1]], joint$entries$champion[[i]])
        expect_true(bracket_is_legal(joint$games, picks_to_vector(joint$games, joint$entries$picks[[i]])))
    }
    expect_identical(joint$comparison$tournaments, 2000L)
    expect_false(joint$budget$proven_optimal)
    # The selected pair builds full brackets through the v1.0 path.
    built <- build_pool_candidate_brackets(joint$entries, teams, list(engine = "fake"), 20, NULL)
    expect_identical(vapply(built, `[[`, character(1), "champion"), joint$entries$champion)
    expect_identical(nrow(dplyr::filter(built[[1]]$matchups, round != "First Four")), 63L)
})

test_that("entry changes match each baseline once regardless of champion order", {
    expect_identical(match_entry_champions(c(2L, 1L), 1:2), 2:1)
    expect_identical(match_entry_champions(c(3L, 1L), 1:2), 2:1)
    expect_identical(match_entry_champions(c(1L, 3L), 1:2), 1:2)
    expect_identical(match_entry_champions(4:3, 1:2), 2:1)
    expect_identical(match_entry_champions(4:3, 2:1), 1:2)
})

test_that("the saved-bundle report respects draw capacity, champion matching and move limits", {
    root <- withr::local_tempdir()
    script <- normalizePath(testthat::test_path("..", "..", "scripts", "evaluate_joint_entries.R"))
    withr::local_dir(dirname(dirname(script)))
    testthat::local_mocked_bindings(load_all = function(...) NULL, .package = "pkgload")
    strength <- stats::setNames(seq(0.1, 0.8, by = 0.1), LETTERS[1:8])
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    tree <- annotated_small_tree(as.list(names(strength)), strength)
    teams <- tibble::tibble(Team = names(strength), Seed = 1:8, Year = "2025")
    baseline <- choose_pool_entries(tree, teams, 2L, champion_margin = 0)
    saved <- lapply(1:2, function(i) list(champion = baseline$champion[i], matchups = baseline$picks[[i]],
        expected_score = baseline$expected_score[i], cost_vs_best = baseline$cost_vs_best[i]))
    attr(saved, "tree") <- tree
    # Run the script against a one-draw tree with a larger configured budget.
    env <- new.env(parent = environment())
    env$commandArgs <- function(trailingOnly) {
        if (trailingOnly) c("--selection-sims=80", "--evaluation-sims=80", "--max-moves=0") else paste0("--file=", script)
    }
    env$load_project_config <- function() list(runtime = list(root = root), model = list(n_draws = 5L))
    env$readRDS <- function(...) list(data = list(current_teams = teams), candidates = saved, model = list(engine = "fake"))
    env$generate_pool_entries <- function(...) saved
    env$read_table_file <- function(...) empty_game_results_table()
    env$resolve_pool_settings <- function(...) list(entries = 2L, round_points = small_weights, champion_margin_points = 0)
    # Keep the first champion and replace only the second to detect baseline reuse.
    env$choose_joint_pool_entries <- function(...) {
        result <- choose_joint_pool_entries(...)
        other <- setdiff(teams$Team, baseline$champion)[1]
        result$pair <- list(result$baseline[[1]], picks_to_vector(result$games, collect_best_picks(tree, other)))
        result
    }
    invisible(capture.output(sys.source(script, envir = env)))
    expect_equal(env$joint$budget$draws, 1L)
    expect_false(env$joint$search$converged[which.max(env$joint$search$final_value)])
    expect_match(env$summary$changes_vs_v1[2], paste0("R3 ", baseline$champion[2], " to "))
    expect_match(env$summary$changes_vs_v1[2], "^none \\| ")
    expect_match(env$summary$changes_vs_v1[1], "none | none", fixed = TRUE)
    expect_match(paste(env$lines, collapse = " "), "selected start reached the move limit", ignore.case = TRUE)

    root <- withr::local_tempdir()
    env$commandArgs <- function(trailingOnly) {
        if (trailingOnly) c("--selection-sims=80", "--evaluation-sims=80") else paste0("--file=", script)
    }
    invisible(capture.output(sys.source(script, envir = env)))
    expect_true(env$joint$search$converged[which.max(env$joint$search$final_value)])
    expect_match(paste(env$lines, collapse = " "), "selected start converged")
    expect_false(any(grepl("reached the move limit", env$lines)))
})
