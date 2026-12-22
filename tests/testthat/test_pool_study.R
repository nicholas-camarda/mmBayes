# Paired pool-size simulation for #96. Synthetic shares and tournaments only.
# Uses credit_setup(), hand_shares and one_row() from test_pool_credit.R's
# definitions, repeated here so this file runs on its own.
study_weights <- c("First Four" = 0, R1 = 1, R2 = 3)
study_setup <- function(strength = stats::setNames(rep(0, 4), paste0("T", 1:4)), env = parent.frame()) {
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength), .env = env)
    games <- flatten_bracket_games(annotated_tiny_tree(as.list(names(strength)), study_weights), study_weights)
    list(games = games, enumerated = enumerate_outcomes(games, strength))
}
# Coherent shares for (T1-T2, T3-T4, final), and a field that always picks chalk.
study_shares <- list(c(0.7, 0.3), c(0.6, 0.4), c(0.5, 0.1, 0.3, 0.1))
chalk_shares <- list(c(1, 0), c(1, 0), c(1, 0, 0, 0))

test_that("overlap counts matching champions and matching scored picks separately", {
    games <- study_setup()$games
    first <- rbind(c(1L, 3L, 1L), c(2L, 4L, 4L))
    second <- rbind(c(1L, 4L, 1L), c(2L, 4L, 2L))
    overlap <- entry_overlap(games, first, second)
    expect_equal(overlap$champion, 1 / 2)
    expect_equal(overlap$picks, 4 / 6)
    expect_error(entry_overlap(games, first, second[1, , drop = FALSE]), "one row per person")
})

test_that("actual champion agreement follows the reuse chance and differs from it", {
    setup <- study_setup()
    games <- setup$games
    outcomes <- setup$enumerated$outcomes[rep(1:8, 250), ]
    # The champion uses one draw, so agreement is r + (1 - r) * sum(share^2).
    independent <- sum(study_shares[[3]]^2)
    for (reuse in c(0, 0.5, 0.8, 1)) {
        drawn <- simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 20L,
            reuse = reuse, seed = 11)
        expected <- reuse + (1 - reuse) * independent
        n <- drawn$overlap$people
        expect_lt(abs(drawn$overlap$champion - expected), 5 * sqrt(expected * (1 - expected) / n) + 1e-12)
        # Both brackets of every person keep every share.
        expect_true(all(abs(drawn$rates$rate - drawn$rates$share) < 5 * sqrt(0.25 / drawn$rates$brackets)),
            info = paste("reuse", reuse))
    }
    # Independent draws still agree on many picks: per game sum(share^2), averaged.
    drawn <- simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 20L, reuse = 0, seed = 12)
    expect_lt(abs(drawn$overlap$picks - mean(c(0.58, 0.52, 0.36))), 0.01)
    expect_equal(simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 5L,
        reuse = 1, seed = 13)$overlap$picks, 1)
})

test_that("herding keeps shares on average but makes a pool lean together", {
    setup <- study_setup()
    games <- setup$games
    outcomes <- setup$enumerated$outcomes[rep(1:8, 250), ]
    herded <- simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 20L,
        reuse = 0.5, herd = 0.5, seed = 21)
    # Brackets in one pool are correlated, so bound by the number of pools, not brackets.
    expect_true(all(abs(herded$rates$rate - herded$rates$share) < 5 * sqrt(0.25 / nrow(outcomes))))
    # Full herding: every bracket in a pool is the same, so all scores in a row match.
    full <- simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 10L,
        reuse = 0, herd = 1, seed = 22)
    expect_true(all(full$scores == full$scores[, 1]))
    plain <- simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 10L, reuse = 0, seed = 22)
    expect_false(all(plain$scores == plain$scores[, 1]))
    # More herding spreads the pool's top less, so the opponents' best score falls on average.
    expect_lt(mean(pool_field_summary(full$scores, full$owners)$top), mean(pool_field_summary(plain$scores, plain$owners)$top))
})

test_that("forced different champions never repeat a champion and refuse an impossible field", {
    setup <- study_setup()
    games <- setup$games
    outcomes <- setup$enumerated$outcomes
    forced <- simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 50L,
        reuse = 0.5, distinct_champions = TRUE, seed = 31)
    expect_equal(forced$overlap$champion, 0)
    expect_error(simulate_opponent_scores(games, outcomes, list(chalk = chalk_shares), opponents = 2L,
        reuse = 0.5, distinct_champions = TRUE, seed = 32), "different champion")
})

test_that("each competitor type keeps its own shares and the mix is checked", {
    setup <- study_setup()
    games <- setup$games
    outcomes <- setup$enumerated$outcomes[rep(1:8, 250), ]
    types <- list(public = study_shares, statistical = games$win_prob)
    mixed <- simulate_opponent_scores(games, outcomes, types, mix = c(public = 0.7, statistical = 0.3),
        opponents = 20L, reuse = 0.5, seed = 41)
    expect_setequal(unique(mixed$rates$type), names(types))
    expect_true(all(abs(mixed$rates$rate - mixed$rates$share) < 5 * sqrt(0.25 / mixed$rates$brackets)))
    share_public <- unique(mixed$rates$brackets[mixed$rates$type == "public"]) / (2 * 20 * nrow(outcomes))
    expect_lt(abs(share_public - 0.7), 0.02)
    expect_error(check_person_types(games, types), "mix is needed")
    expect_error(check_person_types(games, types, c(public = 0.7, statistical = 0.2)), "summing to one")
    expect_error(check_person_types(games, types, c(public = 0.7, other = 0.3)), "one nonnegative probability")
    expect_error(check_person_types(games, list(study_shares)), "unique names")
    expect_error(simulate_opponent_scores(games, outcomes, list(public = study_shares), opponents = 2L,
        reuse = 0.5, herd = 2, seed = 1), "between 0 and 1")
})

test_that("nested pools reuse the first opponents and a field of identical brackets gives the hand answer", {
    setup <- study_setup()
    games <- setup$games
    outcomes <- setup$enumerated$outcomes
    chalk <- simulate_opponent_scores(games, outcomes, list(chalk = chalk_shares), opponents = 4L, reuse = 0.5, seed = 51)
    fields <- nested_pool_fields(chalk, c(three = 3L, five = 5L))
    expect_equal(fields$three$scores, chalk$scores[, 1:4])
    expect_equal(fields$five$scores, chalk$scores)
    expect_error(nested_pool_fields(chalk, c(9L)), "at most the simulated number")
    public <- simulate_opponent_scores(games, outcomes[rep(1:8, 20), ], list(public = study_shares), opponents = 4L,
        reuse = 0.5, seed = 52)
    nested <- nested_pool_fields(public, c(three = 3L, five = 5L))
    expect_equal(nested$three$scores, public$scores[, 1:4])
    expect_equal(nested$three[c("top", "count")], pool_field_summary(public$scores[, 1:4], public$owners[1:4]))
    expect_equal(nested$five[c("top", "count")], pool_field_summary(public$scores, public$owners))
    # The unchecked search credit matches the checked rule, including our two tied at the top.
    field <- list(top = c(7, 7, 7, 7), count = c(3, 3, 3, 3))
    expect_equal(pair_credit(c(7, 7, 8, 6), c(7, 6, 1, 6), field), c(2 / 5, 1 / 4, 1, 0))
    expect_equal(pair_credit(c(7, 7, 8, 6), c(7, 6, 1, 6), field), summary_credit(cbind(c(7, 7, 8, 6), c(7, 6, 1, 6)), field))
    # Our chalk bracket always ties the four or eight chalk opponents' brackets.
    # Pair (chalk, T3 champion) in the eight equally likely outcomes: B alone on
    # top in two (credit 1), A and B tied with the field in four (2/6 or 2/10)
    # and A alone tied with the field in two (1/5 or 1/9).
    pair <- list(c(1L, 3L, 1L), c(1L, 3L, 3L))
    result <- compare_pool_strategies(games, outcomes, fields, list(base = pair), "base")
    expect_equal(result$credit, c((2 + 4 * 2 / 6 + 2 / 5) / 8, (2 + 4 * 2 / 10 + 2 / 9) / 8))
    expect_equal(result$even_share, c(1 / 3, 1 / 5))
    # Our better bracket ties the chalk field (half credit for rank) except when B beats it.
    expect_equal(result$percentile, c(5 / 8, 5 / 8))
    expect_equal(result$best_score, rep(mean(pmax(pool_entry_scores(games, outcomes, pair)[, 1],
        pool_entry_scores(games, outcomes, pair)[, 2])), 2))
    expect_equal(result$difference, c(0, 0))
    expect_equal(result$difference_lower, c(0, 0))
    # Eight identical differences of zero: the decision interval spans the whole range.
    expect_equal(result$bound_lower, c(-1, -1))
    expect_equal(result$bound_upper, c(1, 1))
})

test_that("the credit search finds the exhaustive best pair in a small enumerated pool", {
    setup <- study_setup(stats::setNames(c(1.5, 0, 1.0, 0), paste0("T", 1:4)))
    games <- setup$games
    enumerated <- setup$enumerated
    brackets <- lapply(seq_len(nrow(enumerated$outcomes)), function(i) enumerated$outcomes[i, ])
    chalk <- simulate_opponent_scores(games, enumerated$outcomes, list(chalk = chalk_shares), opponents = 2L,
        reuse = 0.5, seed = 61)
    field <- nested_pool_fields(chalk, c(three = 3L))$three
    exhaustive <- max(vapply(utils::combn(8L, 2L, simplify = FALSE), function(ij) {
        mean_best(summary_credit(pool_entry_scores(games, enumerated$outcomes, brackets[ij]), field), enumerated$prob)
    }, numeric(1)))
    starts <- list(favorites = public_favorite_pair(games, study_shares), chalk_pair = brackets[1:2])
    found <- search_credit_pair(games, enumerated$outcomes, field, starts, weights = enumerated$prob)
    expect_equal(found$value, exhaustive)
    expect_true(all(found$starts$final_value >= found$starts$initial_value))
    expect_true(all(found$starts$converged))
    expect_false(identical(entry_key(games, found$pair[[1]]), entry_key(games, found$pair[[2]])))
    expect_error(search_credit_pair(games, enumerated$outcomes, field, list(brackets[c(1, 1)])), "must differ")
})

test_that("public favorites follow the largest shares and differ in champion", {
    games <- study_setup()$games
    # T1 (0.5) and T3 (0.3) lead; with T1 champion the other side's T3 has q = 0.5 = T4's,
    # so the lower id (T3) wins the tie. With T3 champion, T1 and T2 also tie (0.2 each), so T1.
    expect_equal(public_favorite_pair(games, study_shares), list(c(1L, 3L, 1L), c(1L, 3L, 3L)))
    # The other side follows what is left after the champion, not its raw share:
    # with T1 champion, T3 keeps 0.60 - 0.35 = 0.25 and T4 keeps 0.40 - 0.05 = 0.35.
    lopsided <- list(c(0.7, 0.3), c(0.6, 0.4), c(0.5, 0.1, 0.35, 0.05))
    expect_equal(public_favorite_pair(games, lopsided), list(c(1L, 4L, 1L), c(1L, 3L, 3L)))
})

test_that("the promising rule needs the main interval above zero and no negative stress mean", {
    results <- tibble::tibble(
        scenario = rep(c("main", "reuse_0", "herd"), each = 3),
        pool = rep(c("small", "medium", "large"), 3), people = rep(c(10, 50, 500), 3), strategy = "proposed",
        difference = c(0.02, 0.02, 0.01, 0.01, -0.001, 0.02, 0.01, 0.01, 0.00),
        bound_lower = c(0.001, 0.005, -0.001, 0, 0, 0, 0, 0, 0))
    verdict <- pool_rule_summary(results, required = c("reuse_0", "herd"))
    expect_equal(verdict$rule[match(c("small", "medium", "large"), verdict$pool)], c(TRUE, FALSE, FALSE))
    expect_identical(unique(pool_rule_summary(dplyr::filter(results, scenario != "main"), required = c("reuse_0", "herd"))$rule), NA)
    expect_error(pool_rule_summary(results, required = character()), "at least one stress")
})

test_that("the paired study runs at 10, 50 and 500 people on shared, independent evaluation draws", {
    strength <- withr::with_seed(5, stats::setNames(stats::rnorm(16), paste0("T", 1:16)))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    weights <- c("First Four" = 0, R1 = 1, R2 = 2, R3 = 4, R4 = 8)
    tree <- annotated_tiny_tree(as.list(names(strength)), weights)
    games <- flatten_bracket_games(tree, weights)
    simulate <- function(n, seed, posterior_seed = bracket_posterior_seed + seed) {
        simulate_study_outcomes(games, list(), list(engine = "fake"), 1L, n, seed, posterior_seed)
    }
    selection <- simulate(300L, 1L)
    evaluation <- simulate(300L, 2L)
    # Public shares from a flatter view of the same teams, so the public over-backs underdogs.
    public_strength <- strength / 2
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(public_strength))
    public <- flatten_bracket_games(annotated_tiny_tree(as.list(names(strength)), weights), weights)$win_prob
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    seeds <- tibble::tibble(Team = games$teams, Seed = seq_along(games$teams))
    v1 <- lapply(choose_pool_entries(tree, seeds, n_entries = 2L, champion_margin = 0)$picks,
        function(picks) picks_to_vector(games, picks))
    app <- choose_entry_set(tree, choose_pool_entries(tree, seeds, n_entries = 2L, champion_margin = 0)$picks,
        list(), list(engine = "fake"), draws = 1L, round_weights = weights, selection_sims = 300L,
        evaluation_sims = 300L)$vectors
    strategies <- list(v1 = v1, current_app = app, public_favorites = public_favorite_pair(games, public))
    scenarios <- approved_pool_scenarios()
    types <- pool_person_types(games, public)
    study <- run_pool_study(games, selection, evaluation, types = types, strategies = strategies,
        baseline = "current_app", selection_seed = 101, evaluation_seed = 202, max_moves = 30L)
    results <- study$results
    expect_equal(nrow(results), length(scenarios) * 3L * 4L)
    expect_setequal(results$people, c(10, 50, 500))
    expect_equal(results$difference[results$strategy == "current_app"], rep(0, length(scenarios) * 3L))
    expect_true(all(results$credit >= 0 & results$credit <= 1))
    expect_equal(results$even_share, 1 / results$people)
    # Actual agreement is reported per scenario and tracks the reuse chance.
    overlap <- stats::setNames(study$overlap$champion, study$overlap$scenario)
    expect_true(overlap[["reuse_0"]] < overlap[["main"]] && overlap[["main"]] < overlap[["reuse_0.8"]])
    expect_equal(overlap[["reuse_1"]], 1)
    expect_equal(overlap[["different_champions"]], 0)
    expect_equal(study$overlap$picks[study$overlap$scenario == "reuse_1"], 1)
    # The proposed pair beats or matches every start on its own selection field.
    expect_true(all(study$search$final_value >= study$search$initial_value))
    expect_setequal(names(study$proposed), c("small", "medium", "large"))
    main_rates <- dplyr::filter(study$rates, scenario == "main", type == "public")
    expect_true(all(abs(main_rates$rate - main_rates$share) < 5 * sqrt(0.25 / main_rates$brackets)))
    # The main rows come from the evaluation tournaments and evaluation field.
    again <- simulate_opponent_scores(games, evaluation, types, scenarios$main$mix, opponents = 499L, reuse = 0.5,
        seed = 202)
    expected <- compare_pool_strategies(games, evaluation,
        nested_pool_fields(again, pool_credit_plan()$people), c(strategies, list(proposed = study$proposed)), "current_app")
    expect_equal(results$credit[results$scenario == "main"], expected$credit)
    # Each type in the mixes keeps its own shares; herding keeps them on average over pools.
    for (name in c("mix_model", "mix_upset")) {
        mixed <- dplyr::filter(study$rates, scenario == name, brackets > 0)
        expect_setequal(unique(mixed$type), c("public", if (name == "mix_model") "model" else "upset_seeker"))
        expect_true(all(abs(mixed$rate - mixed$share) < 5 * sqrt(0.25 / mixed$brackets)), info = name)
    }
    for (name in c("herd_0.3", "herd_0.6")) {
        herded <- dplyr::filter(study$rates, scenario == name, type == "public")
        expect_true(all(abs(herded$rate - herded$share) < 5 * sqrt(0.25 / nrow(evaluation))), info = name)
    }
    # Only the proposed pair against the current app pair gets a verdict.
    expect_true(all(is.na(promising_strategies(study)$promising)))
    expect_true(all(is.na(promising_strategies(study, decided = "v1")$promising)))
    fixture <- tempfile()
    writeLines("fixture", fixture)
    testthat::local_mocked_bindings(
        approved_public_snapshot = function() digest::digest(file = fixture, algo = "sha256"),
        default_round_weights = function() weights,
        read_public_field = function(...) list(shares = public, season = 2019L,
            quality = "synthetic", max_change_pct = 0, snapshot_sha256 = approved_public_snapshot()),
        choose_entry_set = function(...) list(vectors = app))
    seeds$Year <- 2019L
    bad <- games
    bad$weight[1] <- 99
    wrong <- simulate_study_outcomes(bad, list(), list(engine = "fake"), 1L, 30L, 4L)
    expect_error(run_public_pool_study(fixture, 2019L, tree, seeds, list(engine = "fake"), 1L,
        wrong, evaluation, 101, 202), "scored forecast")
    other <- tempfile()
    writeLines("other", other)
    expect_error(run_public_pool_study(other, 2019L, tree, seeds, list(engine = "fake"), 1L,
        selection, evaluation, 101, 202), "Unapproved")
    study <- run_public_pool_study(fixture, 2019L, tree, seeds, list(engine = "fake"), 1L,
        selection, evaluation, selection_seed = 101, evaluation_seed = 202, max_moves = 3L)
    verdict <- promising_strategies(study)
    expect_true(all(is.na(promising_strategies(study, decided = "v1")$promising)))
    for (change in c("snapshot", "weights", "app", "shares", "season")) {
        altered <- study
        if (change == "snapshot") altered$public_input$snapshot_sha256 <- "changed"
        if (change == "weights") altered$provenance$weights[1] <- 99
        if (change == "app") altered$provenance$app_pair <- rev(app)
        if (change == "shares") altered$provenance$types$public <- list()
        if (change == "season") altered$public_input$season <- 2020L
        expect_identical(pool_verdict_blockers(altered), "unverified public inputs or reference pair")
        expect_true(all(is.na(promising_strategies(altered)$promising)), info = change)
    }
    expect_equal(nrow(verdict), 3L * 4L)
    expect_true(all(verdict$missing == ""))
    expect_true(all(verdict$blocked[verdict$strategy == "proposed"] == ""))
    expect_false(any(is.na(verdict$promising[verdict$strategy == "proposed"])))
    expect_true(all(is.na(verdict$promising[verdict$strategy != "proposed"])))
    expect_true(all(verdict$blocked[verdict$strategy != "proposed"] == "descriptive only"))
    expect_equal(verdict$promising[verdict$strategy == "proposed"], verdict$rule[verdict$strategy == "proposed"])
    # Selection and evaluation must not share any random stream; 1, 1L and 1.0 are one seed.
    expect_error(run_pool_study(games, selection, selection, list(public = public), strategies = strategies,
        baseline = "current_app", selection_seed = 101, evaluation_seed = 202), "different seeds")
    expect_error(run_pool_study(games, selection, evaluation, list(public = public), strategies = strategies,
        baseline = "current_app", selection_seed = 101, evaluation_seed = 101L), "different seeds")
    expect_error(run_pool_study(games, selection, evaluation, list(public = public), strategies = strategies,
        baseline = "current_app", selection_seed = 2, evaluation_seed = 202), "different seeds")
    expect_error(run_pool_study(games, selection, evaluation, list(public = public), strategies = strategies,
        baseline = "current_app", selection_seed = 101.5, evaluation_seed = 202), "whole number")
    expect_error(simulate(10L, 1.5), "whole number")
    # Scenario names and keys must be unique.
    expect_error(run_pool_study(games, selection, evaluation, types, strategies = strategies, baseline = "current_app",
        scenarios = list(main = list(reuse = 0.5, reuse = 0.8)), selection_seed = 101, evaluation_seed = 202), "once each")
    expect_error(run_pool_study(games, selection, evaluation, types, strategies = strategies, baseline = "current_app",
        scenarios = list(main = list(reuse = 0.5), main = list(reuse = 0.5)), selection_seed = 101, evaluation_seed = 202),
        "unique names")
    # The required set cannot be overridden for a verdict.
    expect_error(promising_strategies(study, required = "reuse_0"), "unused argument")
    # Altered results, rows from another run, edited records or a plain table get no verdict.
    blocked_by <- function(x) unique(promising_strategies(x)$blocked[promising_strategies(x)$strategy == "proposed"])
    edited <- study
    edited$results$difference[[1]] <- edited$results$difference[[1]] + 0.5
    expect_match(blocked_by(edited), "results changed")
    mixed <- study
    mixed$results$run_id[[1]] <- "another"
    expect_match(blocked_by(mixed), "another run")
    faked <- study
    faked$provenance$realized$herd_0.6[["herd"]] <- 0.3
    expect_match(blocked_by(faked), "realized sharing differs from the setting: herd_0.6")
    expect_match(blocked_by(study$results), "exploratory only")
    expect_true(all(is.na(promising_strategies(study$results)$promising)))
    # Edited or extended tournaments lose their generation record.
    changed <- evaluation
    changed[1, 1] <- changed[1, 1] + 1L
    expect_null(outcome_stream(changed))
    expect_null(outcome_stream(rbind(selection, evaluation)))
    expect_null(outcome_stream(evaluation[1:10, ]))
    expect_equal(outcome_stream(evaluation)[c("seed", "rows")], list(seed = 2L, rows = 300L))
    # Isolate each reason on a verified control, in addition to exercising the
    # exploratory reruns below. Refresh only dependent fixture checksums.
    expect_identical(pool_verdict_blockers(study), character())
    reject_only <- function(x, reason) {
        expect_identical(pool_verdict_blockers(x), reason)
        expect_true(all(is.na(promising_strategies(x)$promising)))
    }
    reject_only(edited, "results changed after the run")
    reject_only(faked, "realized sharing differs from the setting: herd_0.6")
    mixed$provenance$results_fingerprint <- object_fingerprint(mixed$results)
    mixed$provenance$input_record <- pool_input_record(mixed)
    reject_only(mixed, "rows from another run")
    changed <- study
    changed$provenance$baseline <- "v1"
    reject_only(changed, "baseline is not current_app")
    changed <- study
    changed$provenance$people <- unname(changed$provenance$people)
    reject_only(changed, "pool sizes differ from 10, 50 and 500 people")
    changed <- study
    changed$provenance$types_approved <- FALSE
    reject_only(changed, "person types differ from the approved generators")
    changed <- study
    changed$provenance$settings$main <- NULL
    reject_only(changed, "scenarios differ from the approved set")
    changed <- study
    changed$provenance$settings$herd_0.6$herd <- 0.3
    changed$provenance$realized$herd_0.6[["herd"]] <- 0.3
    reject_only(changed, "settings differ from the approved values: herd_0.6")
    changed <- study
    changed$provenance$outcome_streams$selection <- NULL
    changed$provenance$input_record <- pool_input_record(changed)
    reject_only(changed, "tournaments lack a generation record from simulate_study_outcomes()")
    changed <- study
    changed$provenance$outcome_streams$selection$posterior_seed <-
        changed$provenance$outcome_streams$evaluation$posterior_seed
    changed$provenance$input_record <- pool_input_record(changed)
    reject_only(changed, "selection and evaluation share a posterior subsample seed")
    # Exploratory reruns must also report the specific problem.
    rerun <- function(..., selection_outcomes = simulate(40L, 11L), evaluation_outcomes = simulate(40L, 12L),
                      run_types = types, run_scenarios = scenarios, run_baseline = "current_app") {
        run_pool_study(games, selection_outcomes, evaluation_outcomes, run_types, strategies = strategies,
            baseline = run_baseline, scenarios = run_scenarios, selection_seed = 101, evaluation_seed = 202,
            max_moves = 3L, ...)
    }
    control <- rerun()
    expect_match(blocked_by(control), "unverified")
    plain <- rerun(selection_outcomes = unclass(simulate(40L, 11L))[seq_len(40), ],
        evaluation_outcomes = unclass(simulate(40L, 12L))[seq_len(40), ])
    expect_match(blocked_by(plain), "generation record")
    expect_match(blocked_by(rerun(evaluation_outcomes = simulate(40L, 12L, posterior_seed = bracket_posterior_seed + 11L))),
        "posterior subsample")
    misset <- scenarios
    misset$herd_0.6$herd <- 0.3
    expect_match(blocked_by(rerun(run_scenarios = misset)), "approved values: herd_0.6")
    flat <- types
    flat$upset_seeker <- flat$public
    expect_match(blocked_by(rerun(run_types = flat)), "person types differ")
    expect_match(blocked_by(rerun(run_baseline = "v1")), "baseline is not current_app")
    expect_match(blocked_by(rerun(people = c(small = 10L, medium = 50L))), "pool sizes differ")
    subset_run <- rerun(run_scenarios = scenarios[c("main", "reuse_0")])
    expect_true(all(is.na(promising_strategies(subset_run)$promising)))
    # A misspelled setting is refused rather than ignored.
    typo <- list(main = list(reuse = 0.5), herd_0.3 = list(reuse = 0.5, hred = 0.3))
    expect_error(run_pool_study(games, selection, evaluation, list(public = public), strategies = strategies,
        baseline = "current_app", scenarios = typo, selection_seed = 101, evaluation_seed = 202,
        people = c(small = 3L)), "only reuse, herd")
    expect_error(run_pool_study(games, selection, evaluation, list(public = public), strategies = strategies,
        baseline = "current_app", scenarios = list(main = list(herd = 0.3)), selection_seed = 101,
        evaluation_seed = 202, people = c(small = 3L)), "needs reuse")
})

test_that("the promising rule makes no claim without every required stress setting", {
    complete <- tibble::tibble(scenario = names(approved_pool_scenarios()), pool = "small", people = 10,
        strategy = "proposed", difference = 0.02, bound_lower = c(0.01, rep(0, 8)))
    # Unchanged controls: complete rows decide the claim either way.
    expect_true(pool_rule_summary(complete)$rule)
    negative <- complete
    negative$difference[[4]] <- -0.001
    expect_false(pool_rule_summary(negative)$rule)
    # A positive main row alone, or with one required stress missing, makes no claim.
    expect_identical(pool_rule_summary(complete[1, ])$rule, NA)
    expect_identical(pool_rule_summary(complete[-3, ])$rule, NA)
    expect_identical(pool_rule_summary(complete[-1, ])$rule, NA)
    missing_value <- complete
    missing_value$difference[[5]] <- NA
    expect_identical(pool_rule_summary(missing_value)$rule, NA)
    # The same setting twice for one pool and strategy is refused.
    expect_error(pool_rule_summary(rbind(complete, complete[2, ])), "more than once")
    # One strategy's gap leaves another strategy's complete claim alone.
    two <- rbind(complete, dplyr::mutate(dplyr::filter(complete, scenario != "different_champions"), strategy = "v1"))
    verdict <- pool_rule_summary(two)
    expect_identical(verdict$rule[match(c("proposed", "v1"), verdict$strategy)], c(TRUE, NA))
    expect_identical(verdict$missing[match(c("proposed", "v1"), verdict$strategy)], c("", "different_champions"))
})

test_that("the approved scenarios change one setting each and require the full set for a claim", {
    scenarios <- approved_pool_scenarios()
    expect_identical(names(scenarios), c("main", "reuse_0", "reuse_0.8", "reuse_1", "different_champions",
        "herd_0.3", "herd_0.6", "mix_model", "mix_upset"))
    main <- scenarios$main
    expect_equal(main$reuse, 0.5)
    expect_equal(main$mix, c(public = 1, model = 0, upset_seeker = 0))
    changed <- vapply(scenarios[-1], function(x) {
        paste(sort(setdiff(union(names(x), names(main)), names(which(vapply(names(x), function(k) identical(x[[k]], main[[k]]), logical(1)))))), collapse = ",")
    }, character(1))
    expect_equal(unname(changed), c("reuse", "reuse", "reuse", "distinct_champions", "herd", "herd", "mix", "mix"))
    expect_equal(scenarios$herd_0.3$herd, 0.3)
    expect_equal(scenarios$herd_0.6$herd, 0.6)
    expect_equal(scenarios$mix_model$mix, c(public = 0.5, model = 0.5, upset_seeker = 0))
    expect_equal(scenarios$mix_upset$mix, c(public = 0.5, model = 0, upset_seeker = 0.5))
    # A claim needs every approved setting: dropping any one leaves no claim, and
    # the complete set still decides (unchanged control).
    complete <- tibble::tibble(scenario = names(scenarios), pool = "small", people = 10, strategy = "proposed",
        difference = 0.02, bound_lower = 0.01)
    expect_true(pool_rule_summary(complete)$rule)
    for (name in names(scenarios)) {
        verdict <- pool_rule_summary(dplyr::filter(complete, scenario != name))
        expect_identical(verdict$rule, NA, info = name)
        expect_identical(verdict$missing, name, info = name)
    }
})

test_that("upset seekers sit halfway between public and coin-flip shares, which stay coherent", {
    games <- study_setup()$games
    expect_equal(coin_flip_shares(games), list(c(0.5, 0.5), c(0.5, 0.5), rep(0.25, 4)))
    types <- pool_person_types(games, study_shares)
    expect_equal(types$upset_seeker, list(c(0.6, 0.4), c(0.55, 0.45), c(0.375, 0.175, 0.275, 0.175)))
    expect_identical(types$model, games$win_prob)
    expect_identical(types$public, study_shares)
    # Eight slots with one undecided Opening Round game: its two teams need one
    # more win, so they reach each later round half as often as the others.
    strength <- stats::setNames(rep(0, 9), paste0("T", 1:9))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    slots <- c(list(c("T1", "T9")), as.list(paste0("T", 2:8)))
    open <- flatten_bracket_games(annotated_small_tree(slots, strength), small_weights)
    coin <- coin_flip_shares(open)
    root <- length(open$round)
    expect_equal(coin[[root]][match(match(c("T1", "T9", "T2"), open$teams), open$eligible[[root]])], c(1 / 16, 1 / 16, 1 / 8))
    expect_silent(check_pick_shares(open, coin))
    # A decided Opening Round game counts as won.
    decided <- flatten_bracket_games(annotated_small_tree(slots, strength, play_in_winners = c(T1 = "T9")), small_weights)
    shares <- coin_flip_shares(decided)
    expect_equal(shares[[root]][match(match(c("T9", "T2"), decided$teams), decided$eligible[[root]])], c(1 / 8, 1 / 8))
    expect_silent(check_pick_shares(decided, pool_person_types(decided, decided$win_prob)$upset_seeker))
})

test_that("a person's type holds for both of their brackets", {
    games <- study_setup()$games
    outcomes <- study_setup()$enumerated$outcomes[rep(1:8, 50), ]
    # Two one-bracket types: if types were drawn per bracket, half of the people
    # would hold one of each, and their picks would disagree.
    types <- list(chalk = chalk_shares, upsets = list(c(0, 1), c(0, 1), c(0, 1, 0, 0)))
    drawn <- simulate_opponent_scores(games, outcomes, types, c(chalk = 0.5, upsets = 0.5), opponents = 10L,
        reuse = 0, seed = 71)
    expect_equal(drawn$overlap$picks, 1)
    expect_equal(drawn$overlap$champion, 1)
    expect_lt(abs(drawn$rates$brackets[drawn$rates$type == "chalk"][[1]] / (2 * 10 * nrow(outcomes)) - 0.5), 0.05)
})

test_that("the empirical Bernstein decision interval matches the formula and blocks rare wins", {
    delta <- 0.05 / 6
    expect_equal(pool_decision_delta(), delta)
    log_term <- log(2 / delta)
    expected <- function(x) {
        n <- length(x)
        radius <- sqrt(2 * sum((x - mean(x))^2) / (n - 1) * log_term / n) + 14 * log_term / (3 * (n - 1))
        c(lower = max(-1, mean(x) - radius), upper = min(1, mean(x) + radius), radius = radius)
    }
    # Four favorable results and 19,996 ties: the old normal interval was above
    # zero, the decision interval is not.
    rare <- c(rep(1, 4), rep(0, 19996))
    expect_gt(mean(rare) - 1.96 * stats::sd(rare) / sqrt(length(rare)), 0)
    rare_bound <- empirical_bernstein_interval(rare, delta)
    expect_equal(rare_bound, expected(rare))
    expect_lt(rare_bound[["lower"]], 0)
    # All ties: no evidence either way.
    ties <- empirical_bernstein_interval(rep(0, 20000), delta)
    expect_equal(ties[["radius"]], 14 * log_term / (3 * 19999))
    expect_lt(ties[["lower"]], 0)
    expect_gt(ties[["upper"]], 0)
    # Reversed differences mirror the interval.
    gains <- rep(c(0.2, 0, -0.05), length.out = 20000)
    expect_equal(empirical_bernstein_interval(-gains, delta)[c("lower", "upper")],
        -empirical_bernstein_interval(gains, delta)[c("upper", "lower")], ignore_attr = TRUE)
    # Fractional tie credits (for example 2/3 - 1/2 and 1/3 - 1/2) keep their values.
    fractional <- rep(c(2 / 3 - 1 / 2, 1 / 3 - 1 / 2, 1 / 4, 0), length.out = 20000)
    expect_equal(empirical_bernstein_interval(fractional, delta), expected(fractional))
    # A clear gain passes; a small sample cannot, and the ends stay in [-1, 1].
    clear <- rep(c(0.2, 0), 10000)
    expect_gt(empirical_bernstein_interval(clear, delta)[["lower"]], 0)
    expect_equal(empirical_bernstein_interval(c(1, 1), delta)[c("lower", "upper")], c(lower = -1, upper = 1))
    expect_equal(empirical_bernstein_interval(clear[1:20], delta)[c("lower", "upper")], c(lower = -1, upper = 1))
    expect_error(empirical_bernstein_interval(1, delta), "at least two")
    expect_error(empirical_bernstein_interval(c(0.5, 1.5), delta), "inside the known range")
    expect_error(empirical_bernstein_interval(c(0, 1), 0), "between 0 and 1")
    # The rule uses the decision bound: rare wins fail, a clear gain passes,
    # and a missing size blocks the verdict.
    rows <- function(lower) tibble::tibble(scenario = names(approved_pool_scenarios()), pool = "small", people = 10,
        strategy = "proposed", difference = 0.0002, bound_lower = c(lower, rep(NA, 8)))
    expect_false(pool_rule_summary(rows(rare_bound[["lower"]]))$rule)
    expect_true(pool_rule_summary(rows(empirical_bernstein_interval(clear, delta)[["lower"]]))$rule)
})

test_that("dashboard pairs use the nested two-entry fields and reject malformed inputs", {
    setup <- study_setup()
    games <- setup$games
    outcomes <- setup$enumerated$outcomes
    starts <- list(app = list(outcomes[1, ], outcomes[8, ]))
    pairs <- encode_pool_pairs(games, pool_option_pairs(games, outcomes, study_shares, starts, 71L,
        outcomes[rep(1:8, 9), ], 171L))
    study <- run_pool_study(games, outcomes, outcomes[8:1, ], pool_person_types(games, study_shares),
        strategies = starts, baseline = "app", scenarios = approved_pool_scenarios()["main"],
        selection_seed = 71L, evaluation_seed = 72L)
    expect_named(pairs, c("10", "13", "50", "500"))
    for (size in c("small", "medium", "large")) {
        for (j in 1:2) {
            expect_identical(as.character(pairs[[as.character(pool_option_sizes()[[size]])]][[j]]),
                games$teams[study$proposed[[size]][[j]]])
        }
    }
    settings <- resolve_pool_settings(list())
    settings$public_snapshot <- "unused"
    settings$entries <- 3L
    expect_error(generate_configured_entries(NULL, NULL, pool_settings = settings), "two best-of-set")
    for (pair in pairs) {
        expect_length(pair, 2)
        expect_false(identical(pair[[1]], pair[[2]]))
        for (picks in pair) {
            expect_true(any(apply(outcomes, 1, function(row) all(games$teams[row] == picks))))
        }
    }
    expect_error(pool_option_pairs(games, outcomes, list(), starts, 71L, outcomes, 171L))
    file <- tempfile()
    writeLines("unapproved", file)
    expect_error(approved_public_field(file, 2026, games), "Unapproved")
})

test_that("pool explanations score legal switches and withhold impossible switches", {
    setup <- study_setup()
    g <- setup$games
    y <- setup$enumerated$outcomes
    fields <- option_fields(g, y, study_shares, 42L)
    base <- list(c(1L, 3L, 1L), c(2L, 3L, 3L))
    pair <- list(c(2L, 3L, 2L), c(1L, 3L, 3L))
    pairs <- lapply(fields, function(f) pair)
    evidence <- pool_evidence(g, base, pairs, y, fields, study_shares,
        function(a, b, round) c(.2, .4, .6, .8))
    expect_length(evidence$changes, 12)
    for (key in names(fields)) {
        field <- fields[[key]]
        size <- pool_option_sizes()[[key]]
        rows <- Filter(function(r) r$size == size, evidence$changes)
        expect_identical(rows[[1]]$linked, list(g$id[3]))
        expect_identical(rows[[2]]$linked, list(g$id[3]))
        expect_null(rows[[1]]$effect)
        expect_null(rows[[2]]$effect)
        expect_equal(rows[[3]]$entry, 2)
        expect_equal(rows[[3]]$effect$mean, .5)
        credit <- function(p) {
            scores <- cbind(pool_entry_scores(g, y, p), field$scores)
            won <- scores == apply(scores, 1, max)
            rowSums(won[, 1:2]) / rowSums(won)
        }
        delta <- credit(pair) - credit(list(pair[[1]], base[[2]]))
        expect_equal(rows[[3]]$effect$gain, mean(delta))
        expect_equal(rows[[3]]$effect$equal, sum(delta == 0))
        expect_equal(evidence$estimates[[as.character(size)]]$pool, mean(credit(pair)))
    }
    unchanged <- pool_evidence(g, base, lapply(fields, function(f) base), y, fields,
        study_shares, function(...) stop("unexpected forecast"))
    expect_length(unchanged$changes, 0)
})

test_that("reverting to an identical pair is not a legal switch", {
    setup <- study_setup()
    g <- setup$games
    y <- setup$enumerated$outcomes
    fields <- option_fields(g, y, study_shares, 42L)
    base <- list(c(1L, 3L, 3L), c(2L, 4L, 4L))
    pairs <- lapply(fields, function(f) list(c(2L, 3L, 3L), base[[1]]))
    rows <- pool_evidence(g, base, pairs, y, fields, study_shares, function(...) c(.4, .6))$changes
    expect_true(isTRUE(rows[[1]]$duplicate))
    expect_null(rows[[1]]$effect)
})

test_that("the family-and-friends pair is chosen against every agreed rival setting", {
    setup <- study_setup()
    games <- setup$games
    # Every setting sees the same eight tournaments, in blocks.
    outcomes <- setup$enumerated$outcomes[rep(rep(1:8, 25), 9), ]
    seen <- list()
    simulate <- simulate_opponent_scores
    testthat::local_mocked_bindings(simulate_opponent_scores = function(games, outcomes, types, mix, opponents, reuse,
                                                                       herd, distinct_champions, seed) {
        seen[[length(seen) + 1L]] <<- list(mix = mix, reuse = reuse, herd = herd, distinct = distinct_champions,
            opponents = opponents, rows = nrow(outcomes), seed = seed)
        simulate(games, outcomes, types, mix, opponents, reuse, herd, distinct_champions, seed)
    })
    field <- all_settings_field(games, outcomes, study_shares, 13L, 300L)
    expect_length(field$top, nrow(outcomes))
    expect_length(field$count, nrow(outcomes))
    scenarios <- approved_pool_scenarios()
    expect_length(seen, length(scenarios))
    for (i in seq_along(seen)) {
        expect_identical(seen[[i]]$reuse, scenarios[[i]]$reuse)
        expect_identical(seen[[i]]$herd, scenarios[[i]]$herd %||% 0)
        expect_identical(seen[[i]]$distinct, isTRUE(scenarios[[i]]$distinct_champions))
        expect_identical(seen[[i]]$mix, scenarios[[i]]$mix)
    }
    # Twelve rivals each time, equal blocks and a different seed per setting.
    expect_identical(unique(lapply(seen, `[`, c("opponents", "rows"))), list(list(opponents = 12L, rows = 200L)))
    expect_identical(vapply(seen, `[[`, integer(1), "seed"), 300:308)
    # Blocks keep tournament order: each block equals its setting simulated alone.
    last <- scenarios[[9]]
    alone <- nested_pool_fields(simulate(games, outcomes[1601:1800, ], pool_person_types(games, study_shares), last$mix,
        12L, last$reuse, 0, FALSE, 308L), c(pool = 13L))[[1]]
    expect_equal(field$top[1601:1800], alone$top)
    expect_equal(field$count[1601:1800], alone$count)
    expect_error(all_settings_field(games, outcomes[-1, ], study_shares, 13L, 300L), "equal blocks")
})
