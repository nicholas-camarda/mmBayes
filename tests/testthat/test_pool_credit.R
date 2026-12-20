# First-place credit for the #96 pool simulations. Expected values are worked by hand.
credit_weights <- c("First Four" = 0, R1 = 1, R2 = 3)

# Four teams, T1-T2 and T3-T4 in round one, winners meet for three points.
# Equal strengths make all eight outcomes equally likely.
credit_setup <- function(strength = stats::setNames(rep(0, 4), paste0("T", 1:4)), env = parent.frame()) {
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength), .env = env)
    tree <- annotated_tiny_tree(as.list(names(strength)), credit_weights)
    games <- flatten_bracket_games(tree, credit_weights)
    list(games = games, enumerated = enumerate_outcomes(games, strength))
}

one_row <- function(...) matrix(c(...), nrow = 1L)

test_that("the agreed rule splits first place across every tied bracket", {
    owners <- c("us", "us", "a", "a", "b", "b")
    # Our two brackets and one other tie: 2/3. Our two alone: 1.
    expect_equal(first_place_credit(one_row(9, 9, 9, 4, 1, 1), owners, "us"), 2 / 3)
    expect_equal(first_place_credit(one_row(9, 9, 8, 4, 1, 1), owners, "us"), 1)
    # One of ours on top alone still earns all of first place, never 2.
    expect_equal(first_place_credit(one_row(9, 2, 8, 4, 1, 1), owners, "us"), 1)
    # One of ours with both brackets of one person: 1/3, and that person gets 2/3.
    expect_equal(first_place_credit(one_row(9, 2, 9, 9, 1, 1), owners, "us"), 1 / 3)
    expect_equal(first_place_credit(one_row(9, 2, 9, 9, 1, 1), owners, "a"), 2 / 3)
    # Both of ours with one bracket from each of two opponents: 2/4.
    expect_equal(first_place_credit(one_row(9, 9, 9, 4, 9, 1), owners, "us"), 1 / 2)
    expect_equal(first_place_credit(one_row(5, 9, 9, 9, 9, 9), owners, "us"), 1 / 5)
    expect_equal(first_place_credit(one_row(5, 5, 9, 1, 1, 1), owners, "us"), 0)
    # All six tied.
    expect_equal(first_place_credit(one_row(rep(7, 6)), owners, "us"), 2 / 6)
})

test_that("credit sums to one per tournament across people and ignores labels and order", {
    owners <- rep(c("us", "a", "b", "c"), each = 2)
    scores <- withr::with_seed(1, matrix(sample(0:3, 400 * 8, replace = TRUE), nrow = 400))
    by_person <- vapply(unique(owners), function(p) first_place_credit(scores, owners, p), numeric(400))
    expect_equal(rowSums(by_person), rep(1, 400))
    expect_true(all(by_person[, "us"] >= 0 & by_person[, "us"] <= 1))
    # Unchanged control: shuffled columns, renamed people and reversed tournaments.
    shuffle <- c(5, 1, 8, 3, 2, 7, 6, 4)
    renamed <- c(us = "me", a = "x", b = "y", c = "z")[owners]
    expect_equal(first_place_credit(scores[, shuffle], renamed[shuffle], "me"), by_person[, "us"])
    expect_equal(first_place_credit(scores[400:1, ], owners, "us"), rev(by_person[, "us"]))
})

test_that("an opponent below the top in every tournament changes nothing", {
    owners <- rep(c("us", "a"), each = 2)
    scores <- matrix(c(9, 4, 9, 7,
        3, 8, 8, 1), nrow = 2L, byrow = TRUE)
    base <- first_place_credit(scores, owners, "us")
    expect_equal(base, c(1 / 2, 1 / 2))
    expect_equal(first_place_credit(cbind(scores, 0, 2), c(owners, "b", "b"), "us"), base)
    # The same opponent raised to the top in the second tournament takes a share.
    expect_equal(first_place_credit(cbind(scores, 0, c(2, 8)), c(owners, "b", "b"), "us"), c(1 / 2, 1 / 3))
})

test_that("a small enumerated tournament gives the hand-worked expected credit", {
    setup <- credit_setup()
    games <- setup$games
    enumerated <- setup$enumerated
    expect_equal(unname(enumerated$prob), rep(1 / 8, 8))
    # Picks are (T1-T2 winner, T3-T4 winner, champion); team ids follow T1..T4.
    ours_a <- c(1L, 3L, 1L)
    ours_b <- c(1L, 3L, 3L)
    copy_a <- c(1L, 3L, 1L) # an opponent identical to our first bracket
    upsets <- c(2L, 4L, 2L)
    scores <- pool_entry_scores(games, enumerated$outcomes, list(ours_a, ours_b, copy_a, upsets))
    owners <- c("us", "us", "a", "a")
    credit <- first_place_credit(scores, owners, "us")
    # Worked by hand for each of the eight outcomes (see the scores below).
    hand <- tibble::tribble(
        ~r1, ~r2, ~champion, ~a, ~b, ~copy, ~upsets, ~credit,
        1, 3, 1, 5, 2, 5, 0, 1 / 2, # our A ties its copy
        2, 3, 2, 1, 1, 1, 4, 0,
        1, 4, 1, 4, 1, 4, 1, 1 / 2,
        2, 4, 2, 0, 0, 0, 5, 0,
        1, 3, 3, 2, 5, 2, 0, 1, # our B alone
        2, 3, 3, 1, 4, 1, 1, 1,
        1, 4, 4, 1, 1, 1, 1, 1 / 2, # all four tie, both of ours included
        2, 4, 4, 0, 0, 0, 2, 0
    )
    expect_equal(unname(enumerated$outcomes), unname(as.matrix(hand[c("r1", "r2", "champion")])),
        ignore_attr = TRUE)
    expect_equal(unname(scores), unname(as.matrix(hand[c("a", "b", "copy", "upsets")])), ignore_attr = TRUE)
    expect_equal(credit, hand$credit)
    expect_equal(mean_best(credit, enumerated$prob), 3.5 / 8)
    expect_equal(mean_best(first_place_credit(scores, owners, "a"), enumerated$prob), 4.5 / 8)
})

test_that("multiplying every round's points by ten (ESPN's scale) leaves credit unchanged", {
    setup <- credit_setup(stats::setNames(c(1.2, -0.3, 0.4, 0.1), paste0("T", 1:4)))
    games <- setup$games
    outcomes <- setup$enumerated$outcomes
    entries <- list(c(1L, 3L, 1L), c(2L, 3L, 3L), c(1L, 4L, 4L), c(1L, 3L, 3L), c(2L, 4L, 2L), c(1L, 3L, 1L))
    owners <- rep(c("us", "a", "b"), each = 2)
    espn <- games
    espn$weight <- 10 * games$weight
    expect_equal(first_place_credit(pool_entry_scores(espn, outcomes, entries), owners, "us"),
        first_place_credit(pool_entry_scores(games, outcomes, entries), owners, "us"))
    expect_equal(pool_credit_plan()$round_points * 10,
        c("First Four" = 0, "Round of 64" = 10, "Round of 32" = 20, "Sweet 16" = 40, "Elite 8" = 80,
            "Final Four" = 160, Championship = 320))
    expect_equal(pool_credit_plan()$people * pool_credit_plan()$entries_per_person,
        c(small = 20L, medium = 100L, large = 1000L))
})

test_that("the opponent summary reproduces the full-pool credit at every agreed pool size", {
    for (people in pool_credit_plan()$people) {
        n <- 300L
        # Few distinct scores, so ties among us, opponents and both are common.
        scores <- withr::with_seed(people, matrix(sample(0:4, n * 2L * people, replace = TRUE), nrow = n))
        owners <- rep(c("us", paste0("p", seq_len(people - 1L))), each = 2L)
        full <- first_place_credit(scores, owners, "us")
        field <- pool_field_summary(scores[, -(1:2), drop = FALSE], owners[-(1:2)])
        expect_equal(summary_credit(scores[, 1:2, drop = FALSE], field), full, info = paste(people, "people"))
        expect_true(any(full > 0 & full < 1), info = paste(people, "people"))
    }
    # Both of ours tied at the opponents' top with three opponent entries: 2/5.
    field <- list(top = 7, count = 3)
    expect_equal(summary_credit(one_row(7, 7), field), 2 / 5)
    expect_equal(summary_credit(one_row(7, 6), field), 1 / 4)
    expect_equal(summary_credit(one_row(8, 8), field), 1)
    expect_equal(summary_credit(one_row(6, 6), field), 0)
})

test_that("expected credit and expected best score can prefer different pairs", {
    # T1 and T3 are favorites. Both opponents enter the expected-points-best
    # bracket twice, so the field is four identical chalk brackets.
    setup <- credit_setup(stats::setNames(c(1.5, 0, 1.0, 0), paste0("T", 1:4)))
    games <- setup$games
    enumerated <- setup$enumerated
    brackets <- lapply(seq_len(nrow(enumerated$outcomes)), function(i) enumerated$outcomes[i, ])
    chalk <- c(1L, 3L, 1L)
    expect_equal(which.max(vapply(brackets, function(p) expected_points_of_picks(games, p), numeric(1))), 1L)
    expect_identical(brackets[[1]], chalk)
    field_scores <- pool_entry_scores(games, enumerated$outcomes, rep(list(chalk), 4))
    field <- pool_field_summary(field_scores, c("a", "a", "b", "b"))
    pairs <- utils::combn(length(brackets), 2L, simplify = FALSE)
    value <- t(vapply(pairs, function(ij) {
        ours <- pool_entry_scores(games, enumerated$outcomes, brackets[ij])
        c(credit = mean_best(summary_credit(ours, field), enumerated$prob),
            best_score = expected_set_best(list(ours[, 1], ours[, 2]), enumerated$prob))
    }, numeric(2)))
    by_credit <- pairs[[which.max(value[, "credit"])]]
    by_score <- pairs[[which.max(value[, "best_score"])]]
    expect_false(1L %in% by_credit)
    expect_true(1L %in% by_score)
    # Cross-check both pairs on the full pool.
    full_credit <- function(ij) {
        scores <- cbind(pool_entry_scores(games, enumerated$outcomes, brackets[ij]), field_scores)
        mean_best(first_place_credit(scores, rep(c("us", "a", "b"), each = 2), "us"), enumerated$prob)
    }
    expect_equal(full_credit(by_credit), max(value[, "credit"]))
    expect_gt(full_credit(by_credit), full_credit(by_score) + 0.1)
})

test_that("invalid pools and score tables are refused", {
    scores <- one_row(9, 9, 9, 4)
    expect_error(first_place_credit(scores, c("us", "us", "a"), "us"), "one column per entry")
    expect_error(first_place_credit(c(9, 9, 9, 4), c("us", "us", "a", "a"), "us"), "one column per entry")
    expect_error(first_place_credit(scores[0, , drop = FALSE], c("us", "us", "a", "a"), "us"), "one row per tournament")
    expect_error(first_place_credit(one_row(9, NA, 9, 4), c("us", "us", "a", "a"), "us"), "finite whole points")
    expect_error(first_place_credit(one_row(9, 8.5, 9, 4), c("us", "us", "a", "a"), "us"), "finite whole points")
    expect_error(first_place_credit(scores, c("us", "us", NA, "a"), "us"), "needs a person")
    expect_error(first_place_credit(scores, c("us", "a", "a", "a"), "us"), "exactly 2 entries")
    expect_error(first_place_credit(scores, c("us", "us", "us", "a"), "us"), "exactly 2 entries")
    expect_error(first_place_credit(one_row(9, 9, 9, 4, 1), c("us", "us", "a", "a", "b"), "us"), "exactly 2 entries")
    expect_error(first_place_credit(scores, c("me", "me", "a", "a"), "us"), "Our entries are missing")
    expect_error(first_place_credit(one_row(9, 9), c("us", "us"), "us"), "at least one opponent")
    expect_error(pool_field_summary(one_row(9, 9, 9), c("a", "a", "b")), "exactly 2 entries")
    expect_error(summary_credit(one_row(9, 9, 9), list(top = 9, count = 1)), "one column per entry")
    expect_error(summary_credit(one_row(9, 9), list(top = c(9, 9), count = c(1, 1))), "same tournaments")
})

# Coherent hand-made shares for the four-team bracket: (T1-T2, T3-T4, final).
hand_shares <- list(c(0.7, 0.3), c(0.6, 0.4), c(0.5, 0.1, 0.3, 0.1))

test_that("public brackets have hand-worked probabilities and exact team-by-round shares", {
    setup <- credit_setup()
    games <- setup$games
    brackets <- setup$enumerated$outcomes
    # T1 champion (0.5), then T3 from the other side: (0.6 - 0.3) / (1 - 0.4) = 0.5.
    expect_equal(public_bracket_probability(games, hand_shares, c(1L, 3L, 1L)), 0.25)
    # T3 champion (0.3), then T2: (0.3 - 0.1) / (1 - 0.6) = 0.5.
    expect_equal(public_bracket_probability(games, hand_shares, c(2L, 3L, 3L)), 0.15)
    for (shares in list(hand_shares, games$win_prob)) {
        p <- apply(brackets, 1, function(pick) public_bracket_probability(games, shares, pick))
        expect_equal(sum(p), 1)
        for (g in seq_along(shares)) {
            rate <- vapply(games$eligible[[g]], function(team) sum(p[brackets[, g] == team]), numeric(1))
            expect_equal(rate, shares[[g]], tolerance = 1e-12)
        }
    }
    # An eight-team bracket with an Opening Round game, from the model's probabilities.
    strength <- withr::with_seed(3, stats::setNames(stats::rnorm(9, sd = 1), paste0("T", 1:9)))
    testthat::local_mocked_bindings(pairwise_win_draws = strength_draws(strength))
    slots <- c(list(c("T1", "T9")), as.list(paste0("T", 2:8)))
    big <- flatten_bracket_games(annotated_small_tree(slots, strength), small_weights)
    all_brackets <- enumerate_outcomes(big, strength)$outcomes
    p <- apply(all_brackets, 1, function(pick) public_bracket_probability(big, big$win_prob, pick))
    expect_equal(sum(p), 1)
    for (g in seq_along(big$round)) {
        rate <- vapply(big$eligible[[g]], function(team) sum(p[all_brackets[, g] == team]), numeric(1))
        expect_equal(unname(rate), big$win_prob[[g]], tolerance = 1e-12, info = paste("game", g))
    }
})

test_that("a person's two correlated entries are legal and both keep the public shares", {
    setup <- credit_setup()
    games <- setup$games
    people <- 40000L
    for (reuse in c(0, 0.7)) {
        entries <- draw_person_entries(games, hand_shares, people, reuse, seed = 7)
        both <- rbind(entries$first, entries$second)
        expect_true(all(apply(both, 1, function(pick) bracket_is_legal(games, pick))))
        for (g in seq_along(hand_shares)) {
            for (which in list(entries$first, entries$second, both)) {
                rate <- vapply(games$eligible[[g]], function(team) mean(which[, g] == team), numeric(1))
                # Within five binomial standard errors of each share.
                expect_true(all(abs(rate - hand_shares[[g]]) < 5 * sqrt(0.25 / nrow(which))), info = paste(reuse, g))
            }
        }
        same <- mean(entries$first[, 3] == entries$second[, 3])
        independent <- sum(hand_shares[[3]]^2)
        if (reuse == 0) expect_lt(abs(same - independent), 5 * sqrt(0.25 / people))
        if (reuse > 0) expect_gt(same, independent + 0.2)
    }
    identical_entries <- draw_person_entries(games, hand_shares, 200L, 1, seed = 8)
    expect_identical(identical_entries$first, identical_entries$second)
    expect_identical(draw_person_entries(games, hand_shares, 50L, 0.5, seed = 9),
        draw_person_entries(games, hand_shares, 50L, 0.5, seed = 9))
})

test_that("incoherent shares and bad draw settings are refused", {
    setup <- credit_setup()
    games <- setup$games
    u <- matrix(0.5, 2, 3)
    expect_error(draw_public_brackets(games, hand_shares[1:2], u), "one value per eligible team")
    expect_error(draw_public_brackets(games, list(c(0.7, 0.2), c(0.6, 0.4), c(0.5, 0.1, 0.3, 0.1)), u), "sum to one")
    expect_error(draw_public_brackets(games, list(c(1.1, -0.1), c(0.6, 0.4), c(0.5, 0.1, 0.3, 0.1)), u), "nonnegative")
    # T2 picked as champion in 40% but to win its first game in only 30%.
    expect_error(draw_public_brackets(games, list(c(0.7, 0.3), c(0.6, 0.4), c(0.3, 0.4, 0.2, 0.1)), u), "more often than its previous game")
    expect_error(draw_public_brackets(games, hand_shares, matrix(0.5, 2, 2)), "one column per game")
    expect_error(draw_public_brackets(games, hand_shares, matrix(1.5, 2, 3)), "one column per game")
    expect_error(draw_person_entries(games, hand_shares, 5L, 1.2, seed = 1), "between 0 and 1")
})
