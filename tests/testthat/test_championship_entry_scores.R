test_that("copy-ready championship scores preserve the combined forecast and the chosen winner", {
    history <- tibble::tibble(Year = c("2025", "2026", "2027", "2026"),
        round = c("Championship", "Championship", "Championship", "Final Four"),
        teamA_score = c(81L, 69L, 150L, 90L), teamB_score = c(69L, 75L, 60L, 60L))
    total <- c(149L, 150L, 1L)
    scores <- split_championship_total(total, history, 2027L)
    expect_identical(scores$winner_score, c(79L, 79L, 1L))
    expect_identical(scores$runner_up_score, c(70L, 71L, 0L))
    expect_identical(scores$winner_score + scores$runner_up_score, total)
    expect_true(all(scores$winner_score > scores$runner_up_score))
    expect_identical(split_championship_total(0L, history, 2027L),
        tibble::tibble(winner_score = NA_integer_, runner_up_score = NA_integer_))
    expect_error(split_championship_total(total, history[3, ], 2027L), "scored historical finals")
})
