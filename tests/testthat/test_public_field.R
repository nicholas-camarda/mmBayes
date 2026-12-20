test_that("published precision limits every adjustment including across rounds", {
    games <- list(left = c(0, 0, 1), right = c(0, 0, 2),
                  eligible = list(1:2, 3:4, 1:4))
    raw <- list(c(.501, .5), c(.4, .6), c(.501, .1, .2, .2))
    expect_error(check_pick_shares(games, raw), "sum to one")
    fixed <- reconcile_public_shares(games, raw, .0005)
    expect_equal(fixed[[1]], c(.5005, .4995))
    expect_lte(fixed[[3]][1], .5005 + 1e-12)
    expect_equal(vapply(fixed, sum, numeric(1)), rep(1, 3))
    expect_equal(reconcile_public_shares(games, fixed, .0005), fixed)
    expect_error(reconcile_public_shares(games, raw, .0001), "inconsistent")
})

test_that("the reader aligns shuffled rows and rejects incomplete fields", {
    path <- tempfile()
    dir.create(path)
    file <- file.path(path, "espn_pick_shares_combined_2012_2026.csv")
    teams <- paste0("Team", 1:64)
    rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
    games <- list(round = rep(rounds, 2^(5:0)), teams = teams,
                  left = c(rep(0, 32), seq(1, 61, 2)), right = c(rep(0, 32), seq(2, 62, 2)))
    games$eligible <- unlist(lapply(1:6, function(i) {
        unname(split(1:64, ceiling((1:64) / 2^i)))
    }), recursive = FALSE)
    rows <- data.frame(team = rev(teams), quality = "fixture", season = 2019,
                       R64_pct = rep(c(40, 60), 32), R32_pct = 25, S16_pct = 12.5,
                       E8_pct = 6.3, F4_pct = 3.1, NCG_pct = 1.6)
    write.csv(rows, file, row.names = FALSE)
    field <- read_public_field(path, 2019, games)
    expect_equal(field$shares[[1]], c(.6, .4))
    expect_equal(field$quality, "fixture")
    expect_equal(field$shares[[63]], rep(1/64, 64))
    write.csv(rows[-1, ], file, row.names = FALSE)
    expect_error(read_public_field(path, 2019, games))
    rows$team[1] <- rows$team[2]
    write.csv(rows, file, row.names = FALSE)
    expect_error(read_public_field(path, 2019, games))
})
