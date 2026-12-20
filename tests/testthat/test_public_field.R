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
    saveRDS(list(version = 1L, data = rows), file)
    snapshot <- file.path(path, paste0("espn-v1-", digest::digest(file = file, algo = "sha256"), ".rds"))
    expect_true(file.rename(file, snapshot))
    field <- read_public_field(snapshot, 2019, games)
    cat("changed", file = snapshot, append = TRUE)
    expect_error(read_public_field(snapshot, 2019, games), "checksum")
    expect_equal(field$shares[[1]], c(.6, .4))
    expect_equal(field$quality, "fixture")
    expect_equal(field$shares[[63]], rep(1/64, 64))
    rows$team[64] <- "Gardner-Webb"
    games$teams[1] <- "Gardner Webb"
    expect_equal(align_public_field(rows, 2019, games)$shares, field$shares)
    games$teams[1] <- "Gardner-Webb"
    expect_equal(align_public_field(rows, 2019, games)$shares, field$shares)
    games$teams[1] <- "Gardner"
    expect_error(align_public_field(rows, 2019, games))
    games$teams[1] <- "Gardner-Webb"
    expect_error(align_public_field(rows[-1, ], 2019, games))
    rows$team[1] <- rows$team[2]
    expect_error(align_public_field(rows, 2019, games))
})

test_that("snapshot creation rejects disagreement and preserves prior snapshots", {
    path <- tempfile()
    dir.create(path)
    dir.create(file.path(path, "mrchmadness_raw"))
    rows <- expand.grid(team = paste0("T", 1:64), season = c(2012:2019, 2021:2026),
                        stringsAsFactors = FALSE)
    rows$source <- rows$quality <- rows$capture_utc <- rows$source_url <- "fixture"
    cols <- c("R64_pct", "R32_pct", "S16_pct", "E8_pct", "F4_pct", "NCG_pct")
    for (i in 1:6) rows[[cols[i]]] <- round(100 / 2^i, 3)
    old <- rows[rows$season <= 2023, ]
    old$archive_url <- old$source_url
    write.csv(old, file.path(path, "espn_who_picked_whom_2012_2023.csv"), row.names = FALSE)
    combined <- file.path(path, "espn_pick_shares_combined_2012_2026.csv")
    write.csv(rows, combined, row.names = FALSE)
    raw <- data.frame(name = unique(rows$team))
    for (i in 1:6) raw[[paste0("round", i)]] <- 1 / 2^i
    for (year in 2024:2026) {
        key <- paste0("pred.pop.men.", year)
        assign(key, raw)
        save(list = key, file = file.path(path, "mrchmadness_raw", paste0(key, ".RData")))
    }
    snapshot <- build_public_snapshot(path)
    expect_identical(build_public_snapshot(path), snapshot)
    rows$R64_pct[1] <- 49
    write.csv(rows, combined, row.names = FALSE)
    expect_error(build_public_snapshot(path))
    rows$R64_pct[1] <- 50
    rows$R64_pct[nrow(rows)] <- 49
    write.csv(rows, combined, row.names = FALSE)
    expect_error(build_public_snapshot(path))
    expect_true(all(readRDS(snapshot)$data$R64_pct == 50))
})

test_that("resolved play-ins contribute certainty without admitting eliminated teams", {
    teams <- paste0("Team", 1:65)
    rows <- data.frame(team = teams[1:64], quality = "fixture", season = 2025,
                       R64_pct = 50, R32_pct = 25, S16_pct = 12.5,
                       E8_pct = 6.25, F4_pct = 3.125, NCG_pct = 1.5625)
    rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
    games <- list(round = c("First Four", rep(rounds, 2^(5:0))), teams = teams,
                  left = c(0, 1, rep(0, 31), seq(2, 62, 2)), right = c(rep(0, 33), seq(3, 63, 2)),
                  resolved = c(1L, integer(63)), left_team = c(65L, integer(63)),
                  right_team = c(1L, integer(63)))
    games$eligible <- c(list(1L), unlist(lapply(1:6, function(i) {
        unname(split(1:64, ceiling((1:64) / 2^i)))
    }), recursive = FALSE))
    field <- align_public_field(rows, 2025, games)
    expect_equal(field$shares[[1]], 1)
    expect_equal(field$shares[[2]], c(.5, .5))
    expect_error(align_public_field(rbind(rows, transform(rows[1, ], team = teams[65])), 2025, games))
    games$weight <- unname(default_round_weights()[games$round])
    first <- draw_public_brackets(games, field$shares, matrix(.001, 2, 64))
    second <- draw_public_brackets(games, field$shares, matrix(.999, 2, 64))
    expect_true(all(first[, 1] == 1L & second[, 1] == 1L))
    expect_false(any(c(first, second) == 65L))
    expect_true(all(first[, -1] != second[, -1]))
    expect_equal(entry_overlap(games, first, second)$picks, 0)
    testthat::local_mocked_bindings(entry_pair_from_uniforms = function(...) list(first = first, second = second))
    sim <- simulate_opponent_scores(games, first, list(public = field$shares),
                                    opponents = 1L, reuse = 0, seed = 91L)
    expect_equal(sim$overlap$picks, 0)
    expect_equal(sim$scores, cbind(c(192L, 192L), c(0L, 0L)))
    expect_equal(pool_entry_scores(games, first, list(first[1, ], second[1, ])), sim$scores)
    rows$season <- 2019
    expect_equal(align_public_field(rows, 2019, games)$shares[[1]], 1)
    rows$season <- 2025
    games$resolved[1] <- 0L
    expect_error(align_public_field(rows, 2025, games))
    games$resolved[1] <- 65L
    expect_error(align_public_field(rows, 2025, games))
})
