test_that("archive spreads are read from the favorite's row and oriented to the first team", {
    season <- data.frame(
        Date = c("315", "315", "316", "316", "1120", "1120"),
        Team = c("Alpha", "Beta", "Gamma", "Delta", "Early", "Game"),
        Final = c("70", "75", "80", "60", "50", "60"),
        Open = c("140", "5", "3", "138", "pk", "130"),
        Close = c("141.5", "6.5", "4", "139", "pk", "131"),
        stringsAsFactors = FALSE
    )
    parsed <- parse_sbr_season(season, 2016L)
    # November games are dropped; only March and April count.
    expect_equal(nrow(parsed), 2L)
    # Beta (second row) is the 6.5-point favorite: Alpha's view is +6.5.
    expect_equal(parsed$close_t1[[1]], 6.5)
    expect_equal(parsed$open_t1[[1]], 5)
    # Gamma (first row) is the 4-point favorite: Gamma's view is -4.
    expect_equal(parsed$close_t1[[2]], -4)
    expect_error(parse_sbr_season(season[1:5, ], 2016L), "odd number of rows")
})

test_that("ESPN lines use sportsbooks only and are the median from the home view", {
    path <- tempfile(fileext = ".json")
    book <- function(name, spread, open) {
        list(provider = list(name = name), spread = spread, homeTeamOdds = list(open = list(pointSpread = list(american = open))))
    }
    jsonlite::write_json(list(items = list(
        book("DraftKings", -6, "-5"),
        book("MGM", -7, "PK"),
        book("Caesars", -6.5, "-5.5"),
        book("numberfire", 3, "3"),
        book("teamrankings", 4, "4"),
        book("ESPN BET - Live Odds", 10, "10")
    )), path, auto_unbox = TRUE)
    lines <- read_espn_game_lines(path)
    expect_equal(lines$close_home, -6.5)
    expect_equal(lines$open_home, -5)
    expect_equal(lines$books, 3L)

    empty <- tempfile(fileext = ".json")
    writeLines('{"count":0,"items":[]}', empty)
    expect_true(is.na(read_espn_game_lines(empty)$close_home))
})

test_that("lines match games by score and names, in either team order", {
    results <- tibble::tibble(
        key = 1:2, Year = 2016L,
        teamA = c("Saint Mary's", "North Carolina"), teamB = c("Middle Tennessee", "Kansas"),
        teamA_score = c(60, 80), teamB_score = c(66, 70)
    )
    lines <- tibble::tibble(
        Year = 2016L,
        t1 = c("MiddleTennState", "NorthCarolina", "Kansas St"),
        t2 = c("StMarys", "Kansas", "Iowa"),
        s1 = c(66, 80, 66), s2 = c(60, 70, 60)
    )
    matched <- match_lines_by_score(results, lines, "t1", "t2", "s1", "s2")
    expect_equal(sort(matched$key), 1:2)
    expect_false(matched$first_is_a[matched$key == 1])
    expect_true(matched$first_is_a[matched$key == 2])
    # Names that match but scores that point the other way are rejected.
    swapped <- lines[2, ] %>% dplyr::mutate(s1 = 70, s2 = 80)
    expect_equal(nrow(match_lines_by_score(results, swapped, "t1", "t2", "s1", "s2")), 0L)
})

test_that("sources combine archive first, then ESPN, then the GitHub set, with disagreements flagged", {
    lines <- tibble::tibble(
        sbr_close = c(-3, NA, NA, NA),
        espn_close = c(-4, -2, NA, 5),
        zach_close = c(-3.5, -2.5, 7, 1),
        sbr_open = c(-2.5, NA, NA, NA),
        espn_open = c(-3, -1.5, NA, 4)
    )
    combined <- combine_line_sources(lines)
    expect_equal(combined$close_spread, c(-3, -2, 7, 5))
    expect_equal(combined$close_source, c("sbr", "espn", "zachmayer", "espn"))
    expect_equal(combined$open_spread, c(-2.5, -1.5, NA, 4))
    expect_equal(combined$sources_disagree, c(FALSE, FALSE, FALSE, TRUE))
})

test_that("a team's market adjustment comes from its first game and is antisymmetric", {
    games <- tibble::tibble(
        Year = 2016L,
        round = c("First Four", "Round of 64", "Round of 64", "Round of 32"),
        teamA = c("PlayIn", "PlayIn", "Gamma", "Gamma"),
        teamB = c("Other", "Beta", "Delta", "PlayIn"),
        p_model = c(0.5, 0.2, 0.6, 0.6),
        p_market = stats::plogis(c(1, -3, 0.405465, 2))
    )
    adj <- first_game_market_adjustments(games)
    get <- function(team) adj$market_adj[adj$team == team]
    # PlayIn's adjustment comes from its Opening Round game, not the first round.
    expect_equal(get("PlayIn"), (1 - 0) / 2)
    expect_equal(get("Other"), -(1 - 0) / 2)
    # In a first-round game the two adjustments differ by the whole logit gap.
    expect_equal(get("Gamma") - get("Delta"), stats::qlogis(games$p_market[3]) - stats::qlogis(0.6))
    expect_equal(nrow(adj), 5L)
})

test_that("spreads attach to matchups in each matchup's own team order", {
    matchups <- tibble::tibble(Year = c("2016", "2016"), round = "Round of 64", teamA = c("Alpha", "Delta"), teamB = c("Beta", "Gamma"))
    lines <- tibble::tibble(Year = 2016L, round = "Round of 64", teamA = c("Alpha", "Gamma"), teamB = c("Beta", "Delta"), close_spread = c(-4, 6))
    attached <- attach_spreads(matchups, lines)
    expect_equal(attached$spread, c(-4, -6))
})

test_that("the market test fits forward in time and gives a team with no first game no adjustment", {
    set.seed(11)
    make_year <- function(year) {
        teams <- paste0("T", year, "_", 1:8)
        strength <- stats::rnorm(8)
        r64 <- tibble::tibble(Year = year, round = "Round of 64", teamA = teams[c(1, 3, 5, 7)], teamB = teams[c(2, 4, 6, 8)])
        r32 <- tibble::tibble(Year = year, round = "Round of 32", teamA = teams[c(1, 5)], teamB = teams[c(3, 7)])
        dplyr::bind_rows(r64, r32) %>%
            dplyr::mutate(
                gap = strength[match(teamA, teams)] - strength[match(teamB, teams)],
                barthag_logit_diff = gap + stats::rnorm(dplyr::n(), sd = 0.5),
                spread = -6 * gap,
                actual_outcome = as.numeric(stats::runif(dplyr::n()) < stats::plogis(gap))
            )
    }
    matchups <- purrr::map_dfr(2008:2017, make_year)
    # A no-contest: the first team of 2016's first game advanced without playing.
    matchups <- matchups %>% dplyr::filter(!(Year == 2016 & round == "Round of 64" & teamA == "T2016_1"))
    results <- evaluate_market_adjustment(matchups, c(2016L, 2017L))
    expect_equal(nrow(results), 6L)
    expect_setequal(results$model, c("barthag", "barthag_market", "market_only"))
    market <- results %>% dplyr::filter(model == "market_only")
    expect_true(all(is.na(market$log_loss)))
    expect_true(all(is.finite(market$first_round_log_loss)))
    expect_match(results$teams_without_first_game[results$holdout_year == 2016][[1]], "T2016_1 2016")
    expect_true(all(results$spread_slope > 0))
    both <- results %>% dplyr::filter(model != "market_only")
    expect_true(all(is.finite(both$log_loss)))
    expect_equal(unique(both$games), c(5, 6))
})
