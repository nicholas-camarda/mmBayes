#' Make a synthetic NCAA contest graph with unresolved opening winners
#'
#' @param field A fixture team table for the requested year.
#' @param year Tournament year to publish in the game dates.
#' @return A parsed response in the form sent by the official feed.
#' @keywords internal
make_official_bracket_fixture <- function(field, year = 2027L) {
    round_order <- standard_bracket_order()
    sections <- c("West", "Midwest", "East", "South")
    sides <- c("Top", "Bottom")
    date <- sprintf("03/17/%s", year)
    create_game <- function(round, region, id, next_id, next_side, teams = list()) {
        list(
            bracketId = id, startDate = date, round = list(roundNumber = round),
            region = list(title = region), victorBracketPositionId = next_id,
            victorGamePosition = next_side, teams = teams
        )
    }
    entrants <- function(rows) {
        lapply(seq_len(nrow(rows)), function(i) list(
            ncaaOrgId = match(rows$Team[[i]], field$Team), nameShort = rows$Team[[i]],
            seed = rows$Seed[[i]], isTop = i == 1L
        ))
    }
    games <- list()
    for (section in seq_along(sections)) {
        region <- sections[[section]]
        regional <- field[field$Region == region, ]
        for (game_index in 1:8) {
            game_id <- 200L + 8L * (section - 1L) + game_index
            teams <- vector("list", 2L)
            for (team_side in 1:2) {
                seed <- round_order[[2L * (game_index - 1L) + team_side]]
                slot <- regional[regional$Seed == seed, ]
                if (nrow(slot) == 2L) {
                    games[[length(games) + 1L]] <- create_game(1L, "", 100L + length(games), game_id,
                        sides[[team_side]], entrants(slot))
                    teams[[team_side]] <- list(isTop = team_side == 1L)
                } else {
                    teams[[team_side]] <- entrants(slot)[[1L]]
                    teams[[team_side]]$isTop <- team_side == 1L
                }
            }
            games[[length(games) + 1L]] <- create_game(2L, region, game_id,
                300L + 4L * (section - 1L) + ceiling(game_index / 2), sides[[(game_index - 1L) %% 2L + 1L]], teams)
        }
        for (round in 3:5) {
            games_per_region <- 2^(5L - round)
            for (slot in seq_len(games_per_region)) {
                step <- games_per_region * (section - 1L) + slot
                games[[length(games) + 1L]] <- create_game(round, region, 100L * round + step,
                    100L * (round + 1L) + ceiling(step / 2), sides[[(step - 1L) %% 2L + 1L]])
            }
        }
    }
    games[[length(games) + 1L]] <- create_game(6L, "", 601L, 701L, "Top")
    games[[length(games) + 1L]] <- create_game(6L, "", 602L, 701L, "Bottom")
    games[[length(games) + 1L]] <- create_game(7L, "", 701L, NULL, NULL)
    list(data = list(mmlContests = games))
}

test_that("the official bracket delivers 76 teams and national slots before games are played", {
    field <- make_fixture_team_features(current_year = 2027L, history_years = integer())
    source <- make_official_bracket_fixture(field)
    testthat::local_mocked_bindings(GET = function(url, query, ...) {
        expect_identical(jsonlite::fromJSON(query$variables)$seasonYear, 2026L)
        structure(list(
            status_code = 200L, headers = list(`content-type` = "application/json"),
            content = charToRaw(jsonlite::toJSON(source, auto_unbox = TRUE, null = "null")),
            url = url
        ), class = "response")
    }, .package = "httr")

    roster <- scrape_tournament_roster(2027L)
    expect_setequal(paste(roster$Team, roster$Region, roster$Seed), paste(field$Team, field$Region, field$Seed))
    expect_equal(sum(dplyr::count(roster, Region, Seed)$n == 2L), 12L)

    teams <- build_team_feature_dataset(make_fixture_bart_ratings(field), roster)
    workbook <- withr::local_tempfile(fileext = ".xlsx")
    writexl::write_xlsx(teams, workbook)
    teams <- normalize_team_features(read_table_file(workbook))
    expect_identical(final_four_pairing(2027L, teams), list(c("West", "Midwest"), c("East", "South")))
    expect_type(build_bracket_tree(teams, 2027L), "list")

    champions <- teams[teams$Seed == 1L, ]
    matchups <- tibble::tibble(round = "Final Four", region = "National",
        teamA = champions$Team[match(c("West", "East"), champions$Region)],
        teamB = champions$Team[match(c("Midwest", "South"), champions$Region)],
        teamA_seed = 1L, teamB_seed = 1L)
    expect_identical(bracket_game_indices(matchups, teams, 2027L), c(1L, 2L))
})

test_that("official bracket ingestion rejects an unpublished or contradictory bracket", {
    teams <- make_fixture_team_features(current_year = 2027L, history_years = integer())
    source <- make_official_bracket_fixture(teams)
    expect_error(parse_official_tournament_bracket(list(data = list(mmlContests = list())), 2027L),
        "no published contests")
    expect_error(parse_official_tournament_bracket(source, 2026L), "requested tournament year")
    matching_ids <- vapply(source$data$mmlContests, function(game) game$bracketId, numeric(1))
    source$data$mmlContests[[match(502L, matching_ids)]]$victorGamePosition <- "Top"
    expect_error(parse_official_tournament_bracket(source, 2027L), "conflicting advancement links")
})
