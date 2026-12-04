#' Download the NCAA's published men's tournament bracket
#'
#' @param year Tournament year. The NCAA feed calls the preceding calendar
#'   year the season year.
#' @return A validated field with the national semifinal entry for each region.
#' @keywords internal
read_official_tournament_roster <- function(year) {
    url <- "https://sdataprod.ncaa.com/"
    query_id <- "e82cdc0123316d8c935d4a0df8d2de02635685a1a416fa2ade10587df0fcb269"
    response <- httr::GET(url, query = list(
        variables = jsonlite::toJSON(list(seasonYear = as.integer(year) - 1L), auto_unbox = TRUE),
        extensions = jsonlite::toJSON(list(persistedQuery = list(version = 1L, sha256Hash = query_id)), auto_unbox = TRUE)
    ), httr::timeout(30))
    httr::stop_for_status(response, task = sprintf("download the official %s NCAA bracket", year))
    body <- httr::content(response, as = "text", encoding = "UTF-8")
    roster <- parse_official_tournament_bracket(jsonlite::fromJSON(body, simplifyVector = FALSE), year)
    logger::log_info("Read official NCAA bracket for {year} from {url} ({nrow(roster)} teams)")
    roster
}

#' Read the tournament field from the NCAA's contest graph
#'
#' @param payload Parsed JSON from the NCAA's published official bracket feed.
#' @param year Tournament year expected in the response.
#' @return The original field, including both entrants in each opening game,
#'   with each region's side of the national semifinal.
#' @keywords internal
parse_official_tournament_bracket <- function(payload, year) {
    invalid <- function(detail) {
        stop_with_message(sprintf("Official %s NCAA bracket: %s", year, detail))
    }
    contests <- payload$data$mmlContests
    if (length(payload$errors) > 0L) {
        invalid("the provider returned an error")
    }
    if (length(contests) == 0L) {
        stop(errorCondition(sprintf("Official %s NCAA bracket: the feed has no published contests", year),
            class = "tournament_field_unpublished"))
    }

    games <- purrr::map_dfr(contests, function(game) {
        tibble::tibble(
            id = game$bracketId %||% NA_integer_,
            date = game$startDate %||% NA_character_,
            round = game$round$roundNumber %||% NA_integer_,
            region = stringr::str_to_title(trimws(game$region$title %||% "")),
            next_id = game$victorBracketPositionId %||% NA_integer_,
            next_side = tolower(game$victorGamePosition %||% ""),
            teams = list(game$teams)
        )
    })
    dates <- games$date[!is.na(games$date) & nzchar(games$date)]
    if (length(dates) == 0L || any(!endsWith(dates, paste0("/", year)))) {
        invalid("game dates do not confirm the requested tournament year")
    }

    expected_rounds <- c(expected_play_in_games(year), 32L, 16L, 8L, 4L, 2L, 1L)
    if (anyNA(games$id) || anyDuplicated(games$id) || anyNA(games$round) ||
        !all(games$round %in% seq_along(expected_rounds)) ||
        !all(tabulate(games$round, nbins = length(expected_rounds)) == expected_rounds)) {
        invalid("game IDs or round counts are incomplete or invalid")
    }
    side <- c("top", "bottom")
    next_games <- match(games$next_id, games$id)
    feeders <- games$round < 7L
    if (anyNA(next_games[feeders]) || any(games$round[next_games[feeders]] != games$round[feeders] + 1L) ||
        !all(games$next_side[feeders] %in% side) ||
        anyDuplicated(games[feeders, c("next_id", "next_side")]) ||
        !is.na(games$next_id[!feeders])) {
        invalid("games have missing or conflicting advancement links")
    }

    regional <- games$round >= 2L & games$round <= 5L
    region_names <- bracket_region_levels()
    counts <- table(factor(games$region[regional], levels = region_names), games$round[regional])
    if (!all(games$region[regional] %in% region_names) ||
        !all(counts == matrix(rep(c(8L, 4L, 2L, 1L), each = length(region_names)), nrow = length(region_names))) ||
        any(games$region[next_games[games$round %in% 2:4]] != games$region[games$round %in% 2:4])) {
        invalid("the regional brackets are incomplete or link across regions")
    }

    semifinalists <- games[games$round == 5L, ]
    semifinals <- match(games$next_side[match(semifinalists$next_id, games$id)], side)
    semifinal_entry <- stats::setNames(paste(semifinals, semifinalists$next_side, sep = "-"), semifinalists$region)

    first_round <- games[games$round == 2L, ]
    opening_round <- games[games$round == 1L, ]
    seeds <- standard_bracket_order()
    roster <- purrr::map_dfr(seq_len(nrow(first_round)), function(index) {
        game <- first_round[index, ]
        main_teams <- read_official_bracket_teams(game$teams[[1]])
        if (nrow(main_teams) != 2L || !setequal(main_teams$side, side)) {
            invalid(sprintf("first-round game %s has invalid team sides", game$id))
        }
        main_teams <- main_teams[match(side, main_teams$side), ]
        teams <- purrr::map(side, function(entry_side) {
            main_team <- main_teams[main_teams$side == entry_side, ]
            feeder <- opening_round[opening_round$next_id == game$id & opening_round$next_side == entry_side, ]
            if (nrow(feeder) == 0L) {
                return(main_team)
            }
            entrants <- read_official_bracket_teams(feeder$teams[[1]])
            if (nrow(entrants) != 2L || !setequal(entrants$side, side) || anyNA(entrants$Seed) ||
                dplyr::n_distinct(entrants$Seed) != 1L ||
                (!is.na(main_team$Seed) && main_team$Seed != entrants$Seed[[1]]) ||
                (!is.na(main_team$Team) && !normalize_team_key(main_team$Team) %in% normalize_team_key(entrants$Team))) {
                invalid(sprintf("Opening Round game %s conflicts with its first-round slot", feeder$id))
            }
            entrants
        })
        first_seeds <- vapply(teams, function(x) x$Seed[[1]], integer(1))
        order_index <- match(first_seeds, seeds)
        if (anyNA(order_index) || anyDuplicated(order_index) ||
            ceiling(order_index[[1]] / 2) != ceiling(order_index[[2]] / 2)) {
            invalid(sprintf("first-round game %s has incompatible seeds", game$id))
        }
        dplyr::bind_rows(teams) %>%
            dplyr::transmute(Year = as.character(year), Team, Seed, Region = game$region,
                Conf = NA_character_, semifinal_entry = unname(semifinal_entry[game$region]),
                first_game = game$id, first_slot = ceiling(order_index[[1]] / 2))
    })

    slots <- dplyr::count(roster, Region, Seed)
    if (nrow(roster) != tournament_field_size(year) || anyNA(roster$Team) ||
        any(!nzchar(roster$Team)) || anyDuplicated(normalize_team_key(roster$Team)) ||
        nrow(slots) != 64L || sum(slots$n == 2L) != expected_play_in_games(year)) {
        invalid("team count, uniqueness or Opening Round slots do not match the published format")
    }
    first_games <- dplyr::distinct(roster, first_game, first_slot)
    positions <- first_games$first_slot[match(first_round$id, first_games$first_game)]
    for (round in 2:4) {
        source <- games[games$round == round, ]
        target <- games[games$round == round + 1L, ]
        # The seed order defines the same pairs at each regional level.
        target_positions <- split(positions, source$next_id)
        if (!all(vapply(target_positions, function(pair) {
            length(pair) == 2L && length(unique(pair)) == 2L && length(unique(ceiling(pair / 2))) == 1L
        }, logical(1)))) {
            invalid("regional advancement links conflict with the main-bracket seed order")
        }
        positions <- ceiling(vapply(target_positions[as.character(target$id)], min, numeric(1)) / 2)
    }
    validate_tournament_roster(dplyr::select(roster, -first_game, -first_slot))
}

#' Read team identities, seed and position from one published contest
#'
#' @param teams List of the NCAA contest's team slots.
#' @return A table with the name, seed and side of each slot.
#' @keywords internal
read_official_bracket_teams <- function(teams) {
    purrr::map_dfr(teams, function(team) {
        tibble::tibble(
            Team = if (!is.null(team$ncaaOrgId)) canonicalize_team_name(team$nameShort %||% NA_character_) else NA_character_,
            Seed = as.integer(team$seed %||% NA_integer_),
            side = c("bottom", "top")[match(team$isTop %||% NA, c(FALSE, TRUE))]
        )
    })
}
