#' Live ESPN pick percentages for the pool strategies (#114)
#'
#' The Selection Week job collects these while entries are open. A capture is
#' kept only when it passes every check here, so the last kept capture is
#' always usable. The official release never reads it.

#' Read one public ESPN JSON or HTML resource
#' @param url Address to read.
#' @return Response body as text.
#' @keywords internal
read_espn_text <- function(url) {
    response <- httr::GET(url, httr::timeout(10))
    httr::stop_for_status(response, task = "read ESPN's public pick data")
    httr::content(response, as = "text", encoding = "UTF-8")
}

#' Collect the current pick percentages for every bracket slot
#' @param year Tournament year.
#' @param clock Function providing the current instant.
#' @param read Function returning the text at a URL.
#' @return A capture from [parse_public_picks()], or `NULL` before the year's
#'   challenge is published.
#' @keywords internal
collect_public_picks <- function(year, clock = Sys.time, read = read_espn_text) {
    page <- read(sprintf("https://fantasy.espn.com/games/tournament-challenge-bracket-%s/howtoplay", year))
    challenge <- parse_espn_challenge(page, year)
    if (is.null(challenge)) return(NULL)
    rounds <- lapply(1:6, function(round) {
        filter <- sprintf('{"filterPropositionScoringPeriodIds":{"value":[%d]}}', round)
        jsonlite::fromJSON(read(sprintf(
            "https://gambit-api.fantasy.espn.com/apis/v1/propositions?challengeId=%d&filter=%s",
            as.integer(challenge$id), utils::URLencode(filter, reserved = TRUE))), simplifyVector = FALSE)
    })
    parse_public_picks(challenge, rounds, year, clock())
}

#' Check and tabulate ESPN's six rounds of pick percentages
#'
#' Slots are identified by region and seed, which ESPN and the official bracket
#' share. Team names are kept for a separate agreement check.
#'
#' @param challenge Challenge record from [parse_espn_challenge()].
#' @param rounds Six lists of ESPN propositions, in round order.
#' @param year Tournament year.
#' @param captured_at Time the percentages were read.
#' @return A list with `year`, `captured_at`, `lock`, `brackets` (fewest picks in
#'   any game) and `slots`: 64 rows with `region`, `seed`, `team` and one share
#'   per round.
#' @keywords internal
parse_public_picks <- function(challenge, rounds, year, captured_at) {
    refuse <- function(detail) stop_with_message(paste("ESPN pick percentages were rejected:", detail))
    regions <- unlist(challenge$settings$regionNames)
    lock <- challenge$propositionLockDate
    if (length(rounds) != 6L || !setequal(toupper(regions), toupper(bracket_region_levels())) ||
        !is.numeric(lock) || length(lock) != 1L) {
        refuse("the challenge format changed")
    }
    tables <- lapply(1:6, function(round) {
        games <- rounds[[round]]
        if (length(games) != 2^(6 - round)) refuse(sprintf("round %d is incomplete", round))
        dplyr::bind_rows(lapply(seq_along(games), function(index) {
            game <- games[[index]]
            if (!identical(as.integer(game$scoringPeriodId), round) || !isTRUE(game$lockDate == lock)) {
                refuse(sprintf("round %d has a different round or lock time", round))
            }
            rows <- dplyr::bind_rows(lapply(game$possibleOutcomes, function(team) {
                counter <- team$choiceCounters
                region <- regions[as.character(team$regionId %||% "")]
                if (length(counter) != 1L || is.na(region) || is.null(team$regionSeed) || is.null(team$name)) {
                    refuse(sprintf("round %d has an unreadable team", round))
                }
                tibble::tibble(region = tools::toTitleCase(tolower(region)), seed = as.integer(team$regionSeed),
                    team = team$name, count = as.numeric(counter[[1]]$count), share = as.numeric(counter[[1]]$percentage))
            }))
            if (nrow(rows) != 2^round || anyNA(rows) || any(rows$share < 0 | rows$share > 1) ||
                abs(sum(rows$share) - 1) > 1e-6) {
                refuse(sprintf("a round %d game does not add up", round))
            }
            dplyr::mutate(rows, game = index, brackets = sum(count))
        }))
    })
    key <- function(x) paste(x$region, x$seed, x$team)
    slots <- tables[[1]][c("region", "seed", "team")]
    if (anyDuplicated(slots[c("region", "seed")]) || !all(slots$seed %in% 1:16)) refuse("bracket slots repeat")
    for (round in 1:6) {
        if (!setequal(key(tables[[round]]), key(slots))) refuse(sprintf("round %d lists different teams", round))
    }
    shares <- tryCatch(link_public_rounds(lapply(tables, function(rows) {
        split(data.frame(slot = match(key(rows), key(slots)), share = rows$share), rows$game)
    })), error = function(problem) refuse(paste("its rounds disagree,", conditionMessage(problem))))
    slots[paste0("round_", 1:6)] <- as.data.frame(shares)
    brackets <- min(vapply(tables, function(rows) min(rows$brackets), numeric(1)))
    # Early percentages from a few entries say little about the field.
    if (brackets < 100000) refuse("too few brackets have been entered")
    list(year = as.integer(year), captured_at = captured_at,
        lock = as.POSIXct(lock / 1000, origin = "1970-01-01", tz = "UTC"), brackets = brackets, slots = slots)
}

#' Reconcile six rounds of shares through ESPN's own bracket
#'
#' ESPN's rounds are read seconds apart while entries arrive, so a team can
#' appear slightly more often in a later round. Shares may move by at most a
#' tenth of a point. A larger conflict, such as one round from an old copy,
#' stops here, before the capture could replace a good one.
#'
#' @param rounds For each round, a list of games holding `slot` and `share`.
#' @return A 64 x 6 matrix of shares by slot and round.
#' @keywords internal
link_public_rounds <- function(rounds) {
    nodes <- unlist(lapply(1:6, function(round) lapply(rounds[[round]], function(game) {
        list(round = round, slot = game$slot, share = game$share)
    })), recursive = FALSE)
    level <- vapply(nodes, `[[`, numeric(1), "round")
    children <- lapply(nodes, function(node) {
        if (node$round == 1L) return(c(0L, 0L))
        fed <- which(level == node$round - 1L)
        fed <- fed[vapply(nodes[fed], function(child) all(child$slot %in% node$slot), logical(1))]
        if (length(fed) != 2L) stop("its games do not link into one bracket")
        fed
    })
    games <- list(eligible = lapply(nodes, `[[`, "slot"), left = vapply(children, `[[`, integer(1), 1L),
        right = vapply(children, `[[`, integer(1), 2L))
    fitted <- reconcile_public_shares(games, lapply(nodes, `[[`, "share"), 0.001)
    shares <- matrix(NA_real_, 64L, 6L)
    for (i in seq_along(nodes)) shares[nodes[[i]]$slot, nodes[[i]]$round] <- fitted[[i]]
    shares
}

#' Require ESPN's slots to describe the official field
#'
#' Region and seed place each team. At least three quarters of the settled names
#' in every region must also agree, so swapped regions or a different season
#' cannot pass, while one unfamiliar nickname does not block a late-night run.
#' Opening Round slots are placed by region and seed alone, because ESPN may
#' show either team or both.
#'
#' @param capture Capture from [parse_public_picks()].
#' @param roster Official field with `Team`, `Region` and `Seed`.
#' @return `capture`, invisibly.
#' @keywords internal
check_public_slots <- function(capture, roster) {
    slot <- function(region, seed) paste(region, as.integer(seed))
    official <- slot(roster$Region, roster$Seed)
    listed <- slot(capture$slots$region, capture$slots$seed)
    settled <- roster[!official %in% official[duplicated(official)], ]
    key <- function(x) normalize_team_key(public_team_names(x))
    agrees <- key(settled$Team) == key(capture$slots$team[match(slot(settled$Region, settled$Seed), listed)])
    by_region <- tapply(agrees, settled$Region, mean)
    if (!setequal(official, listed) || anyNA(agrees) || length(by_region) != 4L || any(by_region < 0.75)) {
        stop_with_message("ESPN pick percentages were rejected: the teams do not match the official field")
    }
    if (!all(agrees)) logger::log_warn("ESPN names matched by slot: {paste(settled$Team[!agrees], collapse = ', ')}")
    invisible(capture)
}

#' Pick shares for every game of a resolved field
#' @param capture Capture from [parse_public_picks()].
#' @param roster Official field with `Team`, `Region` and `Seed`.
#' @param games Games from [flatten_bracket_games()] with Opening Round winners known.
#' @return Shares aligned with `games$eligible`.
#' @keywords internal
live_public_shares <- function(capture, roster, games) {
    check_public_slots(capture, roster)
    opening <- games$round == "First Four"
    if (any(games$resolved[opening] <= 0L)) stop_with_message("Pool strategies need every Opening Round winner")
    teams <- roster[match(games$teams, roster$Team), ]
    row <- match(paste(teams$Region, as.integer(teams$Seed)), paste(capture$slots$region, capture$slots$seed))
    rounds <- setdiff(round_levels(), "First Four")
    shares <- lapply(seq_along(games$round), function(g) {
        if (opening[[g]]) return(1)
        capture$slots[[paste0("round_", match(games$round[[g]], rounds))]][row[games$eligible[[g]]]]
    })
    check_pick_shares(games, shares)
    shares
}

#' Whether the configured entries support the pool strategies
#' @param settings Settings from [resolve_pool_settings()].
#' @return `TRUE` or `FALSE`.
#' @keywords internal
supports_pool_options <- function(settings) {
    identical(settings$selection, "best_of_set") && settings$entries == 2L &&
        settings$champion_margin_points == 1 && isTRUE(all.equal(settings$round_points, default_round_weights()))
}
