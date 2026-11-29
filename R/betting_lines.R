#' Historical betting lines for NCAA tournament games (#25)
#'
#' Three free sources, all saved under the Project Vault `data/raw/odds/`
#' folder with SHA-256 checksums:
#' * Sportsbook Reviews Online archive (`sbr_archive/`): one file per season,
#'   2007-08 to 2021-22, with opening and closing spreads and moneylines.
#' * ESPN odds API responses (`espn_core/<game_id>.json`): several books per
#'   game from 2013, with opening and closing spreads.
#' * zachmayer/point_spreads (`zachmayer_point_spreads/`): closing spreads
#'   curated from covers.com, 2011-2024.
#'
#' Every spread here is from team A's view of `tournament_game_results.xlsx`:
#' negative means team A is favored (team A -4.5 means A is expected to win by
#' 4.5 points).

#' ESPN providers that publish model projections rather than market lines
#' @keywords internal
espn_projection_providers <- function() {
    c("teamrankings", "numberfire", "accuscore")
}

#' Normalize a team name for fuzzy matching across odds sources
#'
#' @param x Character vector of team names.
#'
#' @return Lower-case letters only, with "St."/"State"/"Saint" unified.
#' @keywords internal
normalize_line_team_name <- function(x) {
    x <- tolower(x)
    x <- gsub("&", "", x)
    x <- gsub("\\bst\\.?\\b", "state", x)
    x <- gsub("saint", "st", x)
    gsub("[^a-z]", "", x)
}

#' Distance between team names from two sources
#'
#' @param a,b Character vectors of the same length.
#'
#' @return 0 when one normalized name contains the other, otherwise the edit
#'   distance scaled by the longer name's length.
#' @keywords internal
line_name_distance <- function(a, b) {
    a <- normalize_line_team_name(a)
    b <- normalize_line_team_name(b)
    as.numeric(mapply(function(x, y) {
        if (grepl(x, y, fixed = TRUE) || grepl(y, x, fixed = TRUE)) {
            return(0)
        }
        utils::adist(x, y)[1, 1] / max(nchar(x), nchar(y), 1)
    }, a, b))
}

#' Parse one season of the Sportsbook Reviews archive
#'
#' Rows come in pairs (visitor, home). The Open and Close columns hold the
#' spread on the favorite's row and the total on the other row, so the smaller
#' of the two values is the spread.
#'
#' @param table A data frame with the archive's columns, read as text.
#' @param season_end The year the season ends (the tournament year).
#'
#' @return One row per March or April game with `t1`, `t2`, final scores and
#'   `open_t1`, `close_t1` spreads from `t1`'s view.
#' @keywords internal
parse_sbr_season <- function(table, season_end) {
    table <- as.data.frame(table, stringsAsFactors = FALSE)
    if (nrow(table) %% 2L != 0L) {
        stop_with_message(sprintf("Sportsbook Reviews %d season has an odd number of rows", season_end))
    }
    first <- table[seq(1L, nrow(table), 2L), , drop = FALSE]
    second <- table[seq(2L, nrow(table), 2L), , drop = FALSE]
    num <- function(v) suppressWarnings(as.numeric(ifelse(tolower(v) %in% c("pk", "pick"), "0", v)))
    spread_from_first <- function(v1, v2) {
        dplyr::case_when(is.na(v1) | is.na(v2) ~ NA_real_, v1 < v2 ~ -v1, TRUE ~ v2)
    }
    o1 <- num(first$Open)
    o2 <- num(second$Open)
    c1 <- num(first$Close)
    c2 <- num(second$Close)
    tibble::tibble(
        Year = as.integer(season_end),
        month = as.integer(substr(sprintf("%04d", as.integer(first$Date)), 1L, 2L)),
        t1 = first$Team,
        t2 = second$Team,
        s1 = num(first$Final),
        s2 = num(second$Final),
        open_t1 = spread_from_first(o1, o2),
        close_t1 = spread_from_first(c1, c2)
    ) %>%
        dplyr::filter(month %in% c(3L, 4L))
}

#' Read every season of the Sportsbook Reviews archive
#'
#' @param sbr_dir The `sbr_archive/` folder.
#'
#' @return Output of [parse_sbr_season()] for all seasons.
#' @keywords internal
read_sbr_lines <- function(sbr_dir) {
    xlsx <- list.files(sbr_dir, pattern = "\\.xlsx$", full.names = TRUE)
    seasons <- purrr::map_dfr(xlsx, function(path) {
        season_end <- as.integer(sub(".*-(\\d{4})-\\d{2}\\.xlsx$", "\\1", basename(path))) + 1L
        parse_sbr_season(readxl::read_excel(path, col_types = "text"), season_end)
    })
    html <- list.files(sbr_dir, pattern = "\\.html$", full.names = TRUE)
    html_seasons <- purrr::map_dfr(html, function(path) {
        season_end <- as.integer(sub(".*-(\\d{4})-\\d{2}\\.html$", "\\1", basename(path))) + 1L
        tables <- rvest::html_table(rvest::read_html(path))
        table <- tables[[which.max(vapply(tables, nrow, integer(1)))]]
        names(table) <- as.character(unlist(table[1, ]))
        table <- table[-1, , drop = FALSE]
        parse_sbr_season(table, season_end)
    })
    dplyr::bind_rows(seasons, html_seasons)
}

#' Median market spread for one ESPN game, from the home team's view
#'
#' @param path Path to a saved ESPN odds JSON response.
#'
#' @return A one-row tibble with `open_home`, `close_home` (medians over
#'   sportsbooks; projection services and live lines excluded) and `books`.
#' @keywords internal
read_espn_game_lines <- function(path) {
    js <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    items <- js$items %||% list()
    rows <- purrr::map_dfr(items, function(item) {
        provider <- tolower(item$provider$name %||% "")
        open_value <- item$homeTeamOdds$open$pointSpread$american %||% NA
        if (toupper(as.character(open_value)) %in% c("PK", "EVEN")) open_value <- 0
        tibble::tibble(
            provider = provider,
            close_home = suppressWarnings(as.numeric(item$spread %||% NA)),
            open_home = suppressWarnings(as.numeric(open_value))
        )
    })
    if (nrow(rows) == 0) {
        return(tibble::tibble(open_home = NA_real_, close_home = NA_real_, books = 0L))
    }
    rows <- rows %>%
        dplyr::filter(
            !provider %in% espn_projection_providers(),
            !grepl("live", provider),
            provider != "opening"
        )
    median_or_na <- function(x) if (any(!is.na(x))) stats::median(x, na.rm = TRUE) else NA_real_
    tibble::tibble(
        open_home = median_or_na(rows$open_home),
        close_home = median_or_na(rows$close_home),
        books = sum(!is.na(rows$close_home))
    )
}

#' Match an odds table to tournament games by final score and team names
#'
#' A game matches when the two final scores agree and the summed name distance
#' of the better orientation is below `max_distance`.
#'
#' @param results Tournament results with `key`, `Year`, `teamA`, `teamB`,
#'   `teamA_score`, `teamB_score`.
#' @param lines Odds rows with `Year`, the two team columns and score columns.
#' @param name1,name2,score1,score2 Column names in `lines`.
#' @param max_distance Largest accepted summed name distance.
#'
#' @return `lines` joined to `key`, with `first_is_a` saying whether the
#'   odds table's first team is team A.
#' @keywords internal
match_lines_by_score <- function(results, lines, name1, name2, score1, score2, max_distance = 1.2) {
    lines <- lines %>%
        dplyr::mutate(.hi = pmax(.data[[score1]], .data[[score2]]), .lo = pmin(.data[[score1]], .data[[score2]]))
    results %>%
        dplyr::transmute(key, Year, teamA, teamB, teamA_score, .hi = pmax(teamA_score, teamB_score), .lo = pmin(teamA_score, teamB_score)) %>%
        dplyr::inner_join(lines, by = c("Year", ".hi", ".lo"), relationship = "many-to-many") %>%
        dplyr::mutate(
            d_first_a = line_name_distance(teamA, .data[[name1]]) + line_name_distance(teamB, .data[[name2]]),
            d_first_b = line_name_distance(teamA, .data[[name2]]) + line_name_distance(teamB, .data[[name1]]),
            first_is_a = d_first_a <= d_first_b,
            distance = ifelse(first_is_a, d_first_a, d_first_b),
            # The names and the scores must agree on which team is team A.
            scores_agree = ifelse(first_is_a, .data[[score1]] == teamA_score, .data[[score2]] == teamA_score)
        ) %>%
        dplyr::filter(distance < max_distance, scores_agree) %>%
        dplyr::group_by(key) %>%
        dplyr::slice_min(distance, n = 1L, with_ties = FALSE) %>%
        dplyr::ungroup()
}

#' Combine line sources into one spread per game
#'
#' Priority follows the #25 decision (the archive or ESPN, the GitHub set only
#' where neither has the game). The Sportsbook Reviews archive comes first
#' because ESPN's 2013 lines usually come from a single book and disagree with
#' the archive in 22% of games, three times in direction; from 2014 the two
#' agree within a point in 96-100% of games. Sources that disagree by more
#' than 3 points are flagged.
#'
#' @param lines One row per game with any of `espn_close`, `sbr_close`,
#'   `zach_close`, `espn_open`, `sbr_open` (team A's view).
#'
#' @return `lines` with `close_spread`, `close_source`, `open_spread`,
#'   `open_source` and `sources_disagree`.
#' @keywords internal
combine_line_sources <- function(lines) {
    for (column in c("espn_close", "sbr_close", "zach_close", "espn_open", "sbr_open")) {
        if (!column %in% names(lines)) lines[[column]] <- NA_real_
    }
    spread_range <- function(...) {
        values <- cbind(...)
        apply(values, 1L, function(v) if (sum(!is.na(v)) < 2L) 0 else diff(range(v, na.rm = TRUE)))
    }
    lines %>%
        dplyr::mutate(
            close_spread = dplyr::coalesce(sbr_close, espn_close, zach_close),
            close_source = dplyr::case_when(
                !is.na(sbr_close) ~ "sbr",
                !is.na(espn_close) ~ "espn",
                !is.na(zach_close) ~ "zachmayer",
                TRUE ~ NA_character_
            ),
            open_spread = dplyr::coalesce(sbr_open, espn_open),
            open_source = dplyr::case_when(
                !is.na(sbr_open) ~ "sbr",
                !is.na(espn_open) ~ "espn",
                TRUE ~ NA_character_
            ),
            sources_disagree = spread_range(espn_close, sbr_close, zach_close) > 3
        )
}

#' Opening and closing spreads for every historical tournament game
#'
#' @param results Canonical tournament results (`tournament_game_results.xlsx`).
#' @param odds_dir The Project Vault `data/raw/odds/` folder.
#' @param espn_schedule_dir The Project Vault `data/raw/espn/` folder with
#'   `mbb_schedule_<year>.csv` files (used to find ESPN game ids).
#'
#' @return One row per game in `results` (same order) with `key`, the source
#'   columns and the combined spreads from [combine_line_sources()].
#' @keywords internal
build_tournament_lines <- function(results, odds_dir, espn_schedule_dir) {
    results <- results %>%
        dplyr::mutate(Year = as.integer(as.character(Year)), key = dplyr::row_number())

    schedules <- purrr::map_dfr(sort(unique(results$Year)), function(year) {
        path <- file.path(espn_schedule_dir, sprintf("mbb_schedule_%d.csv", year))
        if (!file.exists(path)) {
            return(tibble::tibble())
        }
        utils::read.csv(path, colClasses = "character") %>%
            dplyr::filter(season_type == "3") %>%
            dplyr::transmute(
                Year = year,
                game_id,
                game_date = as.Date(substr(date, 1L, 10L)),
                home = home_location,
                away = away_location,
                home_score = as.numeric(home_score),
                away_score = as.numeric(away_score)
            )
    })
    espn_matches <- match_lines_by_score(results, schedules, "home", "away", "home_score", "away_score")
    espn <- purrr::map_dfr(seq_len(nrow(espn_matches)), function(i) {
        path <- file.path(odds_dir, "espn_core", paste0(espn_matches$game_id[[i]], ".json"))
        if (!file.exists(path)) {
            return(tibble::tibble(key = espn_matches$key[[i]], espn_open = NA_real_, espn_close = NA_real_, espn_books = 0L))
        }
        game <- read_espn_game_lines(path)
        sign_a <- if (espn_matches$first_is_a[[i]]) 1 else -1
        tibble::tibble(
            key = espn_matches$key[[i]],
            espn_open = sign_a * game$open_home,
            espn_close = sign_a * game$close_home,
            espn_books = game$books
        )
    })
    game_dates <- espn_matches %>% dplyr::select(key, game_date)

    sbr <- match_lines_by_score(results, read_sbr_lines(file.path(odds_dir, "sbr_archive")), "t1", "t2", "s1", "s2") %>%
        dplyr::transmute(
            key,
            sbr_open = ifelse(first_is_a, open_t1, -open_t1),
            sbr_close = ifelse(first_is_a, close_t1, -close_t1)
        )

    zach_raw <- utils::read.csv(
        file.path(odds_dir, "zachmayer_point_spreads", "spreads_and_totals.csv"),
        stringsAsFactors = FALSE
    ) %>%
        dplyr::mutate(game_date = as.Date(game_date)) %>%
        dplyr::filter(as.integer(format(game_date, "%m")) %in% c(3L, 4L))
    zach <- results %>%
        dplyr::select(key, teamA, teamB) %>%
        dplyr::inner_join(game_dates, by = "key") %>%
        dplyr::mutate(lo = game_date - 1, hi = game_date + 1) %>%
        dplyr::inner_join(zach_raw %>% dplyr::rename(line_date = game_date), by = dplyr::join_by(lo <= line_date, hi >= line_date)) %>%
        dplyr::mutate(
            d_home_a = line_name_distance(teamA, home_team) + line_name_distance(teamB, away_team),
            d_away_a = line_name_distance(teamA, away_team) + line_name_distance(teamB, home_team),
            distance = pmin(d_home_a, d_away_a),
            home_is_a = d_home_a <= d_away_a
        ) %>%
        dplyr::filter(distance < 0.8) %>%
        dplyr::group_by(key) %>%
        dplyr::slice_min(distance, n = 1L, with_ties = FALSE) %>%
        dplyr::ungroup() %>%
        dplyr::transmute(key, zach_close = ifelse(home_is_a, spread, -spread))

    results %>%
        dplyr::select(key, Year, round, region, teamA, teamB, teamA_score, teamB_score) %>%
        dplyr::left_join(espn, by = "key") %>%
        dplyr::left_join(sbr, by = "key") %>%
        dplyr::left_join(zach, by = "key") %>%
        combine_line_sources()
}

#' Attach team A's spread to historical matchups
#'
#' @param matchups One row per game from [build_explicit_matchup_history()].
#' @param lines Output of [build_tournament_lines()].
#' @param column Spread column to attach (`close_spread` or `open_spread`).
#'
#' @return `matchups` with `spread` from its own team A's view (NA where the
#'   source has no line).
#' @keywords internal
attach_spreads <- function(matchups, lines, column = "close_spread") {
    pair_key <- function(year, round, a, b) paste(year, round, pmin(a, b), pmax(a, b), sep = "|")
    keyed <- lines %>%
        dplyr::transmute(
            .pair = pair_key(Year, as.character(round), teamA, teamB),
            .line_a = teamA,
            .line = .data[[column]]
        )
    if (anyDuplicated(keyed$.pair) > 0L) {
        stop_with_message("Betting lines have duplicate games; cannot attach spreads")
    }
    matchups %>%
        dplyr::mutate(.pair = pair_key(as.integer(as.character(Year)), as.character(round), teamA, teamB)) %>%
        dplyr::left_join(keyed, by = ".pair") %>%
        dplyr::mutate(spread = ifelse(.line_a == teamA, .line, -.line)) %>%
        dplyr::select(-.pair, -.line_a, -.line)
}

#' Each team's market adjustment from its first game (#25)
#'
#' The adjustment is half the logit gap between the market's and the
#' Barthag-only model's chance for that team in its first game (its Opening
#' Round game if it played one, otherwise its first-round game). In that game
#' the two teams' adjustments differ by the whole gap, so a combined model
#' with both coefficients at 1 reproduces the market there.
#'
#' @param games Rows with `Year`, `round`, `teamA`, `teamB`, `p_model` and
#'   `p_market` (team A's chances).
#'
#' @return One row per team and year: `Year`, `team`, `market_adj`.
#' @keywords internal
first_game_market_adjustments <- function(games) {
    first_rounds <- c("First Four", "Round of 64")
    gap <- stats::qlogis(games$p_market) - stats::qlogis(games$p_model)
    sides <- dplyr::bind_rows(
        tibble::tibble(Year = games$Year, round = as.character(games$round), team = games$teamA, market_adj = gap / 2),
        tibble::tibble(Year = games$Year, round = as.character(games$round), team = games$teamB, market_adj = -gap / 2)
    ) %>%
        dplyr::filter(round %in% first_rounds) %>%
        dplyr::mutate(order = match(round, first_rounds)) %>%
        dplyr::group_by(Year, team) %>%
        dplyr::slice_min(order, n = 1L, with_ties = FALSE) %>%
        dplyr::ungroup()
    sides %>% dplyr::select(Year, team, market_adj)
}

#' Forward-in-time test of the market adjustment against Barthag only (#25)
#'
#' For each holdout season, using earlier seasons only: fit the spread-to-
#' probability slope, P(A wins) = logistic(-k x spread); fit the Barthag-only
#' logistic; give every team its first-game market adjustment; fit
#' P(A wins) = logistic(b1 x barthag_logit_diff + b2 x (adj_A - adj_B)); then
#' score both models on the holdout's main-bracket games.
#'
#' @param matchups Matchups with `spread` attached by [attach_spreads()].
#' @param holdout_years Seasons to predict.
#'
#' @return One row per holdout season and model (`barthag`, `barthag_market`)
#'   with metrics on all main-bracket games and on first-round and later games
#'   separately, plus `market_only` (the spread's implied chance) on first-round
#'   games, the only games with a line at entry; the fitted coefficients, the teams that played no first game
#'   (adjustment 0), and a `predictions` list column.
#' @keywords internal
evaluate_market_adjustment <- function(matchups, holdout_years) {
    matchups <- matchups %>% dplyr::mutate(Year = as.integer(as.character(Year)), round = as.character(round))
    purrr::map_dfr(holdout_years, function(holdout) {
        train <- matchups %>% dplyr::filter(Year < holdout)
        seasons <- c(sort(unique(train$Year)), holdout)
        used <- matchups %>% dplyr::filter(Year %in% seasons)
        first_games <- used %>% dplyr::filter(round %in% c("First Four", "Round of 64"))
        missing <- first_games %>% dplyr::filter(is.na(spread))
        if (nrow(missing) > 0) {
            stop_with_message(sprintf(
                "Holdout %d: %d first games have no line (%s)",
                holdout, nrow(missing), paste(unique(missing$Year), collapse = ", ")
            ))
        }

        with_line <- train %>% dplyr::filter(!is.na(spread))
        slope <- stats::coef(stats::glm(actual_outcome ~ 0 + I(-spread), family = stats::binomial(), data = with_line))[[1]]
        barthag_fit <- stats::glm(actual_outcome ~ 0 + barthag_logit_diff, family = stats::binomial(), data = train)

        adjustments <- first_games %>%
            dplyr::mutate(
                p_model = stats::predict(barthag_fit, newdata = first_games, type = "response"),
                p_market = stats::plogis(-slope * spread)
            ) %>%
            first_game_market_adjustments()
        # A team with no played first game (a no-contest, as for Oregon in
        # 2021) has no line known at entry, so it carries no market information.
        teams <- dplyr::bind_rows(
            used %>% dplyr::transmute(Year, team = teamA),
            used %>% dplyr::transmute(Year, team = teamB)
        ) %>%
            dplyr::distinct()
        no_first_game <- teams %>% dplyr::anti_join(adjustments, by = c("Year", "team"))
        adjustments <- dplyr::bind_rows(adjustments, no_first_game %>% dplyr::mutate(market_adj = 0))
        with_adj <- used %>%
            dplyr::left_join(adjustments %>% dplyr::rename(teamA = team, adj_a = market_adj), by = c("Year", "teamA")) %>%
            dplyr::left_join(adjustments %>% dplyr::rename(teamB = team, adj_b = market_adj), by = c("Year", "teamB")) %>%
            dplyr::mutate(adj_diff = adj_a - adj_b)
        combined_fit <- stats::glm(
            actual_outcome ~ 0 + barthag_logit_diff + adj_diff,
            family = stats::binomial(),
            data = with_adj %>% dplyr::filter(Year < holdout)
        )
        test <- with_adj %>% dplyr::filter(Year == holdout, round != "First Four")
        predictions <- list(
            barthag = stats::predict(barthag_fit, newdata = test, type = "response"),
            barthag_market = stats::predict(combined_fit, newdata = test, type = "response")
        )
        first <- test$round == "Round of 64"
        # The market alone exists at entry only for first-round games.
        market_first <- stats::plogis(-slope * test$spread[first])
        market_only <- dplyr::bind_cols(
            tibble::tibble(holdout_year = holdout, model = "market_only"),
            holdout_metrics(market_first, test$actual_outcome[first]) %>%
                dplyr::rename_with(~ paste0("first_round_", .x)),
            tibble::tibble(
                spread_slope = slope,
                predictions = list(tibble::tibble(round = "Round of 64", p = market_first, y = test$actual_outcome[first]))
            )
        )
        rows <- purrr::imap_dfr(predictions, function(p, model) {
            dplyr::bind_cols(
                tibble::tibble(holdout_year = holdout, model = model),
                holdout_metrics(p, test$actual_outcome),
                holdout_metrics(p[first], test$actual_outcome[first]) %>%
                    dplyr::rename_with(~ paste0("first_round_", .x)),
                holdout_metrics(p[!first], test$actual_outcome[!first]) %>%
                    dplyr::rename_with(~ paste0("later_", .x)),
                tibble::tibble(
                    teams_without_first_game = paste(sprintf("%s %s", no_first_game$team, no_first_game$Year), collapse = "; "),
                    spread_slope = slope,
                    b_barthag = if (model == "barthag") stats::coef(barthag_fit)[["barthag_logit_diff"]] else stats::coef(combined_fit)[["barthag_logit_diff"]],
                    b_market = if (model == "barthag") NA_real_ else stats::coef(combined_fit)[["adj_diff"]],
                    predictions = list(tibble::tibble(round = test$round, p = as.numeric(p), y = test$actual_outcome))
                )
            )
        })
        dplyr::bind_rows(rows, market_only)
    })
}
