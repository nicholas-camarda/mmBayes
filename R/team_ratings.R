library(dplyr)
library(logger)
library(tibble)

# Team ratings computed from ESPN game-level box scores.
#
# Source: sportsdataverse ESPN men's college basketball team box scores and
# schedules, published as GitHub release files (2005-present). Ratings use only
# games played on or before a cutoff date (Selection Sunday), so they cannot
# include NCAA tournament games.

#' Release download URL for a sportsdataverse ESPN men's basketball file
#'
#' @param kind Either `"team_box"` or `"schedule"`.
#' @param season Season year (the year the tournament is played).
#'
#' @return A single URL string.
#' @keywords internal
espn_release_url <- function(kind = c("team_box", "schedule"), season) {
    kind <- match.arg(kind)
    tag <- switch(kind,
        team_box = "espn_mens_college_basketball_team_boxscores",
        schedule = "espn_mens_college_basketball_schedules"
    )
    file_name <- espn_release_file_name(kind, season)
    sprintf("https://github.com/sportsdataverse/sportsdataverse-data/releases/download/%s/%s", tag, file_name)
}

#' File name of a sportsdataverse ESPN release file
#'
#' @param kind Either `"team_box"` or `"schedule"`.
#' @param season Season year.
#'
#' @return A single file name.
#' @keywords internal
espn_release_file_name <- function(kind = c("team_box", "schedule"), season) {
    kind <- match.arg(kind)
    switch(kind,
        team_box = sprintf("team_box_%d.csv", as.integer(season)),
        schedule = sprintf("mbb_schedule_%d.csv", as.integer(season))
    )
}

#' Download one season of ESPN box scores and schedules
#'
#' Files are kept in `dest_dir` and recorded in `manifest.csv` with their
#' SHA-256, size, source URL and download time. Completed seasons are
#' downloaded once and reused; pass `refresh = TRUE` to replace them (for
#' example the current season on Selection Sunday).
#'
#' @param season Season year.
#' @param dest_dir Directory for raw downloads.
#' @param refresh Whether to download again when the files already exist.
#'
#' @return A named character vector of local paths (`team_box`, `schedule`).
#' @keywords internal
download_espn_season_files <- function(season, dest_dir, refresh = FALSE) {
    dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
    paths <- c(
        team_box = file.path(dest_dir, espn_release_file_name("team_box", season)),
        schedule = file.path(dest_dir, espn_release_file_name("schedule", season))
    )

    for (kind in names(paths)) {
        path <- paths[[kind]]
        if (file.exists(path) && !isTRUE(refresh)) {
            next
        }
        url <- espn_release_url(kind, season)
        logger::log_info("Downloading {basename(path)} from {url}")
        temp_path <- paste0(path, ".part")
        response <- httr::GET(
            url,
            httr::user_agent("mmBayes-data-refresh/0.2"),
            httr::write_disk(temp_path, overwrite = TRUE)
        )
        if (httr::http_error(response)) {
            unlink(temp_path)
            stop_with_message(sprintf("Download failed (HTTP %s): %s", httr::status_code(response), url))
        }
        file.rename(temp_path, path)
        record_espn_download(dest_dir, path, url)
    }

    paths
}

#' Record a downloaded file in the raw-data manifest
#'
#' @param dest_dir Raw-data directory holding `manifest.csv`.
#' @param path Downloaded file path.
#' @param url Source URL.
#'
#' @return Invisibly, the updated manifest.
#' @keywords internal
record_espn_download <- function(dest_dir, path, url) {
    manifest_path <- file.path(dest_dir, "manifest.csv")
    entry <- tibble::tibble(
        file = basename(path),
        sha256 = digest::digest(file = path, algo = "sha256"),
        bytes = as.numeric(file.size(path)),
        source_url = url,
        downloaded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    )
    manifest <- if (file.exists(manifest_path)) {
        utils::read.csv(manifest_path, colClasses = "character") %>%
            tibble::as_tibble() %>%
            dplyr::mutate(bytes = as.numeric(bytes)) %>%
            dplyr::filter(file != entry$file)
    } else {
        entry[0, ]
    }
    manifest <- dplyr::bind_rows(manifest, entry) %>% dplyr::arrange(file)
    utils::write.csv(manifest, manifest_path, row.names = FALSE)
    invisible(manifest)
}

#' Box-score columns required to compute team ratings
#'
#' @return A character vector of column names.
#' @keywords internal
espn_team_box_columns <- function() {
    c(
        "game_id", "game_date", "team_id", "team_location", "team_home_away",
        "team_score", "field_goals_attempted", "three_point_field_goals_made",
        "three_point_field_goals_attempted", "free_throws_made", "free_throws_attempted",
        "offensive_rebounds", "defensive_rebounds", "total_turnovers",
        "opponent_team_id", "opponent_team_score"
    )
}

#' Schedule columns required to compute team ratings
#'
#' @return A character vector of column names.
#' @keywords internal
espn_schedule_columns <- function() {
    c(
        "game_id", "neutral_site", "home_id", "away_id", "home_conference_id",
        "away_conference_id"
    )
}

#' Read one season of ESPN box scores and schedules
#'
#' @param paths Named paths from [download_espn_season_files()].
#'
#' @return A list with `team_box` and `schedule` tibbles.
#' @keywords internal
read_espn_season_files <- function(paths) {
    read_required <- function(path, required) {
        data <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
        missing <- setdiff(required, names(data))
        if (length(missing) > 0) {
            stop_with_message(sprintf("%s is missing columns: %s", basename(path), paste(missing, collapse = ", ")))
        }
        tibble::as_tibble(data[, required])
    }
    list(
        team_box = read_required(paths[["team_box"]], espn_team_box_columns()),
        schedule = read_required(paths[["schedule"]], espn_schedule_columns())
    )
}

#' Parse an ESPN true/false column
#'
#' @param x A logical or character vector.
#'
#' @return A logical vector.
#' @keywords internal
parse_espn_flag <- function(x) {
    if (is.logical(x)) {
        return(x)
    }
    tolower(as.character(x)) %in% c("true", "t", "1")
}

#' Build team-game rows for Division I games
#'
#' Joins each team's box-score row to its opponent's row and the schedule.
#' Eligible teams have at least `min_games` box-score rows in the requested
#' window. Games against other opponents are dropped.
#'
#' @param team_box Team box-score rows for one season.
#' @param schedule Schedule rows for the same season.
#' @param min_games Minimum games in the window for a team to count as Division I.
#' @param cutoff_date Last game date in the window, or NULL for the full file.
#'
#' @return A tibble with one row per team per Division I game, carrying both
#'   teams' counting stats, possessions, location and conference IDs.
#' @keywords internal
build_espn_team_games <- function(team_box, schedule, min_games = 15L, cutoff_date = NULL) {
    box <- team_box %>%
        dplyr::mutate(
            game_id = as.character(game_id),
            team_id = as.character(team_id),
            opponent_team_id = as.character(opponent_team_id),
            game_date = as.Date(substr(as.character(game_date), 1, 10))
        ) %>%
        dplyr::distinct(game_id, team_id, .keep_all = TRUE)

    if (!is.null(cutoff_date)) {
        box <- dplyr::filter(box, game_date <= as.Date(cutoff_date))
    }

    division_one <- box %>%
        dplyr::count(team_id, name = "games") %>%
        dplyr::filter(games >= min_games) %>%
        dplyr::pull(team_id)

    opponent <- box %>%
        dplyr::select(
            game_id,
            opponent_team_id = team_id,
            opp_fga = field_goals_attempted,
            opp_3pm = three_point_field_goals_made,
            opp_3pa = three_point_field_goals_attempted,
            opp_ftm = free_throws_made,
            opp_fta = free_throws_attempted,
            opp_oreb = offensive_rebounds,
            opp_dreb = defensive_rebounds,
            opp_to = total_turnovers
        )

    sched <- schedule %>%
        dplyr::mutate(
            game_id = as.character(game_id),
            home_id = as.character(home_id),
            away_id = as.character(away_id),
            neutral_site = parse_espn_flag(neutral_site)
        ) %>%
        dplyr::distinct(game_id, .keep_all = TRUE) %>%
        dplyr::select(game_id, neutral_site, home_id, away_id, home_conference_id, away_conference_id)

    box %>%
        dplyr::filter(team_id %in% division_one, opponent_team_id %in% division_one) %>%
        dplyr::inner_join(opponent, by = c("game_id", "opponent_team_id")) %>%
        dplyr::inner_join(sched, by = "game_id") %>%
        dplyr::filter(!is.na(team_score), !is.na(opponent_team_score)) %>%
        dplyr::mutate(
            team_poss = field_goals_attempted - offensive_rebounds + total_turnovers + 0.475 * free_throws_attempted,
            opp_poss = opp_fga - opp_oreb + opp_to + 0.475 * opp_fta,
            poss = (team_poss + opp_poss) / 2,
            location = dplyr::case_when(
                neutral_site ~ 0,
                team_home_away == "home" ~ 1,
                team_home_away == "away" ~ -1,
                TRUE ~ 0
            ),
            conference_id = dplyr::if_else(team_id == home_id, home_conference_id, away_conference_id)
        )
}

#' Fit additive team effects with sum-to-zero constraints
#'
#' Fits `y = mu + a[first] + b[second] + h * location` by weighted least
#' squares, then centres `a` and `b` to mean zero across teams.
#'
#' @param y Response.
#' @param first Team index for the first effect (integer, 1..n_teams).
#' @param second Team index for the second effect, or `NULL` to fit only one
#'   effect.
#' @param n_teams Number of teams.
#' @param location Optional location covariate (+1 home, -1 away, 0 neutral).
#' @param weights Observation weights.
#' @param same_effect Whether `first` and `second` share one effect vector
#'   (used for tempo, where both teams contribute the same way).
#' @param prior_a,prior_b Optional prior values of `mu + a` and `mu + b` for
#'   each team (NA for no prior), added as pseudo-observations against an
#'   average opponent at a neutral site.
#' @param prior_weight Weight of each pseudo-observation (in the same units as
#'   `weights`).
#'
#' @return A list with `mu`, `a`, `b` and `h`.
#' @keywords internal
fit_additive_team_effects <- function(y, first, second, n_teams, location = NULL, weights = rep(1, length(y)), same_effect = FALSE,
                                      prior_a = NULL, prior_b = NULL, prior_weight = 0) {
    n <- length(y)
    a_block <- matrix(0, n, n_teams)
    a_block[cbind(seq_len(n), first)] <- 1
    if (same_effect) {
        a_block[cbind(seq_len(n), second)] <- a_block[cbind(seq_len(n), second)] + 1
        design <- cbind(1, a_block[, -1, drop = FALSE])
    } else {
        b_block <- matrix(0, n, n_teams)
        b_block[cbind(seq_len(n), second)] <- 1
        design <- cbind(1, a_block[, -1, drop = FALSE], b_block[, -1, drop = FALSE])
    }
    if (!is.null(location)) {
        design <- cbind(design, location)
    }
    if (prior_weight > 0 && !same_effect) {
        # Each prior is one row: y = mu + a_i (or mu + b_i), opponent average, neutral site.
        prior_rows <- function(values, offset) {
            teams <- which(!is.na(values))
            rows <- matrix(0, length(teams), ncol(design))
            rows[, 1] <- 1
            for (k in seq_along(teams)) {
                if (teams[[k]] > 1L) rows[k, offset + teams[[k]] - 1L] <- 1
            }
            list(design = rows, y = values[teams])
        }
        pa <- prior_rows(prior_a %||% rep(NA_real_, n_teams), 1L)
        pb <- prior_rows(prior_b %||% rep(NA_real_, n_teams), n_teams)
        design <- rbind(design, pa$design, pb$design)
        y <- c(y, pa$y, pb$y)
        weights <- c(weights, rep(prior_weight, length(pa$y) + length(pb$y)))
    }

    fit <- stats::lm.wfit(design, y, weights)
    coefs <- unname(fit$coefficients)
    if (anyNA(coefs)) {
        stop_with_message("Team-effect regression is not identified; the game graph may be disconnected")
    }

    mu <- coefs[[1]]
    a <- c(0, coefs[2:n_teams])
    if (same_effect) {
        shift <- mean(a)
        a <- a - shift
        mu <- mu + 2 * shift
        b <- a
    } else {
        b <- c(0, coefs[(n_teams + 1):(2 * n_teams - 1)])
        a_shift <- mean(a)
        b_shift <- mean(b)
        a <- a - a_shift
        b <- b - b_shift
        mu <- mu + a_shift + b_shift
    }
    h <- if (!is.null(location)) coefs[[length(coefs)]] else 0

    list(mu = mu, a = a, b = b, h = h)
}

#' Compute pre-tournament team ratings from team-game rows
#'
#' @param games Team-game rows from [build_espn_team_games()].
#' @param cutoff_date Last game date (inclusive) to use.
#' @param conference_names Lookup with `conference_id` and `Conf`.
#' @param bubble_rank Barthag rank of the reference "bubble" team for WAB.
#' @param pythag_exponent Exponent for Barthag and game win probabilities.
#' @param half_life_days Recency half-life in days: a game this many days
#'   before the cutoff counts half as much (`Inf`, the default, weights every
#'   game equally).
#' @param margin_cap Largest scoring margin, in points per 100 possessions,
#'   that a game contributes; larger margins are shrunk to the cap
#'   symmetrically around the game's average efficiency (`Inf` = no cap).
#' @param prior Optional tibble with `espn_team_id`, `prior_oe` and `prior_de`
#'   (for example last season's ratings regressed toward the mean).
#' @param prior_games Weight of each team's prior in games (one game = that
#'   season's average possessions per game); 0 means no prior.
#'
#' @return A tibble with one row per Division I team: `espn_team_id`, `Team`,
#'   `Conf`, `G`, `ratings_cutoff`, `Barthag`, `AdjOE`, `AdjDE`, `WAB`, `TOR`,
#'   `TORD`, `ORB`, `DRB`, `3P%`, `3P%D`, `Adj T.`.
#' @keywords internal
compute_team_ratings <- function(games, cutoff_date, conference_names = NULL, bubble_rank = 45L, pythag_exponent = 11.5,
                                 half_life_days = Inf, margin_cap = Inf, prior = NULL, prior_games = 0) {
    cutoff_date <- as.Date(cutoff_date)
    window <- games %>% dplyr::filter(game_date <= cutoff_date)
    if (nrow(window) == 0) {
        stop_with_message(sprintf("No Division I games on or before %s", cutoff_date))
    }

    invalid <- window %>% dplyr::filter(!is.finite(poss) | poss < 40 | poss > 110)
    if (nrow(invalid) > 0) {
        logger::log_warn("Dropping {nrow(invalid)} team-game rows with implausible possession counts (outside 40-110)")
        window <- window %>% dplyr::anti_join(invalid, by = c("game_id", "team_id"))
    }

    team_ids <- sort(unique(c(window$team_id, window$opponent_team_id)))
    n_teams <- length(team_ids)
    window <- window %>%
        dplyr::mutate(
            team_index = match(team_id, team_ids),
            opp_index = match(opponent_team_id, team_ids)
        )

    # Efficiency per game, with margins beyond the cap shrunk symmetrically.
    average_eff <- 50 * (window$team_score + window$opponent_team_score) / window$poss
    margin <- 100 * (window$team_score - window$opponent_team_score) / window$poss
    capped_margin <- pmax(pmin(margin, margin_cap), -margin_cap)
    days_before <- as.numeric(cutoff_date - window$game_date)
    recency <- if (is.finite(half_life_days)) 0.5^(days_before / half_life_days) else 1
    prior_oe <- prior_de <- NULL
    if (!is.null(prior) && prior_games > 0) {
        prior_oe <- prior$prior_oe[match(team_ids, prior$espn_team_id)]
        prior_de <- prior$prior_de[match(team_ids, prior$espn_team_id)]
    }
    efficiency <- fit_additive_team_effects(
        y = average_eff + capped_margin / 2,
        first = window$team_index,
        second = window$opp_index,
        n_teams = n_teams,
        location = window$location,
        weights = window$poss * recency,
        prior_a = prior_oe,
        prior_b = prior_de,
        prior_weight = prior_games * mean(window$poss)
    )

    one_row_per_game <- window %>% dplyr::filter(team_id < opponent_team_id)
    tempo <- fit_additive_team_effects(
        y = one_row_per_game$poss,
        first = one_row_per_game$team_index,
        second = one_row_per_game$opp_index,
        n_teams = n_teams,
        same_effect = TRUE
    )

    ratings <- tibble::tibble(
        team_id = team_ids,
        AdjOE = efficiency$mu + efficiency$a,
        AdjDE = efficiency$mu + efficiency$b,
        `Adj T.` = tempo$mu + tempo$a
    ) %>%
        dplyr::mutate(Barthag = AdjOE^pythag_exponent / (AdjOE^pythag_exponent + AdjDE^pythag_exponent))

    if (n_teams < bubble_rank) {
        stop_with_message(sprintf("Only %d teams rated; cannot use rank %d as the WAB bubble team", n_teams, bubble_rank))
    }
    bubble <- ratings %>%
        dplyr::arrange(dplyr::desc(Barthag)) %>%
        dplyr::slice(as.integer(bubble_rank))
    wab <- window %>%
        dplyr::left_join(ratings %>% dplyr::select(opponent_team_id = team_id, opp_oe = AdjOE, opp_de = AdjDE), by = "opponent_team_id") %>%
        dplyr::mutate(
            bubble_eff = bubble$AdjOE + opp_de - efficiency$mu + efficiency$h * location,
            opp_eff = opp_oe + bubble$AdjDE - efficiency$mu - efficiency$h * location,
            bubble_win_prob = bubble_eff^pythag_exponent / (bubble_eff^pythag_exponent + opp_eff^pythag_exponent),
            win = as.numeric(team_score > opponent_team_score)
        ) %>%
        dplyr::group_by(team_id) %>%
        dplyr::summarise(WAB = sum(win - bubble_win_prob), .groups = "drop")

    factors <- window %>%
        dplyr::group_by(team_id) %>%
        dplyr::summarise(
            Team = dplyr::first(team_location),
            conference_id = names(sort(table(conference_id), decreasing = TRUE))[1] %||% NA_character_,
            G = dplyr::n(),
            TOR = 100 * sum(total_turnovers) / sum(poss),
            TORD = 100 * sum(opp_to) / sum(poss),
            ORB = 100 * sum(offensive_rebounds) / (sum(offensive_rebounds) + sum(opp_dreb)),
            DRB = 100 * sum(opp_oreb) / (sum(opp_oreb) + sum(defensive_rebounds)),
            `3P%` = 100 * sum(three_point_field_goals_made) / sum(three_point_field_goals_attempted),
            `3P%D` = 100 * sum(opp_3pm) / sum(opp_3pa),
            .groups = "drop"
        )

    conference_names <- conference_names %||% espn_conference_names()
    factors %>%
        dplyr::inner_join(ratings, by = "team_id") %>%
        dplyr::left_join(wab, by = "team_id") %>%
        dplyr::mutate(conference_id = as.character(conference_id)) %>%
        dplyr::left_join(conference_names %>% dplyr::mutate(conference_id = as.character(conference_id)), by = "conference_id") %>%
        dplyr::transmute(
            espn_team_id = team_id,
            Team = canonicalize_team_name(Team),
            Conf,
            G,
            ratings_cutoff = format(cutoff_date, "%Y-%m-%d"),
            Barthag,
            AdjOE,
            AdjDE,
            WAB = dplyr::coalesce(WAB, 0),
            TOR,
            TORD,
            ORB,
            DRB,
            `3P%`,
            `3P%D`,
            `Adj T.`
        ) %>%
        dplyr::arrange(dplyr::desc(Barthag))
}

#' ESPN conference IDs and stable short names
#'
#' ESPN conference IDs are stable across seasons, but the names in each
#' season's schedule file are incomplete and vary (for example "A 10" and
#' "A-10"). Conference labels are used to identify same-conference matchups,
#' so one name per ID is used for every season. ID 43 holds Division I
#' independents (and transitional members such as the Great West).
#'
#' @return A tibble with `conference_id` (character) and `Conf`.
#' @keywords internal
espn_conference_names <- function() {
    tibble::tribble(
        ~conference_id, ~Conf,
        "1", "Am. East",
        "2", "ACC",
        "3", "A-10",
        "4", "Big East",
        "5", "Big Sky",
        "6", "Big South",
        "7", "Big Ten",
        "8", "Big 12",
        "9", "Big West",
        "10", "CAA",
        "11", "CUSA",
        "12", "Ivy",
        "13", "MAAC",
        "14", "MAC",
        "16", "MEAC",
        "18", "MVC",
        "19", "NEC",
        "20", "OVC",
        "21", "Pac-12",
        "22", "Patriot",
        "23", "SEC",
        "24", "SoCon",
        "25", "Southland",
        "26", "SWAC",
        "27", "Sun Belt",
        "29", "WCC",
        "30", "WAC/UAC",
        "43", "Ind.",
        "44", "Mountain West",
        "45", "Horizon",
        "46", "ASUN",
        "49", "Summit",
        "62", "American"
    )
}

#' Settings of the strength rating behind the winner model (#116)
#'
#' Chosen on late-season games from 2006 to 2015 and then fixed before the
#' 2016 to 2026 checks. Change them only with a new comparison.
#'
#' @return A list: `three_point_luck` and `free_throw_luck`, the share of each
#'   shooting surprise removed; `margin_scale`, where large margins flatten (points
#'   per 100 possessions); `half_life_days`; `prior_games`, the weight of last
#'   season; `new_team_quantile`, the starting point of a team without one; and
#'   `barthag_scale`, strength points per unit of log-odds.
#' @keywords internal
team_strength_settings <- function() {
    list(three_point_luck = 0.25, free_throw_luck = 0.5, margin_scale = 60, half_life_days = 90,
        prior_games = 2, new_team_quantile = 0.15, barthag_scale = 8)
}

#' One row per game with a luck-adjusted, flattened margin
#'
#' Three-point and free-throw makes move part of the way to that season's
#' average accuracy, for both teams. The margin per 100 possessions is then
#' flattened with `margin_scale * tanh(margin / margin_scale)`.
#'
#' @param games Team-game rows from [build_espn_team_games()].
#' @param cutoff_date Last game date (inclusive) to use.
#' @param settings [team_strength_settings()].
#' @return A tibble with `team_id`, `opponent_team_id`, `location`, `game_date`,
#'   `margin` and `weight` (possessions relative to the average game).
#' @keywords internal
strength_game_rows <- function(games, cutoff_date, settings = team_strength_settings()) {
    shooting <- c("three_point_field_goals_made", "three_point_field_goals_attempted", "free_throws_made",
        "free_throws_attempted", "opp_3pm", "opp_3pa", "opp_ftm", "opp_fta")
    window <- games %>%
        dplyr::filter(game_date <= as.Date(cutoff_date), is.finite(poss), poss >= 40, poss <= 110)
    complete <- stats::complete.cases(window[shooting])
    if (mean(complete) < 0.95 || !any(complete)) {
        stop_with_message(sprintf("Shooting detail is missing from too many games through %s", cutoff_date))
    }
    if (any(!complete)) {
        logger::log_warn("Leaving {sum(!complete)} team-game rows without shooting detail out of the strength ratings")
    }
    window <- window[complete, ]
    three <- sum(window$three_point_field_goals_made) / sum(window$three_point_field_goals_attempted)
    free <- sum(window$free_throws_made) / sum(window$free_throws_attempted)
    window %>%
        dplyr::filter(team_id < opponent_team_id) %>%
        dplyr::mutate(
            three_surprise = 3 * ((three_point_field_goals_made - three * three_point_field_goals_attempted) -
                (opp_3pm - three * opp_3pa)),
            free_surprise = (free_throws_made - free * free_throws_attempted) - (opp_ftm - free * opp_fta),
            margin = 100 * (team_score - opponent_team_score - settings$three_point_luck * three_surprise -
                settings$free_throw_luck * free_surprise) / poss,
            margin = settings$margin_scale * tanh(margin / settings$margin_scale),
            weight = poss / mean(poss)
        ) %>%
        dplyr::select(team_id, opponent_team_id, location, game_date, margin, weight)
}

#' Fit team strengths, each pulled toward a starting value
#'
#' Weighted least squares on `margin = strength[team] - strength[opponent] +
#' home * location`, with each team also carrying `prior_games` average games at
#' its starting value.
#'
#' @param rows Rows from [strength_game_rows()].
#' @param cutoff_date Date the ratings describe.
#' @param prior Named starting strengths. A team missing from it starts at the
#'   `new_team_quantile` of `prior`. `NULL` starts everyone at zero.
#' @param half_life_days Days for a game to lose half its weight (`Inf` for none).
#' @param settings [team_strength_settings()].
#' @return Strengths in points per 100 possessions, averaging zero, named by team.
#' @keywords internal
fit_team_strengths <- function(rows, cutoff_date, prior = NULL, half_life_days = Inf,
                               settings = team_strength_settings()) {
    teams <- sort(unique(c(rows$team_id, rows$opponent_team_id)))
    n <- length(teams)
    start <- rep(0, n)
    if (!is.null(prior)) {
        start <- unname(prior[teams])
        start[is.na(start)] <- stats::quantile(prior, settings$new_team_quantile, names = FALSE)
    }
    # A game on the cutoff date counts as one day old: the ratings are used from the next day.
    age <- as.numeric(as.Date(cutoff_date) - rows$game_date) + 1
    weight <- rows$weight * 0.5^(age / half_life_days)
    design <- matrix(0, nrow(rows), n + 1L)
    design[cbind(seq_len(nrow(rows)), match(rows$team_id, teams))] <- 1
    design[cbind(seq_len(nrow(rows)), match(rows$opponent_team_id, teams))] <- -1
    design[, n + 1L] <- rows$location
    pull <- c(rep(settings$prior_games, n), 0)
    fit <- solve(crossprod(design, weight * design) + diag(pull),
        crossprod(design, weight * rows$margin) + pull * c(start, 0))
    strength <- fit[seq_len(n)]
    stats::setNames(strength - mean(strength), teams)
}

#' Last date used from the season before a rated season
#'
#' The 2020 season ended on March 12 without a tournament.
#' @param season Season year.
#' @return A single Date.
#' @keywords internal
season_strength_cutoff <- function(season) {
    if (as.integer(season) == 2020L) as.Date("2020-03-15") else ratings_cutoff_date(season)
}

#' Compute one season's team ratings through its Selection Sunday
#'
#' `Strength` is the winner model's rating (#116): opponent-adjusted scoring
#' margin per 100 possessions, starting from last season's final strength.
#' `Barthag` restates it as the chance of beating an average team on a neutral
#' floor. The other columns describe this season's games only.
#'
#' @param season Tournament year.
#' @param raw_dir Directory holding raw ESPN downloads.
#' @param cutoff_date Last game date to use; defaults to Selection Sunday.
#' @param refresh Whether to download the season files again.
#'
#' @return A team ratings tibble with a `Year` column.
#' @keywords internal
compute_season_team_ratings <- function(season, raw_dir, cutoff_date = ratings_cutoff_date(season), refresh = FALSE) {
    season <- as.integer(season)
    season_games <- function(year, cutoff, refresh = FALSE) {
        data <- read_espn_season_files(download_espn_season_files(year, raw_dir, refresh = refresh))
        build_espn_team_games(data$team_box, data$schedule, cutoff_date = cutoff)
    }
    games <- season_games(season, cutoff_date, refresh)
    last_cutoff <- season_strength_cutoff(season - 1L)
    last <- fit_team_strengths(strength_game_rows(season_games(season - 1L, last_cutoff), last_cutoff), last_cutoff)
    settings <- team_strength_settings()
    strength <- fit_team_strengths(strength_game_rows(games, cutoff_date), cutoff_date, prior = last,
        half_life_days = settings$half_life_days)
    compute_team_ratings(games, cutoff_date, conference_names = espn_conference_names()) %>%
        dplyr::mutate(
            Year = as.character(season),
            Strength = unname(strength[espn_team_id]),
            Barthag = barthag_from_strength(Strength)
        ) %>%
        dplyr::relocate(Year) %>%
        dplyr::relocate(Strength, .before = Barthag)
}

#' Chance of beating an average team, from strength
#' @param strength Points per 100 possessions better than average.
#' @return Probabilities.
#' @keywords internal
barthag_from_strength <- function(strength) stats::plogis(strength / team_strength_settings()$barthag_scale)


#' Read the independent archived May 1 ratings used for comparison
#'
#' @param path Path to an archived Torvik feature workbook.
#' @param features Rating columns to compare.
#' @return A table of comparison rows keyed by season and canonical team.
#' @keywords internal
read_torvik_reference <- function(path, features) {
    reference <- read_table_file(path)
    if ("ratings_cutoff" %in% names(reference)) {
        stop_with_message("The Torvik reference must be an archived May 1 workbook, without canonical ratings_cutoff provenance")
    }
    missing <- setdiff(c("Year", "Team", features), names(reference))
    if (length(missing) > 0L || nrow(reference) == 0L) {
        stop_with_message("The Torvik reference must contain team seasons and all requested rating columns")
    }
    reference <- reference %>%
        dplyr::mutate(Year = as.character(Year), team_key = normalize_team_key(Team))
    if (anyDuplicated(reference[c("Year", "team_key")]) > 0L) {
        stop_with_message("The Torvik reference contains duplicate year/team rows")
    }
    reference
}
