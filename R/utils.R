library(dplyr)
library(logger)
library(stringr)
library(tibble)

#' Stop with a simplified message
#'
#' @param message Error text to raise.
#'
#' @return This function does not return; it raises an error.
#' @keywords internal
stop_with_message <- function(message) {
    stop(message, call. = FALSE)
}

#' Normalize a model-overview payload for dashboard rendering
#'
#' @param model_overview A model overview object or wrapper bundle.
#'
#' @return A single model-overview list suitable for HTML rendering.
#' @keywords internal
normalize_model_overview <- function(model_overview) {
    if (is.null(model_overview) || length(model_overview) == 0) {
        return(list())
    }

    if (!is.null(model_overview$engine) || !is.null(model_overview$engine_label) || !is.null(model_overview$predictor_count)) {
        return(model_overview)
    }

    if (!is.null(model_overview$matchup)) {
        return(model_overview$matchup)
    }

    if (!is.null(model_overview$primary)) {
        return(model_overview$primary)
    }

    list_candidates <- Filter(is.list, model_overview)
    if (length(list_candidates) > 0) {
        return(list_candidates[[1]])
    }

    list()
}

#' Bundle matchup and total-points model overviews for dashboard rendering
#'
#' @param matchup_overview Model overview for the matchup model.
#' @param totals_overview Model overview for the total-points model.
#'
#' @return A wrapper list with `matchup` and `totals` entries, or an empty list
#'   when neither overview is available.
#' @keywords internal
bundle_model_overview <- function(matchup_overview = NULL, totals_overview = NULL) {
    has_matchup <- !is.null(matchup_overview) && length(matchup_overview) > 0
    has_totals <- !is.null(totals_overview) && length(totals_overview) > 0

    if (!has_matchup && !has_totals) {
        return(list())
    }

    list(
        matchup = if (has_matchup) matchup_overview else NULL,
        totals = if (has_totals) totals_overview else NULL
    )
}

#' Coerce a model-overview payload into a matchup-plus-totals bundle
#'
#' @param model_overview A single-model overview or a pre-bundled overview.
#' @param totals_overview Optional total-points overview to merge in when
#'   `model_overview` only contains the matchup model.
#'
#' @return A wrapper list with `matchup` and `totals` entries, or an empty list.
#' @keywords internal
as_model_overview_bundle <- function(model_overview, totals_overview = NULL) {
    if (is.null(model_overview) || length(model_overview) == 0) {
        return(bundle_model_overview(matchup_overview = NULL, totals_overview = totals_overview))
    }

    if (!is.null(model_overview$matchup) || !is.null(model_overview$totals)) {
        return(bundle_model_overview(
            matchup_overview = model_overview$matchup %||% NULL,
            totals_overview = model_overview$totals %||% totals_overview
        ))
    }

    bundle_model_overview(matchup_overview = model_overview, totals_overview = totals_overview)
}

#' Safely coerce values to numeric
#'
#' @param x A vector to coerce.
#' @param default Fallback value for invalid or missing entries.
#'
#' @return A numeric vector.
#' @keywords internal
safe_numeric <- function(x, default = 0) {
    value <- suppressWarnings(as.numeric(x))
    ifelse(is.na(value) | !is.finite(value), default, value)
}

#' Load environment variables from a `.env`-style file
#'
#' This helper supports simple `KEY=VALUE` lines, optionally quoted values, and
#' ignores blank lines or comments beginning with `#`. It is designed to avoid
#' introducing new dependencies while keeping secrets out of version control.
#'
#' @param path Path to the `.env` file.
#' @param override Whether to override existing environment variables.
#'
#' @return Invisibly returns a character vector of environment keys loaded.
#' @export
load_dotenv_file <- function(path = ".env", override = FALSE) {
    if (!file.exists(path)) {
        return(invisible(character()))
    }

    lines <- readLines(path, warn = FALSE)
    loaded <- character()

    for (line in lines) {
        line <- stringr::str_trim(line %||% "")
        if (!nzchar(line) || startsWith(line, "#")) {
            next
        }

        if (!grepl("=", line, fixed = TRUE)) {
            next
        }

        parts <- strsplit(line, "=", fixed = TRUE)[[1]]
        key <- stringr::str_trim(parts[[1]] %||% "")
        value <- paste(parts[-1], collapse = "=")
        value <- stringr::str_trim(value)
        if (!nzchar(key)) {
            next
        }

        if ((startsWith(value, "\"") && endsWith(value, "\"")) ||
            (startsWith(value, "'") && endsWith(value, "'"))) {
            value <- substr(value, 2, nchar(value) - 1)
        }

        if (!isTRUE(override) && nzchar(Sys.getenv(key, unset = ""))) {
            next
        }

        do.call(Sys.setenv, stats::setNames(list(value), key))
        loaded <- c(loaded, key)
    }

    invisible(unique(loaded))
}

#' Build a raw normalization key for team names
#'
#' @param x A character vector of team names.
#'
#' @return A normalized character vector used for alias lookups.
#' @keywords internal
raw_team_name_key <- function(x) {
    x %>%
        as.character() %>%
        stringr::str_replace_all("[\u2018\u2019]", "'") %>%
        stringr::str_squish() %>%
        tolower() %>%
        gsub("&", "and", ., fixed = TRUE) %>%
        gsub("[^a-z0-9]", "", .)
}

#' Return canonical team-name aliases used across data sources
#'
#' @return A named character vector mapping normalized aliases to canonical team
#'   display names.
#' @keywords internal
team_name_aliases <- function() {
    c(
        "alabamast" = "Alabama State",
        "appalachianst" = "Appalachian State",
        "arizonast" = "Arizona State",
        "boisest" = "Boise State",
        "calbaptist" = "Cal Baptist",
        "cabaptist" = "Cal Baptist",
        "californiabaptist" = "Cal Baptist",
        "californiabaptistlancers" = "Cal Baptist",
        "calstfullerton" = "Cal State Fullerton",
        "clevelandst" = "Cleveland State",
        "collegeofcharleston" = "Charleston",
        "coloradost" = "Colorado State",
        "fdu" = "Fairleigh Dickinson",
        "floridast" = "Florida State",
        "grambling" = "Grambling State",
        "georgiast" = "Georgia State",
        "gramblingst" = "Grambling State",
        "iowast" = "Iowa State",
        "jacksonvillest" = "Jacksonville State",
        "kansasst" = "Kansas State",
        "kennesawst" = "Kennesaw State",
        "kentst" = "Kent State",
        "longbeachst" = "Long Beach State",
        "liubrooklyn" = "LIU",
        "longisland" = "LIU",
        "longislanduniversity" = "LIU",
        "longislanduniversitybrooklyn" = "LIU",
        "loyolail" = "Loyola Chicago",
        "louisianalafayette" = "Louisiana",
        "mcneese" = "McNeese State",
        "mcneesest" = "McNeese State",
        "miami" = "Miami (FL)",
        "miamifl" = "Miami (FL)",
        "miamioh" = "Miami OH",
        "miamiohio" = "Miami OH",
        "michiganst" = "Michigan State",
        "mississippi" = "Mississippi",
        "mississippist" = "Mississippi State",
        "montanast" = "Montana State",
        "moreheadst" = "Morehead State",
        "murrayst" = "Murray State",
        "newmexicost" = "New Mexico State",
        "ncstate" = "NC State",
        "ncst" = "NC State",
        "ncstatewolfpack" = "NC State",
        "ndakotast" = "North Dakota State",
        "northdakotast" = "North Dakota State",
        "northcarolina" = "North Carolina",
        "northcarolinast" = "NC State",
        "northcarolinastate" = "NC State",
        "norfolkst" = "Norfolk State",
        "ohiost" = "Ohio State",
        "olemiss" = "Mississippi",
        "oklahomast" = "Oklahoma State",
        "oregonst" = "Oregon State",
        "pennst" = "Penn State",
        "pitt" = "Pittsburgh",
        "prairieview" = "Prairie View A&M",
        "prairieviewaandm" = "Prairie View A&M",
        "queensnc" = "Queens",
        "queensuniversity" = "Queens",
        "siuedwardsville" = "SIU-Edwardsville",
        "etsu" = "East Tennessee State",
        "loyolamd" = "Loyola Maryland",
        "albanyny" = "Albany",
        "ualbany" = "Albany",
        "pennsylvania" = "Penn",
        "americanuniversity" = "American",
        "queensnorthcarolina" = "Queens",
        "saintfrancispa" = "Saint Francis",
        "saintjohns" = "Saint John's",
        "saintpeters" = "Saint Peter's",
        "sandiegost" = "San Diego State",
        "southdakotast" = "South Dakota State",
        "southeastmissourist" = "Southeast Missouri State",
        "stfrancis" = "Saint Francis",
        "stfrancispa" = "Saint Francis",
        "stjohns" = "Saint John's",
        "stjohnsny" = "Saint John's",
        "stpeters" = "Saint Peter's",
        "tennesseestate" = "Tennessee St.",
        "tennesseest" = "Tennessee St.",
        "texasaandmcorpuschris" = "Texas A&M Corpus Christi",
        "texasaandmcorpuschristi" = "Texas A&M Corpus Christi",
        "uconn" = "Connecticut",
        "ucsandiego" = "UC San Diego",
        "ucsb" = "UC Santa Barbara",
        "unc" = "North Carolina",
        "utahst" = "Utah State",
        "washingtonst" = "Washington State",
        "wichitast" = "Wichita State",
        "wrightst" = "Wright State",
        "omaha" = "Nebraska Omaha"
    )
}

#' Canonicalize team names across scraped sources
#'
#' @param x A character vector of team names.
#'
#' @return A character vector of canonical team display names.
#' @keywords internal
canonicalize_team_name <- function(x) {
    aliases <- team_name_aliases()
    keys <- raw_team_name_key(x)
    canonical <- unname(aliases[keys])
    fallback <- x %>%
        as.character() %>%
        stringr::str_replace_all("[\u2018\u2019]", "'") %>%
        stringr::str_squish()
    dplyr::coalesce(canonical, fallback)
}

#' Normalize team names for joins
#'
#' @param x A character vector of team names.
#'
#' @return A normalized character vector suitable for key-based joins.
#' @keywords internal
normalize_team_key <- function(x) {
    raw_team_name_key(canonicalize_team_name(x))
}

#' Return the ordered set of tournament round labels
#'
#' @return A character vector of round labels used throughout the package.
#' @keywords internal
round_levels <- function() {
    c("First Four", "Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
}

#' Return the bracket fill order for regions
#'
#' @return A character vector of region labels in ESPN bracket order.
#' @keywords internal
bracket_region_levels <- function() {
    c("East", "South", "Midwest", "West")
}

#' List allowed pre-tournament feature columns
#'
#' @return A character vector of season-available team feature names.
#' @keywords internal
pre_tournament_feature_columns <- function() {
    c("barthag_logit", "AdjOE", "AdjDE", "WAB", "TOR", "TORD", "ORB", "DRB", "3P%", "3P%D", "Adj T.")
}

#' List betting-derived matchup predictor columns
#'
#' @return A character vector of betting feature names for winner models.
#' @keywords internal
betting_matchup_feature_columns <- function() {
    c(
        "betting_prob_centered",
        "betting_spread_teamA",
        "betting_bookmakers",
        "betting_line_available",
        "betting_minutes_before_commence",
        "betting_prob_dispersion",
        "betting_spread_dispersion"
    )
}

#' Return the core matchup predictor columns without betting terms
#'
#' @param predictor_columns Candidate matchup predictors.
#'
#' @return The input columns with betting-derived predictors removed.
#' @keywords internal
core_matchup_predictor_columns <- function(predictor_columns) {
    setdiff(unique(as.character(predictor_columns %||% character(0))), betting_matchup_feature_columns())
}

#' Return neutral default betting features for a matchup
#'
#' @return A named list of neutral betting feature values.
#' @keywords internal
default_matchup_betting_features <- function() {
    list(
        implied_prob_teamA = 0.5,
        spread_teamA = 0,
        n_bookmakers = 0,
        line_available = 0,
        minutes_before_commence = 0,
        prob_dispersion = 0,
        spread_dispersion = 0
    )
}

#' Return neutral default betting features for a total-points matchup
#'
#' @return A named list of neutral total-points betting feature values.
#' @keywords internal
default_total_points_betting_features <- function() {
    default_matchup_betting_features()
}

#' List leakage-prone columns excluded from modeling
#'
#' @return A character vector of disallowed post-tournament columns.
#' @keywords internal
leakage_columns <- function() {
    c("R64", "R32", "S16", "E8", "F4", "F2", "Champ", "Clutch_Index", "Conf_Strength", "historical_performance")
}

#' List continuous matchup-difference columns
#'
#' @return A character vector of continuous matchup-difference predictor names.
#' @keywords internal
continuous_matchup_diff_columns <- function() {
    c(
        "seed_diff",
        "barthag_logit_diff",
        "AdjOE_diff",
        "AdjDE_diff",
        "WAB_diff",
        "TOR_diff",
        "TORD_diff",
        "ORB_diff",
        "DRB_diff",
        "3P%_diff",
        "3P%D_diff",
        "Adj T._diff",
        "betting_prob_centered",
        "betting_spread_teamA",
        "betting_bookmakers",
        "betting_line_available",
        "betting_minutes_before_commence",
        "betting_prob_dispersion",
        "betting_spread_dispersion"
    )
}

#' Return default bracket scoring weights by round
#'
#' @return A named numeric vector of round weights.
#' @keywords internal
default_round_weights <- function() {
    c(
        "First Four" = 0,
        "Round of 64" = 1,
        "Round of 32" = 2,
        "Sweet 16" = 4,
        "Elite 8" = 8,
        "Final Four" = 16,
        "Championship" = 32
    )
}

#' Return expected game counts by round for a completed tournament
#'
#' @param year Optional tournament year. When supplied, known exceptions such as
#'   the 2021 COVID no-contest are reflected in the expected counts.
#'
#' @return A named integer vector of expected completed-tournament round counts.
#' @keywords internal
expected_completed_round_counts <- function(year = NULL) {
    counts <- c(
        "First Four" = 4L,
        "Round of 64" = 32L,
        "Round of 32" = 16L,
        "Sweet 16" = 8L,
        "Elite 8" = 4L,
        "Final Four" = 2L,
        "Championship" = 1L
    )

    year_value <- suppressWarnings(as.integer(year))
    if (length(year_value) == 1L && !is.na(year_value)) {
        counts["First Four"] <- expected_play_in_games(year_value)
        if (year_value == 2021L) {
            counts["Round of 64"] <- 31L
        }
    }

    counts
}

#' Resolve the configured history window
#'
#' @param history_window A positive whole number of most recent completed
#'   seasons, or `"all"` for every completed season with data.
#'
#' @return A positive integer, or `Inf` for all seasons.
#' @keywords internal
resolve_history_window <- function(history_window) {
    if (identical(tolower(as.character(history_window)), "all") || identical(history_window, Inf)) {
        return(Inf)
    }
    value <- suppressWarnings(as.integer(history_window))
    if (length(value) != 1L || is.na(value) || value < 1L) {
        stop_with_message(sprintf("history_window must be a positive whole number or \"all\", not %s", paste(history_window, collapse = ", ")))
    }
    value
}

#' Label for a resolved history window
#'
#' @param history_window A configured history window.
#'
#' @return `"all"` or the number of seasons as text.
#' @keywords internal
history_window_label <- function(history_window) {
    resolved <- resolve_history_window(history_window)
    if (is.infinite(resolved)) "all" else as.character(resolved)
}

#' Number of teams in the NCAA men's tournament field
#'
#' The field had 65 teams (one play-in game) through 2010, 68 teams (four
#' First Four games) from 2011 to 2026, and 76 teams (twelve Opening Round
#' games) from 2027.
#'
#' @param year Tournament year(s).
#'
#' @return An integer vector of field sizes.
#' @keywords internal
tournament_field_size <- function(year) {
    year <- suppressWarnings(as.integer(year))
    dplyr::case_when(year <= 2010L ~ 65L, year <= 2026L ~ 68L, TRUE ~ 76L)
}

#' Number of play-in games in a tournament year
#'
#' Play-in games are stored under the round label "First Four" in every year,
#' including the twelve-game Opening Round from 2027.
#'
#' @param year Tournament year(s).
#'
#' @return An integer vector of play-in game counts.
#' @keywords internal
expected_play_in_games <- function(year) {
    year <- suppressWarnings(as.integer(year))
    dplyr::case_when(year <= 2010L ~ 1L, year <= 2026L ~ 4L, TRUE ~ 12L)
}

#' Return expected historical teams without a completed game
#'
#' @param year Optional tournament year.
#'
#' @return A character vector of canonical team names whose lack of a completed
#'   result is expected for that year.
#' @keywords internal
expected_historical_unplayed_teams <- function(year = NULL) {
    year_value <- suppressWarnings(as.integer(year))
    if (length(year_value) == 1L && !is.na(year_value) && year_value == 2021L) {
        return("VCU")
    }

    character()
}

#' Return an empty tournament game-results table
#'
#' @return A zero-row tibble with the canonical tournament game-results schema.
#' @keywords internal
empty_game_results_table <- function() {
    tibble::tibble(
        Year = character(),
        region = character(),
        round = character(),
        game_index = integer(),
        teamA = character(),
        teamB = character(),
        teamA_seed = integer(),
        teamB_seed = integer(),
        teamA_score = integer(),
        teamB_score = integer(),
        total_points = integer(),
        winner = character(),
        completed_at = character(),
        source = character()
    )
}

#' Build a single matchup feature row
#'
#' @param team_a A one-row team feature data frame for team A.
#' @param team_b A one-row team feature data frame for team B.
#' @param ... Passed to [build_matchup_feature_rows()].
#'
#' @return A one-row matchup feature tibble.
#' @keywords internal
build_matchup_feature_row <- function(team_a, team_b, ...) {
    if (nrow(team_a) != 1 || nrow(team_b) != 1) {
        stop_with_message("Matchup feature rows require exactly one row for each team")
    }
    build_matchup_feature_rows(team_a, team_b, ...)
}

#' Build matchup feature rows for many pairings at once
#'
#' @param team_a Team feature data frame, one row per matchup, for team A.
#' @param team_b Team feature data frame for team B, in the same matchup order.
#' @param round_name The round label, one for all matchups or one per matchup.
#' @param actual_outcome Optional observed outcomes for team A.
#' @param metadata Optional metadata such as year, region, team names, and winner.
#' @param betting_features Optional named betting feature values.
#'
#' @return A matchup feature tibble with one row per pairing.
#' @keywords internal
build_matchup_feature_rows <- function(team_a, team_b, round_name, actual_outcome = NA_real_, metadata = list(), betting_features = NULL) {
    n_games <- nrow(team_a)
    if (n_games < 1L || nrow(team_b) != n_games) {
        stop_with_message("Matchup feature rows require one row per matchup for each team")
    }

    conf_a <- stringr::str_squish(dplyr::coalesce(as.character(team_a$Conf), ""))
    conf_b <- stringr::str_squish(dplyr::coalesce(as.character(team_b$Conf), ""))

    diff_feature <- function(feature_name) {
        if (!all(c(feature_name %in% names(team_a), feature_name %in% names(team_b)))) {
            stop_with_message(sprintf("Matchup feature %s is missing", feature_name))
        }
        safe_numeric(team_a[[feature_name]]) - safe_numeric(team_b[[feature_name]])
    }
    betting_features <- betting_features %||% default_matchup_betting_features()
    actual_outcome <- rep_len(safe_numeric(actual_outcome, default = NA_real_), n_games)
    observed_winner <- ifelse(actual_outcome %in% 1, as.character(team_a$Team),
        ifelse(actual_outcome %in% 0, as.character(team_b$Team), NA_character_))

    tibble::tibble(
        Year = as.character(metadata$Year %||% team_a$Year),
        region = as.character(metadata$region %||% team_a$Region),
        round = as.character(round_name),
        game_index = safe_numeric(metadata$game_index %||% NA_real_, default = NA_real_),
        teamA = as.character(metadata$teamA %||% team_a$Team),
        teamB = as.character(metadata$teamB %||% team_b$Team),
        winner = as.character(metadata$winner %||% observed_winner),
        actual_outcome = actual_outcome,
        same_conf = as.integer(nzchar(conf_a) & nzchar(conf_b) & conf_a == conf_b),
        seed_diff = safe_numeric(team_a$Seed) - safe_numeric(team_b$Seed),
        barthag_logit_diff = diff_feature("barthag_logit"),
        AdjOE_diff = diff_feature("AdjOE"),
        AdjDE_diff = diff_feature("AdjDE"),
        WAB_diff = diff_feature("WAB"),
        TOR_diff = diff_feature("TOR"),
        TORD_diff = diff_feature("TORD"),
        ORB_diff = diff_feature("ORB"),
        DRB_diff = diff_feature("DRB"),
        `3P%_diff` = diff_feature("3P%"),
        `3P%D_diff` = diff_feature("3P%D"),
        `Adj T._diff` = diff_feature("Adj T."),
        betting_prob_centered = safe_numeric(betting_features$implied_prob_teamA %||% 0.5) - 0.5,
        betting_spread_teamA = safe_numeric(betting_features$spread_teamA %||% 0),
        betting_bookmakers = safe_numeric(betting_features$n_bookmakers %||% 0),
        betting_line_available = safe_numeric(betting_features$line_available %||% 0),
        betting_minutes_before_commence = safe_numeric(betting_features$minutes_before_commence %||% 0),
        betting_prob_dispersion = safe_numeric(betting_features$prob_dispersion %||% 0),
        betting_spread_dispersion = safe_numeric(betting_features$spread_dispersion %||% 0)
    )
}

#' One side of each joined historical game as a team feature table
#'
#' @param joined One row per game, with `_teamA` and `_teamB` feature columns.
#' @param side Either `"teamA"` or `"teamB"`.
#'
#' @return Team features in game order.
#' @keywords internal
joined_team_rows <- function(joined, side) {
    columns <- c("Seed", "Region", "Conf", pre_tournament_feature_columns())
    teams <- stats::setNames(joined[paste0(columns, "_", side)], columns)
    tibble::add_column(teams, Year = joined$Year, Team = joined[[side]], .before = 1L)
}

#' Matchup rows for historical games joined to both teams' features
#'
#' @param joined One row per game, with `_teamA` and `_teamB` feature columns.
#'
#' @return Matchup rows in source order.
#' @keywords internal
joined_matchup_rows <- function(joined) {
    if (!nrow(joined)) return(tibble::tibble())
    build_matchup_feature_rows(
        team_a = joined_team_rows(joined, "teamA"),
        team_b = joined_team_rows(joined, "teamB"),
        round_name = joined$round,
        actual_outcome = as.numeric(joined$winner == joined$teamA),
        metadata = joined[c("Year", "region", "game_index", "teamA", "teamB", "winner")]
    )
}

#' Build a single total-points feature row
#'
#' @param team_a A one-row team feature data frame for team A.
#' @param team_b A one-row team feature data frame for team B.
#' @param ... Passed to [build_total_points_feature_rows()].
#'
#' @return A one-row matchup feature tibble for total-points modeling.
#' @keywords internal
build_total_points_feature_row <- function(team_a, team_b, ...) {
    if (nrow(team_a) != 1 || nrow(team_b) != 1) {
        stop_with_message("Total-points feature rows require exactly one row for each team")
    }
    build_total_points_feature_rows(team_a, team_b, ...)
}

#' Build total-points feature rows for many pairings at once
#'
#' @param team_a Team feature data frame, one row per matchup, for team A.
#' @param team_b Team feature data frame for team B, in the same matchup order.
#' @param round_name The round label, one for all matchups or one per matchup.
#' @param total_points Optional observed combined scores.
#' @param metadata Optional metadata such as year, region, game index, and team
#'   names.
#' @param betting_features Optional named betting feature values.
#'
#' @return A total-points feature tibble with one row per pairing.
#' @keywords internal
build_total_points_feature_rows <- function(team_a, team_b, round_name, total_points = NA_real_, metadata = list(), betting_features = NULL) {
    if (nrow(team_a) < 1L || nrow(team_b) != nrow(team_a)) {
        stop_with_message("Total-points feature rows require one row per matchup for each team")
    }

    conf_a <- stringr::str_squish(dplyr::coalesce(as.character(team_a$Conf), ""))
    conf_b <- stringr::str_squish(dplyr::coalesce(as.character(team_b$Conf), ""))

    # Build aggregate predictors from the paired team rows.
    value_a <- function(feature_name) safe_numeric(team_a[[feature_name]])
    value_b <- function(feature_name) safe_numeric(team_b[[feature_name]])
    sum_feature <- function(feature_name) value_a(feature_name) + value_b(feature_name)
    # Average tempo-like features across the two teams.
    mean_feature <- function(feature_name) sum_feature(feature_name) / 2
    # Track matchup spread for features where distance matters more than level.
    gap_feature <- function(feature_name) abs(value_a(feature_name) - value_b(feature_name))
    betting_features <- betting_features %||% default_total_points_betting_features()
    implied_prob_teamA <- safe_numeric(betting_features$implied_prob_teamA %||% 0.5)

    tibble::tibble(
        Year = as.character(metadata$Year %||% team_a$Year),
        region = as.character(metadata$region %||% team_a$Region),
        round = as.character(round_name),
        game_index = safe_numeric(metadata$game_index %||% NA_real_, default = NA_real_),
        teamA = as.character(metadata$teamA %||% team_a$Team),
        teamB = as.character(metadata$teamB %||% team_b$Team),
        same_conf = as.integer(nzchar(conf_a) & nzchar(conf_b) & conf_a == conf_b),
        seed_sum = safe_numeric(team_a$Seed) + safe_numeric(team_b$Seed),
        seed_gap = abs(safe_numeric(team_a$Seed) - safe_numeric(team_b$Seed)),
        barthag_logit_sum = sum_feature("barthag_logit"),
        barthag_logit_gap = gap_feature("barthag_logit"),
        AdjOE_sum = sum_feature("AdjOE"),
        AdjDE_sum = sum_feature("AdjDE"),
        WAB_sum = sum_feature("WAB"),
        TOR_sum = sum_feature("TOR"),
        TORD_sum = sum_feature("TORD"),
        ORB_sum = sum_feature("ORB"),
        DRB_sum = sum_feature("DRB"),
        `3P%_sum` = sum_feature("3P%"),
        `3P%D_sum` = sum_feature("3P%D"),
        `Adj T._mean` = mean_feature("Adj T."),
        `Adj T._gap` = gap_feature("Adj T."),
        betting_abs_prob_edge = abs(implied_prob_teamA - 0.5),
        betting_abs_spread = abs(safe_numeric(betting_features$spread_teamA %||% 0)),
        betting_bookmakers = safe_numeric(betting_features$n_bookmakers %||% 0),
        betting_line_available = safe_numeric(betting_features$line_available %||% 0),
        betting_minutes_before_commence = safe_numeric(betting_features$minutes_before_commence %||% 0),
        betting_prob_dispersion = safe_numeric(betting_features$prob_dispersion %||% 0),
        betting_spread_dispersion = safe_numeric(betting_features$spread_dispersion %||% 0),
        total_points = safe_numeric(total_points, default = NA_real_)
    )
}

#' Read a supported tabular data file
#'
#' @param path Path to an `.xlsx`, `.xls`, or `.csv` file.
#'
#' @return A data frame read from disk.
#' @keywords internal
read_table_file <- function(path) {
    if (!file.exists(path)) {
        stop_with_message(sprintf("Required data file not found: %s", path))
    }

    extension <- tolower(tools::file_ext(path))
    if (extension %in% c("xlsx", "xls")) {
        # Monitoring columns can be empty until the latest season at the bottom of the workbook.
        return(readxl::read_excel(path, guess_max = 10000L))
    }
    if (extension == "csv") {
        return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
    }

    stop_with_message(sprintf("Unsupported data file extension for %s", path))
}

#' Add safe derived pre-tournament features
#'
#' @param data A team-level feature table.
#'
#' @return The input data with safe derived fields added when available.
#' @keywords internal
add_safe_pre_tournament_features <- function(data) {
    data <- dplyr::mutate(
        data,
        Year = as.character(Year),
        Seed = safe_numeric(Seed),
        Seed = as.integer(Seed)
    )

    if (!"barthag_logit" %in% names(data) && "Barthag" %in% names(data)) {
        data <- dplyr::mutate(
            data,
            barthag_logit = log((pmin(pmax(Barthag, 1e-9), 1 - 1e-9)) / (1 - pmin(pmax(Barthag, 1e-9), 1 - 1e-9)))
        )
    }

    data
}

#' Validate required team-level input columns
#'
#' @param data A team-level data frame.
#' @param metrics_to_use Optional required feature columns.
#'
#' @return `TRUE` if validation passes.
#' @export
validate_input_data <- function(data, metrics_to_use = NULL) {
    if (!is.data.frame(data)) {
        stop_with_message("Input must be a data frame")
    }

    required_cols <- c("Year", "Team", "Seed", "Region", "Conf")
    missing_cols <- setdiff(required_cols, names(data))
    if (length(missing_cols) > 0) {
        stop_with_message(
            sprintf("Missing required columns: %s", paste(missing_cols, collapse = ", "))
        )
    }

    if (!is.null(metrics_to_use)) {
        missing_metrics <- setdiff(metrics_to_use, names(data))
        if (length(missing_metrics) > 0) {
            stop_with_message(
                sprintf("Missing required metrics: %s", paste(missing_metrics, collapse = ", "))
            )
        }
    }

    if (any(is.na(data$Seed)) || any(data$Seed < 1 | data$Seed > 16)) {
        stop_with_message("Invalid seed values detected")
    }

    TRUE
}

#' Impute missing numeric columns
#'
#' @param data A data frame to impute.
#' @param reference Optional reference data used when the current column has no
#'   finite median.
#'
#' @return The input data with missing numeric values imputed.
#' @keywords internal
impute_numeric_columns <- function(data, reference = NULL) {
    numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]

    for (col in numeric_cols) {
        if (!anyNA(data[[col]])) {
            next
        }

        fill_value <- stats::median(data[[col]], na.rm = TRUE)
        if (!is.finite(fill_value) && !is.null(reference) && col %in% names(reference)) {
            fill_value <- stats::median(reference[[col]], na.rm = TRUE)
        }
        if (!is.finite(fill_value)) {
            fill_value <- 0
        }

        data[[col]][is.na(data[[col]])] <- fill_value
    }

    data
}

#' Compute a simple composite team strength
#'
#' @param team A one-row team feature data frame.
#' @param metrics Optional feature names to use.
#'
#' @return A numeric scalar summarizing team strength.
#' @export
compute_team_strength <- function(team, metrics = NULL) {
    if (!is.data.frame(team) || nrow(team) == 0) {
        stop_with_message("Team data must contain at least one row")
    }

    metrics <- metrics %||% pre_tournament_feature_columns()
    available <- metrics[metrics %in% names(team)]
    if (length(available) == 0) {
        return(0.5)
    }

    values <- vapply(available, function(metric) safe_numeric(team[[metric]][1]), numeric(1))
    if ("AdjDE" %in% available) {
        values[available == "AdjDE"] <- -values[available == "AdjDE"]
    }

    mean(values, na.rm = TRUE)
}

#' Return the standard NCAA bracket seed order
#'
#' @return An integer vector describing the within-region seed order.
#' @keywords internal
standard_bracket_order <- function() {
    c(1, 16, 8, 9, 5, 12, 4, 13, 6, 11, 3, 14, 7, 10, 2, 15)
}

#' Flatten simulated matchup results into one table
#'
#' @param simulation_results A full bracket simulation result bundle.
#'
#' @return A data frame containing all regional and national matchup results.
#' @export
flatten_matchup_results <- function(simulation_results) {
    region_rows <- purrr::imap_dfr(simulation_results$region_results, function(region_result, region_name) {
        purrr::imap_dfr(region_result$results, function(round_result, round_name) {
            if (nrow(round_result) == 0) {
                return(tibble::tibble())
            }
            dplyr::mutate(round_result, region = region_name, round = round_name)
        })
    })

    final_rows <- dplyr::bind_rows(
        dplyr::mutate(simulation_results$final_four$semifinals[[1]], region = "National", round = "Final Four"),
        dplyr::mutate(simulation_results$final_four$semifinals[[2]], region = "National", round = "Final Four"),
        dplyr::mutate(simulation_results$final_four$championship, region = "National", round = "Championship")
    )

    dplyr::bind_rows(region_rows, final_rows)
}

#' Compute the implied log probability of a flattened bracket
#'
#' @param flattened_matchups A flattened matchup table with `win_prob_A`.
#'
#' @return A one-row tibble with bracket-level log-probability summaries.
#' @keywords internal
summarize_bracket_probability <- function(flattened_matchups) {
    chosen_prob <- ifelse(
        flattened_matchups$winner == flattened_matchups$teamA,
        flattened_matchups$win_prob_A,
        1 - flattened_matchups$win_prob_A
    )
    chosen_prob <- pmin(pmax(chosen_prob, 1e-6), 1 - 1e-6)

    tibble::tibble(
        bracket_log_prob = sum(log(chosen_prob), na.rm = TRUE),
        mean_game_prob = mean(chosen_prob, na.rm = TRUE)
    )
}

#' Score a predicted bracket against actual results
#'
#' @param predicted_matchups A flattened predicted matchup table.
#' @param actual_results A table of actual tournament results.
#' @param round_weights Optional round scoring weights.
#'
#' @return A list containing game-level comparison rows and a one-row summary.
#' @export
score_bracket_against_results <- function(predicted_matchups, actual_results, round_weights = default_round_weights()) {
    if (!"Year" %in% names(actual_results)) {
        stop_with_message("Year is required for scoring actual tournament results")
    }

    actual_lookup <- actual_results %>%
        dplyr::select(Year, region, round, matchup_number = game_index, actual_winner = winner)
    actual_key <- actual_lookup %>%
        dplyr::select(Year, region, round, matchup_number)
    if (anyDuplicated(actual_key) > 0L) {
        stop_with_message("Actual tournament results are ambiguous; duplicate game identities detected")
    }

    unplaced <- predicted_matchups %>% dplyr::filter(is.na(region) | is.na(round) | is.na(matchup_number))
    if (nrow(unplaced) > 0L) {
        stop_with_message(sprintf("%d predicted game(s) have no region, round or game number and cannot be scored", nrow(unplaced)))
    }
    predicted_lookup <- predicted_matchups %>%
        dplyr::mutate(region = as.character(region), round = as.character(round)) %>%
        dplyr::select(dplyr::any_of("Year"), region, round, matchup_number, predicted_winner = winner)
    if (!"Year" %in% names(predicted_lookup)) {
        actual_years <- unique(actual_lookup$Year)
        actual_years <- actual_years[!is.na(actual_years)]
        if (length(actual_years) != 1L) {
            stop_with_message("Predicted matchups must include Year when scoring against multiple seasons of actual results")
        }
        predicted_lookup <- predicted_lookup %>%
            dplyr::mutate(Year = actual_years[[1]])
    }
    predicted_key <- predicted_lookup %>%
        dplyr::select(Year, region, round, matchup_number)
    if (anyDuplicated(predicted_key) > 0L) {
        stop_with_message("Predicted bracket rows are ambiguous; duplicate game identities detected")
    }

    comparison <- predicted_lookup %>%
        dplyr::left_join(actual_lookup, by = c("Year", "region", "round", "matchup_number")) %>%
        dplyr::mutate(
            round_weight = unname(round_weights[round]),
            round_weight = dplyr::coalesce(round_weight, 0),
            correct = predicted_winner == actual_winner,
            score = ifelse(correct, round_weight, 0)
        )

    list(
        comparison = comparison,
        summary = tibble::tibble(
            correct_picks = sum(comparison$correct, na.rm = TRUE),
            total_games = sum(!is.na(comparison$actual_winner)),
            bracket_score = sum(comparison$score, na.rm = TRUE)
        )
    )
}

#' Summarize calibration bins for predictions
#'
#' @param predictions A data frame containing `predicted_prob` and `actual_outcome`.
#' @param bins Number of probability bins to use.
#'
#' @return A tibble of calibration summaries by bin.
#' @export
summarize_calibration <- function(predictions, bins = 10L) {
    if (nrow(predictions) == 0) {
        return(tibble::tibble())
    }

    clipped <- pmin(pmax(predictions$predicted_prob, 1e-6), 1 - 1e-6)
    breaks <- seq(0, 1, length.out = bins + 1L)

    tibble::tibble(
        predicted_prob = clipped,
        actual_outcome = predictions$actual_outcome
    ) %>%
        dplyr::mutate(
            bin = cut(predicted_prob, breaks = breaks, include.lowest = TRUE, right = TRUE)
        ) %>%
        dplyr::group_by(bin) %>%
        dplyr::summarise(
            mean_predicted = mean(predicted_prob),
            empirical_rate = mean(actual_outcome),
            n_games = dplyr::n(),
            .groups = "drop"
        )
}

#' Compute binary classification metrics
#'
#' @param predicted_prob Predicted probabilities for the positive class.
#' @param actual_outcome Observed binary outcomes.
#'
#' @return A one-row tibble containing log loss, Brier score, and accuracy.
#' @export
compute_binary_metrics <- function(predicted_prob, actual_outcome) {
    clipped <- pmin(pmax(predicted_prob, 1e-6), 1 - 1e-6)
    actual_numeric <- safe_numeric(actual_outcome)

    tibble::tibble(
        log_loss = -mean(actual_numeric * log(clipped) + (1 - actual_numeric) * log(1 - clipped)),
        brier = mean((clipped - actual_numeric)^2),
        accuracy = mean((clipped >= 0.5) == (actual_numeric >= 0.5))
    )
}
