library(dplyr)
library(tibble)

#' Summarize unresolved result-team references by year
#'
#' @param missing_rows A data frame of unresolved result-team references.
#'
#' @return A character scalar summarizing unresolved teams grouped by year.
#' @keywords internal
format_missing_team_summary <- function(missing_rows) {
    if (nrow(missing_rows) == 0) {
        return("")
    }

    yearly <- missing_rows %>%
        dplyr::arrange(Year, Team, source_column) %>%
        dplyr::group_by(Year) %>%
        dplyr::summarise(
            teams = paste(unique(Team), collapse = ", "),
            .groups = "drop"
        )

    paste(
        sprintf("%s: %s", yearly$Year, yearly$teams),
        collapse = "; "
    )
}

#' Identify unresolved tournament-result teams
#'
#' @param team_features A normalized team feature table.
#' @param game_results A normalized game-results table.
#'
#' @return A tibble of result-team names that could not be matched by year.
#' @keywords internal
find_unresolved_result_teams <- function(team_features, game_results) {
    team_lookup <- team_features %>%
        dplyr::transmute(
            Year = as.character(Year),
            team_key = normalize_team_key(Team)
        ) %>%
        dplyr::distinct()

    result_teams <- dplyr::bind_rows(
        game_results %>%
            dplyr::transmute(Year = as.character(Year), source_column = "teamA", Team = as.character(teamA)),
        game_results %>%
            dplyr::transmute(Year = as.character(Year), source_column = "teamB", Team = as.character(teamB)),
        game_results %>%
            dplyr::transmute(Year = as.character(Year), source_column = "winner", Team = as.character(winner))
    ) %>%
        dplyr::mutate(
            Team = canonicalize_team_name(Team),
            team_key = normalize_team_key(Team)
        ) %>%
        dplyr::distinct()

    result_teams %>%
        dplyr::anti_join(team_lookup, by = c("Year", "team_key")) %>%
        dplyr::select(Year, source_column, Team) %>%
        dplyr::arrange(Year, Team, source_column)
}

#' Find Final Four games whose regions differ from the pairing table
#'
#' @param team_features A team feature table (for each team's region).
#' @param game_results A game-results table.
#'
#' @return A tibble of offending Final Four games with the observed and
#'   expected region pairs.
#' @keywords internal
find_final_four_pairing_issues <- function(team_features, game_results) {
    regions <- team_features %>%
        dplyr::distinct(Year = as.character(Year), team_key = normalize_team_key(Team), Region)
    pairings <- final_four_pairings() %>%
        tidyr::pivot_longer(-Year, names_to = "slot", values_to = "Region") %>%
        dplyr::mutate(game_index = ifelse(grepl("^game1", slot), 1L, 2L)) %>%
        dplyr::group_by(Year, game_index) %>%
        dplyr::summarise(expected_pair = paste(sort(Region), collapse = "-"), .groups = "drop")

    game_results %>%
        dplyr::filter(round == "Final Four") %>%
        dplyr::mutate(Year = as.character(Year), a = normalize_team_key(teamA), b = normalize_team_key(teamB)) %>%
        dplyr::left_join(regions %>% dplyr::rename(a = team_key, region_a = Region), by = c("Year", "a")) %>%
        dplyr::left_join(regions %>% dplyr::rename(b = team_key, region_b = Region), by = c("Year", "b")) %>%
        dplyr::mutate(observed_pair = purrr::map2_chr(region_a, region_b, ~ paste(sort(c(.x, .y)), collapse = "-"))) %>%
        dplyr::left_join(pairings, by = c("Year", "game_index")) %>%
        dplyr::filter(is.na(expected_pair) | observed_pair != expected_pair) %>%
        dplyr::select(Year, game_index, teamA, teamB, observed_pair, expected_pair)
}

#' Find team-feature rows whose ratings were not cut off at Selection Sunday
#'
#' Every team-feature row must record a `ratings_cutoff` equal to that year's
#' Selection Sunday. Rows without the column (workbooks written before the
#' cutoff was enforced) or with a later date may include tournament games.
#'
#' @param team_features A team feature table.
#'
#' @return A tibble of offending rows with `Year`, `Team`, `ratings_cutoff` and
#'   `expected_cutoff`.
#' @keywords internal
find_ratings_cutoff_issues <- function(team_features) {
    observed <- if ("ratings_cutoff" %in% names(team_features)) {
        as.character(team_features$ratings_cutoff)
    } else {
        rep(NA_character_, nrow(team_features))
    }
    expected <- selection_sunday_dates() %>%
        dplyr::transmute(Year, expected_cutoff = format(selection_sunday, "%Y-%m-%d"))

    team_features %>%
        dplyr::transmute(Year = as.character(Year), Team, ratings_cutoff = observed) %>%
        dplyr::left_join(expected, by = "Year") %>%
        dplyr::filter(is.na(ratings_cutoff) | is.na(expected_cutoff) | ratings_cutoff != expected_cutoff) %>%
        dplyr::arrange(Year, Team)
}

#' Evaluate canonical data quality for modeling readiness
#'
#' @param team_features A team feature table.
#' @param game_results A game-results table.
#'
#' @return A list containing quality summaries, issue tables, and a pass flag.
#' @keywords internal
evaluate_canonical_data_quality <- function(team_features, game_results) {
    team_features <- normalize_team_features(team_features)
    game_results <- normalize_game_results(game_results)

    current_year <- max(suppressWarnings(as.integer(team_features$Year)), na.rm = TRUE)
    current_year <- as.character(current_year)
    historical_results <- game_results %>%
        dplyr::filter(Year != current_year)
    current_year_results <- game_results %>%
        dplyr::filter(Year == current_year)
    current_year_completed_results <- current_year_results %>%
        dplyr::filter(!is.na(teamA_score), !is.na(teamB_score))

    years <- sort(unique(as.character(historical_results$Year)))
    games_per_year <- historical_results %>%
        dplyr::count(Year, name = "games") %>%
        dplyr::rowwise() %>%
        dplyr::mutate(expected_games = sum(expected_completed_round_counts(Year))) %>%
        dplyr::ungroup() %>%
        dplyr::mutate(ok = games == expected_games)

    round_counts <- historical_results %>%
        dplyr::count(Year, round, name = "games") %>%
        dplyr::mutate(round = factor(round, levels = names(expected_completed_round_counts()))) %>%
        dplyr::arrange(Year, round)

    expected_round_grid <- purrr::map_dfr(years, function(year) {
        tibble::tibble(
            Year = year,
            round = names(expected_completed_round_counts(year)),
            expected_games = unname(expected_completed_round_counts(year))
        )
    })

    round_count_issues <- expected_round_grid %>%
        dplyr::left_join(round_counts, by = c("Year", "round")) %>%
        dplyr::mutate(
            games = dplyr::coalesce(games, 0L),
            ok = games == expected_games
        ) %>%
        dplyr::filter(!ok)

    current_play_in_results <- prepare_current_play_in_results(team_features, game_results, current_year)
    valid_current_slots <- team_features %>%
        dplyr::filter(Year == current_year) %>%
        dplyr::count(Region, Seed, name = "n") %>%
        dplyr::filter(n > 1L) %>%
        dplyr::transmute(play_in_region = Region, slot_seed = Seed)

    current_year_non_play_in <- current_year_results %>%
        dplyr::filter(round != "First Four")

    current_year_round_scope_issues <- current_year_completed_results %>%
        dplyr::filter(
            (region %in% bracket_region_levels() & round %in% c("Final Four", "Championship")) |
                (region == "National" & round %in% c("Round of 64", "Round of 32", "Sweet 16", "Elite 8")) |
                (region == "First Four" & round != "First Four") |
                (round == "First Four" & region != "First Four")
        ) %>%
        dplyr::arrange(round, region, game_index)

    current_year_round_count_issues <- current_year_completed_results %>%
        dplyr::count(round, name = "games") %>%
        dplyr::mutate(
            expected_games = unname(expected_completed_round_counts(current_year)[round]),
            exceeds_expected = !is.na(expected_games) & games > expected_games
        ) %>%
        dplyr::filter(exceeds_expected)

    current_year_game_index_limits <- tibble::tibble(
        region = c(rep(bracket_region_levels(), each = 4L), "National", "National", "First Four"),
        round = c(
            rep(c("Round of 64", "Round of 32", "Sweet 16", "Elite 8"), times = length(bracket_region_levels())),
            "Final Four",
            "Championship",
            "First Four"
        ),
        max_game_index = c(rep(c(8L, 4L, 2L, 1L), times = length(bracket_region_levels())), 2L, 1L, expected_play_in_games(current_year))
    )

    current_year_game_index_issues <- current_year_completed_results %>%
        dplyr::left_join(current_year_game_index_limits, by = c("region", "round")) %>%
        dplyr::filter(
            is.na(max_game_index) |
                is.na(game_index) |
                game_index < 1L |
                game_index > max_game_index
        ) %>%
        dplyr::select(Year, region, round, game_index, teamA, teamB, max_game_index) %>%
        dplyr::arrange(round, region, game_index)

    invalid_current_play_in <- current_play_in_results %>%
        dplyr::filter(
            is.na(play_in_region) |
                is.na(slot_seed) |
                teamA_seed != teamB_seed
        ) %>%
        dplyr::select(Year, teamA, teamB, winner, play_in_region, slot_seed)

    unmatched_current_slots <- current_play_in_results %>%
        dplyr::distinct(play_in_region, slot_seed) %>%
        dplyr::anti_join(valid_current_slots, by = c("play_in_region", "slot_seed"))

    duplicate_current_slots <- current_play_in_results %>%
        dplyr::count(play_in_region, slot_seed, name = "n") %>%
        dplyr::filter(n > 1L)

    suspicious_first_four <- game_results %>%
        dplyr::filter(
            region == "First Four",
            round == "First Four",
            teamA_seed == 1L,
            teamB_seed == 1L
        ) %>%
        dplyr::arrange(Year, game_index)

    invalid_score_rows <- game_results %>%
        dplyr::filter(
            xor(is.na(teamA_score), is.na(teamB_score)) |
                (
                    !is.na(teamA_score) &
                        !is.na(teamB_score) &
                        (
                            is.na(total_points) |
                                total_points != teamA_score + teamB_score |
                                winner != ifelse(teamA_score > teamB_score, teamA, teamB)
                        )
                )
        ) %>%
        dplyr::arrange(Year, round, region, game_index)

    unresolved_teams <- find_unresolved_result_teams(team_features, game_results)
    ratings_cutoff_issues <- find_ratings_cutoff_issues(team_features)
    final_four_pairing_issues <- find_final_four_pairing_issues(team_features, game_results)
    passed <- all(games_per_year$ok) &&
        nrow(ratings_cutoff_issues) == 0 &&
        nrow(final_four_pairing_issues) == 0 &&
        nrow(round_count_issues) == 0 &&
        nrow(current_year_round_scope_issues) == 0 &&
        nrow(current_year_round_count_issues) == 0 &&
        nrow(current_year_game_index_issues) == 0 &&
        nrow(invalid_current_play_in) == 0 &&
        nrow(unmatched_current_slots) == 0 &&
        nrow(duplicate_current_slots) == 0 &&
        nrow(suspicious_first_four) == 0 &&
        nrow(invalid_score_rows) == 0 &&
        nrow(unresolved_teams) == 0

    summary <- tibble::tibble(
        team_rows = nrow(team_features),
        result_rows = nrow(game_results),
        years = paste(sort(unique(as.character(game_results$Year))), collapse = ","),
        bad_game_years = sum(!games_per_year$ok),
        bad_round_rows = nrow(round_count_issues),
        current_year_completed_rows = nrow(current_year_completed_results),
        current_year_non_play_in_rows = nrow(current_year_non_play_in),
        current_year_round_scope_issue_rows = nrow(current_year_round_scope_issues),
        current_year_round_count_issue_rows = nrow(current_year_round_count_issues),
        current_year_game_index_issue_rows = nrow(current_year_game_index_issues),
        invalid_current_play_in_rows = nrow(invalid_current_play_in),
        unmatched_current_slot_rows = nrow(unmatched_current_slots),
        duplicate_current_slot_rows = nrow(duplicate_current_slots),
        suspicious_first_four_rows = nrow(suspicious_first_four),
        invalid_score_rows = nrow(invalid_score_rows),
        unresolved_team_rows = nrow(unresolved_teams),
        ratings_cutoff_issue_rows = nrow(ratings_cutoff_issues),
        final_four_pairing_issue_rows = nrow(final_four_pairing_issues),
        passed = passed
    )

    list(
        summary = summary,
        games_per_year = games_per_year,
        round_counts = round_counts,
        round_count_issues = round_count_issues,
        current_year_completed_results = current_year_completed_results,
        current_year_non_play_in = current_year_non_play_in,
        current_year_round_scope_issues = current_year_round_scope_issues,
        current_year_round_count_issues = current_year_round_count_issues,
        current_year_game_index_issues = current_year_game_index_issues,
        current_play_in_results = current_play_in_results,
        invalid_current_play_in = invalid_current_play_in,
        unmatched_current_slots = unmatched_current_slots,
        duplicate_current_slots = duplicate_current_slots,
        suspicious_first_four = suspicious_first_four,
        invalid_score_rows = invalid_score_rows,
        unresolved_teams = unresolved_teams,
        ratings_cutoff_issues = ratings_cutoff_issues,
        final_four_pairing_issues = final_four_pairing_issues,
        passed = isTRUE(passed)
    )
}

#' Evaluate canonical tournament coverage and bracket integrity
#'
#' @param team_features A team feature table.
#' @param game_results A game-results table.
#'
#' @return A list containing audit summaries and issue tables.
#' @keywords internal
evaluate_canonical_tournament_audit <- function(team_features, game_results) {
    team_features <- normalize_team_features(team_features)
    game_results <- normalize_game_results(game_results)

    quality_report <- evaluate_canonical_data_quality(team_features, game_results)
    current_year <- max(suppressWarnings(as.integer(team_features$Year)), na.rm = TRUE)
    current_year <- as.character(current_year)

    roster <- team_features %>%
        dplyr::transmute(
            Year = as.character(Year),
            Team = canonicalize_team_name(Team),
            Seed = as.integer(Seed),
            Region = as.character(Region),
            Conf = as.character(Conf),
            team_key = normalize_team_key(Team)
        ) %>%
        dplyr::distinct()

    roster_validation_issue <- tryCatch(
        {
            validate_tournament_roster(
                roster %>%
                    dplyr::select(Year, Team, Seed, Region, Conf),
                require_seed = TRUE
            )
            NULL
        },
        error = function(err) err$message
    )

    duplicate_game_keys <- game_results %>%
        dplyr::count(Year, region, round, game_index, name = "n") %>%
        dplyr::filter(n > 1L) %>%
        dplyr::arrange(Year, round, region, game_index)

    participant_rows <- dplyr::bind_rows(
        game_results %>%
            dplyr::transmute(
                Year = as.character(Year),
                source_column = "teamA",
                Team = canonicalize_team_name(teamA),
                reported_seed = as.integer(teamA_seed)
            ),
        game_results %>%
            dplyr::transmute(
                Year = as.character(Year),
                source_column = "teamB",
                Team = canonicalize_team_name(teamB),
                reported_seed = as.integer(teamB_seed)
            )
    ) %>%
        dplyr::mutate(team_key = normalize_team_key(Team)) %>%
        dplyr::distinct()

    roster_lookup <- roster %>%
        dplyr::select(Year, Team, team_key, expected_seed = Seed, expected_region = Region)

    historical_years <- sort(setdiff(unique(roster$Year), current_year))
    allowed_historical_nonparticipants <- purrr::map_dfr(historical_years, function(year) {
        teams <- expected_historical_unplayed_teams(year)
        if (length(teams) == 0) {
            return(tibble::tibble(Year = character(), team_key = character()))
        }

        tibble::tibble(
            Year = as.character(year),
            team_key = normalize_team_key(teams)
        )
    })

    historical_team_participation_issues <- roster %>%
        dplyr::filter(Year %in% historical_years) %>%
        dplyr::anti_join(
            participant_rows %>%
                dplyr::select(Year, team_key) %>%
                dplyr::distinct(),
            by = c("Year", "team_key")
        ) %>%
        dplyr::anti_join(allowed_historical_nonparticipants, by = c("Year", "team_key")) %>%
        dplyr::select(Year, Team, Seed, Region) %>%
        dplyr::arrange(Year, Region, Seed, Team)

    current_year_unplayed_teams <- roster %>%
        dplyr::filter(Year == current_year) %>%
        dplyr::anti_join(
            participant_rows %>%
                dplyr::filter(Year == current_year) %>%
                dplyr::select(Year, team_key) %>%
                dplyr::distinct(),
            by = c("Year", "team_key")
        ) %>%
        dplyr::select(Year, Team, Seed, Region) %>%
        dplyr::arrange(Region, Seed, Team)

    result_seed_mismatches <- participant_rows %>%
        dplyr::inner_join(roster_lookup, by = c("Year", "team_key")) %>%
        dplyr::filter(!is.na(reported_seed), !is.na(expected_seed), reported_seed != expected_seed) %>%
        dplyr::select(Year, source_column, Team = Team.x, reported_seed, expected_seed, expected_region) %>%
        dplyr::distinct() %>%
        dplyr::arrange(Year, Team, source_column)

    historical_participation_summary <- roster %>%
        dplyr::filter(Year %in% historical_years) %>%
        dplyr::count(Year, name = "roster_teams") %>%
        dplyr::left_join(
            participant_rows %>%
                dplyr::filter(Year %in% historical_years) %>%
                dplyr::distinct(Year, team_key) %>%
                dplyr::count(Year, name = "teams_with_results"),
            by = "Year"
        ) %>%
        dplyr::left_join(
            allowed_historical_nonparticipants %>%
                dplyr::count(Year, name = "expected_unplayed_teams"),
            by = "Year"
        ) %>%
        dplyr::mutate(
            teams_with_results = dplyr::coalesce(teams_with_results, 0L),
            expected_unplayed_teams = dplyr::coalesce(expected_unplayed_teams, 0L),
            missing_teams = roster_teams - teams_with_results - expected_unplayed_teams
        ) %>%
        dplyr::select(Year, roster_teams, teams_with_results, expected_unplayed_teams, missing_teams) %>%
        dplyr::arrange(Year)

    summary <- tibble::tibble(
        roster_years = dplyr::n_distinct(roster$Year),
        roster_rows = nrow(roster),
        result_rows = nrow(game_results),
        duplicate_game_key_rows = nrow(duplicate_game_keys),
        historical_participation_issue_rows = nrow(historical_team_participation_issues),
        result_seed_mismatch_rows = nrow(result_seed_mismatches),
        current_year_unplayed_team_rows = nrow(current_year_unplayed_teams),
        passed = is.null(roster_validation_issue) &&
            isTRUE(quality_report$passed) &&
            nrow(duplicate_game_keys) == 0 &&
            nrow(historical_team_participation_issues) == 0 &&
            nrow(result_seed_mismatches) == 0
    )

    list(
        summary = summary,
        quality_report = quality_report,
        roster_validation_issue = roster_validation_issue,
        duplicate_game_keys = duplicate_game_keys,
        historical_participation_summary = historical_participation_summary,
        historical_team_participation_issues = historical_team_participation_issues,
        current_year_unplayed_teams = current_year_unplayed_teams,
        result_seed_mismatches = result_seed_mismatches,
        passed = isTRUE(summary$passed[[1]])
    )
}

#' Assert canonical tournament coverage and bracket integrity
#'
#' @param team_features A team feature table.
#' @param game_results A game-results table.
#'
#' @return Invisibly returns the audit report when all checks pass.
#' @keywords internal
assert_canonical_tournament_audit <- function(team_features, game_results) {
    quality_issue <- tryCatch(
        {
            assert_canonical_data_quality(team_features, game_results)
            NULL
        },
        error = function(err) err$message
    )
    report <- evaluate_canonical_tournament_audit(team_features, game_results)

    issues <- character()
    if (!is.null(quality_issue)) {
        issues <- c(issues, quality_issue)
    }

    if (!is.null(report$roster_validation_issue)) {
        issues <- c(issues, report$roster_validation_issue)
    }

    if (nrow(report$duplicate_game_keys) > 0) {
        duplicate_text <- report$duplicate_game_keys %>%
            dplyr::mutate(text = sprintf("%s %s %s #%s=%s", Year, round, region, game_index, n)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Duplicate Year/region/round/game_index keys detected:", paste(duplicate_text, collapse = "; "))
        )
    }

    if (nrow(report$historical_team_participation_issues) > 0) {
        historical_text <- report$historical_team_participation_issues %>%
            dplyr::group_by(Year) %>%
            dplyr::summarise(teams = paste(Team, collapse = ", "), .groups = "drop") %>%
            dplyr::mutate(text = sprintf("%s: %s", Year, teams)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Historical tournament teams missing from completed results:", paste(historical_text, collapse = "; "))
        )
    }

    if (nrow(report$result_seed_mismatches) > 0) {
        mismatch_text <- report$result_seed_mismatches %>%
            dplyr::mutate(
                text = sprintf(
                    "%s %s %s-seed (expected %s, %s)",
                    Year,
                    Team,
                    reported_seed,
                    expected_seed,
                    source_column
                )
            ) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Result rows disagree with roster seed assignments:", paste(mismatch_text, collapse = "; "))
        )
    }

    if (length(issues) > 0) {
        stop_with_message(paste(issues, collapse = "\n"))
    }

    invisible(report)
}

#' Assert that canonical data is ready for modeling
#'
#' @param team_features A team feature table.
#' @param game_results A game-results table.
#'
#' @return Invisibly returns the quality report when all checks pass.
#' @keywords internal
assert_canonical_data_quality <- function(team_features, game_results) {
    report <- evaluate_canonical_data_quality(team_features, game_results)

    issues <- character()
    if (nrow(report$ratings_cutoff_issues) > 0) {
        cutoff_text <- report$ratings_cutoff_issues %>%
            dplyr::count(Year, ratings_cutoff, expected_cutoff, name = "teams") %>%
            dplyr::mutate(text = sprintf(
                "%s: %s teams have ratings_cutoff=%s (expected Selection Sunday %s)",
                Year, teams, dplyr::coalesce(ratings_cutoff, "missing"), dplyr::coalesce(expected_cutoff, "unknown")
            )) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste(
                "Team ratings are not restricted to games through Selection Sunday; re-run scripts/update_data.R:",
                paste(cutoff_text, collapse = "; ")
            )
        )
    }
    if (nrow(report$final_four_pairing_issues) > 0) {
        pairing_text <- report$final_four_pairing_issues %>%
            dplyr::mutate(text = sprintf("%s semifinal %s: %s vs %s is %s, table says %s", Year, game_index, teamA, teamB, observed_pair, dplyr::coalesce(expected_pair, "missing"))) %>%
            dplyr::pull(text)
        issues <- c(issues, paste("Final Four games do not match final_four_pairings():", paste(pairing_text, collapse = "; ")))
    }
    bad_game_years <- report$games_per_year %>%
        dplyr::filter(!ok)
    if (nrow(bad_game_years) > 0) {
        issues <- c(
            issues,
            paste(
                "Unexpected completed-tournament game counts:",
                paste(sprintf("%s=%s", bad_game_years$Year, bad_game_years$games), collapse = ", ")
            )
        )
    }

    if (nrow(report$round_count_issues) > 0) {
        round_text <- report$round_count_issues %>%
            dplyr::mutate(text = sprintf("%s %s=%s (expected %s)", Year, round, games, expected_games)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Unexpected per-year round counts:", paste(round_text, collapse = "; "))
        )
    }

    if (nrow(report$current_year_round_scope_issues) > 0) {
        current_text <- report$current_year_round_scope_issues %>%
            dplyr::mutate(text = sprintf("%s %s %s vs %s (%s)", Year, region, teamA, teamB, round)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Current-year completed rows include impossible region/round combinations:", paste(current_text, collapse = "; "))
        )
    }

    if (nrow(report$current_year_round_count_issues) > 0) {
        current_round_text <- report$current_year_round_count_issues %>%
            dplyr::mutate(text = sprintf("%s=%s (expected at most %s)", round, games, expected_games)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Current-year completed rows exceed tournament round maxima:", paste(current_round_text, collapse = "; "))
        )
    }

    if (nrow(report$current_year_game_index_issues) > 0) {
        current_game_index_text <- report$current_year_game_index_issues %>%
            dplyr::mutate(text = sprintf("%s %s #%s (max %s) %s vs %s", region, round, game_index, max_game_index, teamA, teamB)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Current-year completed rows contain impossible game-index assignments:", paste(current_game_index_text, collapse = "; "))
        )
    }

    if (nrow(report$invalid_current_play_in) > 0) {
        invalid_text <- report$invalid_current_play_in %>%
            dplyr::mutate(text = sprintf("%s %s vs %s", Year, teamA, teamB)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Current-year First Four rows could not be mapped to a valid region/seed slot:", paste(invalid_text, collapse = "; "))
        )
    }

    if (nrow(report$unmatched_current_slots) > 0) {
        slot_text <- report$unmatched_current_slots %>%
            dplyr::mutate(text = sprintf("%s %s-seed", play_in_region, slot_seed)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Current-year First Four rows do not match the active bracket's duplicate seed slots:", paste(slot_text, collapse = "; "))
        )
    }

    if (nrow(report$duplicate_current_slots) > 0) {
        duplicate_text <- report$duplicate_current_slots %>%
            dplyr::mutate(text = sprintf("%s %s-seed=%s", play_in_region, slot_seed, n)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Current-year First Four rows contain duplicate completed slots:", paste(duplicate_text, collapse = "; "))
        )
    }

    if (nrow(report$suspicious_first_four) > 0) {
        suspicious_text <- report$suspicious_first_four %>%
            dplyr::mutate(text = sprintf("%s %s vs %s", Year, teamA, teamB)) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Suspicious First Four rows with 1-seeds:", paste(suspicious_text, collapse = "; "))
        )
    }

    if (nrow(report$invalid_score_rows) > 0) {
        score_text <- report$invalid_score_rows %>%
            dplyr::mutate(
                text = sprintf(
                    "%s %s %s #%s (%s %s, %s %s, winner %s)",
                    Year,
                    round,
                    region,
                    game_index,
                    teamA,
                    teamA_score,
                    teamB,
                    teamB_score,
                    winner
                )
            ) %>%
            dplyr::pull(text)
        issues <- c(
            issues,
            paste("Invalid score-bearing rows detected:", paste(score_text, collapse = "; "))
        )
    }

    if (nrow(report$unresolved_teams) > 0) {
        issues <- c(
            issues,
            paste("Result teams missing matching pre-tournament features after aliasing:", format_missing_team_summary(report$unresolved_teams))
        )
    }

    if (length(issues) > 0) {
        stop_with_message(paste(issues, collapse = "\n"))
    }

    invisible(report)
}
