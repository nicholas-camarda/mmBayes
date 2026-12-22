#' Build a synthetic ESPN season with known team strengths
#'
#' Every pair of teams plays twice (home and away) plus once at a neutral
#' site. Possessions are fixed at 70 per team per game, so offensive
#' efficiency is exactly `mu + offense[i] + defense[j] + home * location`.
#'
#' @param n_teams Number of Division I teams.
#' @param start_date Date of the first game.
#'
#' @return A list with `team_box`, `schedule`, and the true `offense`,
#'   `defense`, `mu` and `home` values.
#' @keywords internal
make_synthetic_espn_season <- function(n_teams = 12L, start_date = as.Date("2024-11-04")) {
    set.seed(11)
    mu <- 105
    home <- 3
    offense <- seq(-6, 6, length.out = n_teams)
    defense <- rev(seq(-5, 5, length.out = n_teams))
    offense <- offense - mean(offense)
    defense <- defense - mean(defense)
    team_ids <- as.character(100 + seq_len(n_teams))

    pairs <- expand.grid(a = seq_len(n_teams), b = seq_len(n_teams))
    pairs <- pairs[pairs$a < pairs$b, ]
    games <- dplyr::bind_rows(
        dplyr::tibble(home = pairs$a, away = pairs$b, neutral = FALSE),
        dplyr::tibble(home = pairs$b, away = pairs$a, neutral = FALSE),
        dplyr::tibble(home = pairs$a, away = pairs$b, neutral = TRUE)
    ) %>%
        dplyr::mutate(
            game_id = as.character(5000 + dplyr::row_number()),
            game_date = start_date + (dplyr::row_number() %% 100)
        )

    team_row <- function(team, opponent, location, game) {
        efficiency <- mu + offense[team] + defense[opponent] + home * location
        dplyr::tibble(
            game_id = game$game_id,
            game_date = format(game$game_date),
            team_id = team_ids[team],
            team_location = sprintf("Synthetic %02d", team),
            team_home_away = if (location >= 0) "home" else "away",
            team_score = efficiency * 0.70,
            field_goals_attempted = 58.5,
            three_point_field_goals_made = 7 + team %% 3,
            three_point_field_goals_attempted = 20,
            free_throws_made = 14,
            free_throws_attempted = 20,
            offensive_rebounds = 10,
            defensive_rebounds = 25,
            total_turnovers = 12,
            opponent_team_id = team_ids[opponent],
            opponent_team_score = NA_real_
        )
    }

    box <- purrr::map_dfr(seq_len(nrow(games)), function(i) {
        game <- games[i, ]
        location <- if (game$neutral) 0 else 1
        dplyr::bind_rows(
            team_row(game$home, game$away, location, game),
            team_row(game$away, game$home, -location, game) %>%
                dplyr::mutate(team_home_away = if (game$neutral) "home" else "away")
        )
    })
    box <- box %>%
        dplyr::group_by(game_id) %>%
        dplyr::mutate(opponent_team_score = rev(team_score)) %>%
        dplyr::ungroup()

    schedule <- games %>%
        dplyr::transmute(
            game_id,
            neutral_site = ifelse(neutral, "true", "false"),
            home_id = team_ids[home],
            away_id = team_ids[away],
            home_conference_id = ifelse(home <= n_teams / 2, 2L, 23L),
            away_conference_id = ifelse(away <= n_teams / 2, 2L, 23L),
            groups_id = 2L,
            groups_short_name = "ACC",
            groups_is_conference = "true"
        )
    schedule <- dplyr::bind_rows(
        schedule,
        dplyr::tibble(
            game_id = "conference-name-row", neutral_site = "false", home_id = NA, away_id = NA,
            home_conference_id = NA, away_conference_id = NA,
            groups_id = 23L, groups_short_name = "SEC", groups_is_conference = "true"
        )
    )

    list(
        team_box = box,
        schedule = schedule,
        offense = stats::setNames(offense, team_ids),
        defense = stats::setNames(defense, team_ids),
        mu = mu,
        home = home,
        team_ids = team_ids
    )
}

#' The synthetic season in a given year, optionally with every team's quality reversed
#' @param year Season year.
#' @param flip Whether to reverse the order of team strengths.
make_strength_season <- function(year, flip = FALSE) {
    season <- make_synthetic_espn_season(start_date = as.Date(sprintf("%d-11-04", year - 1)))
    if (flip) {
        ids <- season$team_ids
        swap <- function(x) rev(ids)[match(x, ids)]
        season$team_box <- dplyr::mutate(season$team_box, team_id = swap(team_id), opponent_team_id = swap(opponent_team_id))
        season$schedule <- dplyr::mutate(season$schedule, home_id = swap(home_id), away_id = swap(away_id))
    }
    season
}
