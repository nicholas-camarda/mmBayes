#' Pool sizes offered in the app, in people including us
#'
#' 10, 50 and 500 come from the #96 study. 13 people with two brackets each is
#' the family-and-friends pool of 20 to 30 brackets from #116.
#' @return Named sizes, smallest first.
#' @keywords internal
pool_option_sizes <- function() c(small = 10L, friends = 13L, medium = 50L, large = 500L)

option_fields <- function(games, outcomes, shares, seed) {
    settings <- approved_pool_scenarios()$main
    people <- pool_option_sizes()
    opponents <- simulate_opponent_scores(games, outcomes, pool_person_types(games, shares),
        settings$mix, max(people) - 1L, reuse = settings$reuse,
        herd = settings$herd %||% 0, distinct_champions = isTRUE(settings$distinct_champions), seed = seed)
    nested_pool_fields(opponents, people)
}

#' Opponents under every agreed setting, one block of tournaments each
#'
#' The family-and-friends pair is chosen against all nine settings together, so
#' it does not lean on one guess about how rivals pick (#116).
#' @param games,shares As in [check_pick_shares()].
#' @param outcomes Tournaments x games winner matrix, split evenly by setting.
#' @param people Pool size, including us.
#' @param seed First of one seed per setting.
#' @return A field summary as from [pool_field_summary()], in tournament order.
#' @keywords internal
all_settings_field <- function(games, outcomes, shares, people, seed) {
    scenarios <- approved_pool_scenarios()
    if (nrow(outcomes) %% length(scenarios) != 0L) stop_with_message("Settings need equal blocks of tournaments")
    block <- rep(seq_along(scenarios), each = nrow(outcomes) / length(scenarios))
    fields <- lapply(seq_along(scenarios), function(i) {
        setting <- scenarios[[i]]
        opponents <- simulate_opponent_scores(games, outcomes[block == i, , drop = FALSE],
            pool_person_types(games, shares), setting$mix, people - 1L, reuse = setting$reuse,
            herd = setting$herd %||% 0, distinct_champions = isTRUE(setting$distinct_champions), seed = seed + i - 1L)
        nested_pool_fields(opponents, c(pool = as.integer(people)))[[1]]
    })
    list(top = unlist(lapply(fields, `[[`, "top")), count = unlist(lapply(fields, `[[`, "count")))
}

#' Best pair for each offered pool size
#' @param outcomes Selection tournaments for the #96 sizes.
#' @param friends_outcomes Selection tournaments for the family-and-friends pool.
#' @param starts Named starting pairs.
#' @param seed,friends_seed Seeds for the two sets of opponents.
#' @return Pairs named like [pool_option_sizes()].
#' @keywords internal
pool_option_pairs <- function(games, outcomes, shares, starts, seed, friends_outcomes, friends_seed) {
    best <- function(outcomes, field) {
        result <- search_credit_pair(games, outcomes, field, starts, max_moves = 200L)
        if (!all(result$starts$converged)) stop_with_message("Pool search did not converge")
        result$pair
    }
    pairs <- lapply(option_fields(games, outcomes, shares, seed), function(field) best(outcomes, field))
    pairs$friends <- best(friends_outcomes,
        all_settings_field(games, friends_outcomes, shares, pool_option_sizes()[["friends"]], friends_seed))
    pairs
}

#' Read one season from the approved historical snapshot
#' @keywords internal
approved_public_field <- function(snapshot, year, games) {
    if (!identical(digest::digest(file = snapshot, algo = "sha256"), approved_public_snapshot())) {
        stop_with_message("Unapproved public snapshot")
    }
    field <- read_public_field(snapshot, year, games)
    stopifnot(identical(field$snapshot_sha256, approved_public_snapshot()))
    field
}

build_pool_options <- function(shares, year, games, app, original, teams, model, draws) {
    starts <- list(v1 = lapply(original, function(x) picks_to_vector(games, x)),
        current_app = app, public_favorites = public_favorite_pair(games, shares))
    seed <- as.integer(year) * 100L
    outcomes <- simulate_study_outcomes(games, teams, model, draws, 4000L, seed + 1L,
        posterior_seed = bracket_posterior_seed + seed + 1L)
    # 1,500 tournaments for each of the nine settings, as in the #116 confirmation.
    friends_outcomes <- simulate_study_outcomes(games, teams, model, draws, 13500L, seed + 10L,
        posterior_seed = bracket_posterior_seed + seed + 10L)
    pairs <- pool_option_pairs(games, outcomes, shares, starts, seed + 3L, friends_outcomes, seed + 11L)
    evaluation <- simulate_study_outcomes(games, teams, model, draws, 5000L, seed + 2L,
        posterior_seed = bracket_posterior_seed + seed + 2L)
    fields <- option_fields(games, evaluation, shares, seed + 4L)
    evidence <- pool_evidence(games, app, pairs, evaluation, fields, shares,
        function(a, b, round) calculate_win_probabilities(teams[[b]], teams[[a]],
            round, model, draws, deterministic = TRUE)$draws)
    evidence$year <- year
    list(pool_pairs = encode_pool_pairs(games, pairs), pool_evidence = evidence)
}

encode_pool_pairs <- function(games, pairs) {
    scored <- games$round != "First Four"
    encoded <- lapply(pairs, function(pair) {
        unname(lapply(pair, function(x) I(games$teams[x[scored]])))
    })
    stats::setNames(encoded, as.character(pool_option_sizes()[names(pairs)]))
}
