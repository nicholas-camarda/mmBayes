option_fields <- function(games, outcomes, shares, seed) {
    settings <- approved_pool_scenarios()$main
    people <- pool_credit_plan()$people
    opponents <- simulate_opponent_scores(games, outcomes, pool_person_types(games, shares),
        settings$mix, max(people) - 1L, reuse = settings$reuse,
        herd = settings$herd %||% 0, distinct_champions = isTRUE(settings$distinct_champions), seed = seed)
    nested_pool_fields(opponents, people)
}

pool_option_pairs <- function(games, outcomes, shares, starts, seed) {
    fields <- option_fields(games, outcomes, shares, seed)
    pairs <- lapply(fields, function(field) {
        result <- search_credit_pair(games, outcomes, field, starts, max_moves = 200L)
        if (!all(result$starts$converged)) stop_with_message("Pool search did not converge")
        result$pair
    })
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
    pairs <- pool_option_pairs(games, outcomes, shares, starts, seed + 3L)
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
    stats::setNames(encoded, as.character(pool_credit_plan()$people))
}
