# Selection only. Keep held-out evaluation and verdicts in the study.
pool_option_pairs <- function(games, outcomes, shares, starts, seed) {
    settings <- approved_pool_scenarios()$main
    people <- pool_credit_plan()$people
    opponents <- simulate_opponent_scores(games, outcomes, pool_person_types(games, shares),
        settings$mix, max(people) - 1L, reuse = settings$reuse,
        herd = settings$herd %||% 0, distinct_champions = isTRUE(settings$distinct_champions), seed = seed)
    fields <- nested_pool_fields(opponents, people)
    scored <- games$round != "First Four"
    pairs <- lapply(fields, function(field) {
        result <- search_credit_pair(games, outcomes, field, starts, max_moves = 200L)
        if (!all(result$starts$converged)) stop_with_message("Pool search did not converge")
        unname(lapply(result$pair, function(x) I(games$teams[x[scored]])))
    })
    stats::setNames(pairs, as.character(people))
}

build_pool_options <- function(snapshot, year, games, app, original, teams, model, draws) {
    if (!identical(digest::digest(file = snapshot, algo = "sha256"), approved_public_snapshot())) {
        stop_with_message("Unapproved public snapshot")
    }
    field <- read_public_field(snapshot, year, games)
    stopifnot(identical(field$snapshot_sha256, approved_public_snapshot()))
    starts <- list(v1 = lapply(original, function(x) picks_to_vector(games, x)),
        current_app = app, public_favorites = public_favorite_pair(games, field$shares))
    seed <- as.integer(year) * 100L
    outcomes <- simulate_study_outcomes(games, teams, model, draws, 4000L, seed + 1L,
        posterior_seed = bracket_posterior_seed + seed + 1L)
    pool_option_pairs(games, outcomes, field$shares, starts, seed + 3L)
}
