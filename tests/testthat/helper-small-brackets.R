# Small synthetic tournaments with exact outcome enumeration (shared by the joint and entry-set tests).
small_weights <- c("First Four" = 0, R1 = 1, R2 = 2, R3 = 4)

# Pairwise probabilities from fixed strengths, identical in every draw.
strength_draws <- function(strength) {
    function(team_a, team_b, round_name, teams_by_name, model_results, draws, seed = NULL) {
        p <- stats::plogis(strength[team_a] - strength[team_b])
        matrix(p, nrow = draws, ncol = length(p), byrow = TRUE)
    }
}

# An 8-slot bracket; a slot given as two names is an Opening Round game.
small_tree <- function(slots) {
    nodes <- lapply(slots, function(teams) list(type = "slot", teams = teams))
    for (round in c("R1", "R2", "R3")) {
        nodes <- lapply(seq(1L, length(nodes), by = 2L), function(i) list(type = "game", round = round, left = nodes[[i]], right = nodes[[i + 1L]]))
    }
    nodes[[1]]
}

annotated_small_tree <- function(slots, strength, play_in_winners = character()) {
    small_tree(slots) %>%
        annotate_win_probabilities(list(), list(engine = "fake"), draws = 1L, play_in_winners = play_in_winners) %>%
        annotate_best_values(small_weights)
}

# Every tournament outcome with its exact probability; every outcome is also a
# legal bracket.
enumerate_outcomes <- function(games, strength) {
    rows <- matrix(0L, nrow = 1L, ncol = length(games$round))
    prob <- 1
    for (g in seq_along(games$round)) {
        a <- if (games$left[[g]] > 0L) rows[, games$left[[g]]] else rep(games$left_team[[g]], nrow(rows))
        b <- if (games$right[[g]] > 0L) rows[, games$right[[g]]] else rep(games$right_team[[g]], nrow(rows))
        if (games$resolved[[g]] > 0L) {
            rows[, g] <- games$resolved[[g]]
            next
        }
        p <- stats::plogis(strength[games$teams[a]] - strength[games$teams[b]])
        top <- rows
        top[, g] <- a
        bottom <- rows
        bottom[, g] <- b
        rows <- rbind(top, bottom)
        prob <- c(prob * p, prob * (1 - p))
    }
    list(outcomes = rows, prob = prob)
}


# A bracket with 2^rounds slots, using round names R1, R2, ...
tiny_tree <- function(slots) {
    nodes <- lapply(slots, function(teams) list(type = "slot", teams = teams))
    round <- 1L
    while (length(nodes) > 1L) {
        nodes <- lapply(seq(1L, length(nodes), by = 2L), function(i) list(type = "game", round = paste0("R", round), left = nodes[[i]], right = nodes[[i + 1L]]))
        round <- round + 1L
    }
    nodes[[1]]
}

annotated_tiny_tree <- function(slots, weights = small_weights) {
    tiny_tree(slots) %>%
        annotate_win_probabilities(list(), list(engine = "fake"), draws = 1L) %>%
        annotate_best_values(weights)
}

# Best expected best-score over every set of k distinct brackets.
brute_force_best_set <- function(games, enumerated, k) {
    keys <- apply(enumerated$outcomes, 1, function(pick) entry_key(games, pick))
    brackets <- enumerated$outcomes[!duplicated(keys), , drop = FALSE]
    scores <- apply(brackets, 1, function(pick) score_picks_on_outcomes(games, enumerated$outcomes, pick))
    best <- -Inf
    for (chosen in utils::combn(nrow(brackets), k, simplify = FALSE)) {
        value <- expected_set_best(lapply(chosen, function(i) scores[, i]), enumerated$prob)
        best <- max(best, value)
    }
    best
}

baseline_pair <- function(tree, games) {
    seeds <- tibble::tibble(Team = games$teams, Seed = seq_along(games$teams))
    chosen <- choose_pool_entries(tree, seeds, n_entries = 2L, champion_margin = 0)
    chosen$picks
}

