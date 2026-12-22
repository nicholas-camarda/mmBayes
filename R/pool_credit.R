#' First-place credit in a simulated bracket pool (#96)
#'
#' Shared by the research study and optional dashboard pool selection.
#'
#' Every person in the pool enters exactly two brackets. Each simulated
#' tournament awards one unit of first-place credit, split equally among all
#' brackets tied for the highest score, with no tiebreaker. A person's credit is
#' the number of their brackets at the top score divided by the number of
#' brackets at that score. If our two brackets and one other bracket tie for
#' first, our credit is 2/3; if our two brackets tie alone, it is 1. Identical
#' brackets are separate entries and each takes its share. The strategy
#' objective is the expected credit over simulated tournaments.
#'
#' Points use the project's round weights (one tenth of ESPN's 10 to 320 per
#' round). Multiplying every weight by ten changes no ranking or tie, so the
#' credit is the same as under ESPN's points.

#' Pool sizes and entry rules agreed for #96
#' @return A list with `people` (persons per pool, including us),
#'   `entries_per_person` and `round_points`.
#' @keywords internal
pool_credit_plan <- function() {
    list(people = c(small = 10L, medium = 50L, large = 500L), entries_per_person = 2L,
        round_points = default_round_weights())
}

#' Check that every person in a pool has the agreed number of entries
#' @param owners Person for each entry.
#' @param us Our person, or `NULL` when `owners` holds opponents only.
#' @param entries_per_person Entries each person must have.
#' @return `owners` as character, invisibly.
#' @keywords internal
check_pool_owners <- function(owners, us = NULL, entries_per_person = 2L) {
    owners <- as.character(owners)
    if (!length(owners) || anyNA(owners) || any(owners == "")) {
        stop_with_message("Every entry needs a person")
    }
    counts <- table(owners)
    if (any(counts != entries_per_person)) {
        stop_with_message(sprintf("Every person needs exactly %d entries", entries_per_person))
    }
    opponents <- setdiff(names(counts), us)
    if (!is.null(us) && !as.character(us) %in% names(counts)) {
        stop_with_message("Our entries are missing from the pool")
    }
    if (!length(opponents)) stop_with_message("A pool needs at least one opponent")
    invisible(owners)
}

#' Check a tournaments x entries score matrix
#' @param scores Points matrix.
#' @param n_entries Required number of columns.
#' @return `scores`, invisibly.
#' @keywords internal
check_pool_scores <- function(scores, n_entries) {
    if (!is.matrix(scores) || !is.numeric(scores) || !nrow(scores) || ncol(scores) != n_entries) {
        stop_with_message("Scores need one row per tournament and one column per entry")
    }
    # Ties are compared exactly, so points must be whole numbers.
    if (any(!is.finite(scores)) || any(scores != round(scores))) {
        stop_with_message("Scores must be finite whole points")
    }
    invisible(scores)
}

#' Score every pool entry on the same simulated tournaments
#' @param games Games from [flatten_bracket_games()].
#' @param outcomes Tournaments x games winner matrix.
#' @param entries List of pick vectors.
#' @return A tournaments x entries matrix of points.
#' @keywords internal
pool_entry_scores <- function(games, outcomes, entries) {
    scores <- vapply(entries, function(pick) score_picks_on_outcomes(games, outcomes, pick), numeric(nrow(outcomes)))
    matrix(scores, nrow = nrow(outcomes), ncol = length(entries))
}

#' Our first-place credit in each simulated tournament
#' @param scores Tournaments x entries points matrix covering the whole pool.
#' @param owners Person for each entry (column).
#' @param us Our person.
#' @param entries_per_person Entries each person must have.
#' @return Our credit per tournament: our entries at the top score divided by
#'   all entries at that score.
#' @keywords internal
first_place_credit <- function(scores, owners, us, entries_per_person = 2L) {
    check_pool_scores(scores, length(owners))
    owners <- check_pool_owners(owners, us, entries_per_person)
    top <- scores == apply(scores, 1L, max)
    rowSums(top[, owners == as.character(us), drop = FALSE]) / rowSums(top)
}

#' Summarize the opponents' top score in each simulated tournament
#'
#' Our credit depends on the opponents only through their top score and how
#' many of their entries reach it, so one summary per field serves every pair
#' of ours compared on that field.
#'
#' @param scores Tournaments x entries points matrix for the opponents only.
#' @param owners Person for each opponent entry.
#' @param entries_per_person Entries each person must have.
#' @return A list with `top` (opponents' highest score) and `count` (opponent
#'   entries at that score) per tournament.
#' @keywords internal
pool_field_summary <- function(scores, owners, entries_per_person = 2L) {
    check_pool_scores(scores, length(owners))
    check_pool_owners(owners, NULL, entries_per_person)
    top <- apply(scores, 1L, max)
    list(top = top, count = rowSums(scores == top))
}

#' Our first-place credit from an opponent summary
#' @param ours Tournaments x entries points matrix for our entries.
#' @param field Result of [pool_field_summary()] on the same tournaments.
#' @param entries_per_person Entries we must have.
#' @return Our credit per tournament, equal to [first_place_credit()] on the
#'   full pool.
#' @keywords internal
summary_credit <- function(ours, field, entries_per_person = 2L) {
    check_pool_scores(ours, entries_per_person)
    if (length(field$top) != nrow(ours) || length(field$count) != nrow(ours)) {
        stop_with_message("Our scores and the field summary need the same tournaments")
    }
    best <- apply(ours, 1L, max)
    at_best <- rowSums(ours == best)
    ifelse(best > field$top, 1, ifelse(best == field$top, at_best / (at_best + field$count), 0))
}

#' Check public team-by-round pick shares against a bracket
#'
#' @param games Games from [flatten_bracket_games()].
#' @param shares List aligned with `games$eligible`: for each game, the share of
#'   brackets picking each eligible team to win it.
#' @param tolerance Allowed rounding error.
#' @return `shares`, invisibly. Each game's shares must be nonnegative and sum to
#'   one, and no team can be picked to win a game more often than its previous
#'   game.
#' @keywords internal
check_pick_shares <- function(games, shares, tolerance = 1e-9) {
    if (length(shares) != length(games$eligible) ||
        !all(lengths(shares) == lengths(games$eligible))) {
        stop_with_message("Pick shares need one value per eligible team in every game")
    }
    for (g in seq_along(shares)) {
        s <- shares[[g]]
        if (anyNA(s) || any(s < 0) || abs(sum(s) - 1) > tolerance) {
            stop_with_message("Each game's pick shares must be nonnegative and sum to one")
        }
        for (child in c(games$left[[g]], games$right[[g]])) {
            if (child == 0L) next
            inside <- match(games$eligible[[child]], games$eligible[[g]])
            if (any(s[inside] > shares[[child]] + tolerance)) {
                stop_with_message("A team cannot be picked to win a game more often than its previous game")
            }
        }
    }
    invisible(shares)
}

#' Pick probabilities for one side of a game whose winner came from the other side
#'
#' Drawing the champion first and then, in each game, the side the winner did
#' not come from with these probabilities gives every team its share in every
#' game: P(u wins child) = s(u, game) + (1 - sum over the child's teams of
#' s(v, game)) q(u).
#'
#' @param games,shares As in [check_pick_shares()].
#' @param g Game index.
#' @param child Child game index of `g`.
#' @return Probabilities over `games$eligible[[child]]`.
#' @keywords internal
other_side_probabilities <- function(games, shares, g, child) {
    above <- shares[[g]][match(games$eligible[[child]], games$eligible[[g]])]
    rest <- pmax(shares[[child]] - above, 0)
    if (sum(rest) <= 0) return(shares[[child]])
    rest / sum(rest)
}

#' Fixed quantities for drawing brackets from one set of pick shares
#'
#' @param games,shares As in [check_pick_shares()].
#' @return `champion`, the cumulative title shares, and `sides`, one entry per
#'   game that feeds a later game: which teams can win it and the cumulative
#'   [other_side_probabilities()].
#' @keywords internal
public_draw_plan <- function(games, shares) {
    check_pick_shares(games, shares)
    n_games <- length(games$round)
    sides <- vector("list", n_games)
    for (g in seq_len(n_games)) {
        for (child in c(games$left[[g]], games$right[[g]])) {
            if (child == 0L) next
            sides[[child]] <- list(eligible = seq_along(games$teams) %in% games$eligible[[child]],
                cumulative = cumsum(other_side_probabilities(games, shares, g, child)))
        }
    }
    list(champion = cumsum(shares[[n_games]]), sides = sides)
}

#' Legal brackets drawn from public team-by-round pick shares
#'
#' @param games,shares As in [check_pick_shares()].
#' @param uniforms Brackets x games matrix of uniform draws; entry `[i, g]`
#'   decides game `g` of bracket `i` when that game is not already fixed by a
#'   later pick.
#' @param plan [public_draw_plan()] for these games and shares.
#' @return Brackets x games matrix of picked team ids. Every bracket is legal,
#'   and over draws each team wins each game at its share.
#' @keywords internal
draw_public_brackets <- function(games, shares, uniforms, plan = public_draw_plan(games, shares)) {
    force(plan)
    n_games <- length(games$round)
    if (!is.matrix(uniforms) || ncol(uniforms) != n_games || anyNA(uniforms) ||
        any(uniforms < 0 | uniforms > 1)) {
        stop_with_message("Uniform draws need one column per game")
    }
    pick_from <- function(teams, cumulative, u) {
        teams[pmin(findInterval(u, cumulative, left.open = TRUE) + 1L, length(teams))]
    }
    picks <- matrix(0L, nrow(uniforms), n_games)
    picks[, n_games] <- pick_from(games$eligible[[n_games]], plan$champion, uniforms[, n_games])
    for (g in rev(seq_len(n_games))) {
        for (child in c(games$left[[g]], games$right[[g]])) {
            if (child == 0L) next
            side <- plan$sides[[child]]
            winners <- picks[, g]
            fresh <- which(!side$eligible[winners])
            if (length(fresh)) {
                winners[fresh] <- pick_from(games$eligible[[child]], side$cumulative, uniforms[fresh, child])
            }
            picks[, child] <- winners
        }
    }
    picks
}

#' Probability that [draw_public_brackets()] returns one bracket
#' @param games,shares As in [check_pick_shares()].
#' @param pick A legal pick vector.
#' @return The exact probability.
#' @keywords internal
public_bracket_probability <- function(games, shares, pick) {
    n_games <- length(pick)
    prob <- shares[[n_games]][match(pick[[n_games]], games$eligible[[n_games]])]
    for (g in seq_len(n_games)) {
        for (child in c(games$left[[g]], games$right[[g]])) {
            if (child == 0L || pick[[g]] %in% games$eligible[[child]]) next
            q <- other_side_probabilities(games, shares, g, child)
            prob <- prob * q[match(pick[[child]], games$eligible[[child]])]
        }
    }
    prob
}

#' Two correlated public brackets for each simulated person
#'
#' Both entries use [draw_public_brackets()]. In each game the second entry
#' reuses the first entry's uniform draw with probability `reuse`, otherwise it
#' takes a fresh one. Each entry's draws are still uniform, so each entry on its
#' own keeps every team's pick share; the two may share a champion. `reuse = 0`
#' gives independent entries and `reuse = 1` identical ones.
#'
#' @param games,shares As in [check_pick_shares()].
#' @param people Number of simulated people.
#' @param reuse Probability that a game's draw is shared between a person's
#'   two entries.
#' @param seed Random seed.
#' @return A list with `first` and `second`, each people x games pick matrices.
#' @keywords internal
draw_person_entries <- function(games, shares, people, reuse, seed) {
    if (!is.numeric(reuse) || length(reuse) != 1L || is.na(reuse) || reuse < 0 || reuse > 1) {
        stop_with_message("The shared-draw probability must be between 0 and 1")
    }
    n_games <- length(games$round)
    withr::with_seed(seed, {
        first <- matrix(stats::runif(people * n_games), people, n_games)
        fresh <- matrix(stats::runif(people * n_games), people, n_games)
        shared <- matrix(stats::runif(people * n_games) < reuse, people, n_games)
    })
    entry_pair_from_uniforms(games, shares, first, fresh, shared)
}
