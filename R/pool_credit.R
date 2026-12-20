#' First-place credit in a simulated bracket pool (#96)
#'
#' Research helpers for #96. They are not called by the live entry pipeline,
#' the dashboards or the annual replay.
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
