#!/usr/bin/env Rscript
# Exploratory comparison of two entries chosen together for the better ESPN
# score (#91) against the v1.0 expected-points pair, on a saved forecast bundle.
# Does not change the default entries.
#
# Usage: Rscript scripts/evaluate_joint_entries.R [--bundle=PATH] [--variant=CHAMPION:FINALIST]
#   [--selection-sims=N] [--evaluation-sims=N] [--max-moves=N]
# --variant edits the v1.0 entry with that champion so FINALIST wins its
# semifinal, and compares it with the v1.0 pair.

args <- commandArgs(trailingOnly = TRUE)
option <- function(name, default = NULL) {
    hit <- grep(sprintf("^--%s=", name), args, value = TRUE)
    if (length(hit)) sub(sprintf("^--%s=", name), "", hit[[1]]) else default
}
known <- "^--(bundle|variant|selection-sims|evaluation-sims|max-moves)="
if (any(!grepl(known, args))) {
    stop("Usage: Rscript scripts/evaluate_joint_entries.R [--bundle=PATH] [--variant=CHAMPION:FINALIST] [--selection-sims=N] [--evaluation-sims=N] [--max-moves=N]", call. = FALSE)
}
script <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
project_root <- normalizePath(file.path(dirname(normalizePath(script)), ".."))
setwd(project_root)
pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)

config <- normalize_project_paths(load_project_config())
bundle_path <- option("bundle", file.path(config$output$path, paste0(config$output$prefix, ".rds")))
bundle <- readRDS(bundle_path)
teams <- bundle$data$current_teams
opening <- bundle$data$current_play_in_results
year <- as.character(teams$Year[[1]])
pool <- resolve_pool_settings(config)
draws <- tournament_draw_budget(config)

# The default entries must reproduce the saved ones before anything is compared.
baseline <- generate_pool_entries(teams, bundle$model, draws, opening, pool$entries, pool$round_points,
    pool$champion_margin_points)
saved <- bundle$candidates
same <- length(saved) == length(baseline) && all(vapply(seq_along(saved), function(i) {
    isTRUE(all.equal(saved[[i]]$matchups, baseline[[i]]$matchups)) &&
        identical(saved[[i]]$champion, baseline[[i]]$champion) &&
        isTRUE(all.equal(saved[[i]]$expected_score, baseline[[i]]$expected_score)) &&
        isTRUE(all.equal(saved[[i]]$cost_vs_best, baseline[[i]]$cost_vs_best))
}, logical(1)))
if (!same) stop("Rebuilt v1.0 entries differ from the saved bundle", call. = FALSE)
cat("Rebuilt v1.0 entries match the saved matchups, champions and expected scores.\n")
if (length(baseline) != 2L) stop("The comparison needs two v1.0 entries", call. = FALSE)

tree <- attr(baseline, "tree")
# The saved fit can have fewer posterior draws than the requested budget.
draws <- nrow(tree$win_draws)
chosen <- choose_pool_entries(tree, teams, 2L, champion_margin = pool$champion_margin_points)
teams_by_name <- lapply(split(teams, teams$Team), function(team) team[1, , drop = FALSE])
joint <- choose_joint_pool_entries(tree, chosen$picks, teams_by_name, bundle$model, draws, pool$round_points,
    selection_sims = as.integer(option("selection-sims", 20000L)),
    evaluation_sims = as.integer(option("evaluation-sims", 20000L)),
    max_moves = as.integer(option("max-moves", 400L)))
games <- joint$games

# Realized scores when the tournament is complete.
results <- normalize_game_results(read_table_file(config$data$game_results_path))
main <- results %>% dplyr::filter(Year == year, round != "First Four")
complete <- nrow(main) == 63L
realized <- function(entries) {
    if (!complete) return(rep(NA_real_, nrow(entries)))
    built <- build_pool_candidate_brackets(entries, teams, bundle$model, draws, opening)
    vapply(built, function(candidate) {
        picks <- dplyr::filter(candidate$matchups, round != "First Four")
        score_bracket_against_results(picks, main, pool$round_points)$summary$bracket_score
    }, numeric(1))
}
as_entries <- function(pair) {
    points <- vapply(pair, function(pick) expected_points_of_picks(games, pick), numeric(1))
    tibble::tibble(entry = seq_along(pair), champion = games$teams[vapply(pair, function(pick) pick[[length(pick)]], integer(1))],
        expected_score = points, cost_vs_best = max(tree$best_value) - points,
        picks = lapply(pair, function(pick) vector_to_picks(games, pick)))
}
agreement <- function(pair) sum(pair[[1]] == pair[[2]] & games$round != "First Four")
changed_picks <- function(from, to) {
    differ <- which(from != to & games$round != "First Four")
    if (!length(differ)) return("none")
    paste(sprintf("%s %s to %s", games$round[differ], games$teams[from[differ]], games$teams[to[differ]]), collapse = "; ")
}

rows <- list(list(label = "v1.0 expected points", pair = joint$baseline))
rows[[2]] <- list(label = "Joint search", pair = joint$pair)
variant <- option("variant")
if (!is.null(variant)) {
    parts <- strsplit(variant, ":", fixed = TRUE)[[1]]
    root <- length(games$round)
    side <- which(games$teams[vapply(joint$baseline, `[[`, integer(1), root)] == parts[[1]])
    finalist <- match(parts[[2]], games$teams)
    semifinal <- which(games$round == "Final Four" & vapply(games$eligible, function(ids) finalist %in% ids, logical(1)))
    if (length(side) != 1L || length(semifinal) != 1L) stop("The variant must name a v1.0 champion and a team", call. = FALSE)
    edited <- joint$baseline
    edited[[side]] <- advance_pick(games, edited[[side]], semifinal, finalist)
    if (edited[[side]][[root]] != joint$baseline[[side]][[root]]) stop("The variant changed the champion", call. = FALSE)
    rows[[3]] <- list(label = sprintf("v1.0 with %s over its semifinal in the %s entry", parts[[2]], parts[[1]]), pair = edited)
}

summary <- purrr::map_dfr(rows, function(row) {
    compared <- compare_entry_pairs(games, joint$evaluation_outcomes, row$pair, joint$baseline)
    entries <- as_entries(row$pair)
    scores <- realized(entries)
    root <- length(games$round)
    original <- match_entry_champions(vapply(row$pair, `[[`, integer(1), root),
        vapply(joint$baseline, `[[`, integer(1), root))
    tibble::tibble(
        strategy = row$label,
        champions = paste(entries$champion, collapse = " / "),
        expected_points = paste(sprintf("%.2f", entries$expected_score), collapse = " / "),
        simulated_entry_means = paste(sprintf("%.2f", compared$proposed_entry_means[[1]]), collapse = " / "),
        expected_better_score = compared$proposed_best,
        difference_vs_v1 = compared$difference,
        difference_se = compared$difference_se,
        difference_lower = compared$difference_lower,
        difference_upper = compared$difference_upper,
        p_higher = compared$p_proposed_higher,
        p_lower = compared$p_proposed_lower,
        games_in_common = agreement(row$pair),
        realized_scores = paste(scores, collapse = " / "),
        realized_better = if (complete) max(scores) else NA_real_,
        changes_vs_v1 = paste(vapply(seq_along(row$pair), function(i) {
            changed_picks(joint$baseline[[original[[i]]]], row$pair[[i]])
        }, character(1)), collapse = " | ")
    )
})

out <- file.path(config$output$path, "joint_entries", year)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(summary, file.path(out, "joint_entries_comparison.csv"))
readr::write_csv(joint$search, file.path(out, "joint_entries_search.csv"))
# Per-tournament better scores on the evaluation tournaments, one column per strategy.
better <- purrr::map(rows, function(row) {
    do.call(pmax, lapply(row$pair, function(pick) score_picks_on_outcomes(games, joint$evaluation_outcomes, pick)))
})
names(better) <- c("v1", "joint", if (length(rows) > 2L) "variant")
readr::write_csv(tibble::as_tibble(better), file.path(out, "joint_entries_evaluation_scores.csv"))
budget <- joint$budget
selected <- which.max(joint$search$final_value)
status <- if (joint$search$converged[[selected]]) {
    "The selected start converged to a local optimum."
} else {
    "The selected start reached the move limit with an improving move remaining."
}
lines <- c(
    sprintf("# %s joint entries (exploratory, #91)", year), "",
    "Two entries chosen together to maximize the expected higher ESPN score, compared with the v1.0 expected-points pair. Same game model, eligible teams, Opening Round results, bracket paths, round weights and distinct-champion rule. 2026 informed the design, so this is an example, not evidence for adoption.", "",
    sprintf("Bundle `%s`. Rebuilt v1.0 entries matched the saved entries.", bundle_path),
    sprintf("Search: steepest ascent over single-entry moves from %d starts (the v1.0 pair and pairs of the %d leading champions), up to %d moves per start, on %d selection tournaments. Evaluation on %d independent tournaments with a separate posterior sampling seed. %d posterior draws. %.0f seconds. Global optimality is unproven.",
        budget$starts, budget$n_champions, budget$max_moves, budget$selection_sims, budget$evaluation_sims, budget$draws, budget$seconds),
    sprintf("%d of %d starts converged. Start %d had the best selection value (%.3f). %s",
        sum(joint$search$converged), nrow(joint$search), selected, joint$selection_value, status), "",
    "Differences are Monte Carlo estimates on the evaluation tournaments with 95% intervals from the paired standard error. They describe uncertainty under the model, not across seasons.", ""
)
for (i in seq_len(nrow(summary))) {
    row <- summary[i, ]
    lines <- c(lines, sprintf("## %s", row$strategy), "",
        sprintf("- Champions %s. Expected points %s (simulated %s). %d of 63 scored picks in common.", row$champions, row$expected_points, row$simulated_entry_means, row$games_in_common),
        sprintf("- Expected better score %.2f. Difference from v1.0 %+.3f (95%% interval %+.3f to %+.3f). Better than v1.0 in %.1f%% of tournaments, worse in %.1f%%.",
            row$expected_better_score, row$difference_vs_v1, row$difference_lower, row$difference_upper, 100 * row$p_higher, 100 * row$p_lower),
        if (complete) sprintf("- Realized %s scores %s, better %g.", year, row$realized_scores, row$realized_better),
        sprintf("- Changes from v1.0: %s.", row$changes_vs_v1), "")
}
writeLines(lines, file.path(out, "joint_entries.md"), useBytes = TRUE)
cat(file.path(out, "joint_entries.md"), "\n")
