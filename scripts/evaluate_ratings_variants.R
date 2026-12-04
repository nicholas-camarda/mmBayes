#!/usr/bin/env Rscript

# Team-ratings changes (#24), judged one at a time.
#
# For each prespecified variant, recompute every season's ratings from ESPN
# box scores through Selection Sunday, join them to the tournament rosters in
# the canonical workbook, and score the Barthag-only logistic forward in time
# on the 2016-2026 holdouts (main-bracket games, all earlier seasons, equal
# weight). Each variant is compared with the current ratings by paired
# held-out log loss. Decision rule (#24): adopt a change only if its best
# value beats the current ratings by more than 2 SE of the paired per-year
# difference; then confirm adopted changes together.
#
# Variants: recency half-life 30 or 60 days; margin cap 20 or 30 points per
# 100 possessions; preseason prior from last season's ratings regressed 40%
# toward the mean, weighted as 3 or 6 games. Overtime scaling is not tested:
# efficiencies are per possession, so overtime changes only tempo, which the
# Barthag-only model does not use.
#
# Writes to <runtime output>/ratings_variants/ with run_info.json.

find_script_path <- function() {
    args <- commandArgs(trailingOnly = FALSE)
    file_arg <- grep("^--file=", args, value = TRUE)
    if (length(file_arg) == 0) {
        return(normalizePath(getwd()))
    }
    normalizePath(sub("^--file=", "", file_arg[1]))
}

project_root <- normalizePath(file.path(dirname(find_script_path()), ".."))
suppressMessages(pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE))
library(dplyr)
logger::log_threshold(logger::WARN)

config <- load_project_config(file.path(project_root, "config.yml"))
out_dir <- file.path(config$output$path, "ratings_variants")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
unlink(file.path(out_dir, "run_info.json"))

workbook <- read_table_file(config$data$team_features_path) %>% mutate(Year = as.character(Year))
results <- normalize_game_results(read_table_file(config$data$game_results_path))
roster <- workbook %>% transmute(Year, Team, Seed = as.integer(Seed), Region, Conf = NA_character_)
years <- sort(as.integer(unique(workbook$Year)))
holdouts <- setdiff(2016:2026, 2020)

# Prior seasons: the year before the first tournament, and 2020 (no tournament;
# its season ended at the cancellation, before the scheduled Selection Sunday).
rated_years <- sort(unique(c(min(years) - 1L, years, 2020L)))
cutoff_for <- function(year) if (year == 2020L) as.Date("2020-03-15") else ratings_cutoff_date(year)
season_games <- lapply(stats::setNames(rated_years, rated_years), function(year) {
    paths <- download_espn_season_files(year, config$data$espn_raw_dir)
    data <- read_espn_season_files(paths)
    build_espn_team_games(data$team_box, data$schedule, cutoff_date = cutoff_for(year))
})
conferences <- espn_conference_names()
season_ratings <- function(year, ...) {
    compute_team_ratings(season_games[[as.character(year)]], cutoff_for(year), conferences, ...) %>%
        mutate(Year = as.character(year), .before = 1)
}

cat("Computing current ratings for", paste(range(rated_years), collapse = "-"), "\n")
base_ratings <- lapply(stats::setNames(rated_years, rated_years), season_ratings)

#' Last season's ratings regressed toward the mean, as a prior
prior_for <- function(year, keep = 0.6) {
    previous <- base_ratings[[as.character(year - 1L)]]
    previous %>%
        transmute(
            espn_team_id,
            prior_oe = mean(AdjOE) + keep * (AdjOE - mean(AdjOE)),
            prior_de = mean(AdjDE) + keep * (AdjDE - mean(AdjDE))
        )
}

variants <- list(
    current = list(),
    recency_30d = list(half_life_days = 30),
    recency_60d = list(half_life_days = 60),
    margin_cap_20 = list(margin_cap = 20),
    margin_cap_30 = list(margin_cap = 30),
    prior_3_games = list(prior_games = 3),
    prior_6_games = list(prior_games = 6)
)

evaluate_variant <- function(name, options) {
    cat("Variant", name, "\n")
    ratings <- purrr::map_dfr(years, function(year) {
        if (name == "current") {
            return(base_ratings[[as.character(year)]])
        }
        args <- options
        if (!is.null(args$prior_games)) args$prior <- prior_for(year)
        do.call(season_ratings, c(list(year), args))
    })
    features <- build_team_feature_dataset(ratings, roster) %>% normalize_team_features()
    if (nrow(features) != nrow(workbook)) {
        stop_with_message(sprintf("Variant %s rated %d tournament teams, expected %d", name, nrow(features), nrow(workbook)))
    }
    matchups <- build_explicit_matchup_history(features, results) %>% mutate(Year = as.character(Year))
    evaluate_logistic_history_grid(
        matchups,
        holdouts,
        list(barthag = actual_outcome ~ 0 + barthag_logit_diff),
        windows = Inf,
        half_lives = Inf
    ) %>%
        mutate(variant = name, .before = 1)
}

by_year <- purrr::imap_dfr(variants, function(options, name) evaluate_variant(name, options))
current <- by_year %>% filter(variant == "current") %>% select(holdout_year, current_log_loss = log_loss)
summary_tbl <- by_year %>%
    left_join(current, by = "holdout_year") %>%
    group_by(variant) %>%
    group_modify(function(rows, key) {
        d <- rows$log_loss - rows$current_log_loss
        pooled <- bind_rows(rows$predictions)
        bind_cols(
            tibble::tibble(
                holdout_years = nrow(rows),
                mean_log_loss = mean(rows$log_loss),
                mean_brier = mean(rows$brier),
                difference_vs_current = mean(d),
                se_difference = stats::sd(d) / sqrt(length(d)),
                years_better = sum(d < 0)
            ),
            calibration_fit(pooled$p, pooled$y)
        )
    }) %>%
    ungroup() %>%
    mutate(beats_current_by_2se = difference_vs_current < -2 * se_difference) %>%
    arrange(mean_log_loss)

readr::write_csv(by_year %>% select(-predictions), file.path(out_dir, "ratings_variants_by_year.csv"))
readr::write_csv(summary_tbl, file.path(out_dir, "ratings_variants_summary.csv"))
git <- function(...) system2("git", c("-C", project_root, ...), stdout = TRUE)
jsonlite::write_json(
    list(
        run_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
        commit = git("rev-parse", "HEAD")[[1]],
        working_tree_clean = length(git("status", "--porcelain")) == 0L,
        holdout_years = as.integer(holdouts)
    ),
    file.path(out_dir, "run_info.json"),
    auto_unbox = TRUE,
    pretty = TRUE
)

cat("\nSummary (difference = variant minus current ratings; negative is better):\n")
print(summary_tbl %>% mutate(across(where(is.numeric), ~ round(.x, 4))), width = 200)
cat("\nOutputs written to", out_dir, "\n")
