#!/usr/bin/env Rscript

# Backtest of the pool-entry method (#13).
#
# For each holdout tournament (2016-2026, no 2020), fit the production
# Barthag-only Stan model on every earlier season, build the pool entries with
# the configured settings, and score them against the actual results under the
# configured round points. The comparison is the previous Candidate 1: the
# bracket that takes the model's favorite in every game.
#
# Writes <runtime output>/pool_entries_backtest/pool_entries_backtest_by_year.csv
# and pool_entries_backtest_summary.csv.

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
pool <- resolve_pool_settings(config)
out_dir <- file.path(config$output$path, "pool_entries_backtest")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

features <- normalize_team_features(read_table_file(config$data$team_features_path))
results <- normalize_game_results(read_table_file(config$data$game_results_path))
raw_result_columns <- c("Year", "region", "round", "game_index", "teamA", "teamB", "teamA_seed", "teamB_seed", "winner")
holdout_years <- setdiff(2016:2026, 2020)

score_matchups <- function(matchups, holdout_results, year) {
    predicted <- matchups %>% mutate(Year = as.character(year))
    actual <- holdout_results %>% select(Year, region, round, game_index, winner)
    score_bracket_against_results(predicted, actual, round_weights = pool$round_points)$summary
}

rows <- purrr::map_dfr(as.character(holdout_years), function(year) {
    message("Holdout ", year)
    train_years <- training_seasons(unique(features$Year), year, Inf)
    train_matchups <- build_explicit_matchup_history(
        features %>% filter(Year %in% train_years),
        results %>% filter(Year %in% train_years) %>% select(all_of(raw_result_columns))
    )
    model <- fit_tournament_model(
        historical_matchups = train_matchups,
        predictor_columns = config$model$required_predictors,
        engine = "stan_glm",
        random_seed = config$model$random_seed,
        include_diagnostics = FALSE,
        cache_dir = config$output$model_cache_path,
        use_cache = TRUE,
        interaction_terms = NULL,
        prior_type = config$model$prior_type
    )
    holdout_teams <- features %>% filter(Year == year)
    holdout_results <- results %>% filter(Year == year)
    entries <- generate_pool_entries(
        holdout_teams, model,
        draws = config$model$n_draws,
        n_entries = pool$entries,
        round_weights = pool$round_points,
        champion_margin = pool$champion_margin_points
    )
    favorite <- flatten_matchup_results(simulate_full_bracket(holdout_teams, model, draws = config$model$n_draws, log_matchups = FALSE, log_stage_progress = FALSE))
    champion <- results %>% filter(Year == year, round == "Championship") %>% pull(winner)

    entry_rows <- purrr::map_dfr(entries, function(entry) {
        score_matchups(entry$matchups, holdout_results, year) %>%
            transmute(year, bracket = paste("entry", entry$candidate_id), champion_pick = entry$champion,
                      expected_score = entry$expected_score, actual_score = bracket_score, correct_picks)
    })
    favorite_champion <- favorite$winner[favorite$round == "Championship"]
    favorite_row <- score_matchups(favorite, holdout_results, year) %>%
        transmute(year, bracket = "favorite in every game", champion_pick = favorite_champion,
                  expected_score = NA_real_, actual_score = bracket_score, correct_picks)
    bind_rows(entry_rows, favorite_row) %>% mutate(actual_champion = champion, champion_correct = champion_pick == champion)
})

summary_tbl <- rows %>%
    group_by(bracket) %>%
    summarise(
        holdout_years = n(),
        mean_expected_score = mean(expected_score),
        mean_actual_score = mean(actual_score),
        se_actual_score = sd(actual_score) / sqrt(n()),
        champions_correct = sum(champion_correct),
        .groups = "drop"
    )
best_of_entries <- rows %>%
    filter(startsWith(bracket, "entry")) %>%
    group_by(year) %>%
    summarise(best_entry_score = max(actual_score), .groups = "drop")

readr::write_csv(rows, file.path(out_dir, "pool_entries_backtest_by_year.csv"))
readr::write_csv(summary_tbl, file.path(out_dir, "pool_entries_backtest_summary.csv"))
print(as.data.frame(rows), digits = 4)
print(as.data.frame(summary_tbl), digits = 4)
cat("Mean score of the better of the entries each year:", round(mean(best_of_entries$best_entry_score), 1), "\n")
cat("Outputs written to", out_dir, "\n")
