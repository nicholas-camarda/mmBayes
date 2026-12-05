#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || (length(args) == 1L && !grepl("^--year=[0-9]{4}$", args))) {
    stop("Usage: Rscript scripts/backtest_pool_entries.R [--year=2027]", call. = FALSE)
}
script <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
project_root <- normalizePath(file.path(dirname(normalizePath(script)), ".."))
setwd(project_root)
pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)

config <- normalize_project_paths(load_project_config())
teams <- normalize_team_features(read_table_file(config$data$team_features_path))
games <- normalize_game_results(read_table_file(config$data$game_results_path))
assert_canonical_data_quality(teams, games)
latest <- as.integer(get_bracket_year(teams))
finished <- sum(games$Year == as.character(latest)) == sum(expected_completed_round_counts(latest))
year <- if (length(args)) as.integer(sub("^--year=", "", args)) else latest + as.integer(finished)
config$output$path <- file.path(config$output$path, "pool_entries_backtest")
history <- load_tournament_history(config, teams, games, year)
code <- build_dashboard_build_metadata(project_root)$commit_full
paths <- write_annual_tuning(prepare_annual_tuning(config, history, code), config)
cat(paste(paths, collapse = "\n"), "\n")
