#!/usr/bin/env Rscript
# Research only. Do not use replay results to tune the strategies.
if (length(commandArgs(trailingOnly = TRUE))) {
    stop("Usage: Rscript scripts/backtest_joint_entries.R", call. = FALSE)
}
script <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
project_root <- normalizePath(file.path(dirname(normalizePath(script)), ".."))
setwd(project_root)
pkgload::load_all(project_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)

commit <- build_dashboard_build_metadata(project_root)$commit_full
if (is.na(commit) || !release_source_is_clean(project_root)) {
    stop("Run the paired replay from a clean committed checkout", call. = FALSE)
}
config <- normalize_project_paths(load_project_config())
plan <- paired_replay_plan(config)
years <- as.character(setdiff(2008:as.integer(plan$example), 2020L))
teams <- normalize_team_features(read_table_file(config$data$team_features_path))
results <- normalize_game_results(read_table_file(config$data$game_results_path))
teams <- teams[teams$Year %in% years, ]
results <- results[results$Year %in% years, ]
validate_team_features(teams)
validate_game_results(results)
assert_canonical_data_quality(teams, results)

run_id <- paste(format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), Sys.getpid(), sep = "-")
path <- run_paired_replay(teams, results, config, commit, run_id)
cat(file.path(path, "replay.md"), "\n")
