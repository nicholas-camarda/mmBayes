#!/usr/bin/env Rscript

# Betting lines as a predictor (#25).
#
# Matches the free historical lines in the Project Vault (data/raw/odds/) to
# every tournament game, then tests the agreed market input forward in time:
# each team gets half the logit gap between the market's and the Barthag-only
# model's chance in its first game, and the combined model
#   P(A wins) = logistic(b1 x barthag_logit_diff + b2 x (adj_A - adj_B))
# is compared with Barthag only by paired held-out log loss on main-bracket
# games. Closing lines: holdouts 2016-2026 (no 2020). Opening lines: holdouts
# 2016-2022, using only seasons where every first game has an opening line.
#
# Writes to <runtime output>/betting_lines/: the per-game line table, source
# coverage, per-year and summary results, and run_info.json.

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
out_dir <- file.path(config$output$path, "betting_lines")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
unlink(file.path(out_dir, "run_info.json"))
data_dir <- dirname(config$data$game_results_path)

features <- normalize_team_features(read_table_file(config$data$team_features_path))
results <- normalize_game_results(read_table_file(config$data$game_results_path))
matchups <- build_explicit_matchup_history(features, results)

lines <- build_tournament_lines(results, file.path(data_dir, "raw", "odds"), config$data$espn_raw_dir)
readr::write_csv(lines, file.path(out_dir, "tournament_lines.csv"))
coverage <- lines %>%
    group_by(Year) %>%
    summarise(
        games = n(),
        close_line = sum(!is.na(close_spread)),
        open_line = sum(!is.na(open_spread)),
        from_archive = sum(close_source %in% "sbr"),
        from_espn = sum(close_source %in% "espn"),
        from_github_set = sum(close_source %in% "zachmayer"),
        sources_disagree = sum(sources_disagree),
        .groups = "drop"
    )
readr::write_csv(coverage, file.path(out_dir, "line_coverage_by_year.csv"))

summarise_variant <- function(by_year, label) {
    market_vs <- by_year %>%
        select(holdout_year, model, first_round_log_loss) %>%
        tidyr::pivot_wider(names_from = model, values_from = first_round_log_loss)
    d_market <- market_vs$market_only - market_vs$barthag
    wide <- by_year %>%
        filter(model != "market_only") %>%
        select(holdout_year, model, log_loss, first_round_log_loss, later_log_loss) %>%
        tidyr::pivot_wider(names_from = model, values_from = c(log_loss, first_round_log_loss, later_log_loss))
    paired <- function(a, b) {
        d <- a - b
        c(mean = mean(d), se = stats::sd(d) / sqrt(length(d)), better = sum(d < 0), years = length(d))
    }
    all_games <- paired(wide$log_loss_barthag_market, wide$log_loss_barthag)
    first_round <- paired(wide$first_round_log_loss_barthag_market, wide$first_round_log_loss_barthag)
    later <- paired(wide$later_log_loss_barthag_market, wide$later_log_loss_barthag)
    pooled <- by_year %>%
        filter(model != "market_only") %>%
        group_by(model) %>%
        group_modify(function(rows, key) {
            p <- bind_rows(rows$predictions)
            bind_cols(
                tibble::tibble(
                    mean_log_loss = mean(rows$log_loss),
                    mean_brier = mean(rows$brier),
                    mean_accuracy = mean(rows$accuracy),
                    mean_b_market = mean(rows$b_market)
                ),
                calibration_fit(p$p, p$y)
            )
        }) %>%
        ungroup()
    pooled %>%
        mutate(
            lines = label,
            holdout_years = nrow(wide),
            .before = 1
        ) %>%
        left_join(
            tibble::tibble(
                model = "barthag_market",
                paired_difference = all_games[["mean"]],
                paired_se = all_games[["se"]],
                years_better = all_games[["better"]],
                first_round_difference = first_round[["mean"]],
                first_round_se = first_round[["se"]],
                later_rounds_difference = later[["mean"]],
                later_rounds_se = later[["se"]]
            ),
            by = "model"
        ) %>%
        bind_rows(tibble::tibble(
            lines = label,
            holdout_years = length(d_market),
            model = "market_only (first round)",
            first_round_difference = mean(d_market),
            first_round_se = stats::sd(d_market) / sqrt(length(d_market)),
            years_better = sum(d_market < 0)
        ))
}

close_matchups <- attach_spreads(matchups, lines, "close_spread")
close_by_year <- evaluate_market_adjustment(close_matchups, setdiff(2016:2026, 2020))
# Opening lines: only seasons where every first game has one (2023 has none;
# 2012 and 2014 each miss one game), holdouts through 2022.
open_matchups <- attach_spreads(matchups, lines, "open_spread")
open_complete <- open_matchups %>%
    filter(as.character(round) %in% c("First Four", "Round of 64")) %>%
    group_by(Year) %>%
    summarise(complete = all(!is.na(spread)), .groups = "drop") %>%
    filter(complete) %>%
    pull(Year)
open_matchups <- open_matchups %>% filter(Year %in% open_complete, as.integer(as.character(Year)) <= 2022L)
cat("Opening-line seasons used:", paste(sort(unique(as.character(open_matchups$Year))), collapse = ", "), "\n")
open_by_year <- evaluate_market_adjustment(open_matchups, intersect(setdiff(2016:2022, 2020), as.integer(as.character(open_complete))))

by_year <- bind_rows(
    close_by_year %>% mutate(lines = "closing", .before = 1),
    open_by_year %>% mutate(lines = "opening", .before = 1)
)
summary_tbl <- bind_rows(
    summarise_variant(close_by_year, "closing"),
    summarise_variant(open_by_year, "opening")
)
readr::write_csv(by_year %>% select(-predictions), file.path(out_dir, "market_adjustment_by_year.csv"))
readr::write_csv(summary_tbl, file.path(out_dir, "market_adjustment_summary.csv"))

git <- function(...) system2("git", c("-C", project_root, ...), stdout = TRUE)
jsonlite::write_json(
    list(
        run_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
        commit = git("rev-parse", "HEAD")[[1]],
        working_tree_clean = length(git("status", "--porcelain")) == 0L
    ),
    file.path(out_dir, "run_info.json"),
    auto_unbox = TRUE,
    pretty = TRUE
)

cat("\nLine coverage by year:\n")
print(coverage, n = 30)
cat("\nPer-year held-out log loss (main-bracket games):\n")
print(
    by_year %>%
        filter(model != "market_only") %>%
        select(lines, holdout_year, model, log_loss) %>%
        tidyr::pivot_wider(names_from = model, values_from = log_loss) %>%
        mutate(difference = barthag_market - barthag) %>%
        mutate(across(where(is.numeric) & !holdout_year, ~ round(.x, 4))),
    n = 30
)
cat("\nSummary (difference = market minus Barthag only; negative favors the market input):\n")
print(summary_tbl %>% mutate(across(where(is.numeric), ~ round(.x, 4))), width = 220)
cat("\nOutputs written to", out_dir, "\n")
