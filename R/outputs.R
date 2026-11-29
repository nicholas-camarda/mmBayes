#' Sync the built static dashboard frontend into output directories
#'
#' Extract a cache-busting token from a dashboard_payloads.js shim.
#'
#' @param payload_js_path Path to dashboard_payloads.js.
#'
#' @return A URL-safe token, or NULL when the file is missing.
#' @keywords internal
extract_payload_cache_token <- function(payload_js_path) {
    if (!file.exists(payload_js_path)) {
        return(NULL)
    }
    line <- readLines(payload_js_path, n = 1L, warn = FALSE)
    token <- stringr::str_match(line, '"commit_short":"([^"]+)"')[, 2]
    if (is.na(token)) {
        token <- stringr::str_match(line, '"generated_at":"([^"]+)"')[, 2]
    }
    if (is.na(token)) {
        token <- format(file.info(payload_js_path)$mtime, "%Y%m%d%H%M%S")
    }
    gsub("[^A-Za-z0-9._-]", "", token)
}

#' Append a version query to dashboard_payloads.js script tags in app HTML.
#'
#' @param app_dir Directory containing index.html and technical.html.
#' @param token Cache-busting token.
#'
#' @return Invisibly NULL.
#' @keywords internal
patch_app_html_payload_cache_bust <- function(app_dir, token) {
    if (is.null(token) || !nzchar(token)) {
        return(invisible(NULL))
    }
    for (page in c("index.html", "technical.html")) {
        path <- file.path(app_dir, page)
        if (!file.exists(path)) {
            next
        }
        html <- readLines(path, warn = FALSE)
        html <- gsub(
            '(src="./dashboard_payloads\\.js)(\\?[^"]*)?(")',
            sprintf('\\1?v=%s\\3', token),
            html,
            perl = TRUE
        )
        writeLines(html, path, useBytes = TRUE)
    }
    invisible(NULL)
}

#' Copies frontend/dist plus the runtime dashboard_payloads.js shim into
#' an app/ directory under the runtime output dir and, optionally, the
#' tracked repo output dir. Soft-skips when the frontend has not been
#' built so R-only workflows never require Node.
#'
#' @param project_root The repository root containing frontend/.
#' @param runtime_output_dir Runtime output directory holding payload artifacts.
#' @param repo_output_dir Optional tracked repo output directory.
#'
#' @return Invisibly, the synced app directories.
#' @keywords internal
sync_frontend_app <- function(project_root, runtime_output_dir, repo_output_dir = NULL) {
    dist_dir <- file.path(project_root, "frontend", "dist")
    if (!dir.exists(dist_dir)) {
        stop_with_message(paste0(
            "Frontend app build not found at frontend/dist. ",
            "Run `cd frontend && npm install && npm run build` before dashboard publication."
        ))
    }

    payload_js <- file.path(runtime_output_dir, "dashboard_payloads.js")
    targets <- c(
        file.path(runtime_output_dir, "app"),
        if (!is.null(repo_output_dir)) file.path(repo_output_dir, "app")
    )
    for (target in targets) {
        unlink(target, recursive = TRUE)
        dir.create(target, recursive = TRUE, showWarnings = FALSE)
        file.copy(
            list.files(dist_dir, full.names = TRUE),
            target,
            recursive = TRUE,
            overwrite = TRUE
        )
        if (file.exists(payload_js)) {
            target_payload_js <- file.path(target, "dashboard_payloads.js")
            file.copy(payload_js, target_payload_js, overwrite = TRUE)
            patch_app_html_payload_cache_bust(
                target,
                extract_payload_cache_token(target_payload_js)
            )
        }
    }
    invisible(targets)
}

#' Provide a default for `NULL`
#'
#' @param x A value to test.
#' @param y A fallback used when `x` is `NULL`.
#'
#' @return `x` when non-`NULL`, otherwise `y`.
#' @keywords internal
`%||%` <- function(x, y) {
    if (is.null(x)) y else x
}

#' Build shareable dashboard metadata for rendered HTML artifacts
#'
#' @param project_root Repository root used for git metadata.
#' @param rendered_at Render timestamp to stamp into the dashboard.
#' @param repo_snapshot_synced Whether the tracked repo dashboard snapshot was
#'   synced as part of the same operator run.
#'
#' @return A named list of dashboard build metadata.
#' @keywords internal
build_dashboard_build_metadata <- function(project_root,
                                           rendered_at = Sys.time(),
                                           repo_snapshot_synced = FALSE) {
    project_root <- normalizePath(project_root, winslash = "/", mustWork = FALSE)

    run_git <- function(args) {
        output <- tryCatch(
            system2("git", c("-C", project_root, args), stdout = TRUE, stderr = FALSE),
            error = function(e) structure(character(), status = 1L)
        )
        status <- attr(output, "status")
        if (is.null(status)) {
            status <- 0L
        }
        if (!identical(status, 0L) || length(output) == 0L) {
            return(NA_character_)
        }
        trimws(output[[1]])
    }

    rendered_at <- as.POSIXct(rendered_at, tz = Sys.timezone())
    rendered_label <- format(rendered_at, "%B %d, %Y at %I:%M %p %Z")
    commit_full <- run_git(c("rev-parse", "HEAD"))
    commit_short <- if (!is.na(commit_full)) substr(commit_full, 1L, 7L) else NA_character_

    list(
        rendered_at = rendered_at,
        rendered_at_label = rendered_label,
        commit_full = commit_full,
        commit_short = commit_short,
        repo_snapshot_synced = isTRUE(repo_snapshot_synced),
        repo_snapshot_label = if (isTRUE(repo_snapshot_synced)) {
            "Synced to tracked repo output in this run"
        } else {
            "Runtime render only"
        }
    )
}

#' Write candidate summaries, decision sheets, and dashboard artifacts
#'
#' @param bracket_year The active bracket year.
#' @param candidates A list of candidate bracket objects.
#' @param output_dir Directory used for output artifacts.
#' @param backtest Optional backtest result bundle.
#' @param model_overview Optional model-overview bundle for the dashboard.
#' @param quality_signature Optional fingerprint used to match a cached quality artifact.
#' @param play_in_resolution Optional one-row tibble from
#'   [summarize_play_in_resolution()] describing whether unresolved simulated
#'   First Four slots remain in the active bracket.
#' @param total_points_predictions Optional list returned by
#'   [predict_candidate_total_points()].
#' @param model_comparison Optional comparison bundle for Stan GLM vs BART.
#'
#' @return A list of decision-artifact file paths and the in-memory decision
#'   sheet.
#' @export
save_decision_outputs <- function(bracket_year, candidates, output_dir = default_runtime_output_root(), current_teams = NULL, backtest = NULL, model_overview = NULL, quality_signature = NULL, play_in_resolution = NULL, total_points_predictions = NULL, live_performance = NULL, model_comparison = NULL, allow_cached_quality = FALSE, dashboard_build_metadata = NULL) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    decision_sheet <- build_decision_sheet(candidates)
    model_overview <- normalize_model_overview(model_overview)
    summary_path <- file.path(output_dir, "bracket_candidates.txt")
    rds_path <- file.path(output_dir, "bracket_candidates.rds")
    decision_sheet_path <- file.path(output_dir, "bracket_decision_sheet.csv")
    tiebreaker_summary_path <- file.path(output_dir, "championship_tiebreaker_summary.csv")
    championship_distribution_path <- file.path(output_dir, "championship_tiebreaker_distribution.csv")
    matchup_totals_path <- file.path(output_dir, "candidate_matchup_total_points.csv")

    saveRDS(candidates, rds_path)
    utils::write.csv(decision_sheet, decision_sheet_path, row.names = FALSE)

    if (!is.null(total_points_predictions)) {
        utils::write.csv(total_points_predictions$candidate_summaries, tiebreaker_summary_path, row.names = FALSE)
        utils::write.csv(total_points_predictions$championship_distribution, championship_distribution_path, row.names = FALSE)
        utils::write.csv(total_points_predictions$matchup_summaries, matchup_totals_path, row.names = FALSE)
    }

    candidate_csv_paths <- vapply(candidates, function(candidate) {
        path <- file.path(output_dir, sprintf("bracket_candidate_%s.csv", candidate$candidate_id))
        utils::write.csv(candidate$matchups, path, row.names = FALSE)
        path
    }, character(1))

    sink(summary_path)
    cat(sprintf("Bracket year: %s\n\n", bracket_year))
    for (candidate in candidates) {
        cat(sprintf("Entry %s\n", candidate$candidate_id))
        cat(sprintf("Champion: %s\n", candidate$champion))
        cat(sprintf("Final Four: %s\n", candidate$final_four))
        cat(sprintf("Expected score: %.1f (%.1f below the best bracket)\n", candidate$expected_score, candidate$cost_vs_best))
        cat(sprintf("Mean picked-game probability: %.4f\n", candidate$mean_game_prob))
        if (!is.null(total_points_predictions) && nrow(total_points_predictions$candidate_summaries) > 0) {
            if ("candidate_id" %in% names(total_points_predictions$candidate_summaries)) {
                tiebreaker_row <- total_points_predictions$candidate_summaries %>%
                    dplyr::filter(candidate_id == candidate$candidate_id)
            } else {
                tiebreaker_row <- tibble::tibble()
            }
            if (nrow(tiebreaker_row) == 1L) {
                champ_matchup <- if ("championship_matchup" %in% names(tiebreaker_row)) tiebreaker_row$championship_matchup[[1]] else NA_character_
                tiebreaker_points <- if ("recommended_tiebreaker_points" %in% names(tiebreaker_row)) tiebreaker_row$recommended_tiebreaker_points[[1]] else NA_integer_
                total_lower <- if ("predicted_total_80_lower" %in% names(tiebreaker_row)) tiebreaker_row$predicted_total_80_lower[[1]] else NA_real_
                total_upper <- if ("predicted_total_80_upper" %in% names(tiebreaker_row)) tiebreaker_row$predicted_total_80_upper[[1]] else NA_real_
                cat(sprintf("Championship matchup: %s\n", champ_matchup))
                cat(sprintf("Recommended tiebreaker: %s\n", tiebreaker_points))
                cat(sprintf(
                    "Championship total 80%% interval: %.1f to %.1f\n",
                    total_lower,
                    total_upper
                ))
            }
        }
        cat(sprintf("%s\n\n", candidate$diff_summary))
    }
    sink()
    dashboard_outputs <- write_dashboard_outputs(
        bracket_year = bracket_year,
        candidates = candidates,
        output_dir = output_dir,
        current_teams = current_teams,
        backtest = backtest,
        model_overview = model_overview,
        quality_signature = quality_signature,
        play_in_resolution = play_in_resolution,
        total_points_predictions = total_points_predictions,
        live_performance = live_performance,
        model_comparison = model_comparison,
        decision_sheet = decision_sheet,
        allow_cached_quality = allow_cached_quality,
        dashboard_build_metadata = dashboard_build_metadata
    )

    list(
        decision_sheet = decision_sheet,
        decision_sheet_path = decision_sheet_path,
        candidates_rds = rds_path,
        candidate_summary = summary_path,
        candidate_csvs = unname(candidate_csv_paths),
        championship_tiebreaker_summary = if (!is.null(total_points_predictions)) tiebreaker_summary_path else NULL,
        championship_tiebreaker_distribution = if (!is.null(total_points_predictions)) championship_distribution_path else NULL,
        matchup_total_points = if (!is.null(total_points_predictions)) matchup_totals_path else NULL,
        bracket_payload = dashboard_outputs$bracket_payload,
        technical_payload = dashboard_outputs$technical_payload,
        payload_js = dashboard_outputs$payload_js,
        model_quality_source_label = dashboard_outputs$model_quality_source_label %||% NULL,
        model_quality_source_path = dashboard_outputs$model_quality_source_path %||% NULL,
        model_quality_used_cached_quality = isTRUE(dashboard_outputs$model_quality_used_cached_quality),
        model_quality_used_fallback = isTRUE(dashboard_outputs$model_quality_used_fallback)
    )
}

#' Write dashboard HTML files without rewriting non-HTML artifacts
#'
#' @param bracket_year The active bracket year.
#' @param candidates A list of candidate bracket objects.
#' @param output_dir Directory used for the rendered HTML files.
#' @param current_teams Optional current-year team table.
#' @param backtest Optional backtest result bundle.
#' @param model_overview Optional model-overview bundle for the dashboards.
#' @param quality_signature Optional fingerprint used to match a cached quality artifact.
#' @param play_in_resolution Optional one-row tibble from
#'   [summarize_play_in_resolution()].
#' @param total_points_predictions Optional list returned by
#'   [predict_candidate_total_points()].
#' @param live_performance Optional live-performance bundle.
#' @param model_comparison Optional comparison bundle for Stan GLM vs BART.
#' @param decision_sheet Optional precomputed decision sheet.
#' @param dashboard_build_metadata Optional build metadata shown on the pages.
#'
#' @return A list with payload file paths and model-quality source metadata.
#' @keywords internal
write_dashboard_outputs <- function(bracket_year,
                                    candidates,
                                    output_dir = default_runtime_output_root(),
                                    current_teams = NULL,
                                    backtest = NULL,
                                    model_overview = NULL,
                                    quality_signature = NULL,
                                    play_in_resolution = NULL,
                                    total_points_predictions = NULL,
                                    live_performance = NULL,
                                    model_comparison = NULL,
                                    decision_sheet = NULL,
                                    allow_cached_quality = FALSE,
                                    dashboard_build_metadata = NULL) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    decision_sheet <- decision_sheet %||% build_decision_sheet(candidates)
    build_metadata <- dashboard_build_metadata %||% list()
    model_overview <- normalize_model_overview(model_overview)
    model_quality_context <- resolve_model_quality_context(
        backtest = backtest,
        output_dir = output_dir,
        quality_signature = quality_signature,
        allow_fallback = isTRUE(allow_cached_quality),
        require_exact_match = TRUE
    )

    payload_paths <- write_dashboard_payloads(
        bracket_payload = build_bracket_dashboard_payload(
            bracket_year = bracket_year,
            candidates = candidates,
            build_metadata = build_metadata
        ),
        technical_payload = build_technical_dashboard_payload(
            bracket_year = bracket_year,
            decision_sheet = decision_sheet,
            candidates = candidates,
            model_quality_context = model_quality_context,
            build_metadata = build_metadata,
            model_overview = model_overview,
            total_points_predictions = total_points_predictions,
            play_in_resolution = play_in_resolution,
            backtest = backtest,
            live_performance = live_performance
        ),
        output_dir = output_dir
    )

    list(
        bracket_payload = payload_paths$bracket,
        technical_payload = payload_paths$technical,
        payload_js = payload_paths$js,
        model_quality_source_label = model_quality_context$source_label %||% NULL,
        model_quality_source_path = model_quality_context$source_path %||% NULL,
        model_quality_used_cached_quality = isTRUE(model_quality_context$used_cached_quality %||% model_quality_context$used_fallback %||% FALSE),
        model_quality_used_fallback = isTRUE(model_quality_context$used_cached_quality %||% model_quality_context$used_fallback %||% FALSE)
    )
}

#' Regenerate dashboard HTML files from a saved full results bundle
#'
#' @param results A result bundle returned by [run_tournament_simulation()].
#' @param output_dir Directory used for runtime dashboard payload files.
#' @param repo_output_dir Deprecated; app syncing is handled by `sync_frontend_app()`.
#'
#' @return A list describing the runtime dashboard payload paths.
#' @keywords internal
regenerate_dashboard_outputs_from_results <- function(results,
                                                      output_dir = default_runtime_output_root(),
                                                      repo_output_dir = NULL,
                                                      dashboard_build_metadata = NULL) {
    if (is.null(results) || !is.list(results)) {
        stop_with_message("Saved results bundle is missing or invalid.")
    }
    if (is.null(results$bracket_year)) {
        stop_with_message("Saved results bundle is missing `bracket_year`.")
    }
    if (is.null(results$candidates) || length(results$candidates) == 0L) {
        stop_with_message("Saved results bundle is missing candidate brackets needed for dashboard regeneration.")
    }
    if (is.null(results$data$current_teams)) {
        stop_with_message("Saved results bundle is missing current team data needed for dashboard regeneration.")
    }

    matchup_model_overview <- results$model_overview %||% summarize_model_overview(results$model, draws = results$draws_budget %||% NULL, history_summary = results$history_summary %||% results$data$history_summary %||% NULL)
    total_points_model_overview <- results$total_points_model_overview %||% summarize_model_overview(results$total_points_model, draws = results$draws_budget %||% NULL)
    model_overview <- as_model_overview_bundle(
        model_overview = matchup_model_overview,
        totals_overview = total_points_model_overview
    )
    play_in_resolution <- summarize_play_in_resolution(
        current_teams = results$data$current_teams,
        actual_play_in_results = results$data$current_play_in_results
    )
    quality_signature <- build_model_quality_signature(results)

    runtime_outputs <- write_dashboard_outputs(
        bracket_year = results$bracket_year,
        candidates = results$candidates,
        output_dir = output_dir,
        current_teams = results$data$current_teams,
        backtest = results$backtest %||% NULL,
        model_overview = model_overview,
        quality_signature = quality_signature,
        play_in_resolution = play_in_resolution,
        total_points_predictions = results$total_points_predictions %||% NULL,
        live_performance = results$live_performance %||% NULL,
        model_comparison = results$model_comparison %||% NULL,
        decision_sheet = results$decision_sheet %||% NULL,
        allow_cached_quality = TRUE,
        dashboard_build_metadata = dashboard_build_metadata
    )

    c(runtime_outputs, list(repo_output_files = character(0)))
}

#' Regenerate dashboard HTML files from the saved full results bundle on disk
#'
#' @param config Optional project configuration list.
#' @param repo_output_dir Optional repo `output/` directory for synced HTML copies.
#'
#' @return A list describing the loaded bundle path and regenerated dashboards.
#' @keywords internal
regenerate_dashboards_from_saved_results <- function(config = NULL,
                                                     repo_output_dir = NULL,
                                                     dashboard_build_metadata = NULL) {
    config <- config %||% load_project_config()
    output_dir <- path.expand(config$output$path %||% default_runtime_output_root())
    prefix <- config$output$prefix %||% "tournament_sim"
    results_path <- file.path(output_dir, paste0(prefix, ".rds"))

    if (!file.exists(results_path)) {
        stop_with_message(sprintf(
            "Saved results bundle not found: %s. Run `Rscript scripts/run_simulation.R` first to create the authoritative cached bundle.",
            results_path
        ))
    }

    regenerated <- regenerate_dashboard_outputs_from_results(
        results = readRDS(results_path),
        output_dir = output_dir,
        repo_output_dir = repo_output_dir,
        dashboard_build_metadata = dashboard_build_metadata
    )

    c(list(results_bundle_path = results_path), regenerated)
}

#' Save simulation outputs to disk
#'
#' @param results A result bundle returned by the main pipeline.
#' @param output_config Output configuration values.
#'
#' @return A list of written output file paths.
#' @export
save_results <- function(results, output_config) {
    output_dir <- output_config$path %||% default_runtime_output_root()
    prefix <- output_config$prefix %||% "tournament_sim"
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    matchup_model_overview <- results$model_overview %||% summarize_model_overview(results$model, draws = results$draws_budget %||% NULL, history_summary = results$history_summary %||% results$data$history_summary %||% NULL)
    total_points_model_overview <- results$total_points_model_overview %||% summarize_model_overview(results$total_points_model, draws = results$draws_budget %||% NULL)
    model_overview <- as_model_overview_bundle(
        model_overview = matchup_model_overview,
        totals_overview = total_points_model_overview
    )
    quality_signature <- build_model_quality_signature(results)

    rds_path <- file.path(output_dir, paste0(prefix, ".rds"))
    model_summary_path <- file.path(output_dir, paste0(prefix, "_model_summary.txt"))
    backtest_summary_path <- file.path(output_dir, paste0(prefix, "_backtest_summary.txt"))
    candidate_summary_path <- file.path(output_dir, paste0(prefix, "_candidate_brackets.txt"))

    saveRDS(results, rds_path)

    sink(model_summary_path)
    print(summary(results$model$model))
    sink()

    if (!is.null(results$backtest)) {
        sink(backtest_summary_path)
        print(results$backtest$summary)
        sink()
    }

    model_quality_artifact <- save_model_quality_artifact(
        backtest = results$backtest,
        output_dir = output_dir,
        quality_signature = quality_signature
    )

    decision_outputs <- if (!is.null(results$candidates) && length(results$candidates) > 0) {
        play_in_resolution <- summarize_play_in_resolution(
            current_teams = results$data$current_teams,
            actual_play_in_results = results$data$current_play_in_results
        )
        save_decision_outputs(
            bracket_year = results$bracket_year,
            candidates = results$candidates,
            output_dir = output_dir,
            current_teams = results$data$current_teams,
            backtest = results$backtest,
            model_overview = model_overview,
            quality_signature = quality_signature,
            play_in_resolution = play_in_resolution,
            total_points_predictions = results$total_points_predictions,
            live_performance = results$live_performance,
            model_comparison = results$model_comparison %||% NULL,
            allow_cached_quality = isTRUE(output_config$allow_cached_model_quality %||% FALSE)
        )
    } else {
        NULL
    }

    if (!is.null(decision_outputs)) {
        file.copy(decision_outputs$candidate_summary, candidate_summary_path, overwrite = TRUE)
    }

    model_quality_latest_path <- if (!is.null(model_quality_artifact)) {
        model_quality_artifact$latest_path
    } else if (!is.null(decision_outputs)) {
        decision_outputs$model_quality_source_path %||% NULL
    } else {
        NULL
    }
    model_quality_archive_path <- model_quality_latest_path
    model_quality_source_label <- if (!is.null(decision_outputs)) decision_outputs$model_quality_source_label %||% NULL else NULL
    model_quality_source_path <- if (!is.null(decision_outputs)) decision_outputs$model_quality_source_path %||% NULL else NULL
    model_quality_used_fallback <- if (!is.null(decision_outputs)) isTRUE(decision_outputs$model_quality_used_fallback) else FALSE
    decision_sheet_path <- if (!is.null(decision_outputs)) decision_outputs$decision_sheet_path %||% NULL else NULL
    decision_csv_paths <- if (!is.null(decision_outputs)) decision_outputs$candidate_csvs %||% NULL else NULL
    decision_rds_path <- if (!is.null(decision_outputs)) decision_outputs$candidates_rds %||% NULL else NULL

    list(
        results = rds_path,
        model_summary = model_summary_path,
        backtest_summary = if (!is.null(results$backtest)) backtest_summary_path else NULL,
        candidate_summary = if (!is.null(results$candidates) && length(results$candidates) > 0) candidate_summary_path else NULL,
        bracket_payload = if (!is.null(decision_outputs)) decision_outputs$bracket_payload %||% NULL else NULL,
        decision_sheet = decision_sheet_path,
        candidate_csvs = decision_csv_paths,
        candidates_rds = decision_rds_path,
        model_quality_archive = model_quality_archive_path,
        model_quality_latest = model_quality_latest_path,
        model_quality_source_label = model_quality_source_label,
        model_quality_source_path = model_quality_source_path,
        model_quality_used_cached_quality = if (!is.null(decision_outputs)) isTRUE(decision_outputs$model_quality_used_cached_quality) else FALSE,
        model_quality_used_fallback = model_quality_used_fallback
    )
}
