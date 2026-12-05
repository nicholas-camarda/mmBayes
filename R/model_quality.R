library(dplyr)
library(tibble)

#' Hash an R object into a stable fingerprint
#'
#' @param object Any serializable R object.
#'
#' @return A single MD5 hash string.
#' @keywords internal
hash_serialized_object <- function(object) {
    tmp <- tempfile(fileext = ".rds")
    on.exit(unlink(tmp), add = TRUE)
    saveRDS(object, tmp)
    tools::md5sum(tmp)[[1]]
}

#' Check whether a backtest bundle contains usable quality metrics
#'
#' @param backtest A backtest result bundle or `NULL`.
#'
#' @return `TRUE` when the bundle has a non-empty `summary` table.
#' @keywords internal
model_quality_has_backtest <- function(backtest) {
    !is.null(backtest) &&
        is.list(backtest) &&
        !is.null(backtest$summary) &&
        inherits(backtest$summary, "data.frame") &&
        nrow(backtest$summary) > 0
}

#' Build the model-quality artifact directory
#'
#' @param output_dir Base output directory.
#'
#' @return A path to the model-quality subdirectory.
#' @keywords internal
build_model_quality_directory <- function(output_dir = default_runtime_output_root()) {
    file.path(output_dir %||% default_runtime_output_root(), "model_quality")
}

#' Build a quality signature for a run bundle
#'
#' @param results A run bundle returned by [run_tournament_simulation()].
#'
#' @return A stable fingerprint used to match cached quality artifacts.
#' @keywords internal
build_model_quality_signature <- function(results) {
    if (is.null(results) || !is.list(results)) {
        return(NULL)
    }

    model_results <- results$model %||% list()
    data_results <- results$data %||% list()

    signature <- list(
        bracket_year = results$bracket_year %||% NULL,
        draws_budget = results$draws_budget %||% NULL,
        model = list(
            engine = model_results$engine %||% NULL,
            predictor_columns = model_results$predictor_columns %||% character(0),
            interaction_terms = model_results$interaction_terms %||% character(0),
            prior_type = model_results$prior_type %||% NULL,
            bart_config = model_results$bart_config %||% NULL,
            scaling_reference = model_results$scaling_reference %||% NULL,
            model_matrix_columns = model_results$model_matrix_columns %||% character(0),
            round_levels = model_results$round_levels %||% character(0)
        ),
        data = list(
            historical_teams = data_results$historical_teams %||% tibble::tibble(),
            historical_actual_results = data_results$historical_actual_results %||% tibble::tibble()
        )
    )

    hash_serialized_object(signature)
}

#' Summarize the model configuration for dashboard display
#'
#' @param model_results A fitted model bundle from [fit_tournament_model()].
#' @param draws Posterior draw budget used for simulation and scoring.
#' @param history_summary An optional history-window summary tibble.
#'
#' @return A named list of display-friendly model details.
#' @keywords internal
summarize_model_overview <- function(model_results, draws = NULL, history_summary = NULL) {
    if (is.null(model_results)) {
        return(list())
    }

    engine <- model_results$engine %||% "unknown"
    predictor_columns <- model_results$predictor_columns %||% character(0)
    feature_columns <- setdiff(predictor_columns, "round")
    betting_predictor_count <- sum(startsWith(feature_columns, "betting_"), na.rm = TRUE)
    bart_config <- model_results$bart_config %||% list()
    draw_budget <- draws %||% (if (identical(engine, "bart")) safe_numeric(bart_config$n_post, default = NA_real_) else NA_real_)

    history_summary <- history_summary %||% tibble::tibble()
    history_row <- if (inherits(history_summary, "data.frame") && nrow(history_summary) > 0) {
        history_summary[1, , drop = FALSE]
    } else {
        tibble::tibble()
    }

    list(
        engine = engine,
        engine_label = if (identical(engine, "bart")) "BART" else "Stan GLM",
        prior_type = model_results$prior_type %||% NULL,
        draw_budget = draw_budget,
        predictor_count = length(feature_columns),
        predictor_columns = feature_columns,
        betting_predictor_count = betting_predictor_count,
        predictor_summary = if (length(feature_columns) == 0) {
            "No predictors were recorded."
        } else {
            head_labels <- utils::head(feature_columns, n = 6L)
            suffix <- if (length(feature_columns) > length(head_labels)) " ..." else ""
            sprintf("%s predictors: %s%s", length(feature_columns), paste(head_labels, collapse = ", "), suffix)
        },
        bart_config = bart_config,
        interaction_terms = model_results$interaction_terms %||% character(0),
        cache_path = model_results$cache_path %||% NULL,
        configured_history_window = if ("configured_history_window" %in% names(history_row)) history_row$configured_history_window[[1]] else NULL,
        effective_historical_years = if ("effective_historical_years" %in% names(history_row)) history_row$effective_historical_years[[1]] else NULL,
        historical_years = if ("historical_years" %in% names(history_row)) history_row$historical_years[[1]] else NULL,
        available_historical_years = if ("available_historical_years" %in% names(history_row)) history_row$available_historical_years[[1]] else NULL,
        skipped_historical_years = if ("skipped_historical_years" %in% names(history_row)) history_row$skipped_historical_years[[1]] else NULL
    )
}

#' Summarize prediction performance by round
#'
#' @param predictions A prediction table containing `round`, `predicted_prob`,
#'   and `actual_outcome`.
#'
#' @return A tibble with one row per round and key metrics.
#' @keywords internal
summarize_prediction_round_performance <- function(predictions) {
    if (!inherits(predictions, "data.frame") || nrow(predictions) == 0 || !all(c("round", "actual_outcome") %in% names(predictions))) {
        return(tibble::tibble())
    }

    if (!"predicted_prob" %in% names(predictions)) {
        if ("stan_glm" %in% names(predictions)) {
            predictions <- predictions %>%
                dplyr::mutate(predicted_prob = stan_glm)
        } else {
            return(tibble::tibble())
        }
    }

    predictions %>%
        dplyr::mutate(round = factor(as.character(round), levels = round_levels())) %>%
        dplyr::group_by(round) %>%
        dplyr::group_modify(function(.x, .y) {
            metrics <- compute_binary_metrics(.x$predicted_prob, .x$actual_outcome)
            dplyr::mutate(
                metrics,
                games = nrow(.x),
                mean_predicted = mean(.x$predicted_prob),
                empirical_rate = mean(.x$actual_outcome)
            )
        }) %>%
        dplyr::ungroup() %>%
        dplyr::mutate(round = as.character(round))
}

#' Extract the rolling holdout years used in a backtest
#'
#' @param backtest A backtest bundle returned by [run_rolling_backtest()].
#'
#' @return An integer vector of unique holdout years in ascending order.
#' @keywords internal
extract_backtest_years <- function(backtest) {
    if (is.null(backtest) || !is.list(backtest)) {
        return(integer())
    }

    years <- c()

    if (inherits(backtest$yearly_metrics, "data.frame") && "year" %in% names(backtest$yearly_metrics)) {
        years <- c(years, backtest$yearly_metrics$year)
    }
    if (inherits(backtest$predictions, "data.frame")) {
        if ("holdout_year" %in% names(backtest$predictions)) {
            years <- c(years, backtest$predictions$holdout_year)
        }
        if ("year" %in% names(backtest$predictions)) {
            years <- c(years, backtest$predictions$year)
        }
    }

    years <- suppressWarnings(as.integer(as.character(years)))
    years <- stats::na.omit(years)
    sort(unique(years))
}

#' Format rolling backtest years for display
#'
#' @param years Integer vector of backtest years.
#'
#' @return A human-readable year list, or `NULL` when no years are available.
#' @keywords internal
format_backtest_years <- function(years) {
    years <- suppressWarnings(as.integer(years))
    years <- stats::na.omit(years)
    years <- sort(unique(years))

    if (length(years) == 0L) {
        return(NULL)
    }

    year_list <- paste(years, collapse = ", ")
    if (length(years) == 1L) {
        return(year_list)
    }

    sprintf("%s (%d seasons)", year_list, length(years))
}

#' Build canonical model-quality artifact paths
#'
#' @param output_dir Base output directory.
#' @param timestamp Timestamp used when the current artifact is written.
#' @param process_id Process identifier used to reduce collisions.
#'
#' @return A named list with quality directory and latest-file paths.
#' @keywords internal
build_model_quality_paths <- function(output_dir = default_runtime_output_root(), timestamp = Sys.time(), process_id = Sys.getpid()) {
    quality_dir <- build_model_quality_directory(output_dir)
    latest_path <- file.path(quality_dir, "latest_model_quality.rds")

    list(
        quality_dir = quality_dir,
        artifact_path = latest_path,
        archive_path = latest_path,
        latest_path = latest_path
    )
}

#' Save a backtest bundle as the latest model-quality artifact
#'
#' @param backtest A backtest result bundle.
#' @param output_dir Base output directory.
#' @param timestamp Timestamp used to name the archived snapshot.
#' @param process_id Process identifier used to reduce collisions.
#' @param quality_signature A stable fingerprint for the current model/data snapshot.
#'
#' @return A list containing the saved paths and the stored artifact, or `NULL`
#'   when no usable backtest summary was supplied.
#' @keywords internal
save_model_quality_artifact <- function(backtest, output_dir = default_runtime_output_root(), timestamp = Sys.time(), process_id = Sys.getpid(), quality_signature = NULL) {
    if (!model_quality_has_backtest(backtest)) {
        return(NULL)
    }

    paths <- build_model_quality_paths(output_dir, timestamp = timestamp, process_id = process_id)
    dir.create(paths$quality_dir, recursive = TRUE, showWarnings = FALSE)

    artifact <- list(
        version = 2L,
        generated_at = as.POSIXct(timestamp, tz = "UTC"),
        source = "current run backtest",
        quality_signature = quality_signature %||% NULL,
        backtest = backtest,
        artifact_path = paths$latest_path,
        archive_path = paths$latest_path,
        latest_path = paths$latest_path
    )

    tmp_path <- tempfile(tmpdir = paths$quality_dir, fileext = ".rds")
    saveRDS(artifact, tmp_path)
    if (file.exists(paths$latest_path)) {
        unlink(paths$latest_path)
    }
    if (!file.rename(tmp_path, paths$latest_path)) {
        unlink(tmp_path)
        stop_with_message(sprintf("Failed to write model-quality artifact to %s", paths$latest_path))
    }

    paths$archive_path <- paths$latest_path
    paths$artifact_path <- paths$latest_path
    c(paths, list(artifact = artifact))
}

#' Load the latest saved model-quality artifact
#'
#' @param output_dir Base output directory.
#'
#' @return A stored model-quality artifact, or `NULL` if no snapshot exists.
#' @keywords internal
load_latest_model_quality_artifact <- function(output_dir = default_runtime_output_root()) {
    paths <- build_model_quality_paths(output_dir)
    if (!file.exists(paths$latest_path)) {
        return(NULL)
    }

    artifact <- readRDS(paths$latest_path)
    if (is.null(artifact$artifact_path)) {
        artifact$artifact_path <- paths$latest_path
    }
    if (is.null(artifact$latest_path)) {
        artifact$latest_path <- paths$latest_path
    }
    if (is.null(artifact$archive_path) && !is.null(artifact$latest_path)) {
        artifact$archive_path <- artifact$latest_path
    }

    artifact
}

#' Resolve the backtest used for dashboard rendering
#'
#' @param backtest An optional backtest bundle from the current run.
#' @param output_dir Base output directory.
#' @param quality_signature A stable fingerprint for the current model/data snapshot.
#' @param allow_fallback Whether a matching cached snapshot may be used.
#' @param require_exact_match Whether cached reuse must match the fingerprint exactly.
#'
#' @return A list containing the effective backtest bundle and source labels.
#' @keywords internal
resolve_model_quality_context <- function(backtest = NULL, output_dir = default_runtime_output_root(), quality_signature = NULL, allow_fallback = FALSE, require_exact_match = TRUE) {
    if (model_quality_has_backtest(backtest)) {
        return(list(
            backtest = backtest,
            source_label = "Current run backtest",
            source_path = NULL,
            used_fallback = FALSE,
            used_cached_quality = FALSE,
            quality_signature = quality_signature %||% NULL
        ))
    }

    if (isFALSE(allow_fallback)) {
        stop_with_message("Model-quality fallback is disabled and no current-run backtest was supplied.")
    }

    if (is.null(quality_signature) && isTRUE(require_exact_match)) {
        stop_with_message("A model-quality fingerprint is required to reuse cached statistics.")
    }

    artifact <- load_latest_model_quality_artifact(output_dir)
    if (!is.null(artifact) && model_quality_has_backtest(artifact$backtest)) {
        matches_signature <- identical(artifact$quality_signature %||% NULL, quality_signature)
        if (!isTRUE(matches_signature) && isTRUE(require_exact_match)) {
            stop_with_message("The latest saved model-quality snapshot does not match the current model/data fingerprint.")
        }
        if (!isTRUE(matches_signature)) {
            stop_with_message("A matching model-quality snapshot was not found for this run.")
        }

        generated_at <- artifact$generated_at
        if (is.null(generated_at)) {
            source_label <- "Cached identical validation snapshot"
        } else {
            source_label <- sprintf(
                "Cached identical validation snapshot from %s",
                format(as.POSIXct(generated_at, tz = "UTC"), "%Y-%m-%d %H:%M UTC")
            )
        }

        return(list(
            backtest = artifact$backtest,
            source_label = source_label,
            source_path = artifact$artifact_path %||% artifact$latest_path,
            used_fallback = TRUE,
            used_cached_quality = TRUE,
            quality_signature = artifact$quality_signature %||% NULL
        ))
    }

    if (!is.null(quality_signature) || isTRUE(require_exact_match) || isTRUE(allow_fallback)) {
        return(list(
            backtest = list(),
            source_label = "Backtest not available for this run.",
            source_path = NULL,
            used_fallback = FALSE,
            used_cached_quality = FALSE,
            quality_signature = quality_signature %||% NULL
        ))
    }

    stop_with_message("No usable model-quality snapshot was available.")
}
