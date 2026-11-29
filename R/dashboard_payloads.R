#' Drop NULL entries from a payload list
#'
#' @param payload A named list.
#'
#' @return The list with NULL members removed.
#' @keywords internal
compact_payload <- function(payload) {
    payload[!vapply(payload, is.null, logical(1))]
}

#' Build the versioned bracket dashboard payload
#'
#' The bracket page reads only the builder bundle (see [build_bracket_builder()])
#' and the build metadata.
#'
#' @param bracket_year The active bracket year.
#' @param candidates Pool entries carrying the `builder` attribute.
#' @param build_metadata Build metadata shown on the page.
#'
#' @return A named list satisfying inst/schemas/bracket_dashboard_payload.schema.json.
#' @keywords internal
build_bracket_dashboard_payload <- function(bracket_year, candidates, build_metadata = list()) {
    builder <- attr(candidates, "builder")
    if (is.null(builder)) {
        stop_with_message("Pool entries are missing the bracket-builder bundle; rerun the pipeline so build_bracket_builder() attaches it")
    }
    list(
        dashboard_schema_version = dashboard_payload_schema_version("bracket"),
        dashboard = "bracket",
        bracket_year = as.integer(bracket_year),
        generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
        build_metadata = build_metadata,
        builder = builder
    )
}

#' Resolve the backtest bundle used for technical dashboard payloads
#'
#' @param model_quality_context Optional resolved model-quality context.
#' @param backtest Optional direct backtest bundle from the active run.
#'
#' @return A backtest bundle or NULL when unavailable.
#' @keywords internal
resolve_technical_backtest <- function(model_quality_context = NULL, backtest = NULL) {
    quality_backtest <- NULL
    if (!is.null(model_quality_context) && is.list(model_quality_context) &&
        model_quality_has_backtest(model_quality_context$backtest %||% NULL)) {
        quality_backtest <- model_quality_context$backtest
    }
    if (!model_quality_has_backtest(quality_backtest) && model_quality_has_backtest(backtest)) {
        quality_backtest <- backtest
    }
    quality_backtest
}

#' Serialize model overview metadata for the technical dashboard payload
#'
#' @param model_overview A normalized or bundled model overview object.
#'
#' @return A compact list for JSON serialization, or NULL when empty.
#' @keywords internal
serialize_model_overview_payload <- function(model_overview) {
    overview <- normalize_model_overview(model_overview)
    if (length(overview) == 0) {
        return(NULL)
    }

    compact_payload(list(
        engine = overview$engine %||% NULL,
        engine_label = overview$engine_label %||% overview$engine %||% NULL,
        predictor_count = overview$predictor_count %||% length(overview$predictor_columns %||% character()),
        predictor_columns = as.list(overview$predictor_columns %||% character()),
        prior_type = overview$prior_type %||% NULL,
        interaction_terms = as.list(overview$interaction_terms %||% character()),
        configured_history_window = overview$configured_history_window %||% NULL,
        effective_historical_years = overview$effective_historical_years %||% NULL
    ))
}

#' Serialize the production model's rolling backtest for the technical page
#'
#' @param quality_backtest A backtest bundle from [run_rolling_backtest()]
#'   (`summary`, `calibration`, `yearly_metrics`, `bracket_scores`).
#' @param quality_source_label Source label for provenance display.
#'
#' @return A list with `summary`, `calibration`, `round_performance`, `yearly`
#'   (one row per held-out tournament) and `backtest_years`, or NULL when no
#'   backtest is available.
#' @keywords internal
serialize_backtest_payload <- function(quality_backtest, quality_source_label = NULL) {
    if (!model_quality_has_backtest(quality_backtest)) {
        return(NULL)
    }
    round_summary <- quality_backtest$round_summary %||%
        summarize_prediction_round_performance(quality_backtest$predictions %||% tibble::tibble())
    yearly <- quality_backtest$yearly_metrics %||% tibble::tibble()
    scores <- quality_backtest$bracket_scores %||% tibble::tibble()
    if (nrow(yearly) > 0 && nrow(scores) > 0) {
        yearly <- yearly %>%
            dplyr::left_join(
                scores %>% dplyr::select(year, bracket_score, correct_picks),
                by = "year"
            )
    }
    compact_payload(list(
        source_label = quality_source_label,
        summary = as.list(quality_backtest$summary[1, , drop = TRUE]),
        calibration = as.data.frame(quality_backtest$calibration %||% tibble::tibble()),
        round_performance = if (nrow(round_summary) > 0) as.data.frame(round_summary) else NULL,
        yearly = if (nrow(yearly) > 0) {
            as.data.frame(yearly %>% dplyr::mutate(year = as.integer(year)) %>% dplyr::arrange(year))
        } else {
            NULL
        },
        backtest_years = format_backtest_years(extract_backtest_years(quality_backtest))
    ))
}

#' Read the saved winner-model comparison for the technical page
#'
#' The comparison comes from `scripts/evaluate_model_selection.R`, which
#' writes its CSVs and, after both stages finish, `run_info.json` to
#' `<output>/model_selection/`. The page shows the comparison only with that
#' run record, so every number on it traces to a dated run of committed code.
#'
#' @param model_selection_dir Directory holding the comparison outputs.
#'
#' @return NULL when no complete run is recorded; otherwise a list with
#'   `run_info`, `candidates` (Bayesian candidates), `paired_differences`
#'   (each candidate against the best, by holdout year) and `baselines`
#'   (seed-only, Barthag-only and log5 logistic fits on all earlier seasons).
#' @keywords internal
load_model_comparison <- function(model_selection_dir) {
    run_info_path <- file.path(model_selection_dir, "run_info.json")
    if (!file.exists(run_info_path)) {
        return(NULL)
    }
    required <- c("bayesian_candidates_summary.csv", "bayesian_candidates_paired_differences.csv", "history_grid_summary.csv")
    missing <- required[!file.exists(file.path(model_selection_dir, required))]
    if (length(missing) > 0) {
        stop_with_message(sprintf(
            "Model comparison run record exists but outputs are missing: %s; rerun scripts/evaluate_model_selection.R",
            paste(missing, collapse = ", ")
        ))
    }
    read <- function(name) utils::read.csv(file.path(model_selection_dir, name), stringsAsFactors = FALSE)
    grid <- read("history_grid_summary.csv")
    baselines <- grid[
        (grid$model == "log5") |
            (grid$model %in% c("seed", "barthag") & is.infinite(grid$window) & is.infinite(grid$half_life)),
        c("model", "holdout_years", "mean_log_loss", "se_log_loss", "mean_brier", "mean_accuracy", "calibration_slope")
    ]
    run_info <- jsonlite::fromJSON(run_info_path)
    # Keep the years an array in JSON even for a single holdout year.
    run_info$holdout_years <- I(as.integer(run_info$holdout_years))
    list(
        run_info = run_info,
        candidates = read("bayesian_candidates_summary.csv"),
        paired_differences = read("bayesian_candidates_paired_differences.csv"),
        baselines = baselines
    )
}

#' Build the versioned technical dashboard payload
#'
#' The technical page holds the evidence behind the winner model: the saved
#' model comparison, the production model's rolling backtest and its
#' calibration (#14, #18).
#'
#' @param bracket_year The active bracket year.
#' @param model_quality_context Optional resolved model-quality context.
#' @param build_metadata Optional build metadata list.
#' @param model_overview Optional model overview bundle.
#' @param backtest Optional direct backtest bundle from the active run.
#' @param model_comparison Optional output of [load_model_comparison()].
#'
#' @return A named list satisfying inst/schemas/technical_dashboard_payload.schema.json.
#' @keywords internal
build_technical_dashboard_payload <- function(bracket_year,
                                              model_quality_context = NULL,
                                              build_metadata = NULL,
                                              model_overview = NULL,
                                              backtest = NULL,
                                              model_comparison = NULL) {
    quality_backtest <- resolve_technical_backtest(model_quality_context, backtest)
    compact_payload(list(
        dashboard_schema_version = dashboard_payload_schema_version("technical"),
        dashboard = "technical",
        bracket_year = as.integer(bracket_year),
        generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
        build_metadata = build_metadata %||% list(),
        model_overview = serialize_model_overview_payload(model_overview),
        backtest = serialize_backtest_payload(
            quality_backtest,
            model_quality_context$source_label %||% "Current run backtest"
        ),
        model_comparison = model_comparison
    ))
}

#' Serialize a dashboard payload list to JSON
#'
#' @param payload A payload list from the dashboard payload builders.
#'
#' @return A length-one JSON character string with rows-oriented data frames.
#' @keywords internal
dashboard_payload_json <- function(payload) {
    as.character(jsonlite::toJSON(
        payload,
        dataframe = "rows",
        auto_unbox = TRUE,
        na = "null",
        digits = 6,
        null = "null"
    ))
}

#' Validate and write dashboard payload artifacts
#'
#' Writes the bracket and technical payload JSON files plus a
#' dashboard_payloads.js window-global shim used by the static frontend
#' over file:// where fetch() is unavailable.
#'
#' @param bracket_payload Payload from [build_bracket_dashboard_payload()].
#' @param technical_payload Payload from [build_technical_dashboard_payload()].
#' @param output_dir Directory receiving the payload artifacts.
#'
#' @return A list with bracket, technical, and js artifact paths.
#' @keywords internal
write_dashboard_payloads <- function(bracket_payload, technical_payload, output_dir) {
    validate_dashboard_payload(bracket_payload, "bracket")
    validate_dashboard_payload(technical_payload, "technical")
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    bracket_json <- dashboard_payload_json(bracket_payload)
    technical_json <- dashboard_payload_json(technical_payload)

    bracket_path <- file.path(output_dir, "bracket_dashboard_payload.json")
    technical_path <- file.path(output_dir, "technical_dashboard_payload.json")
    js_path <- file.path(output_dir, "dashboard_payloads.js")

    writeLines(bracket_json, bracket_path, useBytes = TRUE)
    writeLines(technical_json, technical_path, useBytes = TRUE)
    writeLines(sprintf(
        "window.__MMBAYES_PAYLOADS__ = {\"bracket\": %s, \"technical\": %s};",
        bracket_json, technical_json
    ), js_path, useBytes = TRUE)

    list(bracket = bracket_path, technical = technical_path, js = js_path)
}
