library(logger)
library(yaml)

#' Return the canonical project slug
#'
#' @return A scalar character project slug.
#' @keywords internal
project_slug <- function() {
    "mmBayes"
}

#' Return the default local runtime root
#'
#' @return A normalized path under the user's home directory.
#' @keywords internal
default_runtime_root <- function() {
    path.expand(file.path("~", "Workspaces", "mmbayes", "runtime"))
}

#' Return the canonical cloud root for shared project files
#'
#' @return A normalized path under OneDrive for shared data and outputs.
#' @keywords internal
default_cloud_root <- function() {
    path.expand(file.path(
        "~", "Library", "CloudStorage", "OneDrive-Personal",
        "Project Vault", "Personal Projects", "mmbayes"
    ))
}

#' Return the default OneDrive project root
#'
#' @return A normalized path to the canonical cloud project root.
#' @keywords internal
default_publish_root <- function() {
    default_cloud_root()
}

#' Return the canonical cloud data root
#'
#' @return A normalized path to the shared cloud data directory.
#' @keywords internal
default_cloud_data_root <- function() {
    file.path(default_cloud_root(), "data")
}

#' Return the local runtime output root
#'
#' @return A normalized path to the runtime output directory.
#' @keywords internal
default_runtime_output_root <- function() {
    file.path(default_runtime_root(), "output")
}

#' Return the dated publish folder for a release
#'
#' @param release_date A date or date-like value used to name the release.
#' @param publish_root Base cloud publish root.
#'
#' @return A normalized path to the dated release folder.
#' @keywords internal
project_publish_release_root <- function(release_date = Sys.Date(), publish_root = default_publish_root()) {
    file.path(path.expand(publish_root), "releases", format(as.Date(release_date), "%Y-%m-%d"))
}

#' Normalize configured runtime-relative paths
#'
#' @param config A project configuration list.
#'
#' @return The input configuration with runtime-aware default paths applied.
#' @keywords internal
normalize_project_paths <- function(config) {
    runtime_root <- path.expand(config$runtime$root %||% default_runtime_root())
    cloud_data_root <- default_cloud_data_root()
    runtime_output_root <- file.path(runtime_root, "output")
    config$runtime <- merge_config_lists(
        list(
            slug = project_slug(),
            root = runtime_root,
            exports_root = file.path(runtime_root, "exports")
        ),
        config$runtime %||% list()
    )
    config$runtime$root <- path.expand(config$runtime$root %||% runtime_root)
    config$runtime$exports_root <- path.expand(config$runtime$exports_root %||% file.path(config$runtime$root, "exports"))

    config$data <- merge_config_lists(
        list(
            team_features_path = file.path(cloud_data_root, "pre_tournament_team_features.xlsx"),
            game_results_path = file.path(cloud_data_root, "tournament_game_results.xlsx"),
            espn_raw_dir = file.path(cloud_data_root, "raw", "espn")
        ),
        config$data %||% list()
    )
    config$data$team_features_path <- path.expand(config$data$team_features_path)
    config$data$game_results_path <- path.expand(config$data$game_results_path)
    config$data$espn_raw_dir <- path.expand(config$data$espn_raw_dir)

    default_model_cache_path <- file.path(default_runtime_output_root(), "model_cache")
    default_log_path <- file.path(default_runtime_output_root(), "logs", "tournament_simulation.log")
    default_refresh_log_path <- file.path(default_runtime_output_root(), "logs", "data_refresh.log")

    config$output$path <- path.expand(config$output$path %||% runtime_output_root)
    config$output$model_cache_path <- path.expand(
        if (is.null(config$output$model_cache_path) ||
            identical(path.expand(config$output$model_cache_path), path.expand(default_model_cache_path))) {
            file.path(config$output$path, "model_cache")
        } else {
            config$output$model_cache_path
        }
    )
    config$output$log_path <- path.expand(
        if (is.null(config$output$log_path) ||
            identical(path.expand(config$output$log_path), path.expand(default_log_path))) {
            file.path(config$output$path, "logs", "tournament_simulation.log")
        } else {
            config$output$log_path
        }
    )
    config$output$refresh_log_path <- path.expand(
        if (is.null(config$output$refresh_log_path) ||
            identical(path.expand(config$output$refresh_log_path), path.expand(default_refresh_log_path))) {
            file.path(config$output$path, "logs", "data_refresh.log")
        } else {
            config$output$refresh_log_path
        }
    )

    config
}

#' Default project configuration
#'
#' @return A nested list containing default data, model, and output settings.
#' @export
default_project_config <- function() {
    runtime_root <- default_runtime_root()
    cloud_data_root <- default_cloud_data_root()
    runtime_output_root <- default_runtime_output_root()
    list(
        runtime = list(
            slug = project_slug(),
            root = runtime_root,
            exports_root = file.path(runtime_root, "exports")
        ),
        data = list(
            team_features_path = file.path(cloud_data_root, "pre_tournament_team_features.xlsx"),
            game_results_path = file.path(cloud_data_root, "tournament_game_results.xlsx"),
            espn_raw_dir = file.path(cloud_data_root, "raw", "espn")
        ),
        model = list(
            history_window = "all",
            backtest = TRUE,
            engine = "stan_glm",
            bart = list(
                n_trees = 200L,
                n_burn = 500L,
                n_post = 1000L,
                k = 2,
                power = 2
            ),
            required_predictors = "barthag_logit_diff",
            interaction_terms = character(0),
            prior_type = "normal",
            random_seed = 42,
            n_draws = 1000
        ),
        output = list(
            path = runtime_output_root,
            prefix = "tournament_sim",
            model_cache_path = file.path(runtime_output_root, "model_cache"),
            log_path = file.path(runtime_output_root, "logs", "tournament_simulation.log"),
            refresh_log_path = file.path(runtime_output_root, "logs", "data_refresh.log")
        )
    ) %>%
        normalize_project_paths()
}

#' Build a unique log file path for the current run
#'
#' @param log_path Base log file path to derive from.
#' @param timestamp Timestamp used to uniquify the file name.
#' @param process_id Process identifier used to reduce collisions.
#'
#' @return A unique log file path in the same directory as `log_path`.
#' @keywords internal
build_run_log_path <- function(log_path, timestamp = Sys.time(), process_id = Sys.getpid()) {
    log_path <- log_path %||% "tournament_simulation.log"
    log_dir <- dirname(log_path)
    log_name <- tools::file_path_sans_ext(basename(log_path))
    log_ext <- tools::file_ext(log_path)
    unique_stamp <- gsub("\\.", "", format(timestamp, "%Y%m%d_%H%M%OS6"))
    unique_name <- paste0(log_name, "_", unique_stamp, "_pid", process_id)
    if (nzchar(log_ext)) {
        unique_name <- paste0(unique_name, ".", log_ext)
    }

    if (identical(log_dir, ".")) {
        unique_name
    } else {
        file.path(log_dir, unique_name)
    }
}

#' Merge nested configuration lists
#'
#' @param base A base configuration list.
#' @param override A list of overriding values.
#'
#' @return A recursively merged configuration list.
#' @keywords internal
merge_config_lists <- function(base, override) {
    if (is.null(override)) {
        return(base)
    }

    result <- base
    for (name in names(override)) {
        if (is.list(base[[name]]) && is.list(override[[name]])) {
            result[[name]] <- merge_config_lists(base[[name]], override[[name]])
        } else {
            result[[name]] <- override[[name]]
        }
    }

    result
}

#' Load the project configuration
#'
#' @param path Path to a YAML configuration file. Defaults to the path in
#'   `MMBAYES_CONFIG`, or `config.yml` when unset.
#' @param project_root Root where the default configuration lives.
#'
#' @return A configuration list combining defaults with any file-based overrides.
#' @export
load_project_config <- function(path = NULL, project_root = ".") {
    config <- default_project_config()
    configured_path <- path %||% Sys.getenv("MMBAYES_CONFIG", unset = "")
    path <- if (nzchar(configured_path)) path.expand(configured_path) else file.path(project_root, "config.yml")

    if (!file.exists(path)) {
        if (nzchar(configured_path)) {
            stop_with_message(sprintf("Configuration file not found: %s", path))
        }
        return(config)
    }

    parsed <- yaml::read_yaml(path)
    parsed_default <- if (is.list(parsed) && !is.null(parsed$default)) {
        parsed$default
    } else {
        parsed
    }

    normalize_project_paths(merge_config_lists(config, parsed_default))
}

#' Initialize logging for the current run
#'
#' @param log_path Path to the log file for the current run.
#' @param tee_to_console Whether to also stream logs to the terminal.
#'
#' @return Invisibly configures the package logger appenders.
#' @export
initialize_logging <- function(log_path = "tournament_simulation.log", tee_to_console = TRUE) {
    log_dir <- dirname(log_path)
    if (!identical(log_dir, ".") && !dir.exists(log_dir)) {
        dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
    }

    logger::log_threshold(logger::INFO)
    appender <- if (isTRUE(tee_to_console)) {
        logger::appender_tee(log_path)
    } else {
        logger::appender_file(log_path)
    }

    logger::log_appender(appender)
}

#' Verified replay cutoffs for archived ESPN men's brackets
#'
#' Cutoffs use the scheduled first scoring game. All recorded Opening Round
#' games tipped on an earlier local day in the NCAA tournament scoreboard.
#' @return Public archive dates with the count of Opening Round games and their sources.
#' @keywords internal
historical_entry_cutoffs <- function() {
    tibble::tribble(
        ~Year, ~entry_cutoff, ~opening_games, ~last_opening_tip, ~source,
        "2016", "2016-03-17T16:15:00Z", 4L, "2016-03-17T01:10:00Z",
        "https://espnpressroom.com/press-release/tournament-challenge-brackets-return-to-espn-com-for-the-19th-consecutive-year/",
        "2017", "2017-03-16T16:15:00Z", 4L, "2017-03-16T01:10:00Z",
        "https://espnpressroom.com/press-release/espn-tournament-challenge-explodes-record-18-8-million-brackets/",
        "2018", "2018-03-15T16:15:00Z", 4L, "2018-03-15T01:10:00Z",
        "https://a.espncdn.com/i/ncaa/basketball/ncaatourney18/ncaa_bracket.pdf",
        "2019", "2019-03-21T16:15:00Z", 4L, "2019-03-21T01:17:00Z",
        "https://espnpressroom.com/press-release/third-times-a-charm-espns-25-hour-tournament-challenge-marathon-returns-monday-march-18/",
        "2021", "2021-03-19T16:15:00Z", 4L, "2021-03-19T02:19:00Z",
        "https://espnpressroom.com/press-release/the-madness-is-back-2021-espn-tournament-challenge-game/",
        "2022", "2022-03-17T16:15:00Z", 4L, "2022-03-17T01:36:00Z",
        "https://espnpressroom.com/press-release/espn-mens-tournament-challenge-collects-17-3-million-brackets/",
        "2023", "2023-03-16T16:15:00Z", 4L, "2023-03-16T01:10:00Z",
        "https://fantasy.espn.com/games/tournament-challenge-bracket-2023/howtoplay",
        "2024", "2024-03-21T16:15:00Z", 4L, "2024-03-21T01:28:00Z",
        "https://espnpressroom.com/press-release/espn-tournament-challenge-2024-no-1-bracket-game-reimagined-rebuilt-for-fans-by-fans/",
        "2025", "2025-03-20T16:15:00Z", 4L, "2025-03-20T01:18:00Z",
        "https://espnpressroom.com/press-release/espn-tournament-challenge-2025-no-1-bracket-game-back-for-fans-with-bracketbrain/",
        "2026", "2026-03-19T16:15:00Z", 4L, "2026-03-19T01:15:00Z",
        "https://support.espn.com/hc/en-us/articles/360021910152-What-is-the-deadline-for-entries"
    )
}
