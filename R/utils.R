library(dplyr)
library(ggplot2)
library(logger)
library(stringr)
library(tibble)

#' Stop with a simplified message
#'
#' @param message Error text to raise.
#'
#' @return This function does not return; it raises an error.
#' @keywords internal
stop_with_message <- function(message) {
    stop(message, call. = FALSE)
}

#' Return the React dashboard app HTML paths used across sync flows
#'
#' @return A character vector of dashboard HTML file names.
#' @keywords internal
dashboard_html_manifest <- function() {
    c(
        file.path("app", "index.html"),
        file.path("app", "technical.html")
    )
}

#' Sync dashboard HTML files from one directory into another
#'
#' @param source_dir Directory containing rendered dashboard HTML files.
#' @param destination_dir Directory that should receive the copied HTML files.
#' @param dashboard_files Optional character vector of file names to sync.
#'
#' @return A named character vector of destination paths.
#' @keywords internal
sync_dashboard_html_files <- function(source_dir,
                                      destination_dir,
                                      dashboard_files = dashboard_html_manifest()) {
    source_dir <- path.expand(source_dir)
    destination_dir <- path.expand(destination_dir)

    if (!dir.exists(source_dir)) {
        stop_with_message(sprintf("Dashboard source directory does not exist: %s", source_dir))
    }

    dir.create(destination_dir, recursive = TRUE, showWarnings = FALSE)

    synced_paths <- vapply(dashboard_files, function(filename) {
        source_path <- file.path(source_dir, filename)
        destination_path <- file.path(destination_dir, filename)
        if (!file.exists(source_path)) {
            stop_with_message(sprintf("Missing dashboard file: %s", source_path))
        }
        dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
        copied <- file.copy(source_path, destination_path, overwrite = TRUE)
        if (!isTRUE(copied)) {
            stop_with_message(sprintf("Failed to sync dashboard file from %s to %s", source_path, destination_path))
        }
        destination_path
    }, character(1), USE.NAMES = TRUE)

    names(synced_paths) <- dashboard_files
    synced_paths
}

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

#' Normalize a model-overview payload for dashboard rendering
#'
#' @param model_overview A model overview object or wrapper bundle.
#'
#' @return A single model-overview list suitable for HTML rendering.
#' @keywords internal
normalize_model_overview <- function(model_overview) {
    if (is.null(model_overview) || length(model_overview) == 0) {
        return(list())
    }

    if (!is.null(model_overview$engine) || !is.null(model_overview$engine_label) || !is.null(model_overview$predictor_count)) {
        return(model_overview)
    }

    if (!is.null(model_overview$matchup)) {
        return(model_overview$matchup)
    }

    if (!is.null(model_overview$primary)) {
        return(model_overview$primary)
    }

    list_candidates <- Filter(is.list, model_overview)
    if (length(list_candidates) > 0) {
        return(list_candidates[[1]])
    }

    list()
}

#' Bundle matchup and total-points model overviews for dashboard rendering
#'
#' @param matchup_overview Model overview for the matchup model.
#' @param totals_overview Model overview for the total-points model.
#'
#' @return A wrapper list with `matchup` and `totals` entries, or an empty list
#'   when neither overview is available.
#' @keywords internal
bundle_model_overview <- function(matchup_overview = NULL, totals_overview = NULL) {
    has_matchup <- !is.null(matchup_overview) && length(matchup_overview) > 0
    has_totals <- !is.null(totals_overview) && length(totals_overview) > 0

    if (!has_matchup && !has_totals) {
        return(list())
    }

    list(
        matchup = if (has_matchup) matchup_overview else NULL,
        totals = if (has_totals) totals_overview else NULL
    )
}

#' Coerce a model-overview payload into a matchup-plus-totals bundle
#'
#' @param model_overview A single-model overview or a pre-bundled overview.
#' @param totals_overview Optional total-points overview to merge in when
#'   `model_overview` only contains the matchup model.
#'
#' @return A wrapper list with `matchup` and `totals` entries, or an empty list.
#' @keywords internal
as_model_overview_bundle <- function(model_overview, totals_overview = NULL) {
    if (is.null(model_overview) || length(model_overview) == 0) {
        return(bundle_model_overview(matchup_overview = NULL, totals_overview = totals_overview))
    }

    if (!is.null(model_overview$matchup) || !is.null(model_overview$totals)) {
        return(bundle_model_overview(
            matchup_overview = model_overview$matchup %||% NULL,
            totals_overview = model_overview$totals %||% totals_overview
        ))
    }

    bundle_model_overview(matchup_overview = model_overview, totals_overview = totals_overview)
}

#' Safely coerce values to numeric
#'
#' @param x A vector to coerce.
#' @param default Fallback value for invalid or missing entries.
#'
#' @return A numeric vector.
#' @keywords internal
safe_numeric <- function(x, default = 0) {
    value <- suppressWarnings(as.numeric(x))
    ifelse(is.na(value) | !is.finite(value), default, value)
}

#' Safely coerce a value to a single character string
#'
#' @param x A value to coerce.
#' @param default Fallback value for missing or empty entries.
#'
#' @return A single character string.
#' @keywords internal
safe_character_scalar <- function(x, default = "") {
    value <- as.character(x)
    if (length(value) == 0L) {
        return(default)
    }

    value <- value[[1]]
    if (is.na(value) || !nzchar(value)) default else value
}

#' Load environment variables from a `.env`-style file
#'
#' This helper supports simple `KEY=VALUE` lines, optionally quoted values, and
#' ignores blank lines or comments beginning with `#`. It is designed to avoid
#' introducing new dependencies while keeping secrets out of version control.
#'
#' @param path Path to the `.env` file.
#' @param override Whether to override existing environment variables.
#'
#' @return Invisibly returns a character vector of environment keys loaded.
#' @export
load_dotenv_file <- function(path = ".env", override = FALSE) {
    if (!file.exists(path)) {
        return(invisible(character()))
    }

    lines <- readLines(path, warn = FALSE)
    loaded <- character()

    for (line in lines) {
        line <- stringr::str_trim(line %||% "")
        if (!nzchar(line) || startsWith(line, "#")) {
            next
        }

        if (!grepl("=", line, fixed = TRUE)) {
            next
        }

        parts <- strsplit(line, "=", fixed = TRUE)[[1]]
        key <- stringr::str_trim(parts[[1]] %||% "")
        value <- paste(parts[-1], collapse = "=")
        value <- stringr::str_trim(value)
        if (!nzchar(key)) {
            next
        }

        if ((startsWith(value, "\"") && endsWith(value, "\"")) ||
            (startsWith(value, "'") && endsWith(value, "'"))) {
            value <- substr(value, 2, nchar(value) - 1)
        }

        if (!isTRUE(override) && nzchar(Sys.getenv(key, unset = ""))) {
            next
        }

        do.call(Sys.setenv, stats::setNames(list(value), key))
        loaded <- c(loaded, key)
    }

    invisible(unique(loaded))
}

#' Build a raw normalization key for team names
#'
#' @param x A character vector of team names.
#'
#' @return A normalized character vector used for alias lookups.
#' @keywords internal
raw_team_name_key <- function(x) {
    x %>%
        as.character() %>%
        stringr::str_replace_all("[\u2018\u2019]", "'") %>%
        stringr::str_squish() %>%
        tolower() %>%
        gsub("&", "and", ., fixed = TRUE) %>%
        gsub("[^a-z0-9]", "", .)
}

#' Return canonical team-name aliases used across data sources
#'
#' @return A named character vector mapping normalized aliases to canonical team
#'   display names.
#' @keywords internal
team_name_aliases <- function() {
    c(
        "alabamast" = "Alabama State",
        "appalachianst" = "Appalachian State",
        "arizonast" = "Arizona State",
        "boisest" = "Boise State",
        "calbaptist" = "Cal Baptist",
        "cabaptist" = "Cal Baptist",
        "californiabaptist" = "Cal Baptist",
        "californiabaptistlancers" = "Cal Baptist",
        "calstfullerton" = "Cal State Fullerton",
        "clevelandst" = "Cleveland State",
        "collegeofcharleston" = "Charleston",
        "coloradost" = "Colorado State",
        "fdu" = "Fairleigh Dickinson",
        "floridast" = "Florida State",
        "grambling" = "Grambling State",
        "georgiast" = "Georgia State",
        "gramblingst" = "Grambling State",
        "iowast" = "Iowa State",
        "jacksonvillest" = "Jacksonville State",
        "kansasst" = "Kansas State",
        "kennesawst" = "Kennesaw State",
        "kentst" = "Kent State",
        "longbeachst" = "Long Beach State",
        "liubrooklyn" = "LIU",
        "longisland" = "LIU",
        "longislanduniversity" = "LIU",
        "longislanduniversitybrooklyn" = "LIU",
        "loyolail" = "Loyola Chicago",
        "louisianalafayette" = "Louisiana",
        "mcneese" = "McNeese State",
        "mcneesest" = "McNeese State",
        "miami" = "Miami (FL)",
        "miamifl" = "Miami (FL)",
        "miamioh" = "Miami OH",
        "michiganst" = "Michigan State",
        "mississippi" = "Mississippi",
        "mississippist" = "Mississippi State",
        "montanast" = "Montana State",
        "moreheadst" = "Morehead State",
        "murrayst" = "Murray State",
        "newmexicost" = "New Mexico State",
        "ncstate" = "NC State",
        "ncst" = "NC State",
        "ncstatewolfpack" = "NC State",
        "ndakotast" = "North Dakota State",
        "northdakotast" = "North Dakota State",
        "northcarolina" = "North Carolina",
        "northcarolinast" = "NC State",
        "northcarolinastate" = "NC State",
        "norfolkst" = "Norfolk State",
        "ohiost" = "Ohio State",
        "olemiss" = "Mississippi",
        "oklahomast" = "Oklahoma State",
        "oregonst" = "Oregon State",
        "pennst" = "Penn State",
        "pitt" = "Pittsburgh",
        "prairieview" = "Prairie View A&M",
        "prairieviewaandm" = "Prairie View A&M",
        "queensnc" = "Queens",
        "queensuniversity" = "Queens",
        "siuedwardsville" = "SIU-Edwardsville",
        "etsu" = "East Tennessee State",
        "loyolamd" = "Loyola Maryland",
        "albanyny" = "Albany",
        "ualbany" = "Albany",
        "pennsylvania" = "Penn",
        "americanuniversity" = "American",
        "queensnorthcarolina" = "Queens",
        "saintfrancispa" = "Saint Francis",
        "saintjohns" = "Saint John's",
        "saintpeters" = "Saint Peter's",
        "sandiegost" = "San Diego State",
        "southdakotast" = "South Dakota State",
        "southeastmissourist" = "Southeast Missouri State",
        "stfrancis" = "Saint Francis",
        "stfrancispa" = "Saint Francis",
        "stjohns" = "Saint John's",
        "stjohnsny" = "Saint John's",
        "stpeters" = "Saint Peter's",
        "tennesseestate" = "Tennessee St.",
        "tennesseest" = "Tennessee St.",
        "texasaandmcorpuschris" = "Texas A&M Corpus Christi",
        "texasaandmcorpuschristi" = "Texas A&M Corpus Christi",
        "uconn" = "Connecticut",
        "ucsandiego" = "UC San Diego",
        "ucsb" = "UC Santa Barbara",
        "unc" = "North Carolina",
        "utahst" = "Utah State",
        "washingtonst" = "Washington State",
        "wichitast" = "Wichita State",
        "wrightst" = "Wright State",
        "omaha" = "Nebraska Omaha"
    )
}

#' Canonicalize team names across scraped sources
#'
#' @param x A character vector of team names.
#'
#' @return A character vector of canonical team display names.
#' @keywords internal
canonicalize_team_name <- function(x) {
    aliases <- team_name_aliases()
    keys <- raw_team_name_key(x)
    canonical <- unname(aliases[keys])
    fallback <- x %>%
        as.character() %>%
        stringr::str_replace_all("[\u2018\u2019]", "'") %>%
        stringr::str_squish()
    dplyr::coalesce(canonical, fallback)
}

#' Normalize team names for joins
#'
#' @param x A character vector of team names.
#'
#' @return A normalized character vector suitable for key-based joins.
#' @keywords internal
normalize_team_key <- function(x) {
    raw_team_name_key(canonicalize_team_name(x))
}

#' Return the ordered set of tournament round labels
#'
#' @return A character vector of round labels used throughout the package.
#' @keywords internal
round_levels <- function() {
    c("First Four", "Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
}

#' Return the bracket fill order for regions
#'
#' @return A character vector of region labels in ESPN bracket order.
#' @keywords internal
bracket_region_levels <- function() {
    c("East", "South", "Midwest", "West")
}

#' Build round-region divergence map rows for the bracket dashboard
#'
#' @param matchup_context_rows Full matchup context rows for the active dashboard.
#' @param candidate_delta_rows Candidate divergence rows for the active
#'   divergence map surface.
#' @param watchlist_rows Dashboard watchlist rows.
#'
#' @return A tibble with one row per round-region bucket, including zero-count
#'   buckets used to render quiet empty cells.
#' @keywords internal
build_divergence_map_rows <- function(matchup_context_rows, candidate_delta_rows, watchlist_rows) {
    if (nrow(matchup_context_rows) == 0) {
        return(tibble::tibble())
    }

    round_order <- round_levels()
    region_order <- c(bracket_region_levels(), "National")

    bucket_seed <- matchup_context_rows %>%
        dplyr::transmute(
            round = as.character(round),
            region = as.character(region)
        ) %>%
        dplyr::filter(!is.na(round), !is.na(region), nzchar(round), nzchar(region)) %>%
        dplyr::distinct() %>%
        dplyr::mutate(
            round_order = match(round, round_order),
            region_order = match(region, region_order),
            late_round_only = round %in% c("Sweet 16", "Elite 8", "Final Four", "Championship")
        ) %>%
        dplyr::arrange(round_order, region_order)

    if (nrow(bucket_seed) == 0) {
        return(tibble::tibble())
    }

    delta_summary <- if (nrow(candidate_delta_rows) == 0) {
        tibble::tibble(
            round = character(),
            region = character(),
            total_count = integer(),
            winner_change_count = integer(),
            path_only_count = integer(),
            first_evidence_id = character(),
            slot_keys = list(),
            evidence_ids = list()
        )
    } else {
        candidate_delta_rows %>%
            dplyr::mutate(
                round = as.character(round),
                region = as.character(region),
                winner_change_flag = difference_mode %in% c("Winner", "Winner and path"),
                path_only_flag = difference_mode == "Path"
            ) %>%
            dplyr::group_by(round, region) %>%
            dplyr::summarise(
                total_count = dplyr::n(),
                winner_change_count = sum(winner_change_flag, na.rm = TRUE),
                path_only_count = sum(path_only_flag, na.rm = TRUE),
                first_evidence_id = dplyr::first(evidence_id),
                slot_keys = list(as.character(slot_key)),
                evidence_ids = list(as.character(evidence_id)),
                .groups = "drop"
            )
    }

    watchlist_summary <- if (nrow(watchlist_rows) == 0) {
        tibble::tibble(
            round = character(),
            region = character(),
            surfaced_count = integer(),
            surfaced_slot_keys = list(),
            surfaced_evidence_ids = list()
        )
    } else {
        watchlist_rows %>%
            dplyr::filter(candidate_diff_flag) %>%
            dplyr::mutate(
                round = as.character(round),
                region = as.character(region)
            ) %>%
            dplyr::group_by(round, region) %>%
            dplyr::summarise(
                surfaced_count = dplyr::n(),
                surfaced_slot_keys = list(as.character(slot_key)),
                surfaced_evidence_ids = list(as.character(evidence_id)),
                .groups = "drop"
            )
    }

    bucket_seed %>%
        dplyr::left_join(delta_summary, by = c("round", "region")) %>%
        dplyr::left_join(watchlist_summary, by = c("round", "region")) %>%
        dplyr::mutate(
            total_count = dplyr::coalesce(total_count, 0L),
            winner_change_count = dplyr::coalesce(winner_change_count, 0L),
            path_only_count = dplyr::coalesce(path_only_count, 0L),
            surfaced_count = dplyr::coalesce(surfaced_count, 0L),
            unsurfaced_count = pmax(total_count - surfaced_count, 0L),
            slot_keys = purrr::map(slot_keys, ~ .x %||% character()),
            evidence_ids = purrr::map(evidence_ids, ~ .x %||% character()),
            surfaced_slot_keys = purrr::map(surfaced_slot_keys, ~ .x %||% character()),
            surfaced_evidence_ids = purrr::map(surfaced_evidence_ids, ~ .x %||% character()),
            has_divergence = total_count > 0L,
            all_in_watchlist = has_divergence & unsurfaced_count == 0L,
            target_evidence_id = purrr::map2_chr(
                surfaced_evidence_ids,
                evidence_ids,
                function(surfaced, all_ids) {
                    if (length(surfaced) > 0L) {
                        return(surfaced[[1]])
                    }
                    if (length(all_ids) > 0L) {
                        return(all_ids[[1]])
                    }
                    NA_character_
                }
            )
        ) %>%
        dplyr::arrange(round_order, region_order) %>%
        dplyr::select(
            round,
            region,
            round_order,
            region_order,
            late_round_only,
            total_count,
            winner_change_count,
            path_only_count,
            surfaced_count,
            unsurfaced_count,
            has_divergence,
            all_in_watchlist,
            first_evidence_id,
            target_evidence_id,
            slot_keys,
            evidence_ids,
            surfaced_slot_keys,
            surfaced_evidence_ids
        )
}

#' List allowed pre-tournament feature columns
#'
#' @return A character vector of season-available team feature names.
#' @keywords internal
pre_tournament_feature_columns <- function() {
    c("barthag_logit", "AdjOE", "AdjDE", "WAB", "TOR", "TORD", "ORB", "DRB", "3P%", "3P%D", "Adj T.")
}

#' Feature metadata for matchup comparison charts in dashboards
#'
#' @return A tibble with display labels, Torvik column codes, definitions, and
#'   column mappings used by the evidence drawer comparison chart.
#' @keywords internal
matchup_comparison_feature_specs <- function() {
    tibble::tibble(
        display_label = c(
            "Same conference",
            "Seed",
            "Overall strength",
            "Adj. offense",
            "Adj. defense",
            "Wins above bubble",
            "Turnover rate",
            "Forced turnovers",
            "Off. rebounding",
            "Def. rebounding",
            "3P shooting",
            "3P defense",
            "Adj. tempo"
        ),
        code = c(
            "same_conf",
            "Seed",
            "Barthag logit",
            "AdjOE",
            "AdjDE",
            "WAB",
            "TOR",
            "TORD",
            "ORB",
            "DRB",
            "3P%",
            "3P%D",
            "Adj T."
        ),
        definition = c(
            "Whether both teams share a conference this season.",
            "Tournament seed. Lower numbers are stronger on paper.",
            "Logit-transformed Barthag rating summarizing overall team strength.",
            "Adjusted offensive efficiency (points scored per 100 possessions).",
            "Adjusted defensive efficiency allowed. Lower is better.",
            "Torvik wins above bubble — resume quality vs the tournament field.",
            "Team turnover rate. Lower is better on offense.",
            "Opponent turnover rate forced by this defense.",
            "Offensive rebounding rate.",
            "Defensive rebounding rate.",
            "Three-point make rate.",
            "Opponent three-point percentage allowed. Lower is better.",
            "Adjusted pace (possessions per 40 minutes)."
        ),
        team_a_column = c(
            "same_conf", "teamA_Seed", "teamA_barthag_logit", "teamA_AdjOE", "teamA_AdjDE", "teamA_WAB",
            "teamA_TOR", "teamA_TORD", "teamA_ORB", "teamA_DRB", "teamA_3P%", "teamA_3P%D", "teamA_Adj T."
        ),
        team_b_column = c(
            "same_conf", "teamB_Seed", "teamB_barthag_logit", "teamB_AdjOE", "teamB_AdjDE", "teamB_WAB",
            "teamB_TOR", "teamB_TORD", "teamB_ORB", "teamB_DRB", "teamB_3P%", "teamB_3P%D", "teamB_Adj T."
        ),
        diff_column = c(
            "same_conf", "seed_diff", "barthag_logit_diff", "AdjOE_diff", "AdjDE_diff", "WAB_diff",
            "TOR_diff", "TORD_diff", "ORB_diff", "DRB_diff", "3P%_diff", "3P%D_diff", "Adj T._diff"
        ),
        digits = c(0L, 0L, 3L, 1L, 1L, 1L, 3L, 3L, 3L, 3L, 3L, 3L, 1L),
        preferred_direction = c(
            "neutral", "lower", "higher", "higher", "lower", "higher",
            "lower", "higher", "higher", "higher", "higher", "lower", "neutral"
        )
    )
}

#' Build hover text for a matchup comparison metric
#'
#' @param definition Plain-language metric definition.
#' @param code Torvik / model column name.
#' @param display_label Label shown in the comparison chart.
#'
#' @return Tooltip text.
#' @keywords internal
matchup_feature_tooltip <- function(definition, code, display_label) {
    if (identical(code, display_label)) {
        return(definition)
    }
    paste0(definition, " Torvik column: ", code, ".")
}

#' List betting-derived matchup predictor columns
#'
#' @return A character vector of betting feature names for winner models.
#' @keywords internal
betting_matchup_feature_columns <- function() {
    c(
        "betting_prob_centered",
        "betting_spread_teamA",
        "betting_bookmakers",
        "betting_line_available",
        "betting_minutes_before_commence",
        "betting_prob_dispersion",
        "betting_spread_dispersion"
    )
}

#' List betting-derived total-points predictor columns
#'
#' @return A character vector of betting feature names for total-points models.
#' @keywords internal
betting_total_points_feature_columns <- function() {
    c(
        "betting_abs_prob_edge",
        "betting_abs_spread",
        "betting_bookmakers",
        "betting_line_available",
        "betting_minutes_before_commence",
        "betting_prob_dispersion",
        "betting_spread_dispersion"
    )
}

#' Return the core matchup predictor columns without betting terms
#'
#' @param predictor_columns Candidate matchup predictors.
#'
#' @return The input columns with betting-derived predictors removed.
#' @keywords internal
core_matchup_predictor_columns <- function(predictor_columns) {
    setdiff(unique(as.character(predictor_columns %||% character(0))), betting_matchup_feature_columns())
}

#' Return the core total-points predictor columns without betting terms
#'
#' @param predictor_columns Candidate total-points predictors.
#'
#' @return The input columns with betting-derived predictors removed.
#' @keywords internal
core_total_points_predictor_columns <- function(predictor_columns = default_total_points_predictors()) {
    setdiff(unique(as.character(predictor_columns %||% character(0))), betting_total_points_feature_columns())
}

#' Return neutral default betting features for a matchup
#'
#' @return A named list of neutral betting feature values.
#' @keywords internal
default_matchup_betting_features <- function() {
    list(
        implied_prob_teamA = 0.5,
        spread_teamA = 0,
        n_bookmakers = 0,
        line_available = 0,
        minutes_before_commence = 0,
        prob_dispersion = 0,
        spread_dispersion = 0
    )
}

#' Return neutral default betting features for a total-points matchup
#'
#' @return A named list of neutral total-points betting feature values.
#' @keywords internal
default_total_points_betting_features <- function() {
    default_matchup_betting_features()
}

#' List leakage-prone columns excluded from modeling
#'
#' @return A character vector of disallowed post-tournament columns.
#' @keywords internal
leakage_columns <- function() {
    c("R64", "R32", "S16", "E8", "F4", "F2", "Champ", "Clutch_Index", "Conf_Strength", "historical_performance")
}

#' List continuous matchup-difference columns
#'
#' @return A character vector of continuous matchup-difference predictor names.
#' @keywords internal
continuous_matchup_diff_columns <- function() {
    c(
        "seed_diff",
        "barthag_logit_diff",
        "AdjOE_diff",
        "AdjDE_diff",
        "WAB_diff",
        "TOR_diff",
        "TORD_diff",
        "ORB_diff",
        "DRB_diff",
        "3P%_diff",
        "3P%D_diff",
        "Adj T._diff",
        "betting_prob_centered",
        "betting_spread_teamA",
        "betting_bookmakers",
        "betting_line_available",
        "betting_minutes_before_commence",
        "betting_prob_dispersion",
        "betting_spread_dispersion"
    )
}

#' Return default bracket scoring weights by round
#'
#' @return A named numeric vector of round weights.
#' @keywords internal
default_round_weights <- function() {
    c(
        "First Four" = 0,
        "Round of 64" = 1,
        "Round of 32" = 2,
        "Sweet 16" = 4,
        "Elite 8" = 8,
        "Final Four" = 16,
        "Championship" = 32
    )
}

#' Return expected game counts by round for a completed tournament
#'
#' @param year Optional tournament year. When supplied, known exceptions such as
#'   the 2021 COVID no-contest are reflected in the expected counts.
#'
#' @return A named integer vector of expected completed-tournament round counts.
#' @keywords internal
expected_completed_round_counts <- function(year = NULL) {
    counts <- c(
        "First Four" = 4L,
        "Round of 64" = 32L,
        "Round of 32" = 16L,
        "Sweet 16" = 8L,
        "Elite 8" = 4L,
        "Final Four" = 2L,
        "Championship" = 1L
    )

    year_value <- suppressWarnings(as.integer(year))
    if (length(year_value) == 1L && !is.na(year_value)) {
        counts["First Four"] <- expected_play_in_games(year_value)
        if (year_value == 2021L) {
            counts["Round of 64"] <- 31L
        }
    }

    counts
}

#' Resolve the configured history window
#'
#' @param history_window A positive whole number of most recent completed
#'   seasons, or `"all"` for every completed season with data.
#'
#' @return A positive integer, or `Inf` for all seasons.
#' @keywords internal
resolve_history_window <- function(history_window) {
    if (identical(tolower(as.character(history_window)), "all") || identical(history_window, Inf)) {
        return(Inf)
    }
    value <- suppressWarnings(as.integer(history_window))
    if (length(value) != 1L || is.na(value) || value < 1L) {
        stop_with_message(sprintf("history_window must be a positive whole number or \"all\", not %s", paste(history_window, collapse = ", ")))
    }
    value
}

#' Label for a resolved history window
#'
#' @param history_window A configured history window.
#'
#' @return `"all"` or the number of seasons as text.
#' @keywords internal
history_window_label <- function(history_window) {
    resolved <- resolve_history_window(history_window)
    if (is.infinite(resolved)) "all" else as.character(resolved)
}

#' Number of teams in the NCAA men's tournament field
#'
#' The field had 65 teams (one play-in game) through 2010, 68 teams (four
#' First Four games) from 2011 to 2026, and 76 teams (twelve Opening Round
#' games) from 2027.
#'
#' @param year Tournament year(s).
#'
#' @return An integer vector of field sizes.
#' @keywords internal
tournament_field_size <- function(year) {
    year <- suppressWarnings(as.integer(year))
    dplyr::case_when(year <= 2010L ~ 65L, year <= 2026L ~ 68L, TRUE ~ 76L)
}

#' Number of play-in games in a tournament year
#'
#' Play-in games are stored under the round label "First Four" in every year,
#' including the twelve-game Opening Round from 2027.
#'
#' @param year Tournament year(s).
#'
#' @return An integer vector of play-in game counts.
#' @keywords internal
expected_play_in_games <- function(year) {
    year <- suppressWarnings(as.integer(year))
    dplyr::case_when(year <= 2010L ~ 1L, year <= 2026L ~ 4L, TRUE ~ 12L)
}

#' Return expected historical teams without a completed game
#'
#' @param year Optional tournament year.
#'
#' @return A character vector of canonical team names whose lack of a completed
#'   result is expected for that year.
#' @keywords internal
expected_historical_unplayed_teams <- function(year = NULL) {
    year_value <- suppressWarnings(as.integer(year))
    if (length(year_value) == 1L && !is.na(year_value) && year_value == 2021L) {
        return("VCU")
    }

    character()
}

#' Return an empty tournament game-results table
#'
#' @return A zero-row tibble with the canonical tournament game-results schema.
#' @keywords internal
empty_game_results_table <- function() {
    tibble::tibble(
        Year = character(),
        region = character(),
        round = character(),
        game_index = integer(),
        teamA = character(),
        teamB = character(),
        teamA_seed = integer(),
        teamB_seed = integer(),
        teamA_score = integer(),
        teamB_score = integer(),
        total_points = integer(),
        winner = character(),
        completed_at = character(),
        source = character()
    )
}

#' Summarize current-year First Four resolution status
#'
#' @param current_teams A current-year team feature table.
#' @param actual_play_in_results A normalized current-year First Four results
#'   table.
#'
#' @return A one-row tibble describing expected, resolved, and unresolved
#'   play-in slots.
#' @keywords internal
summarize_play_in_resolution <- function(current_teams, actual_play_in_results = NULL) {
    duplicate_slots <- current_teams %>%
        dplyr::count(Region, Seed, name = "n") %>%
        dplyr::filter(n > 1L) %>%
        dplyr::transmute(play_in_region = Region, slot_seed = Seed)

    actual_play_in_results <- actual_play_in_results %||%
        tibble::tibble(play_in_region = character(), slot_seed = integer())

    resolved_slots <- actual_play_in_results %>%
        dplyr::distinct(play_in_region, slot_seed)

    expected_slots <- nrow(duplicate_slots)
    resolved_count <- duplicate_slots %>%
        dplyr::inner_join(resolved_slots, by = c("play_in_region", "slot_seed")) %>%
        nrow()

    tibble::tibble(
        expected_slots = expected_slots,
        resolved_slots = resolved_count,
        unresolved_slots = max(expected_slots - resolved_count, 0L),
        has_unresolved_slots = max(expected_slots - resolved_count, 0L) > 0L
    )
}

#' Build a single matchup feature row
#'
#' @param team_a A one-row team feature data frame for team A.
#' @param team_b A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#' @param actual_outcome Optional observed outcome for team A.
#' @param metadata Optional metadata such as year, region, team names, and winner.
#' @param betting_features Optional named betting feature values for the matchup.
#'
#' @return A one-row matchup feature tibble.
#' @keywords internal
build_matchup_feature_row <- function(team_a, team_b, round_name, actual_outcome = NA_real_, metadata = list(), betting_features = NULL) {
    if (nrow(team_a) != 1 || nrow(team_b) != 1) {
        stop_with_message("Matchup feature rows require exactly one row for each team")
    }

    conf_a <- stringr::str_squish(dplyr::coalesce(as.character(team_a$Conf[1]), ""))
    conf_b <- stringr::str_squish(dplyr::coalesce(as.character(team_b$Conf[1]), ""))
    same_conf_value <- if (nzchar(conf_a) && nzchar(conf_b) && conf_a == conf_b) 1L else 0L

    available_features <- intersect(pre_tournament_feature_columns(), intersect(names(team_a), names(team_b)))
    diff_values <- purrr::map_dbl(available_features, function(feature_name) {
        safe_numeric(team_a[[feature_name]][1]) - safe_numeric(team_b[[feature_name]][1])
    })
    names(diff_values) <- paste0(available_features, "_diff")
    betting_features <- betting_features %||% default_matchup_betting_features()

    tibble::tibble(
        Year = as.character(metadata$Year %||% team_a$Year[1]),
        region = as.character(metadata$region %||% team_a$Region[1]),
        round = as.character(round_name),
        game_index = safe_numeric(metadata$game_index %||% NA_real_, default = NA_real_),
        teamA = as.character(metadata$teamA %||% team_a$Team[1]),
        teamB = as.character(metadata$teamB %||% team_b$Team[1]),
        winner = as.character(metadata$winner %||% if (isTRUE(actual_outcome == 1)) team_a$Team[1] else if (isTRUE(actual_outcome == 0)) team_b$Team[1] else NA_character_),
        actual_outcome = safe_numeric(actual_outcome, default = NA_real_),
        same_conf = same_conf_value,
        seed_diff = safe_numeric(team_a$Seed[1]) - safe_numeric(team_b$Seed[1]),
        barthag_logit_diff = diff_values[["barthag_logit_diff"]] %||% 0,
        AdjOE_diff = diff_values[["AdjOE_diff"]] %||% 0,
        AdjDE_diff = diff_values[["AdjDE_diff"]] %||% 0,
        WAB_diff = diff_values[["WAB_diff"]] %||% 0,
        TOR_diff = diff_values[["TOR_diff"]] %||% 0,
        TORD_diff = diff_values[["TORD_diff"]] %||% 0,
        ORB_diff = diff_values[["ORB_diff"]] %||% 0,
        DRB_diff = diff_values[["DRB_diff"]] %||% 0,
        `3P%_diff` = diff_values[["3P%_diff"]] %||% 0,
        `3P%D_diff` = diff_values[["3P%D_diff"]] %||% 0,
        `Adj T._diff` = diff_values[["Adj T._diff"]] %||% 0,
        betting_prob_centered = safe_numeric(betting_features$implied_prob_teamA %||% 0.5) - 0.5,
        betting_spread_teamA = safe_numeric(betting_features$spread_teamA %||% 0),
        betting_bookmakers = safe_numeric(betting_features$n_bookmakers %||% 0),
        betting_line_available = safe_numeric(betting_features$line_available %||% 0),
        betting_minutes_before_commence = safe_numeric(betting_features$minutes_before_commence %||% 0),
        betting_prob_dispersion = safe_numeric(betting_features$prob_dispersion %||% 0),
        betting_spread_dispersion = safe_numeric(betting_features$spread_dispersion %||% 0)
    )
}

#' Build a single total-points feature row
#'
#' @param team_a A one-row team feature data frame for team A.
#' @param team_b A one-row team feature data frame for team B.
#' @param round_name The round label for the matchup.
#' @param total_points Optional observed combined score for the matchup.
#' @param metadata Optional metadata such as year, region, game index, and team
#'   names.
#' @param betting_features Optional named betting feature values for the matchup.
#'
#' @return A one-row matchup feature tibble for total-points modeling.
#' @keywords internal
build_total_points_feature_row <- function(team_a, team_b, round_name, total_points = NA_real_, metadata = list(), betting_features = NULL) {
    if (nrow(team_a) != 1 || nrow(team_b) != 1) {
        stop_with_message("Total-points feature rows require exactly one row for each team")
    }

    conf_a <- stringr::str_squish(dplyr::coalesce(as.character(team_a$Conf[1]), ""))
    conf_b <- stringr::str_squish(dplyr::coalesce(as.character(team_b$Conf[1]), ""))
    same_conf_value <- if (nzchar(conf_a) && nzchar(conf_b) && conf_a == conf_b) 1L else 0L

    # Build aggregate predictors from the paired team rows.
    sum_feature <- function(feature_name) {
        safe_numeric(team_a[[feature_name]][1]) + safe_numeric(team_b[[feature_name]][1])
    }
    # Average tempo-like features across the two teams.
    mean_feature <- function(feature_name) {
        mean(c(safe_numeric(team_a[[feature_name]][1]), safe_numeric(team_b[[feature_name]][1])), na.rm = TRUE)
    }
    # Track matchup spread for features where distance matters more than level.
    gap_feature <- function(feature_name) {
        abs(safe_numeric(team_a[[feature_name]][1]) - safe_numeric(team_b[[feature_name]][1]))
    }
    betting_features <- betting_features %||% default_total_points_betting_features()
    implied_prob_teamA <- safe_numeric(betting_features$implied_prob_teamA %||% 0.5)

    tibble::tibble(
        Year = as.character(metadata$Year %||% team_a$Year[1]),
        region = as.character(metadata$region %||% team_a$Region[1]),
        round = as.character(round_name),
        game_index = safe_numeric(metadata$game_index %||% NA_real_, default = NA_real_),
        teamA = as.character(metadata$teamA %||% team_a$Team[1]),
        teamB = as.character(metadata$teamB %||% team_b$Team[1]),
        same_conf = same_conf_value,
        seed_sum = safe_numeric(team_a$Seed[1]) + safe_numeric(team_b$Seed[1]),
        seed_gap = abs(safe_numeric(team_a$Seed[1]) - safe_numeric(team_b$Seed[1])),
        barthag_logit_sum = sum_feature("barthag_logit"),
        barthag_logit_gap = gap_feature("barthag_logit"),
        AdjOE_sum = sum_feature("AdjOE"),
        AdjDE_sum = sum_feature("AdjDE"),
        WAB_sum = sum_feature("WAB"),
        TOR_sum = sum_feature("TOR"),
        TORD_sum = sum_feature("TORD"),
        ORB_sum = sum_feature("ORB"),
        DRB_sum = sum_feature("DRB"),
        `3P%_sum` = sum_feature("3P%"),
        `3P%D_sum` = sum_feature("3P%D"),
        `Adj T._mean` = mean_feature("Adj T."),
        `Adj T._gap` = gap_feature("Adj T."),
        betting_abs_prob_edge = abs(implied_prob_teamA - 0.5),
        betting_abs_spread = abs(safe_numeric(betting_features$spread_teamA %||% 0)),
        betting_bookmakers = safe_numeric(betting_features$n_bookmakers %||% 0),
        betting_line_available = safe_numeric(betting_features$line_available %||% 0),
        betting_minutes_before_commence = safe_numeric(betting_features$minutes_before_commence %||% 0),
        betting_prob_dispersion = safe_numeric(betting_features$prob_dispersion %||% 0),
        betting_spread_dispersion = safe_numeric(betting_features$spread_dispersion %||% 0),
        total_points = safe_numeric(total_points, default = NA_real_)
    )
}

#' Read a supported tabular data file
#'
#' @param path Path to an `.xlsx`, `.xls`, or `.csv` file.
#'
#' @return A data frame read from disk.
#' @keywords internal
read_table_file <- function(path) {
    if (!file.exists(path)) {
        stop_with_message(sprintf("Required data file not found: %s", path))
    }

    extension <- tolower(tools::file_ext(path))
    if (extension %in% c("xlsx", "xls")) {
        return(readxl::read_excel(path))
    }
    if (extension == "csv") {
        return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
    }

    stop_with_message(sprintf("Unsupported data file extension for %s", path))
}

#' Add safe derived pre-tournament features
#'
#' @param data A team-level feature table.
#'
#' @return The input data with safe derived fields added when available.
#' @keywords internal
add_safe_pre_tournament_features <- function(data) {
    data <- dplyr::mutate(
        data,
        Year = as.character(Year),
        Seed = safe_numeric(Seed),
        Seed = as.integer(Seed)
    )

    if (!"barthag_logit" %in% names(data) && "Barthag" %in% names(data)) {
        data <- dplyr::mutate(
            data,
            barthag_logit = log((pmin(pmax(Barthag, 1e-9), 1 - 1e-9)) / (1 - pmin(pmax(Barthag, 1e-9), 1 - 1e-9)))
        )
    }

    data
}

#' Validate required team-level input columns
#'
#' @param data A team-level data frame.
#' @param metrics_to_use Optional required feature columns.
#'
#' @return `TRUE` if validation passes.
#' @export
validate_input_data <- function(data, metrics_to_use = NULL) {
    if (!is.data.frame(data)) {
        stop_with_message("Input must be a data frame")
    }

    required_cols <- c("Year", "Team", "Seed", "Region", "Conf")
    missing_cols <- setdiff(required_cols, names(data))
    if (length(missing_cols) > 0) {
        stop_with_message(
            sprintf("Missing required columns: %s", paste(missing_cols, collapse = ", "))
        )
    }

    if (!is.null(metrics_to_use)) {
        missing_metrics <- setdiff(metrics_to_use, names(data))
        if (length(missing_metrics) > 0) {
            stop_with_message(
                sprintf("Missing required metrics: %s", paste(missing_metrics, collapse = ", "))
            )
        }
    }

    if (any(is.na(data$Seed)) || any(data$Seed < 1 | data$Seed > 16)) {
        stop_with_message("Invalid seed values detected")
    }

    TRUE
}

#' Impute missing numeric columns
#'
#' @param data A data frame to impute.
#' @param reference Optional reference data used when the current column has no
#'   finite median.
#'
#' @return The input data with missing numeric values imputed.
#' @keywords internal
impute_numeric_columns <- function(data, reference = NULL) {
    numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]

    for (col in numeric_cols) {
        if (!anyNA(data[[col]])) {
            next
        }

        fill_value <- stats::median(data[[col]], na.rm = TRUE)
        if (!is.finite(fill_value) && !is.null(reference) && col %in% names(reference)) {
            fill_value <- stats::median(reference[[col]], na.rm = TRUE)
        }
        if (!is.finite(fill_value)) {
            fill_value <- 0
        }

        data[[col]][is.na(data[[col]])] <- fill_value
    }

    data
}

#' Compute a simple composite team strength
#'
#' @param team A one-row team feature data frame.
#' @param metrics Optional feature names to use.
#'
#' @return A numeric scalar summarizing team strength.
#' @export
compute_team_strength <- function(team, metrics = NULL) {
    if (!is.data.frame(team) || nrow(team) == 0) {
        stop_with_message("Team data must contain at least one row")
    }

    metrics <- metrics %||% pre_tournament_feature_columns()
    available <- metrics[metrics %in% names(team)]
    if (length(available) == 0) {
        return(0.5)
    }

    values <- vapply(available, function(metric) safe_numeric(team[[metric]][1]), numeric(1))
    if ("AdjDE" %in% available) {
        values[available == "AdjDE"] <- -values[available == "AdjDE"]
    }

    mean(values, na.rm = TRUE)
}

#' Return the standard NCAA bracket seed order
#'
#' @return An integer vector describing the within-region seed order.
#' @keywords internal
standard_bracket_order <- function() {
    c(1, 16, 8, 9, 5, 12, 4, 13, 6, 11, 3, 14, 7, 10, 2, 15)
}

#' Flatten simulated matchup results into one table
#'
#' @param simulation_results A full bracket simulation result bundle.
#'
#' @return A data frame containing all regional and national matchup results.
#' @export
flatten_matchup_results <- function(simulation_results) {
    region_rows <- purrr::imap_dfr(simulation_results$region_results, function(region_result, region_name) {
        purrr::imap_dfr(region_result$results, function(round_result, round_name) {
            if (nrow(round_result) == 0) {
                return(tibble::tibble())
            }
            dplyr::mutate(round_result, region = region_name, round = round_name)
        })
    })

    final_rows <- dplyr::bind_rows(
        dplyr::mutate(simulation_results$final_four$semifinals[[1]], region = "National", round = "Final Four"),
        dplyr::mutate(simulation_results$final_four$semifinals[[2]], region = "National", round = "Final Four"),
        dplyr::mutate(simulation_results$final_four$championship, region = "National", round = "Championship")
    )

    dplyr::bind_rows(region_rows, final_rows)
}

#' Compute the implied log probability of a flattened bracket
#'
#' @param flattened_matchups A flattened matchup table with `win_prob_A`.
#'
#' @return A one-row tibble with bracket-level log-probability summaries.
#' @keywords internal
summarize_bracket_probability <- function(flattened_matchups) {
    chosen_prob <- ifelse(
        flattened_matchups$winner == flattened_matchups$teamA,
        flattened_matchups$win_prob_A,
        1 - flattened_matchups$win_prob_A
    )
    chosen_prob <- pmin(pmax(chosen_prob, 1e-6), 1 - 1e-6)

    tibble::tibble(
        bracket_log_prob = sum(log(chosen_prob), na.rm = TRUE),
        mean_game_prob = mean(chosen_prob, na.rm = TRUE)
    )
}

#' Classify the confidence tier for a matchup
#'
#' @param favorite_prob Posterior win probability for the favored side.
#' @param ci_lower Lower credible bound for the favored side.
#' @param ci_upper Upper credible bound for the favored side.
#'
#' @return A character scalar describing the confidence tier.
#' @keywords internal
classify_confidence_tier <- function(favorite_prob, ci_lower, ci_upper) {
    interval_width <- safe_numeric(ci_upper) - safe_numeric(ci_lower)

    if (interval_width > 0.35) {
        return("Volatile")
    }
    if (safe_numeric(favorite_prob) >= 0.8 && safe_numeric(ci_lower) >= 0.6) {
        return("Lock")
    }
    if (safe_numeric(favorite_prob) >= 0.65 && interval_width <= 0.3) {
        return("Lean")
    }

    "Toss-up"
}

#' Build a short decision rationale for a matchup
#'
#' @param confidence_tier Confidence tier returned by
#'   [classify_confidence_tier()].
#' @param round_weight Standard scoring weight for the round.
#' @param favorite_prob Posterior win probability for the favored side.
#' @param underdog_prob Posterior win probability for the underdog.
#' @param interval_width Width of the favored-side credible interval.
#'
#' @return A short sentence suitable for dashboards and decision sheets.
#' @keywords internal
build_decision_rationale <- function(confidence_tier, round_weight, favorite_prob, underdog_prob, interval_width) {
    if (identical(confidence_tier, "Lock")) {
        return("Take the favorite. The posterior edge is strong and stable.")
    }
    if (safe_numeric(round_weight) >= 8 && safe_numeric(underdog_prob) >= 0.35) {
        return("Late-round leverage spot. The underdog path is still live.")
    }
    if (identical(confidence_tier, "Volatile")) {
        return("Wide posterior interval. This matchup is unstable enough to swing a bracket.")
    }
    if (safe_numeric(favorite_prob) < 0.6) {
        return("Near coin flip. Either side is defensible in pool play.")
    }
    if (safe_numeric(interval_width) > 0.25) {
        return("The favorite has the edge, but uncertainty is still meaningful.")
    }

    "Lean favorite. The safer side is clear, but it is not a lock."
}

#' Add decision-oriented metadata to matchup predictions
#'
#' @param matchups A flattened matchup table.
#' @param round_weights Optional named round-weight vector.
#'
#' @return The matchup table with favorite, uncertainty, and leverage columns.
#' @export
augment_matchup_decisions <- function(matchups, round_weights = default_round_weights()) {
    if (nrow(matchups) == 0) {
        return(tibble::tibble())
    }

    favorite_prob <- pmax(matchups$win_prob_A, 1 - matchups$win_prob_A)
    underdog_prob <- 1 - favorite_prob
    favorite_ci_lower <- ifelse(matchups$win_prob_A >= 0.5, matchups$ci_lower, 1 - matchups$ci_upper)
    favorite_ci_upper <- ifelse(matchups$win_prob_A >= 0.5, matchups$ci_upper, 1 - matchups$ci_lower)
    interval_width <- pmax(0, favorite_ci_upper - favorite_ci_lower)
    confidence_tier <- vapply(
        seq_len(nrow(matchups)),
        function(index) {
            classify_confidence_tier(
                favorite_prob = favorite_prob[[index]],
                ci_lower = favorite_ci_lower[[index]],
                ci_upper = favorite_ci_upper[[index]]
            )
        },
        character(1)
    )

    augmented <- matchups %>%
        dplyr::mutate(
            slot_key = sprintf("%s|%s|%s", region, round, matchup_number),
            round = factor(round, levels = round_levels()),
            round_weight = unname(round_weights[as.character(round)]),
            round_weight = dplyr::coalesce(round_weight, 0),
            posterior_favorite = ifelse(win_prob_A >= 0.5, teamA, teamB),
            favorite_seed = ifelse(win_prob_A >= 0.5, teamA_seed, teamB_seed),
            underdog = ifelse(win_prob_A >= 0.5, teamB, teamA),
            underdog_seed = ifelse(win_prob_A >= 0.5, teamB_seed, teamA_seed),
            upset = winner == underdog,
            win_prob_favorite = favorite_prob,
            win_prob_underdog = underdog_prob,
            favorite_ci_lower = favorite_ci_lower,
            favorite_ci_upper = favorite_ci_upper,
            interval_width = interval_width,
            posterior_edge = win_prob_favorite - 0.5,
            confidence_tier = confidence_tier,
            decision_score = round_weight * (win_prob_underdog + interval_width),
            upset_leverage = round_weight * win_prob_underdog * (1 + interval_width)
        ) %>%
        dplyr::mutate(
            inspection_level = dplyr::case_when(
                confidence_tier == "Toss-up" ~ "primary",
                confidence_tier == "Volatile" ~ "secondary",
                TRUE ~ "none"
            ),
            inspection_flag = inspection_level != "none",
            rationale_short = purrr::pmap_chr(
                list(confidence_tier, round_weight, win_prob_favorite, win_prob_underdog, interval_width),
                build_decision_rationale
            )
        )

    ranking <- augmented %>%
        dplyr::arrange(dplyr::desc(decision_score), dplyr::desc(interval_width), round, region, matchup_number) %>%
        dplyr::transmute(slot_key, decision_rank = dplyr::row_number())

    augmented %>%
        dplyr::left_join(ranking, by = "slot_key") %>%
        dplyr::mutate(
            region = factor(region, levels = bracket_region_levels()),
            round = factor(round, levels = round_levels())
        ) %>%
        dplyr::arrange(region, round, matchup_number)
}

#' Build a stable key for a full bracket path
#'
#' @param flattened_matchups A flattened matchup table.
#'
#' @return A character scalar uniquely identifying the bracket winners by game.
#' @keywords internal
build_bracket_key <- function(flattened_matchups) {
    flattened_matchups %>%
        dplyr::arrange(factor(round, levels = round_levels()), region, matchup_number) %>%
        dplyr::transmute(key = sprintf("%s|%s|%s|%s", round, region, matchup_number, winner)) %>%
        dplyr::pull(key) %>%
        paste(collapse = " || ")
}

#' Compare two candidate brackets slot by slot
#'
#' @param base_matchups The baseline candidate matchup table.
#' @param alt_matchups The alternate candidate matchup table.
#'
#' @return A joined comparison table keyed by bracket slot.
#' @keywords internal
compare_candidate_matchups <- function(base_matchups, alt_matchups) {
    base_prepped <- if ("slot_key" %in% names(base_matchups)) base_matchups else augment_matchup_decisions(base_matchups)
    alt_prepped <- if ("slot_key" %in% names(alt_matchups)) alt_matchups else augment_matchup_decisions(alt_matchups)

    base_prepped %>%
        dplyr::transmute(
            slot_key,
            region,
            round,
            matchup_number,
            candidate_1_matchup = sprintf("%s vs %s", teamA, teamB),
            candidate_1_pick = winner,
            candidate_1_upset = upset,
            confidence_tier,
            upset_leverage,
            decision_score
        ) %>%
        dplyr::left_join(
            alt_prepped %>%
                dplyr::transmute(
                    slot_key,
                    candidate_2_matchup = sprintf("%s vs %s", teamA, teamB),
                    candidate_2_pick = winner,
                    candidate_2_upset = upset
                ),
            by = "slot_key"
        ) %>%
        dplyr::mutate(
            candidate_2_matchup = dplyr::coalesce(candidate_2_matchup, candidate_1_matchup),
            candidate_2_pick = dplyr::coalesce(candidate_2_pick, candidate_1_pick),
            candidate_2_upset = dplyr::coalesce(candidate_2_upset, candidate_1_upset),
            candidate_diff_flag = candidate_1_pick != candidate_2_pick |
                candidate_1_matchup != candidate_2_matchup
        )
}

#' Build a short rationale for a candidate flip
#'
#' @param comparison_row A one-row comparison tibble from
#'   [compare_candidate_matchups()].
#'
#' @return A short sentence explaining why the alternate pick is plausible.
#' @keywords internal
build_flip_rationale <- function(comparison_row) {
    if (!isTRUE(comparison_row$candidate_diff_flag[[1]])) {
        return("Matches the primary bracket.")
    }

    if (isTRUE(comparison_row$candidate_2_upset[[1]]) && comparison_row$confidence_tier[[1]] %in% c("Toss-up", "Volatile")) {
        return("Live underdog pivot in a volatile matchup.")
    }
    if (comparison_row$round[[1]] %in% c("Sweet 16", "Elite 8", "Final Four", "Championship")) {
        return("High-leverage late-round pivot.")
    }
    if (comparison_row$confidence_tier[[1]] == "Toss-up") {
        return("Near coin flip, so the alternate bracket takes the other side.")
    }

    "Controlled alternate path with a plausible downstream payoff."
}

#' Build a canonical candidate-usage label for dashboard summaries
#'
#' @param candidate_1_pick Candidate 1's selected team.
#' @param candidate_2_pick Candidate 2's selected team.
#' @param candidate_1_upset Whether Candidate 1 is taking the underdog.
#' @param candidate_2_upset Whether Candidate 2 is taking the underdog.
#'
#' @return A single-line usage label for dashboard cards and evidence chips.
#' @keywords internal
build_candidate_usage_label <- function(candidate_1_pick, candidate_2_pick, candidate_1_upset = FALSE, candidate_2_upset = FALSE) {
    # Keep candidate-usage labels compact while surfacing upset selections.
    format_pick <- function(prefix, pick, upset_flag) {
        pick_text <- NA_character_
        if (length(pick) > 0) {
            pick_value <- pick[[1]]
            if (!is.null(pick_value) && !(length(pick_value) == 1L && is.na(pick_value))) {
                pick_text <- trimws(as.character(pick_value))
            }
        }

        if (is.na(pick_text) || !nzchar(pick_text)) {
            return(sprintf("%s: n/a", prefix))
        }

        usage_label <- if (isTRUE(upset_flag)) "Underdog" else "Favorite"
        sprintf("%s: %s (%s)", prefix, pick_text, usage_label)
    }

    paste(
        format_pick("C1", candidate_1_pick, candidate_1_upset),
        format_pick("C2", candidate_2_pick, candidate_2_upset),
        sep = "; "
    )
}

#' Build the bracket dashboard context used by the main HTML page
#'
#' @param current_teams A current-year team feature table.
#' @param decision_sheet The canonical decision sheet.
#' @param candidates A list of bracket candidate objects.
#' @param total_points_predictions Optional list returned by
#'   [predict_candidate_total_points()].
#' @param play_in_resolution Optional play-in summary table.
#'
#' @return A named list of dashboard-ready context tables.
#' @keywords internal
build_bracket_dashboard_context <- function(current_teams = NULL, decision_sheet = tibble::tibble(), candidates = list(), total_points_predictions = NULL, play_in_resolution = NULL, dashboard_build_metadata = NULL) {
    decision_sheet <- decision_sheet %||% tibble::tibble()
    candidates <- candidates %||% list()

    round_fill_levels <- round_levels()
    region_fill_levels <- bracket_region_levels()
    first_four_actionable <- TRUE
    if (!is.null(play_in_resolution) &&
        nrow(play_in_resolution) > 0 &&
        "has_unresolved_slots" %in% names(play_in_resolution) &&
        !is.na(play_in_resolution$has_unresolved_slots[[1]]) &&
        !isTRUE(play_in_resolution$has_unresolved_slots[[1]])) {
        first_four_actionable <- FALSE
    }

    team_lookup <- tibble::tibble()
    if (!is.null(current_teams) && nrow(current_teams) > 0) {
        team_lookup <- current_teams %>%
            dplyr::mutate(
                team_key = normalize_team_key(Team)
            ) %>%
            dplyr::distinct(team_key, .keep_all = TRUE)

        if (!"Barthag" %in% names(team_lookup) && "barthag_logit" %in% names(team_lookup)) {
            team_lookup$Barthag <- stats::plogis(safe_numeric(team_lookup$barthag_logit, default = NA_real_))
        }
    }

    team_context_cols <- c(
        "Team",
        "Seed",
        "Region",
        "Conf",
        "Barthag",
        "barthag_logit",
        pre_tournament_feature_columns()
    )
    team_context_cols <- intersect(team_context_cols, names(team_lookup))

    matchup_context_rows <- decision_sheet %>%
        dplyr::mutate(
            slot_key = dplyr::coalesce(as.character(slot_key), sprintf("%s|%s|%s", region, round, matchup_number)),
            is_first_four_row = as.character(round) == "First Four",
            teamA_key = normalize_team_key(teamA),
            teamB_key = normalize_team_key(teamB)
        )

    if (nrow(team_lookup) > 0) {
        team_a_lookup <- team_lookup %>%
            dplyr::select(team_key, dplyr::all_of(team_context_cols)) %>%
            dplyr::rename_with(~ paste0("teamA_", .x), -team_key)
        team_b_lookup <- team_lookup %>%
            dplyr::select(team_key, dplyr::all_of(team_context_cols)) %>%
            dplyr::rename_with(~ paste0("teamB_", .x), -team_key)

        matchup_context_rows <- matchup_context_rows %>%
            dplyr::left_join(team_a_lookup, by = c("teamA_key" = "team_key")) %>%
            dplyr::left_join(team_b_lookup, by = c("teamB_key" = "team_key"))
    }

    if (nrow(matchup_context_rows) > 0) {
        if ("teamA_Barthag" %in% names(matchup_context_rows) || "teamA_barthag_logit" %in% names(matchup_context_rows)) {
            matchup_context_rows <- matchup_context_rows %>%
                dplyr::mutate(
                    teamA_Barthag = dplyr::coalesce(
                        if ("teamA_Barthag" %in% names(matchup_context_rows)) teamA_Barthag else NA_real_,
                        if ("teamA_barthag_logit" %in% names(matchup_context_rows)) stats::plogis(safe_numeric(teamA_barthag_logit, default = NA_real_)) else NA_real_
                    ),
                    teamB_Barthag = dplyr::coalesce(
                        if ("teamB_Barthag" %in% names(matchup_context_rows)) teamB_Barthag else NA_real_,
                        if ("teamB_barthag_logit" %in% names(matchup_context_rows)) stats::plogis(safe_numeric(teamB_barthag_logit, default = NA_real_)) else NA_real_
                    )
                )
        }

        diff_spec <- c(
            Seed = "seed_diff",
            barthag_logit = "barthag_logit_diff",
            AdjOE = "AdjOE_diff",
            AdjDE = "AdjDE_diff",
            WAB = "WAB_diff",
            TOR = "TOR_diff",
            TORD = "TORD_diff",
            ORB = "ORB_diff",
            DRB = "DRB_diff",
            `3P%` = "3P%_diff",
            `3P%D` = "3P%D_diff",
            `Adj T.` = "Adj T._diff"
        )

        for (source_name in names(diff_spec)) {
            lhs <- paste0("teamA_", source_name)
            rhs <- paste0("teamB_", source_name)
            target <- diff_spec[[source_name]]
            if (lhs %in% names(matchup_context_rows) && rhs %in% names(matchup_context_rows)) {
                matchup_context_rows[[target]] <- safe_numeric(matchup_context_rows[[lhs]], default = NA_real_) - safe_numeric(matchup_context_rows[[rhs]], default = NA_real_)
            } else {
                matchup_context_rows[[target]] <- NA_real_
            }
        }

        if ("teamA_Conf" %in% names(matchup_context_rows) && "teamB_Conf" %in% names(matchup_context_rows)) {
            matchup_context_rows <- matchup_context_rows %>%
                dplyr::mutate(
                    same_conf = dplyr::case_when(
                        !is.na(teamA_Conf) & !is.na(teamB_Conf) & teamA_Conf == teamB_Conf ~ 1L,
                        TRUE ~ 0L
                    )
                )
        } else {
            matchup_context_rows$same_conf <- NA_integer_
        }
    }

    if (nrow(matchup_context_rows) == 0) {
        candidate_delta_rows <- tibble::tibble()
    } else {
        candidate_delta_rows <- matchup_context_rows %>%
            dplyr::filter(candidate_diff_flag) %>%
            dplyr::mutate(
                round = factor(as.character(round), levels = round_fill_levels),
                region = factor(as.character(region), levels = region_fill_levels),
                fill_round = round,
                fill_region = region,
                matchup_slot = matchup_number,
                difference_mode = dplyr::case_when(
                    candidate_1_pick != candidate_2_pick & matchup_label != candidate_2_matchup ~ "Winner and path",
                    candidate_1_pick != candidate_2_pick ~ "Winner",
                    matchup_label != candidate_2_matchup ~ "Path",
                    TRUE ~ "Same"
                ),
                why_swap_exists = alternate_rationale %||% "Matches the primary bracket.",
                candidate_1_usage = dplyr::if_else(candidate_1_upset %||% FALSE, underdog, posterior_favorite),
                candidate_2_usage = dplyr::if_else(candidate_2_upset %||% FALSE, underdog, posterior_favorite),
                candidate_1_usage_label = dplyr::if_else(candidate_1_upset %||% FALSE, "Underdog", "Favorite"),
                candidate_2_usage_label = dplyr::if_else(candidate_2_upset %||% FALSE, "Underdog", "Favorite"),
                downstream_implication_text = dplyr::if_else(
                    candidate_diff_flag,
                    vapply(
                        seq_len(n()),
                        function(index) build_divergence_change_text(
                            candidate_one_pick = candidate_1_pick[[index]],
                            candidate_two_pick = candidate_2_pick[[index]],
                            round_name = as.character(round[[index]]),
                            confidence_tier = confidence_tier[[index]],
                            candidate_one_matchup = matchup_label[[index]],
                            candidate_two_matchup = candidate_2_matchup[[index]]
                        ),
                        character(1)
                    ),
                    NA_character_
                ),
                evidence_id = paste0("evidence-", slot_key)
            ) %>%
            dplyr::arrange(fill_round, fill_region, matchup_number) %>%
            dplyr::transmute(
                slot_key,
                is_first_four_row,
                candidate_diff_flag,
                round = as.character(round),
                region = as.character(region),
                matchup_slot,
                candidate_1_pick,
                candidate_2_pick,
                posterior_favorite,
                win_prob_favorite,
                confidence_tier,
                why_swap_exists,
                difference_mode,
                candidate_1_matchup = matchup_label,
                candidate_2_matchup,
                candidate_1_usage,
                candidate_2_usage,
                candidate_1_usage_label,
                candidate_2_usage_label,
                downstream_implication_text,
                evidence_id
            )
    }

    actionable_matchup_context_rows <- matchup_context_rows %>%
        dplyr::filter(!is_first_four_row | first_four_actionable)

    actionable_candidate_delta_rows <- if ("is_first_four_row" %in% names(candidate_delta_rows)) {
        candidate_delta_rows %>%
            dplyr::filter(!is_first_four_row | first_four_actionable)
    } else {
        candidate_delta_rows
    }

    watchlist_seed <- actionable_matchup_context_rows %>%
        dplyr::mutate(
            fill_round = factor(as.character(round), levels = round_fill_levels),
            fill_region = factor(as.character(region), levels = region_fill_levels),
            late_round_only = as.character(round) %in% c("Sweet 16", "Elite 8", "Final Four", "Championship"),
            candidate_1_usage = dplyr::if_else(candidate_1_upset %||% FALSE, underdog, posterior_favorite),
            candidate_2_usage = dplyr::if_else(candidate_2_upset %||% FALSE, underdog, posterior_favorite),
            candidate_1_usage_label = dplyr::if_else(candidate_1_upset %||% FALSE, "Underdog", "Favorite"),
            candidate_2_usage_label = dplyr::if_else(candidate_2_upset %||% FALSE, "Underdog", "Favorite"),
            evidence_id = paste0("evidence-", slot_key)
        )

    assigned_slots <- character()

    bracket_rows <- watchlist_seed %>%
        dplyr::filter(candidate_diff_flag | inspection_level == "primary") %>%
        dplyr::arrange(fill_round, fill_region, matchup_number) %>%
        dplyr::mutate(
            reason_surface = "Bracket-changing toss-ups",
            reason_surface_rank = 1L,
            why_this_matters = vapply(
                seq_len(n()),
                function(index) {
                    if (isTRUE(candidate_diff_flag[[index]])) {
                        if (as.character(round[[index]]) %in% c("Sweet 16", "Elite 8", "Final Four", "Championship")) {
                            return(build_divergence_note(as.character(round[[index]]), confidence_tier[[index]]))
                        }
                        return(alternate_rationale[[index]] %||% build_divergence_note(as.character(round[[index]]), confidence_tier[[index]]))
                    }
                    build_ranked_decision_note(
                        candidate_diff_flag = candidate_diff_flag[[index]],
                        confidence_tier = confidence_tier[[index]],
                        round_name = as.character(round[[index]])
                    )
                },
                character(1)
            ),
            surface_filter = "Bracket-changing"
        )
    assigned_slots <- bracket_rows$slot_key

    upset_rows <- watchlist_seed %>%
        dplyr::filter(!(slot_key %in% assigned_slots), candidate_1_upset | candidate_2_upset) %>%
        dplyr::arrange(dplyr::desc(upset_leverage), fill_round, fill_region, matchup_number) %>%
        dplyr::slice_head(n = 6L) %>%
        dplyr::mutate(
            reason_surface = "Upset pivots",
            reason_surface_rank = 2L,
            why_this_matters = purrr::pmap_chr(
                list(candidate_1_pick, candidate_2_pick, underdog, as.character(round)),
                build_upset_pivot_note
            ),
            surface_filter = "Upset pivots"
        )
    assigned_slots <- c(assigned_slots, upset_rows$slot_key)

    fragile_rows <- watchlist_seed %>%
        dplyr::filter(!(slot_key %in% assigned_slots), !candidate_diff_flag) %>%
        dplyr::arrange(dplyr::desc(decision_score), dplyr::desc(interval_width), fill_round, fill_region, matchup_number) %>%
        dplyr::slice_head(n = 6L) %>%
        dplyr::mutate(
            reason_surface = "Fragile favorites",
            reason_surface_rank = 3L,
            why_this_matters = sprintf(
                "Both candidates agree here, but the decision score is still %.2f, so the favorite is fragile enough to re-check.",
                safe_numeric(decision_score, default = NA_real_)
            ),
            surface_filter = "Fragile favorites"
        )

    watchlist_rows <- dplyr::bind_rows(bracket_rows, upset_rows, fragile_rows) %>%
        dplyr::mutate(
            late_round_only = as.character(round) %in% c("Sweet 16", "Elite 8", "Final Four", "Championship"),
            candidate_usage = vapply(
                seq_len(n()),
                function(index) build_candidate_usage_label(
                    candidate_1_pick = candidate_1_pick[[index]],
                    candidate_2_pick = candidate_2_pick[[index]],
                    candidate_1_upset = candidate_1_upset[[index]],
                    candidate_2_upset = candidate_2_upset[[index]]
                ),
                character(1)
            ),
            why_this_matters = dplyr::coalesce(why_this_matters, alternate_rationale, rationale_short),
            downstream_implication_text = dplyr::if_else(
                candidate_diff_flag,
                vapply(
                    seq_len(n()),
                    function(index) build_divergence_change_text(
                        candidate_one_pick = candidate_1_pick[[index]],
                        candidate_two_pick = candidate_2_pick[[index]],
                        round_name = as.character(round[[index]]),
                        confidence_tier = confidence_tier[[index]],
                        candidate_one_matchup = matchup_label[[index]],
                        candidate_two_matchup = candidate_2_matchup[[index]]
                    ),
                    character(1)
                ),
                NA_character_
            ),
            evidence_id = paste0("evidence-", slot_key)
        ) %>%
        dplyr::arrange(reason_surface_rank, fill_round, fill_region, matchup_number)

    divergence_map_rows <- build_divergence_map_rows(
        matchup_context_rows = actionable_matchup_context_rows,
        candidate_delta_rows = actionable_candidate_delta_rows,
        watchlist_rows = watchlist_rows
    )

    late_round_diff_count <- if (nrow(candidate_delta_rows) > 0) {
        sum(as.character(candidate_delta_rows$round) %in% c("Sweet 16", "Elite 8", "Final Four", "Championship"), na.rm = TRUE)
    } else {
        0L
    }
    diff_count <- nrow(candidate_delta_rows)

    total_points_summary <- total_points_predictions$candidate_summaries %||% tibble::tibble()
    if (!"candidate_id" %in% names(total_points_summary)) {
        total_points_summary <- tibble::tibble()
    }

    # Pull scalar values from optional summaries without repeated index checks.
    first_or_default <- function(x, default = NA) {
        if (length(x) == 0) {
            return(default)
        }
        value <- x[[1]]
        if (is.null(value) || (length(value) == 1 && is.na(value))) default else value
    }

    # Read a column from a one-row tibble using the same fallback semantics.
    first_or_default_from_df <- function(data, name, default = NA) {
        if (nrow(data) == 0 || !(name %in% names(data))) {
            return(default)
        }
        first_or_default(data[[name]], default)
    }

    # Explain each candidate card relative to the baseline bracket.
    build_identity_text <- function(candidate, diff_count, late_round_diff_count) {
        candidate_type <- candidate$type %||% ""
        if (identical(candidate_type, "safe")) {
            return("Baseline bracket that follows the model's favored side in each slot.")
        }
        if (diff_count == 0) {
            return("Alternate bracket that mirrors Candidate 1.")
        }
        if (late_round_diff_count > 0) {
            return(sprintf(
                "Alternate bracket that keeps most early picks aligned but changes %s late-round slot%s on the title route.",
                late_round_diff_count,
                ifelse(late_round_diff_count == 1L, "", "s")
            ))
        }
        sprintf(
            "Alternate bracket that stays on the same late-round route and changes %s earlier slot%s.",
            diff_count,
            ifelse(diff_count == 1L, "", "s")
        )
    }

    # Surface the card's comparison metric in a fixed label/value shape.
    build_candidate_comparison_summary <- function(candidate_id, diff_count, late_round_diff_count) {
        if (identical(as.integer(candidate_id), 1L)) {
            return(list(
                label = "Card role",
                value = "Baseline reference"
            ))
        }

        list(
            label = "Changed slots from baseline",
            value = sprintf(
                "%s total | %s late-round",
                safe_numeric(diff_count, default = 0L),
                safe_numeric(late_round_diff_count, default = 0L)
            )
        )
    }

    candidate_summary_rows <- purrr::map_dfr(candidates, function(candidate) {
        if (nrow(total_points_summary) > 0 && "candidate_id" %in% names(total_points_summary)) {
            tiebreaker_row <- total_points_summary %>%
                dplyr::filter(candidate_id == candidate$candidate_id)
        } else {
            tiebreaker_row <- tibble::tibble()
        }
        path_summary <- summarize_candidate_path(candidate$matchups)
        candidate_diff_count <- diff_count
        comparison_summary <- build_candidate_comparison_summary(
            candidate_id = candidate$candidate_id,
            diff_count = candidate_diff_count,
            late_round_diff_count = late_round_diff_count
        )
        tibble::tibble(
            candidate_id = candidate$candidate_id,
            candidate_type = candidate$type %||% "unknown",
            champion = first_or_default(candidate$champion, NA_character_),
            final_four = first_or_default(candidate$final_four, NA_character_),
            bracket_log_probability = first_or_default(candidate$bracket_log_prob, NA_real_),
            mean_picked_game_probability = first_or_default(candidate$mean_game_prob, NA_real_),
            title_path_mean_prob = first_or_default(candidate$title_path_mean_prob, first_or_default(path_summary$title_path_mean_prob, NA_real_)),
            title_path_min_prob = first_or_default(candidate$title_path_min_prob, first_or_default(path_summary$title_path_min_prob, NA_real_)),
            championship_matchup = first_or_default_from_df(tiebreaker_row, "championship_matchup", NA_character_),
            recommended_tiebreaker_points = first_or_default_from_df(tiebreaker_row, "recommended_tiebreaker_points", NA_integer_),
            predicted_total_median = first_or_default_from_df(tiebreaker_row, "predicted_total_median", NA_real_),
            predicted_total_80_lower = first_or_default_from_df(tiebreaker_row, "predicted_total_80_lower", NA_real_),
            predicted_total_80_upper = first_or_default_from_df(tiebreaker_row, "predicted_total_80_upper", NA_real_),
            diff_count = candidate_diff_count,
            late_round_diff_count = late_round_diff_count,
            identity_text = build_identity_text(candidate, diff_count = candidate_diff_count, late_round_diff_count = late_round_diff_count),
            path_support_label = candidate$path_support_label %||% NA_character_,
            comparison_summary_label = comparison_summary$label %||% NA_character_,
            comparison_summary_value = comparison_summary$value %||% NA_character_,
            path_link = sprintf("#candidate-path-%s", candidate$candidate_id),
            evidence_link = "#evidence"
        )
    })

    list(
        matchup_context_rows = matchup_context_rows,
        candidate_delta_rows = candidate_delta_rows,
        divergence_map_rows = divergence_map_rows,
        watchlist_rows = watchlist_rows,
        candidate_summary_rows = candidate_summary_rows,
        play_in_resolution = play_in_resolution %||% tibble::tibble(),
        team_lookup = team_lookup,
        bracket_tree_data = build_bracket_tree_data(candidates),
        build_metadata = dashboard_build_metadata %||% list()
    )
}

#' Build node and edge data for the interactive bracket tree visualization
#'
#' Computes SVG layout coordinates for each game's actual path within a single
#' candidate bracket. The visualization uses a stacked-region layout where each
#' of the four regions occupies one horizontal band and rounds progress
#' left-to-right.
#'
#' @param candidates A list of bracket candidate result objects. Each candidate
#'   must supply a `matchups` table representing its actual bracket path.
#' @param ff_region_pairs A list of two-element character vectors naming the
#'   regional pairs that meet in the Final Four, in matchup order.
#'
#' @return A list with one element, `trees`, containing one entry per candidate:
#'   \describe{
#'     \item{trees}{A list of candidate tree objects. Each object has
#'       `candidate_id`, `candidate_label`, `nodes`, and `edges`.}
#'   }
#' @keywords internal
build_bracket_tree_data <- function(
    candidates = list(),
    ff_region_pairs = list(c("South", "West"), c("East", "Midwest"))
) {
    if (length(candidates) == 0) {
        return(list(trees = list()))
    }

    TOP_MARGIN    <- 55L
    REGION_HEIGHT <- 240L

    round_x <- c(
        "Round of 64"  = 170L,
        "Round of 32"  = 350L,
        "Sweet 16"     = 530L,
        "Elite 8"      = 710L,
        "Final Four"   = 890L,
        "Championship" = 1070L
    )

    region_row_index <- c("East" = 0L, "South" = 1L, "Midwest" = 2L, "West" = 3L)
    round_depth_map  <- c("Round of 64" = 0L, "Round of 32" = 1L, "Sweet 16" = 2L, "Elite 8" = 3L)
    regional_rounds  <- names(round_depth_map)

    # Position each regional matchup within its region band.
    regional_game_y <- function(region_name, round_name, matchup_num) {
        row_idx   <- region_row_index[[as.character(region_name)]]
        depth     <- round_depth_map[[as.character(round_name)]]
        num_games <- 8L / (2L ^ depth)
        slot_h    <- REGION_HEIGHT / num_games
        y_offset  <- TOP_MARGIN + row_idx * REGION_HEIGHT
        y_offset + (matchup_num - 0.5) * slot_h
    }

    # Reuse the vertical center for Final Four connectors and labels.
    region_center_y <- function(region_name) {
        row_idx <- region_row_index[[as.character(region_name)]]
        TOP_MARGIN + row_idx * REGION_HEIGHT + REGION_HEIGHT / 2L
    }

    ff_y <- vapply(ff_region_pairs, function(pair) {
        (region_center_y(pair[1]) + region_center_y(pair[2])) / 2
    }, numeric(1))

    champ_y <- mean(ff_y)

    # Connect each node to its parent matchup to form the tree paths.
    build_edges <- function(nodes) {
        parent_round_map <- c(
            "Round of 64" = "Round of 32",
            "Round of 32" = "Sweet 16",
            "Sweet 16"    = "Elite 8"
        )

        child_rounds <- regional_rounds[seq_len(length(regional_rounds) - 1L)]
        child_nodes <- nodes[nodes$round %in% child_rounds, , drop = FALSE]

        regional_edges <- lapply(seq_len(nrow(child_nodes)), function(i) {
            child <- child_nodes[i, ]
            parent_round <- parent_round_map[[child$round]]
            parent_mn <- ceiling(child$matchup_number / 2L)
            parent_idx <- which(
                nodes$region == child$region &
                nodes$round == parent_round &
                nodes$matchup_number == parent_mn
            )
            if (length(parent_idx) == 0L) {
                return(NULL)
            }
            parent <- nodes[parent_idx[[1L]], ]
            tibble::tibble(
                from_slot = as.character(child$slot_key),
                to_slot = as.character(parent$slot_key),
                x1 = child$node_x,
                y1 = child$node_y,
                x2 = parent$node_x,
                y2 = parent$node_y
            )
        })

        e8_nodes <- nodes[nodes$round == "Elite 8", , drop = FALSE]
        ff_nodes <- nodes[nodes$round == "Final Four", , drop = FALSE]

        e8_ff_edges <- unlist(lapply(seq_along(ff_region_pairs), function(i) {
            pair <- ff_region_pairs[[i]]
            ff_row <- ff_nodes[ff_nodes$matchup_number == i, , drop = FALSE]
            if (nrow(ff_row) == 0L) {
                return(list())
            }
            lapply(pair, function(region_name) {
                e8_row <- e8_nodes[e8_nodes$region == region_name, , drop = FALSE]
                if (nrow(e8_row) == 0L) {
                    return(NULL)
                }
                tibble::tibble(
                    from_slot = as.character(e8_row$slot_key[[1L]]),
                    to_slot = as.character(ff_row$slot_key[[1L]]),
                    x1 = e8_row$node_x[[1L]],
                    y1 = e8_row$node_y[[1L]],
                    x2 = ff_row$node_x[[1L]],
                    y2 = ff_row$node_y[[1L]]
                )
            })
        }), recursive = FALSE)

        champ_nodes <- nodes[nodes$round == "Championship", , drop = FALSE]
        ff_champ_edges <- if (nrow(champ_nodes) > 0L && nrow(ff_nodes) > 0L) {
            lapply(seq_len(nrow(ff_nodes)), function(i) {
                ff_row <- ff_nodes[i, ]
                tibble::tibble(
                    from_slot = as.character(ff_row$slot_key),
                    to_slot = as.character(champ_nodes$slot_key[[1L]]),
                    x1 = ff_row$node_x,
                    y1 = ff_row$node_y,
                    x2 = champ_nodes$node_x[[1L]],
                    y2 = champ_nodes$node_y[[1L]]
                )
            })
        } else {
            list()
        }

        edge_list <- Filter(Negate(is.null), c(regional_edges, e8_ff_edges, ff_champ_edges))
        if (length(edge_list) == 0L) {
            return(tibble::tibble())
        }
        dplyr::bind_rows(edge_list)
    }

    baseline_nodes <- NULL

    trees <- Filter(Negate(is.null), lapply(seq_along(candidates), function(index) {
        candidate <- candidates[[index]]
        matchups <- candidate$matchups %||% tibble::tibble()
        if (nrow(matchups) == 0L) {
            return(NULL)
        }

        candidate_id <- suppressWarnings(as.integer(candidate$candidate_id %||% index))
        if (!is.finite(candidate_id)) {
            candidate_id <- index
        }
        candidate_label <- sprintf("Candidate %d", candidate_id)

        nodes <- if ("slot_key" %in% names(matchups)) {
            matchups
        } else {
            augment_matchup_decisions(matchups)
        }
        nodes <- nodes[!(as.character(nodes$round) %in% "First Four"), , drop = FALSE]
        if (nrow(nodes) == 0L) {
            return(NULL)
        }

        nodes$round <- as.character(nodes$round)
        nodes$region <- as.character(nodes$region)
        nodes$node_x <- unname(round_x[nodes$round])
        nodes$node_y <- vapply(seq_len(nrow(nodes)), function(i) {
            round_name <- nodes$round[[i]]
            if (round_name %in% regional_rounds) {
                regional_game_y(nodes$region[[i]], round_name, nodes$matchup_number[[i]])
            } else if (round_name == "Final Four") {
                ff_y[[as.integer(nodes$matchup_number[[i]])]]
            } else if (round_name == "Championship") {
                champ_y
            } else {
                NA_real_
            }
        }, numeric(1))
        nodes$evidence_id <- paste0("evidence-", as.character(nodes$slot_key))
        nodes$candidate_id <- candidate_id
        nodes$candidate_label <- candidate_label
        nodes$candidate_pick <- nodes$winner
        nodes$route_diff <- FALSE

        if (index == 1L) {
            baseline_nodes <<- nodes %>%
                dplyr::transmute(
                    slot_key = as.character(slot_key),
                    baseline_matchup = paste(as.character(teamA), as.character(teamB), sep = " vs "),
                    baseline_winner = as.character(winner)
                )
        } else if (!is.null(baseline_nodes) && nrow(baseline_nodes) > 0) {
            nodes <- nodes %>%
                dplyr::left_join(baseline_nodes, by = "slot_key") %>%
                dplyr::mutate(
                    current_matchup = paste(as.character(teamA), as.character(teamB), sep = " vs "),
                    route_diff = is.na(baseline_matchup) |
                        current_matchup != baseline_matchup |
                        as.character(winner) != baseline_winner
                ) %>%
                dplyr::select(-baseline_matchup, -baseline_winner, -current_matchup)
        }

        edges <- build_edges(nodes)
        if (nrow(edges) > 0 && "route_diff" %in% names(nodes)) {
            route_diff_slots <- as.character(nodes$slot_key[isTRUE(nodes$candidate_id[[1]] != 1L) & nodes$route_diff])
            edges$route_diff <- as.character(edges$from_slot) %in% route_diff_slots |
                as.character(edges$to_slot) %in% route_diff_slots
        }

        list(
            candidate_id = candidate_id,
            candidate_label = candidate_label,
            nodes = nodes,
            edges = edges
        )
    }))

    list(trees = trees)
}

#' Summarize path-level details for a bracket candidate
#'
#' @param matchups A candidate matchup table.
#'
#' @return A one-row tibble describing the candidate's title path.
#' @keywords internal
summarize_candidate_path <- function(matchups) {
    title_path <- matchups %>%
        dplyr::filter(round %in% c("Final Four", "Championship")) %>%
        dplyr::transmute(
            round = as.character(round),
            chosen_prob = ifelse(winner == teamA, win_prob_A, 1 - win_prob_A)
        )

    tibble::tibble(
        title_path_mean_prob = mean(title_path$chosen_prob, na.rm = TRUE),
        title_path_min_prob = min(title_path$chosen_prob, na.rm = TRUE)
    )
}

#' Build the bracket decision sheet used by the dashboard and CSV export
#'
#' @param candidates A list of bracket candidate result objects.
#' @param round_weights Optional named round-weight vector.
#'
#' @return A sorted decision-sheet tibble.
#' @export
build_decision_sheet <- function(candidates, round_weights = default_round_weights()) {
    if (length(candidates) == 0) {
        return(tibble::tibble())
    }

    primary <- if ("slot_key" %in% names(candidates[[1]]$matchups)) {
        candidates[[1]]$matchups
    } else {
        augment_matchup_decisions(candidates[[1]]$matchups, round_weights = round_weights)
    }
    alternate <- if (length(candidates) >= 2) {
        if ("slot_key" %in% names(candidates[[2]]$matchups)) {
            candidates[[2]]$matchups
        } else {
            augment_matchup_decisions(candidates[[2]]$matchups, round_weights = round_weights)
        }
    } else {
        primary
    }

    comparison <- compare_candidate_matchups(primary, alternate)
    comparison$alternate_rationale <- vapply(
        seq_len(nrow(comparison)),
        function(index) build_flip_rationale(comparison[index, , drop = FALSE]),
        character(1)
    )

    primary %>%
        dplyr::transmute(
            slot_key,
            region,
            round = factor(round, levels = round_levels()),
            matchup_number,
            matchup_label = sprintf("%s vs %s", teamA, teamB),
            teamA,
            teamB,
            teamA_seed,
            teamB_seed,
            posterior_favorite,
            favorite_seed,
            underdog,
            underdog_seed,
            win_prob_A,
            win_prob_favorite,
            win_prob_underdog,
            ci_lower = favorite_ci_lower,
            ci_upper = favorite_ci_upper,
            interval_width,
            prediction_sd,
            confidence_tier,
            inspection_flag,
            inspection_level,
            round_weight = unname(round_weights[as.character(round)]),
            decision_score,
            upset_leverage,
            decision_rank,
            rationale_short,
            candidate_1_pick = winner,
            candidate_1_upset = upset
        ) %>%
        dplyr::left_join(
            comparison %>%
                dplyr::select(
                    slot_key,
                    candidate_2_matchup,
                    candidate_2_pick,
                    candidate_2_upset,
                    candidate_diff_flag,
                    alternate_rationale
                ),
            by = "slot_key"
        ) %>%
        dplyr::mutate(
            candidate_2_matchup = dplyr::coalesce(candidate_2_matchup, matchup_label),
            candidate_2_pick = dplyr::coalesce(candidate_2_pick, candidate_1_pick),
            candidate_2_upset = dplyr::coalesce(candidate_2_upset, candidate_1_upset),
            candidate_diff_flag = dplyr::coalesce(candidate_diff_flag, FALSE),
            upset_flag_if_picked = candidate_1_upset
        ) %>%
        dplyr::mutate(
            region_order = factor(region, levels = bracket_region_levels()),
            round_order = factor(round, levels = round_levels())
        ) %>%
        dplyr::arrange(region_order, round_order, matchup_number) %>%
        dplyr::select(-region_order, -round_order)
}

#' Summarize posterior total-points draws
#'
#' @param draws A numeric vector of posterior predictive total-points draws.
#'
#' @return A one-row tibble of mean, median, spread, and interval summaries.
#' @keywords internal
summarize_total_points_draws <- function(draws) {
    draws <- suppressWarnings(as.numeric(draws))
    draws <- draws[is.finite(draws)]

    if (length(draws) == 0) {
        return(tibble::tibble(
            predicted_total_mean = NA_real_,
            predicted_total_median = NA_real_,
            predicted_total_sd = NA_real_,
            predicted_total_50_lower = NA_real_,
            predicted_total_50_upper = NA_real_,
            predicted_total_80_lower = NA_real_,
            predicted_total_80_upper = NA_real_,
            predicted_total_95_lower = NA_real_,
            predicted_total_95_upper = NA_real_,
            recommended_tiebreaker_points = NA_integer_
        ))
    }

    tibble::tibble(
        predicted_total_mean = mean(draws),
        predicted_total_median = stats::median(draws),
        predicted_total_sd = stats::sd(draws),
        predicted_total_50_lower = as.numeric(stats::quantile(draws, 0.25)),
        predicted_total_50_upper = as.numeric(stats::quantile(draws, 0.75)),
        predicted_total_80_lower = as.numeric(stats::quantile(draws, 0.10)),
        predicted_total_80_upper = as.numeric(stats::quantile(draws, 0.90)),
        predicted_total_95_lower = as.numeric(stats::quantile(draws, 0.025)),
        predicted_total_95_upper = as.numeric(stats::quantile(draws, 0.975)),
        recommended_tiebreaker_points = as.integer(round(stats::median(draws)))
    )
}

#' Build total-points prediction rows for a candidate bracket
#'
#' @param candidate A candidate bracket object with a `matchups` table.
#' @param team_lookup A current-year team feature lookup table keyed by team.
#'
#' @return A matchup-level tibble ready for total-points prediction.
#' @keywords internal
build_candidate_total_points_rows <- function(candidate, team_lookup) {
    if (is.null(candidate$matchups) || nrow(candidate$matchups) == 0) {
        return(tibble::tibble())
    }

    purrr::pmap_dfr(
        candidate$matchups,
        function(...) {
            row <- tibble::as_tibble(list(...))
            team_a <- team_lookup %>%
                dplyr::filter(team_key == normalize_team_key(row$teamA[[1]]))
            team_b <- team_lookup %>%
                dplyr::filter(team_key == normalize_team_key(row$teamB[[1]]))

            if (nrow(team_a) != 1 || nrow(team_b) != 1) {
                stop_with_message(
                    sprintf(
                        "Could not build total-points features for %s vs %s",
                        row$teamA[[1]],
                        row$teamB[[1]]
                    )
                )
            }

            build_total_points_feature_row(
                team_a = team_a,
                team_b = team_b,
                round_name = as.character(row$round[[1]]),
                metadata = list(
                    Year = team_a$Year[[1]],
                    region = as.character(row$region[[1]]),
                    game_index = row$matchup_number[[1]],
                    teamA = row$teamA[[1]],
                    teamB = row$teamB[[1]]
                )
            ) %>%
                dplyr::mutate(
                    candidate_id = candidate$candidate_id,
                    candidate_type = candidate$type,
                    matchup_number = row$matchup_number[[1]],
                    confidence_tier = row$confidence_tier[[1]],
                    inspection_flag = row$inspection_flag[[1]],
                    inspection_level = row$inspection_level[[1]],
                    chosen_winner = row$winner[[1]]
                )
        }
    )
}

#' Predict candidate-level championship and matchup total points
#'
#' @param candidates A list of bracket candidate objects.
#' @param current_teams A current-year team feature table.
#' @param total_points_model A fitted total-points model result bundle.
#' @param draws Number of posterior predictive draws to retain per matchup.
#'
#' @return A list containing candidate summaries, championship distributions,
#'   and full matchup-level total summaries.
#' @export
predict_candidate_total_points <- function(candidates, current_teams, total_points_model, draws = 1000) {
    if (length(candidates) == 0 || is.null(total_points_model)) {
        return(list(
            candidate_summaries = tibble::tibble(),
            championship_distribution = tibble::tibble(),
            matchup_summaries = tibble::tibble()
        ))
    }

    team_lookup <- current_teams %>%
        dplyr::mutate(team_key = normalize_team_key(Team)) %>%
        dplyr::distinct(team_key, .keep_all = TRUE)

    candidate_rows <- purrr::map(candidates, build_candidate_total_points_rows, team_lookup = team_lookup)

    matchup_summaries <- purrr::map_dfr(candidate_rows, function(candidate_rows_tbl) {
        if (nrow(candidate_rows_tbl) == 0) {
            return(tibble::tibble())
        }

        draw_matrix <- predict_total_points_rows(candidate_rows_tbl, total_points_model, draws = draws)
        draw_summaries <- purrr::map_dfr(seq_len(ncol(draw_matrix)), function(index) {
            summarize_total_points_draws(draw_matrix[, index])
        })

        dplyr::bind_cols(candidate_rows_tbl, draw_summaries) %>%
            dplyr::transmute(
                candidate_id,
                candidate_type,
                round = as.character(round),
                region = as.character(region),
                matchup_number = as.integer(matchup_number),
                teamA,
                teamB,
                chosen_winner,
                confidence_tier,
                inspection_flag,
                inspection_level,
                predicted_total_mean,
                predicted_total_median,
                predicted_total_sd,
                predicted_total_50_lower,
                predicted_total_50_upper,
                predicted_total_80_lower,
                predicted_total_80_upper,
                predicted_total_95_lower,
                predicted_total_95_upper,
                recommended_tiebreaker_points
            )
    })

    candidate_summaries <- matchup_summaries %>%
        dplyr::filter(round == "Championship") %>%
        dplyr::transmute(
            candidate_id,
            candidate_type,
            championship_matchup = sprintf("%s vs %s", teamA, teamB),
            finalist_a = teamA,
            finalist_b = teamB,
            recommended_tiebreaker_points,
            predicted_total_mean,
            predicted_total_median,
            predicted_total_sd,
            predicted_total_50_lower,
            predicted_total_50_upper,
            predicted_total_80_lower,
            predicted_total_80_upper,
            predicted_total_95_lower,
            predicted_total_95_upper
        )

    championship_distribution <- purrr::map_dfr(candidate_rows, function(candidate_rows_tbl) {
        if (nrow(candidate_rows_tbl) == 0) {
            return(tibble::tibble())
        }

        championship_index <- which(as.character(candidate_rows_tbl$round) == "Championship")
        if (length(championship_index) != 1L) {
            return(tibble::tibble())
        }

        championship_row <- candidate_rows_tbl[championship_index, , drop = FALSE]
        championship_draws <- predict_total_points_rows(championship_row, total_points_model, draws = draws)[, 1]
        championship_draws <- pmax(0, round(championship_draws))
        distribution <- as.data.frame(table(championship_draws), stringsAsFactors = FALSE)
        names(distribution) <- c("total_points", "n")

        distribution %>%
            dplyr::as_tibble() %>%
            dplyr::mutate(
                candidate_id = championship_row$candidate_id[[1]],
                candidate_type = championship_row$candidate_type[[1]],
                championship_matchup = sprintf("%s vs %s", championship_row$teamA[[1]], championship_row$teamB[[1]]),
                total_points = as.integer(total_points),
                probability = n / sum(n)
            ) %>%
            dplyr::select(candidate_id, candidate_type, championship_matchup, total_points, probability) %>%
            dplyr::arrange(candidate_id, total_points)
    })

    list(
        candidate_summaries = candidate_summaries,
        championship_distribution = championship_distribution,
        matchup_summaries = matchup_summaries
    )
}

#' Generate the top bracket candidates for the current field
#'
#' @param all_teams A current-year team feature table.
#' @param model_results A fitted matchup-model result bundle.
#' @param draws Number of posterior draws per matchup.
#' @param actual_play_in_results Optional normalized current-year First Four
#'   results used to replace simulated duplicate-seed outcomes when available.
#' @param n_candidates Number of bracket candidates to retain.
#' @param n_simulations Number of stochastic brackets to explore.
#' @param random_seed Random seed for stochastic exploration.
#' @param parallel_workers Number of worker processes used for stochastic
#'   candidate simulation. `NULL` chooses a conservative local default.
#'
#' @return A list with candidate metadata and flattened matchup tables.
#' @export
generate_bracket_candidates <- function(all_teams, model_results, draws = 1000, actual_play_in_results = NULL, n_candidates = 2L, n_simulations = 250L, random_seed = 123, simulation_method = c("coherent_draw", "posterior_mean"), parallel_workers = NULL) {
    simulation_method <- match.arg(simulation_method)
    candidate_start <- Sys.time()
    deterministic_start <- Sys.time()
    logger::log_info("Building deterministic reference bracket")
    deterministic_bracket <- simulate_full_bracket(
        all_teams = all_teams,
        model_results = model_results,
        draws = draws,
        actual_play_in_results = actual_play_in_results,
        deterministic = TRUE,
        log_matchups = FALSE,
        log_stage_progress = FALSE
    )
    deterministic_flat <- augment_matchup_decisions(flatten_matchup_results(deterministic_bracket))
    deterministic_summary <- summarize_bracket_probability(deterministic_flat)
    deterministic_path <- summarize_candidate_path(deterministic_flat)
    deterministic_final_four <- paste(vapply(deterministic_bracket$final_four$semifinalists, function(team) team$Team[[1]], character(1)), collapse = ", ")
    logger::log_info(
        "Deterministic reference bracket complete in {format_elapsed_seconds(deterministic_start)}; champion={deterministic_bracket$final_four$champion$Team[[1]]}; final_four={deterministic_final_four}; mean_game_prob={round(deterministic_summary$mean_game_prob[[1]], 3)}"
    )

    candidates <- list(
        list(
            candidate_id = 1L,
            bracket_key = build_bracket_key(deterministic_flat),
            type = "safe",
            champion = deterministic_bracket$final_four$champion$Team[[1]],
            final_four = paste(vapply(deterministic_bracket$final_four$semifinalists, function(team) team$Team[[1]], character(1)), collapse = ", "),
            frequency = NA_integer_,
            bracket_log_prob = deterministic_summary$bracket_log_prob[[1]],
            mean_game_prob = deterministic_summary$mean_game_prob[[1]],
            title_path_mean_prob = deterministic_path$title_path_mean_prob[[1]],
            title_path_min_prob = deterministic_path$title_path_min_prob[[1]],
            diff_summary = "Primary bracket built from the higher posterior-mean pick in every slot.",
            path_support_label = "Deterministic posterior-mean reference bracket.",
            simulation = deterministic_bracket,
            matchups = deterministic_flat
        )
    )

    if (n_candidates <= 1L || n_simulations <= 0L) {
        return(candidates)
    }

    workers <- resolve_candidate_simulation_workers(n_simulations, parallel_workers)
    simulation_tasks <- build_candidate_simulation_tasks(
        n_simulations = n_simulations,
        draws = draws,
        random_seed = random_seed,
        simulation_method = simulation_method
    )
    worker_source <- describe_candidate_worker_source(parallel_workers)
    engine_label <- model_results$engine %||% "stan_glm"
    logger::log_info("Exploring {n_simulations} stochastic bracket simulations with {simulation_method} path sampling on {workers} worker(s)")
    simulated_rows <- vector("list", n_simulations)
    progress_points <- sort(unique(pmax(1L, as.integer(round(seq(0.2, 1, by = 0.2) * n_simulations)))))
    task_chunks <- split(
        seq_len(n_simulations),
        ceiling(seq_len(n_simulations) / max(1L, ceiling(n_simulations / 5L)))
    )
    chunk_count <- length(task_chunks)
    chunk_target_size <- max(1L, ceiling(n_simulations / 5L))
    logger::log_info(
        "Candidate simulation settings: engine={engine_label}, draws={draws}, random_seed={random_seed}, worker_source={worker_source}, chunks={chunk_count}, chunk_target_size={chunk_target_size}"
    )
    for (chunk_index in seq_along(task_chunks)) {
        task_indices <- task_chunks[[chunk_index]]
        chunk_start <- Sys.time()
        logger::log_info(
            "Candidate simulation chunk {chunk_index}/{chunk_count} started: simulations {min(task_indices)}-{max(task_indices)} ({length(task_indices)} task(s))"
        )
        task_list <- lapply(task_indices, function(index) simulation_tasks[index, , drop = FALSE])
        chunk_rows <- if (workers > 1L) {
            parallel::mclapply(
                task_list,
                simulate_bracket_candidate_task,
                all_teams = all_teams,
                model_results = model_results,
                draws = draws,
                actual_play_in_results = actual_play_in_results,
                mc.cores = workers,
                mc.preschedule = FALSE
            )
        } else {
            lapply(
                task_list,
                simulate_bracket_candidate_task,
                all_teams = all_teams,
                model_results = model_results,
                draws = draws,
                actual_play_in_results = actual_play_in_results
            )
        }
        failed_rows <- vapply(chunk_rows, inherits, logical(1), "try-error")
        if (any(failed_rows)) {
            stop_with_message(sprintf(
                "Candidate simulation worker failed: %s",
                as.character(chunk_rows[[which(failed_rows)[[1]]]])[[1]]
            ))
        }
        simulated_rows[task_indices] <- chunk_rows
        completed <- max(task_indices)
        chunk_elapsed_seconds <- as.numeric(difftime(Sys.time(), chunk_start, units = "secs"))
        chunk_rate <- if (chunk_elapsed_seconds > 0) {
            sprintf("%.2f", length(task_indices) / chunk_elapsed_seconds)
        } else {
            "NA"
        }
        logger::log_info(
            "Candidate simulation chunk {chunk_index}/{chunk_count} complete in {format_elapsed_seconds(chunk_start)}; completed={completed}/{n_simulations}; chunk_rate={chunk_rate} simulations/sec"
        )
        if (completed %in% progress_points || completed == n_simulations) {
            logger::log_info("Candidate simulations complete: {completed}/{n_simulations}")
        }
    }

    logger::log_info("Collapsing simulations into unique bracket paths")
    ranked_candidates <- dplyr::bind_rows(simulated_rows) %>%
        dplyr::group_by(bracket_key) %>%
        dplyr::summarise(
            champion = champion[[1]],
            final_four = final_four[[1]],
            frequency = dplyr::n(),
            bracket_log_prob = mean(bracket_log_prob),
            mean_game_prob = mean(mean_game_prob),
            representative_log_prob = max(bracket_log_prob),
            simulation = list(simulation[[which.max(bracket_log_prob)]]),
            matchups = list(matchups[[which.max(bracket_log_prob)]]),
            .groups = "drop"
        ) %>%
        dplyr::arrange(dplyr::desc(frequency), dplyr::desc(bracket_log_prob))

    logger::log_info("Found {nrow(ranked_candidates)} unique bracket paths")
    if (nrow(ranked_candidates) > 0L) {
        top_path <- ranked_candidates[1, , drop = FALSE]
        logger::log_info(
            "Top stochastic path: champion={top_path$champion[[1]]}; final_four={top_path$final_four[[1]]}; frequency={top_path$frequency[[1]]}/{n_simulations}; mean_game_prob={round(top_path$mean_game_prob[[1]], 3)}"
        )
    }

    alternate_candidates <- purrr::map_dfr(seq_len(nrow(ranked_candidates)), function(index) {
        row <- ranked_candidates[index, , drop = FALSE]
        comparison <- compare_candidate_matchups(deterministic_flat, row$matchups[[1]])
        diff_rows <- comparison %>%
            dplyr::filter(candidate_diff_flag)

        tibble::tibble(
            row_index = index,
            diff_count = nrow(diff_rows),
            round64_diff_count = sum(diff_rows$round == "Round of 64"),
            leverage_sum = sum(diff_rows$upset_leverage, na.rm = TRUE),
            frequency = row$frequency[[1]],
            bracket_log_prob = row$bracket_log_prob[[1]],
            diff_summary = if (nrow(diff_rows) == 0) {
                "Matches the primary bracket."
            } else {
                paste(
                    sprintf(
                        "%s (%s)",
                        diff_rows$candidate_2_pick[seq_len(min(3L, nrow(diff_rows)))],
                        diff_rows$round[seq_len(min(3L, nrow(diff_rows)))]
                    ),
                    collapse = "; "
                )
            }
        )
    }) %>%
        dplyr::filter(diff_count > 0) %>%
        dplyr::arrange(dplyr::desc(frequency), dplyr::desc(bracket_log_prob), round64_diff_count, diff_count)

    for (index in seq_len(min(n_candidates - 1L, nrow(alternate_candidates)))) {
        row <- ranked_candidates[alternate_candidates$row_index[[index]], , drop = FALSE]
        path_summary <- summarize_candidate_path(row$matchups[[1]])
        candidates[[length(candidates) + 1L]] <- list(
            candidate_id = length(candidates) + 1L,
            bracket_key = row$bracket_key[[1]],
            type = "alternate",
            champion = row$champion[[1]],
            final_four = row$final_four[[1]],
            frequency = row$frequency[[1]],
            bracket_log_prob = row$bracket_log_prob[[1]],
            mean_game_prob = row$mean_game_prob[[1]],
            title_path_mean_prob = path_summary$title_path_mean_prob[[1]],
            title_path_min_prob = path_summary$title_path_min_prob[[1]],
            diff_summary = alternate_candidates$diff_summary[[index]],
            path_support_label = sprintf(
                "Observed in %s of %s coherent posterior-draw simulations.",
                row$frequency[[1]],
                n_simulations
            ),
            simulation = row$simulation[[1]],
            matchups = row$matchups[[1]]
        )
    }

    candidate_summary <- paste(
        vapply(candidates, function(candidate) {
            sprintf(
                "Candidate %s [%s] champion=%s final_four=%s",
                candidate$candidate_id,
                candidate$type,
                candidate$champion,
                candidate$final_four
            )
        }, character(1)),
        collapse = " | "
    )
    logger::log_info("Selected {length(candidates)} bracket candidate(s) in {format_elapsed_seconds(candidate_start)}: {candidate_summary}")
    candidates
}

#' Format elapsed wall-clock time for logs
#'
#' @param start_time A POSIXct timestamp captured before the work started.
#' @param end_time A POSIXct timestamp captured after the work finished.
#'
#' @return A compact elapsed-time label.
#' @keywords internal
format_elapsed_seconds <- function(start_time, end_time = Sys.time()) {
    elapsed <- as.numeric(difftime(end_time, start_time, units = "secs"))
    if (is.na(elapsed)) {
        return("unknown")
    }
    if (elapsed < 60) {
        return(sprintf("%.1fs", elapsed))
    }
    sprintf("%dm %.1fs", as.integer(elapsed %/% 60), elapsed %% 60)
}

#' Choose the candidate-simulation worker count
#'
#' @keywords internal
resolve_candidate_simulation_workers <- function(n_simulations, requested_workers = NULL) {
    option_workers <- getOption("mmBayes.candidate_workers", NULL)
    env_workers <- Sys.getenv("MMBAYES_CANDIDATE_WORKERS", unset = "")
    requested_workers <- requested_workers %||% option_workers
    if (is.null(requested_workers) && nzchar(env_workers)) {
        requested_workers <- env_workers
    }

    if (is.null(requested_workers)) {
        if (n_simulations < 16L || !supports_candidate_fork_workers()) {
            return(1L)
        }
        detected_cores <- parallel::detectCores(logical = FALSE)
        if (is.na(detected_cores) || detected_cores < 2L) {
            detected_cores <- parallel::detectCores(logical = TRUE)
        }
        if (is.na(detected_cores) || detected_cores < 2L) {
            detected_cores <- 1L
        }
        return(max(1L, min(as.integer(n_simulations), 4L, as.integer(detected_cores) - 1L)))
    }

    workers <- suppressWarnings(as.integer(requested_workers[[1]]))
    if (is.na(workers) || workers < 1L) {
        stop_with_message("Candidate simulation workers must be a positive integer")
    }
    if (workers > 1L && !supports_candidate_fork_workers()) {
        stop_with_message("Parallel candidate simulation requires forked worker support on this R runtime")
    }

    min(workers, as.integer(n_simulations))
}

#' Describe where the candidate worker count came from
#'
#' @keywords internal
describe_candidate_worker_source <- function(requested_workers = NULL) {
    if (!is.null(requested_workers)) {
        return("function argument")
    }
    if (!is.null(getOption("mmBayes.candidate_workers", NULL))) {
        return("R option mmBayes.candidate_workers")
    }
    if (nzchar(Sys.getenv("MMBAYES_CANDIDATE_WORKERS", unset = ""))) {
        return("environment variable MMBAYES_CANDIDATE_WORKERS")
    }
    "automatic local default"
}

#' Detect whether forked candidate workers are supported
#'
#' @keywords internal
supports_candidate_fork_workers <- function() {
    .Platform$OS.type == "unix"
}

#' Build deterministic task records for stochastic candidate simulation
#'
#' @keywords internal
build_candidate_simulation_tasks <- function(n_simulations, draws, random_seed, simulation_method) {
    if (is.null(random_seed) || length(random_seed) == 0L || is.na(random_seed[[1]])) {
        stop_with_message("Candidate simulation random_seed must be supplied")
    }

    with_preserved_rng(random_seed, {
        tibble::tibble(
            simulation_index = seq_len(n_simulations),
            simulation_seed = sample.int(.Machine$integer.max, n_simulations),
            posterior_draw_index = if (identical(simulation_method, "coherent_draw")) {
                sample.int(max(1L, as.integer(draws)), n_simulations, replace = TRUE)
            } else {
                rep(NA_integer_, n_simulations)
            }
        )
    })
}

#' Run one stochastic candidate simulation task
#'
#' @keywords internal
simulate_bracket_candidate_task <- function(task, all_teams, model_results, draws, actual_play_in_results = NULL) {
    set.seed(task$simulation_seed[[1]])
    posterior_draw_index <- task$posterior_draw_index[[1]]
    if (is.na(posterior_draw_index)) {
        posterior_draw_index <- NULL
    }

    bracket <- simulate_full_bracket(
        all_teams = all_teams,
        model_results = model_results,
        draws = draws,
        actual_play_in_results = actual_play_in_results,
        deterministic = FALSE,
        log_matchups = FALSE,
        log_stage_progress = FALSE,
        posterior_draw_index = posterior_draw_index
    )
    flattened <- flatten_matchup_results(bracket)
    summary_row <- summarize_bracket_probability(flattened)

    tibble::tibble(
        bracket_key = build_bracket_key(flattened),
        champion = bracket$final_four$champion$Team[[1]],
        final_four = paste(vapply(bracket$final_four$semifinalists, function(team) team$Team[[1]], character(1)), collapse = ", "),
        bracket_log_prob = summary_row$bracket_log_prob[[1]],
        mean_game_prob = summary_row$mean_game_prob[[1]],
        posterior_draw_index = posterior_draw_index %||% NA_integer_,
        simulation = list(bracket),
        matchups = list(augment_matchup_decisions(flattened))
    )
}

#' Evaluate an expression with a temporary RNG seed
#'
#' @keywords internal
with_preserved_rng <- function(seed, expr) {
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) {
        get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    } else {
        NULL
    }
    on.exit({
        if (had_seed) {
            assign(".Random.seed", old_seed, envir = .GlobalEnv)
        } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
            rm(".Random.seed", envir = .GlobalEnv)
        }
    }, add = TRUE)

    set.seed(seed)
    force(expr)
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
    dashboard_context <- build_bracket_dashboard_context(
        current_teams = current_teams,
        decision_sheet = decision_sheet,
        candidates = candidates,
        total_points_predictions = total_points_predictions,
        play_in_resolution = play_in_resolution,
        dashboard_build_metadata = dashboard_build_metadata
    )
    model_overview <- normalize_model_overview(model_overview)
    summary_path <- file.path(output_dir, "bracket_candidates.txt")
    rds_path <- file.path(output_dir, "bracket_candidates.rds")
    decision_sheet_path <- file.path(output_dir, "bracket_decision_sheet.csv")
    matchup_context_path <- file.path(output_dir, "bracket_matchup_context.csv")
    tiebreaker_summary_path <- file.path(output_dir, "championship_tiebreaker_summary.csv")
    championship_distribution_path <- file.path(output_dir, "championship_tiebreaker_distribution.csv")
    matchup_totals_path <- file.path(output_dir, "candidate_matchup_total_points.csv")

    saveRDS(candidates, rds_path)
    utils::write.csv(decision_sheet, decision_sheet_path, row.names = FALSE)
    utils::write.csv(dashboard_context$matchup_context_rows, matchup_context_path, row.names = FALSE)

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
        cat(sprintf("Candidate %s (%s)\n", candidate$candidate_id, candidate$type))
        cat(sprintf("Champion: %s\n", candidate$champion))
        cat(sprintf("Final Four: %s\n", candidate$final_four))
        cat(sprintf("Bracket log probability: %.4f\n", candidate$bracket_log_prob))
        cat(sprintf("Mean picked-game probability: %.4f\n", candidate$mean_game_prob))
        cat(sprintf("Title path mean probability: %.4f\n", candidate$title_path_mean_prob %||% NA_real_))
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
        if (!is.na(candidate$frequency)) {
            cat(sprintf("Coherent posterior path support: %s simulations\n", candidate$frequency))
        }
        if (!is.null(candidate$path_support_label)) {
            cat(sprintf("Path support note: %s\n", candidate$path_support_label))
        }
        if (!is.null(candidate$diff_summary)) {
            cat(sprintf("Alternate rationale: %s\n", candidate$diff_summary))
        }
        cat("\n")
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
        dashboard_context = dashboard_context,
        allow_cached_quality = allow_cached_quality,
        dashboard_build_metadata = dashboard_build_metadata
    )

    list(
        decision_sheet = decision_sheet,
        decision_sheet_path = decision_sheet_path,
        dashboard = dashboard_outputs$dashboard,
        technical_dashboard = dashboard_outputs$technical_dashboard,
        model_comparison_dashboard = NULL,
        matchup_context = matchup_context_path,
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
#' @param dashboard_context Optional precomputed dashboard context bundle.
#'
#' @return A list with dashboard file paths and model-quality source metadata.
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
                                    dashboard_context = NULL,
                                    allow_cached_quality = FALSE,
                                    dashboard_build_metadata = NULL) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    decision_sheet <- decision_sheet %||% build_decision_sheet(candidates)
    dashboard_context <- dashboard_context %||% build_bracket_dashboard_context(
        current_teams = current_teams,
        decision_sheet = decision_sheet,
        candidates = candidates,
        total_points_predictions = total_points_predictions,
        play_in_resolution = play_in_resolution,
        dashboard_build_metadata = dashboard_build_metadata
    )
    model_overview <- normalize_model_overview(model_overview)
    model_quality_context <- resolve_model_quality_context(
        backtest = backtest,
        output_dir = output_dir,
        quality_signature = quality_signature,
        allow_fallback = isTRUE(allow_cached_quality),
        require_exact_match = TRUE
    )

    retired_dashboard_paths <- file.path(output_dir, c(
        "bracket_dashboard.html",
        "technical_dashboard.html",
        "model_comparison_dashboard.html"
    ))
    existing_retired_paths <- retired_dashboard_paths[file.exists(retired_dashboard_paths)]
    if (length(existing_retired_paths) > 0L) {
        unlink(existing_retired_paths)
    }

    payload_paths <- write_dashboard_payloads(
        bracket_payload = build_bracket_dashboard_payload(
            bracket_year = bracket_year,
            candidates = candidates,
            decision_sheet = decision_sheet,
            dashboard_context = dashboard_context,
            total_points_predictions = total_points_predictions,
            play_in_resolution = play_in_resolution
        ),
        technical_payload = build_technical_dashboard_payload(
            bracket_year = bracket_year,
            decision_sheet = decision_sheet,
            candidates = candidates,
            model_quality_context = model_quality_context,
            build_metadata = dashboard_context$build_metadata %||% list(),
            model_overview = model_overview,
            total_points_predictions = total_points_predictions,
            play_in_resolution = play_in_resolution,
            backtest = backtest,
            live_performance = live_performance
        ),
        output_dir = output_dir
    )

    list(
        dashboard = NULL,
        technical_dashboard = NULL,
        model_comparison_dashboard = NULL,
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
    decision_dashboard_path <- if (!is.null(decision_outputs)) decision_outputs$dashboard %||% NULL else NULL
    decision_technical_dashboard_path <- if (!is.null(decision_outputs)) decision_outputs$technical_dashboard %||% NULL else NULL
    decision_sheet_path <- if (!is.null(decision_outputs)) decision_outputs$decision_sheet_path %||% NULL else NULL
    decision_matchup_context_path <- if (!is.null(decision_outputs)) decision_outputs$matchup_context %||% NULL else NULL
    decision_csv_paths <- if (!is.null(decision_outputs)) decision_outputs$candidate_csvs %||% NULL else NULL
    decision_rds_path <- if (!is.null(decision_outputs)) decision_outputs$candidates_rds %||% NULL else NULL

    list(
        results = rds_path,
        model_summary = model_summary_path,
        backtest_summary = if (!is.null(results$backtest)) backtest_summary_path else NULL,
        candidate_summary = if (!is.null(results$candidates) && length(results$candidates) > 0) candidate_summary_path else NULL,
        dashboard = decision_dashboard_path,
        technical_dashboard = decision_technical_dashboard_path,
        model_comparison_dashboard = if (!is.null(decision_outputs)) decision_outputs$model_comparison_dashboard %||% NULL else NULL,
        decision_sheet = decision_sheet_path,
        matchup_context = decision_matchup_context_path,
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

#' Score a predicted bracket against actual results
#'
#' @param predicted_matchups A flattened predicted matchup table.
#' @param actual_results A table of actual tournament results.
#' @param round_weights Optional round scoring weights.
#'
#' @return A list containing game-level comparison rows and a one-row summary.
#' @export
score_bracket_against_results <- function(predicted_matchups, actual_results, round_weights = default_round_weights()) {
    if (!"Year" %in% names(actual_results)) {
        stop_with_message("Year is required for scoring actual tournament results")
    }

    actual_lookup <- actual_results %>%
        dplyr::select(Year, region, round, matchup_number = game_index, actual_winner = winner)
    actual_key <- actual_lookup %>%
        dplyr::select(Year, region, round, matchup_number)
    if (anyDuplicated(actual_key) > 0L) {
        stop_with_message("Actual tournament results are ambiguous; duplicate game identities detected")
    }

    predicted_lookup <- predicted_matchups %>%
        dplyr::select(dplyr::any_of("Year"), region, round, matchup_number, predicted_winner = winner)
    if (!"Year" %in% names(predicted_lookup)) {
        actual_years <- unique(actual_lookup$Year)
        actual_years <- actual_years[!is.na(actual_years)]
        if (length(actual_years) != 1L) {
            stop_with_message("Predicted matchups must include Year when scoring against multiple seasons of actual results")
        }
        predicted_lookup <- predicted_lookup %>%
            dplyr::mutate(Year = actual_years[[1]])
    }
    predicted_key <- predicted_lookup %>%
        dplyr::select(Year, region, round, matchup_number)
    if (anyDuplicated(predicted_key) > 0L) {
        stop_with_message("Predicted bracket rows are ambiguous; duplicate game identities detected")
    }

    comparison <- predicted_lookup %>%
        dplyr::left_join(actual_lookup, by = c("Year", "region", "round", "matchup_number")) %>%
        dplyr::mutate(
            round_weight = unname(round_weights[round]),
            round_weight = dplyr::coalesce(round_weight, 0),
            correct = predicted_winner == actual_winner,
            score = ifelse(correct, round_weight, 0)
        )

    list(
        comparison = comparison,
        summary = tibble::tibble(
            correct_picks = sum(comparison$correct, na.rm = TRUE),
            total_games = sum(!is.na(comparison$actual_winner)),
            bracket_score = sum(comparison$score, na.rm = TRUE)
        )
    )
}

#' Summarize calibration bins for predictions
#'
#' @param predictions A data frame containing `predicted_prob` and `actual_outcome`.
#' @param bins Number of probability bins to use.
#'
#' @return A tibble of calibration summaries by bin.
#' @export
summarize_calibration <- function(predictions, bins = 10L) {
    if (nrow(predictions) == 0) {
        return(tibble::tibble())
    }

    clipped <- pmin(pmax(predictions$predicted_prob, 1e-6), 1 - 1e-6)
    breaks <- seq(0, 1, length.out = bins + 1L)

    tibble::tibble(
        predicted_prob = clipped,
        actual_outcome = predictions$actual_outcome
    ) %>%
        dplyr::mutate(
            bin = cut(predicted_prob, breaks = breaks, include.lowest = TRUE, right = TRUE)
        ) %>%
        dplyr::group_by(bin) %>%
        dplyr::summarise(
            mean_predicted = mean(predicted_prob),
            empirical_rate = mean(actual_outcome),
            n_games = dplyr::n(),
            .groups = "drop"
        )
}

#' Compute binary classification metrics
#'
#' @param predicted_prob Predicted probabilities for the positive class.
#' @param actual_outcome Observed binary outcomes.
#'
#' @return A one-row tibble containing log loss, Brier score, and accuracy.
#' @export
compute_binary_metrics <- function(predicted_prob, actual_outcome) {
    clipped <- pmin(pmax(predicted_prob, 1e-6), 1 - 1e-6)
    actual_numeric <- safe_numeric(actual_outcome)

    tibble::tibble(
        log_loss = -mean(actual_numeric * log(clipped) + (1 - actual_numeric) * log(1 - clipped)),
        brier = mean((clipped - actual_numeric)^2),
        accuracy = mean((clipped >= 0.5) == (actual_numeric >= 0.5))
    )
}
