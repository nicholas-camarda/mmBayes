#' Capture the point-earning picks and tiebreakers before ESPN locks entries
#' @param results Completed forecast bundle.
#' @param deadline ESPN entry lock time checked for this release.
#' @return Entries and the favorite-in-every-game bracket in the frozen dashboard.
#' @keywords internal
freeze_entry_picks <- function(results, deadline) {
    scoring_picks <- function(matchups) {
        matchups %>%
            dplyr::filter(round != "First Four") %>%
            dplyr::transmute(region = as.character(region), round = as.character(round), matchup_number, winner) %>%
            as.data.frame()
    }
    tiebreakers <- results$total_points_predictions$candidate_summaries
    entries <- lapply(results$candidates, function(candidate) {
        row <- match(candidate$candidate_id, tiebreakers$candidate_id)
        tie <- tiebreakers$recommended_tiebreaker_points[row]
        winner <- tiebreakers$winner_score[row]
        runner_up <- tiebreakers$runner_up_score[row]
        if (length(c(tie, winner, runner_up)) != 3L || any(!is.finite(c(tie, winner, runner_up))) ||
            winner <= runner_up || winner + runner_up != tie) {
            stop_with_message("A frozen entry requires a championship score for each finalist")
        }
        list(id = as.integer(candidate$candidate_id), tiebreaker = as.integer(tie),
            winner_score = as.integer(winner), runner_up_score = as.integer(runner_up),
            picks = scoring_picks(candidate$matchups))
    })
    list(entry_deadline = format(deadline, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        entries = entries, favorites = scoring_picks(flatten_matchup_results(results$simulations)))
}

#' Read the JSON object injected into an archived dashboard
#' @param app Directory containing the archived static app.
#' @return Bracket and technical payloads, preserving their JSON structure.
#' @keywords internal
read_archived_dashboard <- function(app) {
    line <- readLines(file.path(app, "dashboard_payloads.js"), warn = FALSE)
    prefix <- "window.__MMBAYES_PAYLOADS__ = "
    if (length(line) != 1L || !startsWith(line, prefix) || !endsWith(line, ";")) {
        stop_with_message("The archived dashboard payload could not be read")
    }
    jsonlite::fromJSON(substr(line, nchar(prefix) + 1L, nchar(line) - 1L), simplifyVector = FALSE)
}

#' Score a frozen delivery and its favorites baseline against completed games
#' @param builder Builder payload from the verified pre-entry release.
#' @param completed Validated completed results for the season.
#' @param run_id Originating forecast release ID.
#' @return Results for the fixed picks and a progress count.
#' @keywords internal
score_frozen_delivery <- function(builder, completed, run_id) {
    frozen <- builder$frozen_entries
    if (is.null(frozen) || length(frozen$entries) != 2L) {
        stop_with_message("The verified release does not contain two frozen scoring entries")
    }
    scoring_games <- 63L
    completed <- completed %>% dplyr::filter(round != "First Four")
    weights <- unlist(builder$round_points)
    score <- function(rows) {
        # The archived JSON keeps row arrays intact, including any one-row arrays.
        picks <- dplyr::bind_rows(rows) %>% dplyr::mutate(Year = as.character(builder$year))
        if (nrow(picks) != scoring_games || anyNA(picks$winner) ||
            any(!picks$round %in% setdiff(names(weights), "First Four"))) {
            stop_with_message("The frozen bracket does not have 63 scoring picks")
        }
        results <- score_bracket_against_results(picks, completed, round_weights = weights)$summary
        if (results$total_games != nrow(completed)) {
            stop_with_message("Completed games could not all be placed in the frozen bracket")
        }
        list(champion = picks$winner[picks$round == "Championship"],
            points = results$bracket_score, correct = results$correct_picks)
    }
    favorites <- score(frozen$favorites)
    entries <- lapply(frozen$entries, function(entry) {
        result <- score(entry$picks)
        c(list(id = entry$id, tiebreaker = entry$tiebreaker), result,
            list(points_vs_favorites = result$points - favorites$points))
    })
    list(run_id = run_id, played = nrow(completed), complete = nrow(completed) == scoring_games,
        entries = entries, favorites = favorites)
}

#' Write the results view beside the immutable entry release
#' @param payloads Archived dashboard payloads with current results added.
#' @param archived_app Immutable published dashboard directory.
#' @param destination Directory for the season results view.
#' @return Path to the refreshed bracket results view.
#' @keywords internal
write_season_results_app <- function(payloads, archived_app, destination) {
    initialize <- !dir.exists(destination)
    app <- destination
    if (initialize) {
        app <- tempfile(".season-results-", dirname(destination))
        on.exit(unlink(app, recursive = TRUE), add = TRUE)
        if (!dir.create(app) || !all(file.copy(list.files(archived_app, full.names = TRUE), app, recursive = TRUE))) {
            stop_with_message("Could not stage the season results view")
        }
    }
    shim <- tempfile(".score-payload-", app)
    on.exit(unlink(shim), add = TRUE)
    writeLines(sprintf("window.__MMBAYES_PAYLOADS__ = %s;", dashboard_payload_json(payloads)), shim, useBytes = TRUE)
    if (!file.rename(shim, file.path(app, "dashboard_payloads.js")) ||
        (initialize && !file.rename(app, destination))) {
        stop_with_message("Could not publish the season results view")
    }
    file.path(destination, "index.html")
}

#' Summarize the season's final scores from the frozen release
#' @param year Tournament season.
#' @param scores Completed result from [score_frozen_delivery()].
#' @param path Destination for the final report.
#' @keywords internal
write_final_season_report <- function(year, scores, path) {
    text <- c(sprintf("# %s bracket results", year), "",
        sprintf("Forecast release `%s` scored against all %d main-bracket games.", scores$run_id, scores$played), "",
        sprintf("- Favorites baseline. %s points and %d correct picks. Champion pick %s.",
            scores$favorites$points, scores$favorites$correct, scores$favorites$champion),
        vapply(scores$entries, function(entry) sprintf(
            "- Entry %d. %s points and %d correct picks. %+g points versus favorites. Champion pick %s. Tiebreaker %d.",
            entry$id, entry$points, entry$correct, entry$points_vs_favorites, entry$champion, entry$tiebreaker), character(1)),
        "", "This report scores the picks delivered by mmBayes. ESPN submissions are tracked separately.")
    staged <- tempfile(".season-report-", dirname(path))
    on.exit(unlink(staged), add = TRUE)
    writeLines(text, staged, useBytes = TRUE)
    if (!file.rename(staged, path)) stop_with_message("Could not save the final season report")
}

#' Refresh one season's results from its verified entry-ready release
#' @param year Tournament year.
#' @param config Project configuration.
#' @param publish_root Destination Project Vault root.
#' @param clock Function providing the current instant.
#' @return A checkpoint linking to the results view and any final report.
#' @keywords internal
run_season_results <- function(year, config, publish_root = default_publish_root(), clock = Sys.time) {
    config <- normalize_project_paths(config)
    run_root <- file.path(config$runtime$root, "selection-week", year)
    dir.create(run_root, recursive = TRUE, showWarnings = FALSE)
    lock <- filelock::lock(file.path(run_root, "run.lock"), timeout = 0)
    if (is.null(lock)) return(list(phase = "running"))
    on.exit(filelock::unlock(lock), add = TRUE)

    selection_path <- file.path(run_root, "status.json")
    if (!file.exists(selection_path)) return(list(phase = "waiting_for_release"))
    selection <- jsonlite::read_json(selection_path)
    if (!identical(selection$phase, "ready")) return(list(phase = "waiting_for_release"))

    selection <- finish_selection_release(selection, config, publish_root, NULL, clock)
    run_id <- selection$release$run_id
    state_path <- file.path(run_root, "results-status.json")
    state <- if (file.exists(state_path)) jsonlite::read_json(state_path) else list()
    if (identical(state$run_id, run_id) && identical(state$phase, "complete") &&
        file.exists(state$report) && file.exists(state$bracket)) return(state)

    archived_app <- dirname(selection$bracket)
    payloads <- read_archived_dashboard(archived_app)
    if (!identical(as.integer(payloads$bracket$bracket_year), as.integer(year))) {
        stop_with_message("The frozen bracket is for a different season")
    }
    today <- as.Date(clock(), tz = "America/New_York")
    games <- refresh_tournament_scoreboard(config, year, tournament_scoreboard_dates(year, today))
    completed <- games %>% dplyr::filter(Year == as.character(year), is.finite(teamA_score), is.finite(teamB_score))
    scores <- score_frozen_delivery(payloads$bracket$builder, completed, run_id)
    signature <- digest::digest(list(run_id, completed), algo = "sha256")
    if (identical(state$signature, signature) && file.exists(state$bracket)) return(state)

    results_dir <- file.path(project_publish_release_root(selection$release$date, publish_root), "results")
    dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
    payloads$bracket$builder$results <- builder_results_rows(completed)
    payloads$bracket$builder$season_scores <- scores
    state <- list(run_id = run_id, signature = signature, phase = if (scores$complete) "complete" else "scoring",
        games_scored = scores$played)
    if (scores$complete) {
        state$report <- file.path(results_dir, "season_results.md")
        write_final_season_report(year, scores, state$report)
    }
    state$bracket <- write_season_results_app(payloads, archived_app, file.path(results_dir, "app"))
    write_selection_checkpoint(state, state_path)
}
