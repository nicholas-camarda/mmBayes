#' Read ESPN's published entry deadline for the men's bracket
#'
#' @param year Tournament year.
#' @return The entry lock time, or `NULL` before this year's challenge is published.
#' @keywords internal
read_espn_bracket_deadline <- function(year) {
    url <- sprintf("https://fantasy.espn.com/games/tournament-challenge-bracket-%s/howtoplay", year)
    response <- httr::GET(url, httr::timeout(30))
    if (httr::status_code(response) == 404L) {
        return(NULL)
    }
    httr::stop_for_status(response, task = sprintf("read the %s ESPN bracket deadline", year))
    parse_espn_bracket_deadline(httr::content(response, as = "text", encoding = "UTF-8"), year)
}

#' Find one year's challenge record in the published ESPN page
#'
#' @param html HTML from the public challenge page.
#' @param year Tournament year to accept.
#' @return ESPN's challenge record, or `NULL` when no challenge for the
#'   requested year is present.
#' @keywords internal
parse_espn_challenge <- function(html, year) {
    marker <- "window['__project-chui__']="
    page <- rvest::read_html(html)
    scripts <- rvest::html_text(rvest::html_elements(page, "script"))
    script <- scripts[grepl(marker, scripts, fixed = TRUE)]
    if (length(script) == 0L) {
        return(NULL)
    }
    if (length(script) != 1L) {
        stop_with_message("ESPN published multiple challenge records on the bracket page")
    }
    start <- regexpr(marker, script, fixed = TRUE)
    payload <- sub(";[[:space:]]*$", "", trimws(substring(script, start + nchar(marker))))
    challenge <- jsonlite::fromJSON(payload, simplifyVector = FALSE)$page$content$challenge
    if (!identical(challenge$key, sprintf("tournament-challenge-bracket-%s", year))) {
        return(NULL)
    }
    challenge
}

#' Extract the deadline from the published ESPN challenge page
#'
#' @param html HTML from the public challenge page.
#' @param year Tournament year to accept.
#' @return The entry lock as a POSIXct time, or `NULL` when no challenge for
#'   the requested year is present.
#' @keywords internal
parse_espn_bracket_deadline <- function(html, year) {
    challenge <- parse_espn_challenge(html, year)
    if (is.null(challenge)) {
        return(NULL)
    }
    milliseconds <- challenge$propositionLockDate
    if (!is.numeric(milliseconds) || length(milliseconds) != 1L || !is.finite(milliseconds)) {
        stop_with_message(sprintf("The %s ESPN men's challenge has no valid bracket deadline", year))
    }
    deadline <- as.POSIXct(milliseconds / 1000, origin = "1970-01-01", tz = "America/New_York")
    if (format(deadline, "%Y", tz = "America/New_York") != as.character(year)) {
        stop_with_message(sprintf("The ESPN bracket deadline does not belong to %s", year))
    }
    deadline
}

#' Update the canonical workbook from the tournament scoreboard
#'
#' @param config Project configuration.
#' @param year Tournament year.
#' @param date_values Optional scoreboard dates for a historical replay.
#' @return The refreshed and validated game results.
#' @keywords internal
refresh_tournament_scoreboard <- function(config, year, date_values = tournament_scoreboard_dates(year)) {
    teams <- normalize_team_features(read_table_file(config$data$team_features_path))
    games_path <- config$data$game_results_path
    previous <- normalize_game_results(read_table_file(games_path))
    incoming <- scrape_espn_tournament_results(year, teams, date_values = date_values)
    merged <- merge_current_year_tournament_results(previous, teams, year, incoming)
    if (!identical(merged, previous)) {
        assert_canonical_data_quality(teams, merged)
        staged <- tempfile(".scoreboard-", dirname(games_path), fileext = ".xlsx")
        on.exit(unlink(staged), add = TRUE)
        writexl::write_xlsx(merged, staged)
        if (!file.rename(staged, games_path)) {
            stop_with_message("Could not replace the scoreboard workbook")
        }
    }
    merged
}

#' Record one complete Selection Week checkpoint
#'
#' @param state Current checkpoint.
#' @param path File to update atomically.
#' @return The saved state.
#' @keywords internal
write_selection_checkpoint <- function(state, path) {
    staged <- tempfile(".selection-", dirname(path))
    on.exit(unlink(staged), add = TRUE)
    jsonlite::write_json(state, staged, auto_unbox = TRUE, pretty = TRUE, null = "null")
    if (!file.rename(staged, path)) {
        stop_with_message("Could not save Selection Week status")
    }
    state
}

#' Identify the published field independently of workbook row order
#'
#' @param roster Team rows for one tournament.
#' @return SHA-256 of the teams, seeds, regions, and semifinal assignments.
#' @keywords internal
selection_roster_signature <- function(roster) {
    field <- roster %>%
        dplyr::transmute(
            year = as.character(Year), team = normalize_team_key(Team),
            region = as.character(Region), seed = as.integer(Seed),
            semifinal = if ("semifinal_entry" %in% names(roster)) as.character(semifinal_entry) else NA_character_
        ) %>%
        dplyr::arrange(year, region, seed, team)
    digest::digest(as.list(field), algo = "sha256")
}

#' Prepare historical fits before the field is announced
#'
#' @param config Project configuration.
#' @param year Tournament year.
#' @param state Last Selection Week checkpoint.
#' @return The checkpoint with its preparation signature.
#' @keywords internal
prepare_selection_history <- function(config, year, state) {
    teams <- normalize_team_features(read_table_file(config$data$team_features_path))
    games <- normalize_game_results(read_table_file(config$data$game_results_path))
    assert_canonical_data_quality(teams, games)
    history <- load_tournament_history(config, teams, games, year)
    signature <- digest::digest(list(state$source_commit, history, config$model, config$output$model_cache_path))
    if (!identical(state$prepared_history, signature)) {
        fit_tournament_history(config, history)
        prepare_annual_tuning(config, history, state$source_commit)
        state$prepared_history <- signature
    }
    state
}

#' Finish or verify the staged entry-ready release
#'
#' @param state Selection Week checkpoint with a staged, complete release.
#' @param config Project configuration.
#' @param publish_root Project Vault root.
#' @param deadline Published entry lock time, if known.
#' @param clock Function providing the current instant.
#' @return The finished or pending checkpoint.
#' @keywords internal
finish_selection_release <- function(state, config, publish_root, deadline, clock) {
    release <- state$release
    root <- project_publish_release_root(release$date, publish_root)
    deliverables <- file.path(root, "deliverables")
    paths <- unlist(release$paths, use.names = FALSE)
    hashes <- unlist(release$hashes, use.names = FALSE)
    if (!dir.exists(root)) {
        if (identical(state$phase, "ready")) {
            stop_with_message("The recorded bracket release is missing from the Project Vault")
        }
        if (is.null(deadline) || clock() >= deadline) {
            return(state)
        }
        receipt <- jsonlite::read_json(file.path(release$output, "release_run.json"), simplifyVector = TRUE)
        if (!identical(receipt$source_commit, state$source_commit) ||
            !identical(receipt$run_id, release$run_id) ||
            !identical(receipt$files$path, paths) || !identical(receipt$files$sha256, hashes)) {
            stop_with_message("The entry-ready release receipt changed before publishing")
        }
        config$output$path <- release$output
        publish_release_bundle(config, as.Date(release$date), publish_root, expected_receipt = receipt, before_publish = function() {
            if (clock() >= deadline) {
                stop(errorCondition("ESPN locked entries before the staged release could be delivered",
                    class = "selection_entry_locked"))
            }
        })
    }
    manifest <- readLines(file.path(root, "release_manifest.txt"), warn = FALSE)
    if (!identical(grep("^run_id:", manifest, value = TRUE), sprintf("run_id: %s", release$run_id)) ||
        !identical(grep("^source_commit:", manifest, value = TRUE), sprintf("source_commit: %s", state$source_commit)) ||
        !identical(release_checksums(deliverables, paths), hashes)) {
        stop_with_message("The dated Project Vault release does not match the staged bracket")
    }
    state$phase <- "ready"
    if (is.null(state$release$verified_at)) {
        state$release$verified_at <- format(clock(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    }
    state$bracket <- file.path(deliverables, "app", "index.html")
    if ("annual_tuning.md" %in% paths) state$annual_tuning <- file.path(deliverables, "annual_tuning.md")
    state
}

#' Advance one unattended Selection Week run
#'
#' @param year Tournament year.
#' @param config Project configuration.
#' @param project_root Checkout containing the built frontend.
#' @param publish_root Destination Project Vault root.
#' @param clock Function providing the current instant.
#' @return A checkpoint with current phase and the preview or entry-ready link.
#' @keywords internal
run_selection_week <- function(year, config, project_root, publish_root = default_publish_root(), clock = Sys.time) {
    config <- normalize_project_paths(config)
    selection_day <- ratings_cutoff_date(year)
    local_date <- function(instant) as.Date(instant, tz = "America/New_York")
    today <- local_date(clock())
    run_root <- file.path(config$runtime$root, "selection-week", year)
    dir.create(run_root, recursive = TRUE, showWarnings = FALSE)
    lock <- filelock::lock(file.path(run_root, "run.lock"), timeout = 0)
    if (is.null(lock)) {
        return(list(year = as.integer(year), phase = "running", detail = "Another Selection Week run holds the lock"))
    }
    on.exit(filelock::unlock(lock), add = TRUE)

    checkpoint <- file.path(run_root, "status.json")
    state <- if (file.exists(checkpoint)) {
        jsonlite::read_json(checkpoint)
    } else {
        list(year = as.integer(year))
    }
    save_status <- function(state, phase, detail) {
        state$phase <- phase
        state$detail <- detail
        state$checked_at <- format(clock(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        write_selection_checkpoint(state, checkpoint)
    }
    advance <- function(state) {
        if (identical(state$phase, "ready")) {
            return(finish_selection_release(state, config, publish_root, NULL, clock))
        }
        if (!is.null(state$release) &&
            dir.exists(project_publish_release_root(state$release$date, publish_root))) {
            state <- finish_selection_release(state, config, publish_root, NULL, clock)
            return(save_status(state, "ready", "Verified entry-ready bracket is in the Project Vault"))
        }
        if (today > selection_day + 5L) {
            return(save_status(state, "missed_deadline", "Selection Week ended without a verified release"))
        }
        if (today < selection_day - 7L) {
            return(save_status(state, "scheduled", "Historical preparation starts one week before Selection Sunday"))
        }

        state$source_commit <- build_dashboard_build_metadata(project_root)$commit_full
        if (today < selection_day) {
            state <- prepare_selection_history(config, year, state)
            return(save_status(state, "prepared", "Historical models prepared for the announced field"))
        }

        deadline <- read_espn_bracket_deadline(year)
        if (!is.null(deadline)) {
            state$deadline <- format(deadline, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        }
        if (!is.null(deadline) && clock() >= deadline) {
            return(save_status(state, "missed_deadline", "ESPN locked entries before a complete release was delivered"))
        }
        if (is.null(deadline) && today >= selection_day + 4L) {
            return(save_status(state, "deadline_unconfirmed", "ESPN has not published a verified deadline for this season"))
        }

        roster <- scrape_tournament_roster(year)
        if (nrow(roster) == 0L) {
            return(save_status(state, "waiting_for_field", "The complete official field has not been published"))
        }
        roster_signature <- selection_roster_signature(roster)
        current_field <- if (file.exists(config$data$team_features_path)) {
            read_table_file(config$data$team_features_path) %>%
                dplyr::filter(Year == as.character(year))
        }
        if (identical(state$roster_signature, roster_signature) &&
            !is.null(current_field) && identical(selection_roster_signature(current_field), roster_signature) &&
            file.exists(config$data$game_results_path)) {
            refresh_tournament_scoreboard(config, year, tournament_scoreboard_dates(year, today))
        } else {
            refresh <- update_tournament_data(config, bracket_year = year, current_roster = roster,
                scoreboard_dates = tournament_scoreboard_dates(year, today))
            if (identical(refresh$status, "blocked")) {
                stop_with_message("The canonical data refresh is blocked. Check the Selection Week log.")
            }
            state$roster_signature <- roster_signature
            state <- save_status(state, "field_ready", "Downloaded and validated the official field and Selection Sunday ratings")
        }
        data <- load_tournament_data(config)
        if (!identical(as.character(data$bracket_year), as.character(year))) {
            stop_with_message("The refreshed field is not for the requested season")
        }
        completed <- nrow(data$current_play_in_results)
        expected <- expected_play_in_games(year)
        state$opening_games_completed <- completed
        state$opening_games_expected <- expected

        final <- completed == expected && !is.null(deadline)
        signature <- digest::digest(list(state$source_commit, config$model, config$pool,
            data$historical_matchups, data$historical_actual_results, data$current_teams,
            if (final) data$current_play_in_results),
            algo = "sha256")
        stage <- if (final) "entry" else "preview"
        config$output$path <- file.path(run_root, paste0(stage, "-", substr(signature, 1, 16)))

        if (!final && identical(state$preview_signature, signature) && file.exists(state$bracket)) {
            return(save_status(state, "preview", "Preview ready. Waiting for all Opening Round results and the ESPN deadline."))
        }

        if (!final || !identical(state$release$signature, signature)) {
            results <- build_tournament_release(config, project_root, entry_deadline = if (final) deadline)
            entries <- results$candidates
            picks <- vapply(entries, function(entry) sum(entry$matchups$round != "First Four"), integer(1))
            tiebreakers <- results$total_points_predictions$candidate_summaries$recommended_tiebreaker_points
            if (length(entries) != 2L || any(picks != 63L) || length(tiebreakers) != 2L || any(!is.finite(tiebreakers))) {
                stop_with_message("Selection Week delivery requires two 63-pick brackets with championship tiebreakers")
            }
            if (!final) {
                state$bracket <- file.path(config$output$path, "app", "index.html")
                state$preview_signature <- signature
                return(save_status(state, "preview", "Preview ready. Waiting for all Opening Round results and the ESPN deadline."))
            }

            record <- jsonlite::read_json(file.path(config$output$path, "release_run.json"), simplifyVector = TRUE)
            state$release <- list(
                date = as.character(today), output = config$output$path, run_id = record$run_id,
                paths = as.list(record$files$path), hashes = as.list(record$files$sha256), signature = signature
            )
            state <- save_status(state, "staged", "Built and checked the final brackets. Confirming the live ESPN deadline.")
        }
        deadline <- read_espn_bracket_deadline(year)
        if (!is.null(deadline)) {
            state$deadline <- format(deadline, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        }
        state <- finish_selection_release(state, config, publish_root, deadline, clock)
        if (identical(state$phase, "ready")) {
            return(save_status(state, "ready", "Verified entry-ready bracket is in the Project Vault"))
        }
        if (is.null(deadline)) {
            return(save_status(state, "staged", "The ESPN deadline could not be verified. The final release has not been delivered."))
        }
        save_status(state, "missed_deadline", "ESPN locked entries before the staged release could be delivered")
    }
    tryCatch(advance(state),
        tournament_field_unpublished = function(problem) {
            save_status(state, "waiting_for_field", conditionMessage(problem))
        },
        error = function(problem) {
            current <- if (file.exists(checkpoint)) jsonlite::read_json(checkpoint) else state
            phase <- if (inherits(problem, "selection_entry_locked")) "missed_deadline" else "needs_attention"
            save_status(current, phase, conditionMessage(problem))
        }
    )
}

#' Build a calendar schedule for the macOS Selection Week job
#'
#' @param year Tournament year.
#' @param project_root Absolute path to the checkout.
#' @param log_dir Directory for launch agent logs.
#' @param config_file Optional absolute configuration path.
#' @param job Scheduled Selection Week or season results runner.
#' @return XML lines for the launch agent.
#' @keywords internal
selection_week_launch_agent <- function(year, project_root, log_dir, config_file = "",
                                       job = c("selection-week", "season-results")) {
    job <- match.arg(job)
    selection_day <- ratings_cutoff_date(year)
    selection <- job == "selection-week"
    window <- if (selection) {
        seq(selection_day - 7L, selection_day + 5L, by = "day")
    } else {
        seq(selection_day + 4L, as.Date(sprintf("%s-04-15", year)), by = "day")
    }
    minutes <- if (selection) seq(0L, 50L, by = 10L) else c(0L, 30L)
    dates <- rep(window, each = length(minutes))
    minute <- rep(minutes, length.out = length(dates))
    xml_text <- function(text) {
        text <- gsub("&", "&amp;", text, fixed = TRUE)
        text <- gsub("<", "&lt;", text, fixed = TRUE)
        gsub(">", "&gt;", text, fixed = TRUE)
    }
    strings <- function(text) paste0("<string>", xml_text(text), "</string>")
    environment <- if (nzchar(config_file)) {
        c("<key>EnvironmentVariables</key><dict>", "<key>MMBAYES_CONFIG</key>",
            strings(config_file), "</dict>")
    }
    c(
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">',
        '<plist version="1.0"><dict>',
        "<key>Label</key>", strings(sprintf("org.mmbayes.%s.%s", job, year)),
        "<key>ProgramArguments</key><array>",
        strings(c(file.path(R.home("bin"), "Rscript"),
            file.path(project_root, "scripts", sprintf("run_%s.R", gsub("-", "_", job))),
            sprintf("--year=%s", year), if (selection) "--notify")),
        "</array>",
        "<key>WorkingDirectory</key>", strings(project_root),
        "<key>StandardOutPath</key>", strings(file.path(log_dir, if (selection) "launchd-output.log" else "results-output.log")),
        "<key>StandardErrorPath</key>", strings(file.path(log_dir, if (selection) "launchd-error.log" else "results-error.log")),
        environment,
        "<key>StartCalendarInterval</key><array>",
        sprintf("<dict><key>Month</key><integer>%d</integer><key>Day</key><integer>%d</integer><key>Minute</key><integer>%d</integer></dict>",
            as.integer(format(dates, "%m")), as.integer(format(dates, "%d")), minute),
        "</array></dict></plist>"
    )
}
