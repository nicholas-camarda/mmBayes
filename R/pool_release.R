#' Add the pool strategies to a copy of the verified official dashboard
#'
#' @param results Saved forecast bundle behind the official release.
#' @param capture Checked capture from [parse_public_picks()].
#' @param payloads Official dashboard payloads from [read_archived_dashboard()].
#' @return `payloads` with the pool pairs and their evidence.
#' @keywords internal
add_live_pool_options <- function(results, capture, payloads) {
    teams <- results$data$current_teams
    weights <- default_round_weights()
    prepared <- prepare_pool_tree(teams, results$model, results$draws_budget,
        results$data$current_play_in_results, weights)
    games <- flatten_bracket_games(prepared$tree, weights)
    sets <- payloads$bracket$builder$entry_sets
    scored <- games$round != "First Four"
    if (!identical(as.character(unlist(sets$games)), games$id[scored]) || length(sets$entries) != 2L) {
        stop_with_message("The official dashboard does not match its saved forecast")
    }
    app <- lapply(sets$entries, function(entry) {
        pick <- games$resolved
        pick[scored] <- match(as.character(unlist(entry$picks)), games$teams)
        if (anyNA(pick) || !bracket_is_legal(games, pick)) {
            stop_with_message("An official bracket could not be read back from its dashboard")
        }
        as.integer(pick)
    })
    original <- choose_pool_entries(prepared$tree, teams, n_entries = 2L, champion_margin = 1)$picks
    options <- build_pool_options(live_public_shares(capture, teams, games), capture$year, games, app, original,
        prepared$teams_by_name, results$model, prepared$draws)
    options$pool_evidence$captured_at <- format(capture$captured_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    payloads$bracket$builder$entry_sets[names(options)] <- options
    payloads
}

#' Write every delivered bracket as one plain page that opens on a phone
#' @param payloads Dashboard payloads, with or without pool pairs.
#' @param path Destination HTML file, replaced in one step.
#' @return `path`, invisibly.
#' @keywords internal
write_picks_page <- function(payloads, path) {
    builder <- payloads$bracket$builder
    sets <- builder$entry_sets
    ids <- strsplit(as.character(unlist(sets$games)), "|", fixed = TRUE)
    round <- vapply(ids, `[[`, character(1), 2L)
    region <- vapply(ids, `[[`, character(1), 1L)
    escape <- function(x) gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE)
    final_score <- function(picks) {
        finalists <- picks[round == "Final Four"]
        champion <- picks[round == "Championship"]
        row <- Filter(function(x) setequal(c(x$a, x$b), finalists), builder$title_tiebreakers)
        if (length(row) != 1L) stop_with_message("A delivered bracket has no championship score")
        sprintf("%s %s, %s %s", champion, row[[1]]$winner_score, setdiff(finalists, champion), row[[1]]$runner_up_score)
    }
    section <- function(title, pairs) {
        c(sprintf("<h2>%s</h2>", title), unlist(lapply(seq_along(pairs), function(i) {
            picks <- as.character(unlist(pairs[[i]]))
            # Regions first, then the Final Four and the title.
            groups <- split(seq_along(picks), paste(match(region == "National", c(FALSE, TRUE)),
                match(region, bracket_region_levels()), match(round, round_levels())))
            lines <- vapply(groups, function(at) {
                sprintf("<p><b>%s, %s</b><br>%s</p>", region[at[1]], round[at[1]], escape(paste(picks[at], collapse = ", ")))
            }, character(1))
            c(sprintf("<details><summary>Bracket %d: %s</summary><p><b>Championship score</b><br>%s</p>", i,
                escape(picks[round == "Championship"]), escape(final_score(picks))), lines, "</details>")
        })))
    }
    captured <- sets$pool_evidence$captured_at
    body <- c(section("Best Score (official)", lapply(sets$entries, `[[`, "picks")),
        if (is.null(sets$pool_pairs)) {
            "<h2>Pool strategies</h2><p>Not available yet.</p>"
        } else {
            c(sprintf("<p>Pool strategies use ESPN picks as of %s.</p>", format(as.POSIXct(captured,
                format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "%a %b %d, %I:%M %p ET", tz = "America/New_York")),
                unlist(lapply(names(sets$pool_pairs), function(size) {
                    section(sprintf("%s people%s", size, switch(size, "13" = " (family and friends)", "500" = "", " (experimental)")),
                        sets$pool_pairs[[size]])
                })))
        })
    staged <- tempfile(".picks-", dirname(path))
    on.exit(unlink(staged), add = TRUE)
    writeLines(c("<!doctype html><html lang=\"en\"><meta charset=\"utf-8\">",
        "<meta name=\"viewport\" content=\"width=device-width\">",
        sprintf("<title>%s picks</title>", builder$year),
        "<style>body{font:17px/1.5 system-ui;margin:16px;max-width:40em}summary{font-weight:600;padding:8px 0}</style>",
        sprintf("<h1>%s picks</h1>", builder$year), body, "</html>"), staged, useBytes = TRUE)
    if (!file.rename(staged, path)) stop_with_message("Could not save the phone pick list")
    invisible(path)
}

#' Collect ESPN picks and deliver the pool strategies beside the official release
#'
#' Runs after [run_selection_week()] in the same scheduled job and keeps its own
#' status. It only reads the official release, and every problem ends in a
#' recorded status, so it cannot delay or change the official brackets.
#'
#' @param year Tournament year.
#' @param config Project configuration.
#' @param publish_root Destination Project Vault root.
#' @param clock Function providing the current instant.
#' @param collect Function returning a capture, as [collect_public_picks()].
#' @return The pool status.
#' @keywords internal
run_pool_release <- function(year, config, publish_root = default_publish_root(), clock = Sys.time,
                             collect = collect_public_picks) {
    config <- normalize_project_paths(config)
    run_root <- file.path(config$runtime$root, "selection-week", year)
    official_path <- file.path(run_root, "status.json")
    if (!file.exists(official_path) || !supports_pool_options(resolve_pool_settings(config))) {
        return(list(year = as.integer(year), phase = "inactive"))
    }
    lock <- filelock::lock(file.path(run_root, "pool.lock"), timeout = 0)
    if (is.null(lock)) return(list(year = as.integer(year), phase = "running"))
    on.exit(filelock::unlock(lock), add = TRUE)

    status_path <- file.path(run_root, "pool-status.json")
    state <- list(year = as.integer(year))
    save_status <- function(phase, detail) {
        state$phase <- phase
        state$detail <- detail
        state$checked_at <- format(clock(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        write_selection_checkpoint(state, status_path)
    }
    advance <- function() {
        if (file.exists(status_path)) state <<- jsonlite::read_json(status_path)
        official <- jsonlite::read_json(official_path)
        # A delivered pool version is final, even while a later official re-check fails.
        if (identical(state$phase, "ready") && identical(state$run_id, official$release$run_id) &&
            file.exists(state$bracket)) return(state)
        ready <- identical(official$phase, "ready")
        retry <- identical(state$phase, "needs_attention")
        if (is.null(official$deadline)) return(save_status("waiting", "Waiting for the field and the ESPN deadline"))
        deadline <- as.POSIXct(official$deadline, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        root <- if (ready) project_publish_release_root(official$release$date, publish_root)
        payloads <- if (ready) read_archived_dashboard(dirname(official$bracket))
        picks_page <- if (ready) file.path(root, "picks.html")
        # The phone page is a convenience, so its failure must not cost the pool strategies.
        save_page <- function() {
            state$picks <<- tryCatch(write_picks_page(payloads, picks_page), error = function(problem) {
                logger::log_warn("Could not write the phone pick list: {conditionMessage(problem)}")
                NULL
            })
        }
        if (ready && !file.exists(picks_page)) save_page()
        if (clock() >= deadline) return(save_status("missed", "Entries locked before the pool strategies were ready"))

        capture_path <- file.path(run_root, "public-picks.rds")
        capture <- if (file.exists(capture_path)) tryCatch(readRDS(capture_path), error = function(problem) NULL)
        if (is.null(capture) || retry || difftime(clock(), capture$captured_at, units = "mins") >= 55) {
            state$collection_problem <<- NULL
            fresh <- tryCatch({
                roster <- read_table_file(config$data$team_features_path) %>%
                    dplyr::filter(Year == as.character(year))
                found <- collect(year, clock)
                if (is.null(found)) stop_with_message("ESPN has not published this year's challenge")
                check_public_slots(found, roster)
                if (found$captured_at >= found$lock || !isTRUE(abs(difftime(found$lock, deadline, units = "secs")) < 1)) {
                    stop_with_message("ESPN pick percentages were rejected: the lock time does not match")
                }
                found
            }, error = function(problem) {
                state$collection_problem <<- conditionMessage(problem)
                NULL
            })
            if (!is.null(fresh)) {
                capture <- fresh
                staged <- tempfile(".public-picks-", run_root)
                on.exit(unlink(staged), add = TRUE)
                saveRDS(capture, staged)
                if (!file.rename(staged, capture_path)) stop_with_message("Could not save the ESPN pick percentages")
            }
        }
        if (is.null(capture)) {
            return(save_status("no_picks", paste("No usable ESPN pick percentages yet.", state$collection_problem %||% "")))
        }
        state$captured_at <<- format(capture$captured_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        if (!ready) return(save_status("collecting", "ESPN picks saved. Waiting for the official brackets."))

        results <- readRDS(file.path(official$release$output, paste0(config$output$prefix %||% "tournament_sim", ".rds")))
        run_id <- tools::file_path_sans_ext(basename(results$output$log_path))
        if (!identical(run_id, official$release$run_id)) {
            stop_with_message("The saved forecast does not belong to the official release")
        }
        payloads <- add_live_pool_options(results, capture, payloads)
        if (clock() >= deadline) return(save_status("missed", "Entries locked before the pool strategies were ready"))
        dir.create(file.path(root, "pool"), showWarnings = FALSE)
        bracket <- write_season_results_app(payloads, dirname(official$bracket), file.path(root, "pool", "app"))
        save_page()
        state$run_id <<- run_id
        state$bracket <<- bracket
        save_status("ready", "Pool strategies for 10, 13, 50 and 500 people are in the Project Vault")
    }
    tryCatch(advance(), error = function(problem) save_status("needs_attention", conditionMessage(problem)))
}

#' Run the official Selection Week work, then the pool strategies
#'
#' Official alerts go out before any pool work starts, and no pool problem can
#' reach the official result.
#'
#' @param year Tournament year.
#' @param config Project configuration.
#' @param project_root Checkout containing the built frontend.
#' @param notify Function of an alert name and its message.
#' @param now Function providing the current instant.
#' @return A list with the `official` and `pool` status.
#' @keywords internal
deliver_selection_week <- function(year, config, project_root, notify, now = Sys.time) {
    official <- run_selection_week(year, config, project_root)
    near_lock <- !is.null(official$deadline) && official$phase != "running" &&
        difftime(as.POSIXct(official$deadline, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), now(), units = "hours") <= 2
    if (official$phase %in% c("deadline_unconfirmed", "missed_deadline")) {
        notify(official$phase, official$detail)
    } else if (identical(official$phase, "ready")) {
        notify("ready", paste(official$detail, official$bracket))
    } else if (near_lock) {
        notify("deadline-at-risk", paste("The entry deadline is approaching.", official$detail))
    }
    pool <- tryCatch(run_pool_release(year, config),
        error = function(problem) list(phase = "needs_attention", detail = conditionMessage(problem)))
    failing <- pool$phase %in% c("no_picks", "needs_attention")
    if (identical(pool$phase, "ready")) {
        notify("pool-ready", paste(c(pool$detail, pool$picks), collapse = " "))
    } else if ((near_lock && !pool$phase %in% c("inactive", "running")) ||
        (failing && identical(official$phase, "ready"))) {
        notify("pool-at-risk", paste("Pool strategies are not ready. Your official brackets are separate.", pool$detail))
    }
    list(official = official, pool = pool)
}
