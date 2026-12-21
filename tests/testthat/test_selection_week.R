test_that("the ESPN deadline belongs to the requested men's challenge", {
    challenge_page <- function(year, deadline) {
        state <- list(page = list(content = list(challenge = list(
            key = sprintf("tournament-challenge-bracket-%s", year),
            propositionLockDate = deadline
        ))))
        paste0("<html><script>window['__CONFIG__']={};window['__project-chui__']=",
            jsonlite::toJSON(state, auto_unbox = TRUE, null = "null"), ";</script></html>")
    }
    scheduled <- as.POSIXct("2027-03-18 12:15:00", tz = "America/New_York")
    milliseconds <- as.numeric(scheduled) * 1000
    expect_identical(parse_espn_bracket_deadline(challenge_page(2027L, milliseconds), 2027L), scheduled)
    expect_null(parse_espn_bracket_deadline(challenge_page(2027L, milliseconds), 2026L))
    expect_null(parse_espn_bracket_deadline("<html><body>Bracket coming soon</body></html>", 2027L))
    expect_error(parse_espn_bracket_deadline(challenge_page(2027L, NULL), 2027L), "no valid bracket deadline")
    expect_error(parse_espn_bracket_deadline(challenge_page(2027L, 1773937440000), 2027L), "does not belong to 2027")
})

test_that("Selection Week previews, retries, and delivers one verified release", {
    root <- withr::local_tempdir()
    config <- default_project_config()
    config$runtime$root <- root
    config$data$team_features_path <- file.path(root, "teams.xlsx")
    config$data$game_results_path <- file.path(root, "games.xlsx")
    config$output$path <- file.path(root, "output")
    publish <- file.path(root, "vault")
    now <- as.POSIXct("2027-03-10 14:00:00", tz = "America/New_York")
    deadline <- as.POSIXct("2027-03-18 12:15:00", tz = "America/New_York")
    commit <- strrep("a", 40)
    source_ready <- FALSE
    locked <- FALSE
    delayed <- FALSE
    open <- 0L
    counts <- c(prepared = 0L, field = 0L, scoreboard = 0L, release = 0L)
    results <- list(
        bracket_year = "2027",
        historical_matchups = tibble::tibble(),
        historical_actual_results = tibble::tibble(),
        current_teams = tibble::tibble(),
        current_play_in_results = tibble::tibble(game_index = integer())
    )
    fake_roster <- tibble::tibble(Year = "2027", Region = "East", Seed = 1L, Team = "Team A")
    testthat::local_mocked_bindings(
        build_dashboard_build_metadata = function(...) list(commit_full = commit),
        prepare_selection_history = function(config, year, state) {
            counts["prepared"] <<- counts["prepared"] + 1L
            state
        },
        read_espn_bracket_deadline = function(year) {
            if (delayed && open == 12L && counts["release"] == 2L) return(NULL)
            deadline
        },
        scrape_tournament_roster = function(year) {
            if (!source_ready) stop(errorCondition("no published contests", class = "tournament_field_unpublished"))
            fake_roster
        },
        update_tournament_data = function(config, ...) {
            counts["field"] <<- counts["field"] + 1L
            writexl::write_xlsx(fake_roster, config$data$team_features_path)
            file.create(config$data$game_results_path)
            list(status = "success")
        },
        refresh_tournament_scoreboard = function(...) {
            counts["scoreboard"] <<- counts["scoreboard"] + 1L
        },
        load_tournament_data = function(...) {
            results$current_play_in_results <- tibble::tibble(game_index = seq_len(open))
            results
        },
        build_tournament_release = function(config, project_root, entry_deadline) {
            counts["release"] <<- counts["release"] + 1L
            expect_identical(entry_deadline, if (open == 12L) deadline)
            annual <- !is.null(entry_deadline)
            for (file in release_deliverable_manifest(entries = 2L, annual_tuning = annual)) {
                path <- file.path(config$output$path, file)
                dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
                writeLines(c("contents", as.character(open)), path)
            }
            record_completed_release(config$output$path, "tournament_sim", 2L, "fixture",
                strrep("a", 40), TRUE, annual_tuning = annual)
            if (locked && open == 12L) now <<- deadline
            picks <- list(matchups = tibble::tibble(round = c(rep("First Four", 12), rep("Round of 64", 63))))
            list(candidates = list(picks, picks),
                total_points_predictions = list(candidate_summaries = tibble::tibble(
                    recommended_tiebreaker_points = c(145, 151))))
        }
    )
    tick <- function() run_selection_week(2027L, config, project_root = root, publish_root = publish,
        clock = function() now)

    expect_identical(tick()$phase, "prepared")
    expect_equal(counts["prepared"], c(prepared = 1))
    now <- as.POSIXct("2027-03-14 22:00:00", tz = "America/New_York")
    expect_identical(tick()$phase, "waiting_for_field")
    expect_equal(counts["release"], c(release = 0))
    source_ready <- TRUE
    preview <- tick()
    expect_identical(preview$phase, "preview")
    expect_true(file.exists(preview$bracket))
    expect_identical(tick()$bracket, preview$bracket)
    expect_equal(counts["release"], c(release = 1))
    expect_equal(counts["field"], c(field = 1))

    now <- as.POSIXct("2027-03-17 23:30:00", tz = "America/New_York")
    open <- 8L
    expect_identical(tick()$phase, "preview")
    expect_equal(counts["release"], c(release = 1))
    expect_false(dir.exists(file.path(publish, "releases")))
    open <- 12L
    delayed <- TRUE
    staged <- tick()
    expect_identical(staged$phase, "staged")
    expect_false(dir.exists(file.path(publish, "releases")))
    delayed <- FALSE
    ready <- tick()
    expect_identical(ready$phase, "ready")
    expect_true(file.exists(ready$bracket))
    expect_true(file.exists(ready$annual_tuning))
    expect_length(list.files(file.path(publish, "releases")), 1L)
    expect_equal(counts["release"], c(release = 2))
    frozen <- readLines(ready$bracket)
    original_counts <- counts
    writeLines("changed upstream", file.path(ready$release$output, "app", "index.html"))
    results$current_teams <- fake_roster
    expect_identical(tick()$release, ready$release)
    expect_identical(counts, original_counts)
    expect_identical(readLines(ready$bracket), frozen)
    results$current_teams <- tibble::tibble()
    now <- deadline + 300
    expect_identical(tick()$bracket, ready$bracket)
    expect_equal(counts["release"], c(release = 2))

    # A crash after publication can leave a staged checkpoint. A later checkout
    # must verify using the delivering commit, even after the deadline.
    write_selection_checkpoint(staged, file.path(root, "selection-week", "2027", "status.json"))
    commit <- strrep("b", 40)
    now <- deadline + 7 * 86400
    recovered <- tick()
    expect_identical(recovered$phase, "ready")
    expect_identical(recovered$source_commit, staged$source_commit)
    expect_identical(readLines(recovered$bracket), frozen)
    expect_identical(counts, original_counts)
    commit <- strrep("a", 40)

    # Simulate a fresh run whose final build crosses the published lock.
    config$runtime$root <- file.path(root, "separate-run")
    publish <- file.path(root, "separate-vault")
    now <- deadline - 60
    locked <- TRUE
    expect_identical(tick()$phase, "missed_deadline")
    expect_false(dir.exists(file.path(publish, "releases")))
    expect_equal(counts["release"], c(release = 3))
})

test_that("an entry lock during Vault staging leaves the destination untouched", {
    root <- withr::local_tempdir()
    output <- file.path(root, "output")
    paths <- release_deliverable_manifest(entries = 2L)
    for (path in file.path(output, paths)) {
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        writeLines("bracket fixture", path)
    }
    record_completed_release(output, "tournament_sim", 2L, "fixture", strrep("1", 40), TRUE)
    state <- list(phase = "staged", source_commit = strrep("1", 40), release = list(
        date = "2027-03-18", output = output, run_id = "fixture", paths = as.list(paths),
        hashes = as.list(release_checksums(output, paths))
    ))
    deadline <- as.POSIXct("2027-03-18 12:00:00", tz = "America/New_York")
    checks <- 0L
    clock <- function() {
        checks <<- checks + 1L
        deadline + c(-10, 1)[checks]
    }
    vault <- file.path(root, "vault")
    expect_error(finish_selection_release(state, list(output = list(path = output)), vault, deadline, clock),
        class = "selection_entry_locked")
    expect_false(dir.exists(project_publish_release_root("2027-03-18", vault)))
    expect_length(list.files(file.path(vault, "releases"), all.files = TRUE, no.. = TRUE), 0L)
})


test_that("a foreign commit cannot publish or impersonate an existing delivery", {
    root <- withr::local_tempdir()
    paths <- release_deliverable_manifest(entries = 2L)
    for (path in file.path(root, paths)) {
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        writeLines("synthetic", path)
    }
    sha <- strrep("a", 40)
    record_completed_release(root, "tournament_sim", 2L, "first", sha, TRUE)
    state <- list(phase = "staged", source_commit = strrep("b", 40), release = list(
        date = "2027-03-18", output = root, run_id = "first", paths = as.list(paths),
        hashes = as.list(release_checksums(root, paths))))
    clock <- function() as.POSIXct("2027-03-18 10:00:00", tz = "UTC")
    deliver <- function(s, vault) finish_selection_release(s, list(output = list(path = root)),
        file.path(root, vault), clock() + 30, clock)
    expect_error(deliver(state, "wrong"), "receipt")
    expect_false(dir.exists(file.path(root, "wrong")))
    valid <- state
    valid$source_commit <- sha
    publish <- publish_release_bundle
    testthat::local_mocked_bindings(publish_release_bundle = function(...) {
        record_completed_release(root, "tournament_sim", 2L, "first", state$source_commit, TRUE)
        publish(...)
    })
    expect_error(deliver(valid, "swapped"), "receipt changed")
    expect_false(dir.exists(file.path(root, "swapped")))
    record_completed_release(root, "tournament_sim", 2L, "first", sha, TRUE)
    testthat::local_mocked_bindings(publish_release_bundle = publish)
    ready <- deliver(valid, "right")
    expect_identical(ready$phase, "ready")
    expect_error(deliver(state, "right"), "does not match")
    manifest <- file.path(dirname(dirname(dirname(ready$bracket))), "release_manifest.txt")
    expect_true(paste0("package_version: ", getNamespaceVersion("mmBayes")) %in% readLines(manifest))
    cat("source_commit: ", sha, "\n", file = manifest, append = TRUE, sep = "")
    expect_error(deliver(ready, "right"), "does not match")
})
