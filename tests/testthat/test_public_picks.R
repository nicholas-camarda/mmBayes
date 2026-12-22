# A synthetic ESPN challenge and pick feed for a fixture field. Each later round
# keeps the same teams and halves their chances toward the better seed.
pick_deadline <- as.POSIXct("2027-03-18 16:15:00", tz = "UTC")
fixture_field <- function(year = 2027) {
    teams <- current_fixture_teams(year)
    opening <- teams %>%
        dplyr::group_by(Region, Seed) %>%
        dplyr::filter(dplyr::n() == 2L) %>%
        dplyr::summarise(teamA = min(Team), teamB = max(Team), .groups = "drop") %>%
        dplyr::mutate(winner = teamB, region = "First Four", round = "First Four", game_index = dplyr::row_number())
    list(teams = teams, opening = opening)
}
fixture_challenge <- function() {
    list(id = 301L, key = "tournament-challenge-bracket-2027",
        propositionLockDate = as.numeric(pick_deadline) * 1000,
        settings = list(regionNames = list(`1` = "EAST", `2` = "SOUTH", `3` = "WEST", `4` = "MIDWEST")))
}
fixture_feed <- function(field, listed = "teamA") {
    slots <- field$teams %>%
        dplyr::filter(!Team %in% unlist(field$opening[setdiff(c("teamA", "teamB"), listed)])) %>%
        dplyr::mutate(id = match(Region, c("East", "South", "West", "Midwest")),
            position = match(Seed, standard_bracket_order())) %>%
        dplyr::arrange(id, position)
    stopifnot(nrow(slots) == 64L)
    weight <- 1 / slots$Seed
    share <- rep(1, 64)
    lapply(1:6, function(round) {
        group <- (seq_len(64) - 1L) %/% 2^round
        share <<- share * weight / stats::ave(share * weight, group, FUN = sum)
        lapply(split(seq_len(64), group), function(rows) {
            list(scoringPeriodId = round, lockDate = as.numeric(pick_deadline) * 1000,
                possibleOutcomes = lapply(rows, function(i) {
                    list(name = slots$Team[[i]], regionId = slots$id[[i]], regionSeed = slots$Seed[[i]],
                        choiceCounters = list(list(count = round(1e6 * share[[i]]), percentage = share[[i]])))
                }))
        })
    })
}
fixture_capture <- function(field = fixture_field(), at = pick_deadline - 3600, ...) {
    parse_public_picks(fixture_challenge(), fixture_feed(field, ...), 2027L, at)
}

test_that("ESPN picks are read by region and seed and rejected when anything is off", {
    field <- fixture_field()
    feed <- fixture_feed(field)
    capture <- fixture_capture(field)
    expect_equal(nrow(capture$slots), 64L)
    expect_equal(unname(colSums(capture$slots[paste0("round_", 1:6)])), 2^(5:0))
    expect_equal(capture$lock, pick_deadline)
    expect_silent(check_public_slots(capture, field$teams))
    rejects <- function(change, message) {
        altered <- list(challenge = fixture_challenge(), rounds = feed)
        altered <- change(altered)
        expect_error(parse_public_picks(altered$challenge, altered$rounds, 2027L, pick_deadline), message)
    }
    rejects(function(x) { x$rounds[[4]] <- x$rounds[[4]][-1]; x }, "round 4 is incomplete")
    rejects(function(x) { x$rounds <- x$rounds[1:5]; x }, "format changed")
    rejects(function(x) { x$challenge$settings$regionNames[[1]] <- "NORTH"; x }, "format changed")
    rejects(function(x) { x$rounds[[2]][[1]]$possibleOutcomes[[1]]$choiceCounters[[1]]$percentage <- 0.99; x }, "does not add up")
    rejects(function(x) { x$rounds[[2]][[1]]$possibleOutcomes[[1]]$choiceCounters <- list(); x }, "unreadable team")
    rejects(function(x) { x$rounds[[6]][[1]]$possibleOutcomes[[1]]$name <- "Someone else"; x }, "lists different teams")
    rejects(function(x) { x$rounds[[3]][[1]]$lockDate <- 1; x }, "different round or lock")
    rejects(function(x) { x$rounds[[1]][[1]]$scoringPeriodId <- 2; x }, "different round or lock")
    rejects(function(x) {
        for (i in 1:2) x$rounds[[1]][[1]]$possibleOutcomes[[i]]$choiceCounters[[1]]$count <- 10
        x
    }, "too few brackets")
})

test_that("the official field accepts one odd nickname and rejects swapped regions", {
    field <- fixture_field()
    capture <- fixture_capture(field)
    renamed <- capture
    renamed$slots$team[renamed$slots$region == "East" & renamed$slots$seed == 2L] <- "A Nickname"
    expect_error(check_public_slots(renamed, field$teams), NA)
    swapped <- capture
    swapped$slots$region <- c(East = "West", West = "East", South = "South", Midwest = "Midwest")[capture$slots$region]
    expect_error(check_public_slots(swapped, field$teams), "do not match the official field")
    expect_error(check_public_slots(capture, field$teams[field$teams$Region != "East", ]), "do not match")
})

test_that("Opening Round slots pass their picks to the winner in a 76-team field", {
    local_fake_model()
    testthat::local_mocked_bindings(final_four_pairings = function() {
        tibble::tibble(Year = "2027", game1_a = "East", game1_b = "West", game2_a = "South", game2_b = "Midwest")
    })
    field <- fixture_field()
    weights <- default_round_weights()
    games <- function(opening) {
        flatten_bracket_games(prepare_pool_tree(field$teams, list(engine = "fake"), 10, opening, weights)$tree, weights)
    }
    # ESPN still lists the first team of each pair, while the second one won.
    capture <- fixture_capture(field, listed = "teamA")
    resolved <- games(field$opening)
    shares <- live_public_shares(capture, field$teams, resolved)
    expect_silent(check_pick_shares(resolved, shares))
    slot <- field$opening[1, ]
    first <- which(resolved$round == "Round of 64" &
        vapply(resolved$eligible, function(team) match(slot$winner, resolved$teams) %in% team, logical(1)))
    expect_equal(shares[[first]][match(match(slot$winner, resolved$teams), resolved$eligible[[first]])],
        capture$slots$round_1[capture$slots$region == slot$Region & capture$slots$seed == slot$Seed])
    expect_error(live_public_shares(capture, field$teams, games(field$opening[-1, ])), "every Opening Round winner")
    # Rounds read seconds apart may disagree slightly, never by a whole point.
    drift <- function(by) {
        moved <- capture
        champion <- which.max(moved$slots$round_6)
        title <- moved$slots$round_5[champion] + by
        moved$slots$round_6[-champion] <- moved$slots$round_6[-champion] * (1 - title) / (1 - moved$slots$round_6[champion])
        moved$slots$round_6[champion] <- title
        moved
    }
    expect_silent(check_pick_shares(resolved, live_public_shares(drift(0.0005), field$teams, resolved)))
    expect_error(live_public_shares(drift(0.01), field$teams, resolved))
})

# An official release that is already verified, as the pool step finds it.
ready_release <- function(env = parent.frame()) {
    root <- withr::local_tempdir(.local_envir = env)
    config <- default_project_config()
    config$runtime$root <- root
    config$data$team_features_path <- file.path(root, "teams.xlsx")
    config$output$path <- file.path(root, "output")
    writexl::write_xlsx(fixture_field()$teams, config$data$team_features_path)
    run_root <- file.path(root, "selection-week", 2027)
    vault <- file.path(root, "vault")
    app <- file.path(project_publish_release_root("2027-03-17", vault), "deliverables", "app")
    staged <- file.path(run_root, "entry")
    for (path in c(app, staged)) dir.create(path, recursive = TRUE)
    writeLines("window.__MMBAYES_PAYLOADS__ = {\"bracket\":{\"official\":true}};", file.path(app, "dashboard_payloads.js"))
    writeLines("app", file.path(app, "index.html"))
    saveRDS(list(output = list(log_path = "logs/run-1.log")), file.path(staged, "tournament_sim.rds"))
    list(config = config, vault = vault, app = app, run_root = run_root, set = function(phase) {
        write_selection_checkpoint(list(year = 2027L, phase = phase, deadline = "2027-03-18T16:15:00Z",
            bracket = file.path(app, "index.html"),
            release = list(date = "2027-03-17", output = staged, run_id = "run-1")), file.path(run_root, "status.json"))
    })
}

test_that("the pool step keeps the last good picks, retries and never touches the official release", {
    release <- ready_release()
    now <- pick_deadline - 40 * 3600
    outage <- FALSE
    reads <- 0L
    broken_build <- FALSE
    collect <- function(year, clock) {
        reads <<- reads + 1L
        if (outage) stop("ESPN is unavailable")
        fixture_capture(at = clock())
    }
    built_from <- NULL
    testthat::local_mocked_bindings(
        write_picks_page = function(payloads, path) writeLines(names(payloads$bracket), path),
        add_live_pool_options = function(results, capture, payloads) {
            if (broken_build) stop("simulated crash")
            built_from <<- capture$captured_at
            payloads$bracket$pool <- TRUE
            payloads
        })
    run <- function() run_pool_release(2027, release$config, release$vault, function() now, collect)
    expect_identical(run()$phase, "inactive")
    official <- function() tools::md5sum(list.files(release$app, full.names = TRUE))
    before <- official()

    release$set("preview")
    outage <- TRUE
    status <- run()
    expect_identical(status$phase, "no_picks")
    expect_match(status$detail, "ESPN is unavailable")
    outage <- FALSE
    expect_identical(run()$phase, "collecting")
    good <- now
    # Fresh picks are not read again for an hour. A later outage keeps the good copy.
    now <- now + 600
    run()
    expect_identical(reads, 2L)
    now <- now + 3600
    outage <- TRUE
    expect_identical(run()$phase, "collecting")
    expect_equal(readRDS(file.path(release$run_root, "public-picks.rds"))$captured_at, good)

    release$set("ready")
    broken_build <- TRUE
    expect_identical(run()$phase, "needs_attention")
    pool_app <- file.path(project_publish_release_root("2027-03-17", release$vault), "pool", "app")
    expect_false(dir.exists(pool_app))
    expect_identical(readLines(file.path(dirname(dirname(pool_app)), "picks.html")), "official")
    broken_build <- FALSE
    status <- run()
    expect_identical(status$phase, "ready")
    expect_equal(built_from, good)
    expect_true(read_archived_dashboard(pool_app)$bracket$pool)
    expect_identical(readLines(status$picks), c("official", "pool"))
    expect_identical(official(), before)
    # A finished pool release is left alone, even after lock.
    done <- reads
    now <- pick_deadline + 60
    expect_identical(run()$phase, "ready")
    expect_identical(reads, done)
})

test_that("the pool step refuses late, mismatched or foreign inputs", {
    release <- ready_release()
    release$set("ready")
    now <- pick_deadline - 1800
    capture <- fixture_capture(at = now)
    built <- 0L
    testthat::local_mocked_bindings(
        write_picks_page = function(payloads, path) file.create(path),
        add_live_pool_options = function(results, capture, payloads) {
            built <<- built + 1L
            now <<- pick_deadline
            payloads
        })
    run <- function(found) run_pool_release(2027, release$config, release$vault, function() now, function(...) found)
    wrong_lock <- capture
    wrong_lock$lock <- pick_deadline + 3600
    expect_match(run(wrong_lock)$detail, "lock time does not match")
    late <- capture
    late$captured_at <- pick_deadline
    expect_match(run(late)$detail, "lock time does not match")
    other <- capture
    other$slots$region <- rev(other$slots$region)
    expect_match(run(other)$detail, "do not match the official field")
    expect_match(run(NULL)$detail, "has not published")
    expect_false(file.exists(file.path(release$run_root, "public-picks.rds")))
    # Entries lock while the brackets are being chosen.
    expect_identical(run(capture)$phase, "missed")
    expect_identical(built, 1L)
    expect_false(dir.exists(file.path(project_publish_release_root("2027-03-17", release$vault), "pool")))

    now <- pick_deadline - 1800
    saveRDS(list(output = list(log_path = "logs/other-run.log")), file.path(release$run_root, "entry", "tournament_sim.rds"))
    status <- run(capture)
    expect_identical(status$phase, "needs_attention")
    expect_match(status$detail, "does not belong to the official release")
    now <- pick_deadline + 1
    expect_identical(run(capture)$phase, "missed")
    release$config$pool$entries <- 3L
    expect_identical(run(capture)$phase, "inactive")
})

test_that("live picks add legal pool pairs and a phone page to a copy of the dashboard", {
    local_fake_model()
    simulate <- simulate_study_outcomes
    testthat::local_mocked_bindings(
        final_four_pairings = function() {
            tibble::tibble(Year = "2027", game1_a = "East", game1_b = "West", game2_a = "South", game2_b = "Midwest")
        },
        simulate_study_outcomes = function(games, teams, model, draws, n_sims, seed, posterior_seed) {
            simulate(games, teams, model, draws, 40L, seed, posterior_seed)
        },
        calculate_win_probabilities = function(...) list(draws = seq(0.4, 0.6, length.out = 10)))
    field <- fixture_field()
    weights <- default_round_weights()
    prepared <- prepare_pool_tree(field$teams, list(engine = "fake"), 10, field$opening, weights)
    games <- flatten_bracket_games(prepared$tree, weights)
    scored <- games$round != "First Four"
    official <- lapply(choose_pool_entries(prepared$tree, field$teams, n_entries = 2L, champion_margin = 1)$picks,
        function(picks) picks_to_vector(games, picks))
    finals <- expand.grid(a = games$teams, b = games$teams, stringsAsFactors = FALSE)
    payloads <- list(bracket = list(builder = list(year = 2027L,
        title_tiebreakers = purrr::pmap(finals, function(a, b) list(a = a, b = b, winner_score = 71L, runner_up_score = 66L))[
            finals$a < finals$b],
        entry_sets = list(games = as.list(games$id[scored]),
            entries = lapply(official, function(pick) list(picks = as.list(games$teams[pick[scored]])))))))
    results <- list(data = list(current_teams = field$teams, current_play_in_results = field$opening),
        model = list(engine = "fake"), draws_budget = 10)
    capture <- fixture_capture(field)
    added <- add_live_pool_options(results, capture, payloads)
    sets <- added$bracket$builder$entry_sets
    expect_named(sets$pool_pairs, c("10", "50", "500"))
    for (pair in sets$pool_pairs) for (picks in pair) {
        vector <- games$resolved
        vector[scored] <- match(picks, games$teams)
        expect_true(bracket_is_legal(games, vector))
    }
    expect_identical(sets$pool_evidence$captured_at, "2027-03-18T15:15:00Z")
    expect_identical(sets$entries, payloads$bracket$builder$entry_sets$entries)

    page <- withr::local_tempfile(fileext = ".html")
    write_picks_page(payloads, page)
    expect_match(paste(readLines(page), collapse = ""), "Pool strategies</h2><p>Not available yet")
    write_picks_page(added, page)
    text <- paste(readLines(page), collapse = "")
    expect_match(text, "ESPN picks as of Thu Mar 18, 11:15 AM ET", fixed = TRUE)
    expect_identical(lengths(regmatches(text, gregexpr("<details>", text))), 8L)
    champion <- games$teams[official[[1]][length(games$round)]]
    expect_match(text, paste("Bracket 1:", champion), fixed = TRUE)
    expect_match(text, paste(champion, "71, "), fixed = TRUE)
    first <- strsplit(text, "</details>", fixed = TRUE)[[1]][[1]]
    headings <- regmatches(first, gregexpr("<b>[A-Z][a-z]+, [^<]+", first))[[1]]
    expect_length(headings, 18L)
    expect_identical(headings[c(1, 17, 18)], c("<b>East, Round of 64", "<b>National, Final Four", "<b>National, Championship"))

    payloads$bracket$builder$entry_sets$entries[[1]]$picks[[63]] <- "Nobody"
    expect_error(add_live_pool_options(results, capture, payloads), "could not be read back")
})
