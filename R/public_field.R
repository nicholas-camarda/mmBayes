#' Find the nearest coherent probabilities within publication precision.
#' @keywords internal
reconcile_public_shares <- function(games, shares, half_unit) {
    p <- unlist(shares, use.names = FALSE)
    stopifnot(all(is.finite(p)), all(p >= 0 & p <= 1), half_unit > 0)
    group <- rep(seq_along(shares), lengths(shares))
    eye <- diag(length(p))
    totals <- rowsum(eye, group)
    edges <- list()
    for (i in seq_along(shares)) {
        for (child in c(games$left[i], games$right[i])) {
            if (!child) next
            parent <- which(group == i)[match(games$eligible[[child]], games$eligible[[i]])]
            edges[[length(edges) + 1L]] <- eye[group == child, , drop = FALSE] -
                eye[parent, , drop = FALSE]
        }
    }
    constraints <- rbind(totals, eye, -eye, do.call(rbind, edges))
    bounds <- c(rep(1, nrow(totals)), pmax(0, p - half_unit),
                -pmin(1, p + half_unit), rep(0, sum(lengths(shares[-length(shares)]))))
    fit <- quadprog::solve.QP(eye, p, t(constraints), bounds, meq = nrow(totals))
    result <- pmax(0, fit$solution)
    stopifnot(max(abs(result - p)) <= half_unit + 1e-12)
    out <- unname(split(result, group))
    check_pick_shares(games, out)
    out
}

#' Match ESPN names to the historical tournament workbook.
#' @keywords internal
public_team_names <- function(x) {
    aliases <- c(
        UVA="Virginia", UNC="North Carolina", Miami="Miami (FL)", Cal="California",
        UConn="Connecticut", "Saint Joe's"="Saint Joseph's", Pitt="Pittsburgh",
        "Wichita St."="Wichita State", "AR-Little Rock"="Little Rock",
        "SF Austin"="Stephen F. Austin", FGCU="Florida Gulf Coast",
        "CSU Bakersfield"="Cal State Bakersfield", "Mid Tennessee"="Middle Tennessee",
        FSU="Florida State", URI="Rhode Island", KSU="Kansas State",
        ETSU="East Tennessee State", "N Kentucky"="Northern Kentucky",
        MSM="Mount St. Mary's", OSU="Ohio State", "Loyola-Chicago"="Loyola Chicago",
        UNCG="UNC Greensboro", "CSU Fullerton"="Cal State Fullerton",
        "Abil Christian"="Abilene Christian", "F. Dickinson"="Fairleigh Dickinson",
        UCSB="UC Santa Barbara", "E Washington"="Eastern Washington",
        "J'Ville State"="Jacksonville State", "Texas A&M-CC"="Texas A&M Corpus Christi",
        FAU="Florida Atlantic", McNeese="McNeese State", "S Dakota State"="South Dakota State",
        "Western KY"="Western Kentucky", Grambling="Grambling State",
        "St John's"="Saint John's", "Ole Miss"="Mississippi", Omaha="Nebraska Omaha",
        SIUE="SIU-Edwardsville", "Mount St Marys"="Mount St. Mary's",
        "CA Baptist"="Cal Baptist", "Hawai'i"="Hawaii", "N Dakota State"="North Dakota State",
        "Tennessee State"="Tennessee St.", "Prairie View"="Prairie View A&M", "Long Island"="LIU"
    )
    x <- sub(" St$", " State", x)
    x[x %in% names(aliases)] <- aliases[x[x %in% names(aliases)]]
    x
}

#' Assemble a versioned offline snapshot from the reviewed private exports.
#' @keywords internal
build_public_snapshot <- function(directory) {
    combined <- "espn_pick_shares_combined_2012_2026.csv"
    archive <- "espn_who_picked_whom_2012_2023.csv"
    years <- c(2012:2019, 2021:2026)
    files <- c(combined, archive, file.path("mrchmadness_raw",
        paste0("pred.pop.men.", 2024:2026, ".RData")))
    paths <- file.path(directory, files)
    hashes <- function() vapply(paths, function(path) {
        digest::digest(file = path, algo = "sha256")
    }, character(1), USE.NAMES = FALSE)
    before <- hashes()
    data <- utils::read.csv(paths[1], colClasses = c(capture_utc = "character"))
    old <- utils::read.csv(paths[2], colClasses = c(capture_utc = "character"))
    cols <- c("R64_pct", "R32_pct", "S16_pct", "E8_pct", "F4_pct", "NCG_pct")
    stopifnot(setequal(data$season, years), !anyNA(data$season),
              all(table(data$season) == 64L), !anyDuplicated(data[c("season", "team")]),
              all(vapply(data[cols], is.numeric, logical(1))),
              all(vapply(data[c("team","quality","source","capture_utc","source_url")],
                         function(x) all(nzchar(trimws(x), keepNA = FALSE)), logical(1))))
    historical <- data[data$season <= 2023, ]
    key <- function(x) paste(x$season, x$team)
    stopifnot(nrow(old) == nrow(historical), setequal(key(old), key(historical)))
    old <- old[match(key(historical), key(old)), ]
    stopifnot(all(old[cols] == historical[cols]), all(old$capture_utc == historical$capture_utc),
              all(old$archive_url == historical$source_url))
    for (year in 2024:2026) {
        idx <- which(data$season == year)
        env <- new.env(parent = emptyenv())
        object <- paste0("pred.pop.men.", year)
        stopifnot(identical(load(paths[year - 2021], envir = env), object))
        raw <- env[[object]]
        stopifnot(nrow(raw) == 64L, setequal(raw$name, data$team[idx]))
        full <- as.matrix(raw[match(data$team[idx], raw$name), paste0("round", 1:6)])
        stopifnot(max(abs(as.matrix(data[idx, cols]) / 100 - full)) <= 0.000005 + 1e-12)
        data[idx, cols] <- 100 * full
    }
    rates <- as.matrix(data[cols])
    stopifnot(all(rates >= 0 & rates <= 100), all(rates[, -1] <= rates[, -6]),
              identical(before, hashes()))
    snapshot <- list(version = 1L, inputs = stats::setNames(before, files), data = data)
    temp <- tempfile(tmpdir = directory)
    on.exit(unlink(temp))
    saveRDS(snapshot, temp, compress = FALSE)
    stopifnot(identical(readRDS(temp), snapshot))
    sha <- digest::digest(file = temp, algo = "sha256")
    target <- file.path(directory, paste0("espn-v1-", sha, ".rds"))
    if (!file.exists(target)) stopifnot(file.rename(temp, target))
    stopifnot(identical(digest::digest(file = target, algo = "sha256"), sha))
    target
}

#' Verify the selected snapshot before loading any season.
#' @keywords internal
read_public_field <- function(snapshot, year, games) {
    sha <- digest::digest(file = snapshot, algo = "sha256")
    if (basename(snapshot) != paste0("espn-v1-", sha, ".rds")) stop("Snapshot checksum mismatch")
    bundle <- readRDS(snapshot)
    stopifnot(identical(bundle$version, 1L))
    field <- align_public_field(bundle$data, year, games)
    field$snapshot_sha256 <- sha
    field
}

#' Align a season to a resolved field in simulator order.
#' @keywords internal
align_public_field <- function(data, year, games) {
    stopifnot(length(year) == 1L, is.numeric(year), is.finite(year))
    rows <- data[which(data$season == year), ]
    rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
    cols <- c("R64_pct", "R32_pct", "S16_pct", "E8_pct", "F4_pct", "NCG_pct")
    teams <- public_team_names(rows$team)
    # The 2019 feature sheet uses a space where ESPN and the results use a hyphen.
    games$teams[games$teams == "Gardner Webb"] <- "Gardner-Webb"
    opening <- which(games$round == "First Four")
    finalists <- games$eligible[[length(games$round)]]
    for (i in opening) {
        winner <- games$resolved[[i]]
        entrants <- c(games$left_team[i], games$right_team[i])
        stopifnot(winner > 0, winner %in% entrants, identical(as.integer(games$eligible[[i]]), as.integer(winner)),
                  identical(as.integer(intersect(entrants, finalists)), as.integer(winner)))
    }
    stopifnot(year %in% c(2016:2019, 2021:2026), length(teams) == 64L,
              !anyDuplicated(teams), setequal(teams, games$teams[finalists]),
              length(finalists) == 64L, !anyDuplicated(games$teams),
              length(games$teams) == 64L + length(opening),
              length(games$round) == 63L + length(opening),
              all(tabulate(match(games$round, rounds), nbins = 6) == 2^(5:0)),
              length(unique(rows$quality)) == 1L, all(nzchar(rows$quality, keepNA = FALSE)))
    p <- as.matrix(rows[cols]) / 100
    index <- match(games$teams, teams)
    shares <- lapply(seq_along(games$round), function(i) {
        if (i %in% opening) return(1)
        unname(p[index[games$eligible[[i]]], match(games$round[i], rounds)])
    })
    original <- unlist(shares)
    if (year < 2024) shares <- reconcile_public_shares(games, shares, 0.0005)
    check_pick_shares(games, shares)
    list(shares = shares, quality = unique(rows$quality), season = year,
         max_change_pct = 100 * max(abs(unlist(shares) - original)))
}

#' Reviewed private snapshot for the historical pool comparison
#' @keywords internal
approved_public_snapshot <- function() {
    "b686d4841c26b8f976729c2022829ff6ca5d2ec1954eb3b8e713e3468db9b6d5"
}

#' Detect edits or substitution of the inputs used for a historical verdict.
#' @keywords internal
pool_input_record <- function(study) {
    run <- study$provenance
    object_fingerprint(list(study$public_input, run$types, run$weights, run$app_pair,
                            run$results_fingerprint, run$outcome_streams, study$proposed))
}

#' Construct the reference pairs from the same forecast and approved scoring.
#' @keywords internal
run_public_pool_study <- function(snapshot, year, tree, teams, model, draws,
                                  selection_outcomes, evaluation_outcomes,
                                  selection_seed, evaluation_seed, max_moves = 200L) {
    weights <- default_round_weights()
    games <- flatten_bracket_games(tree, weights)
    stopifnot(identical(unique(as.character(teams$Year)), as.character(year)),
              setequal(teams$Team, games$teams), !anyDuplicated(teams$Team))
    if (!identical(digest::digest(file = snapshot, algo = "sha256"), approved_public_snapshot())) {
        stop_with_message("Unapproved public snapshot")
    }
    field <- read_public_field(snapshot, year, games)
    stopifnot(identical(field$snapshot_sha256, approved_public_snapshot()))
    for (outcomes in list(selection_outcomes, evaluation_outcomes)) {
        if (!identical(outcome_stream(outcomes)$field, object_fingerprint(games))) {
            stop_with_message("Tournament stream does not match the scored forecast")
        }
    }
    original <- choose_pool_entries(tree, teams, n_entries = 2L, champion_margin = 1)$picks
    app <- choose_entry_set(tree, original, split(teams, teams$Team), model, draws, weights)
    pairs <- list(v1 = lapply(original, function(x) picks_to_vector(games, x)),
                  current_app = app$vectors, public_favorites = public_favorite_pair(games, field$shares))
    result <- run_pool_study(games, selection_outcomes, evaluation_outcomes,
        types = pool_person_types(games, field$shares), strategies = pairs, baseline = "current_app",
        selection_seed = selection_seed, evaluation_seed = evaluation_seed, max_moves = max_moves)
    result$public_input <- field[c("season", "quality", "max_change_pct", "snapshot_sha256")]
    result$provenance$weights <- games$weight
    result$provenance$app_pair <- app$vectors
    result$provenance$input_record <- pool_input_record(result)
    result
}
