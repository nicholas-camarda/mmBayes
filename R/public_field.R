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

#' Read one resolved 64-team field for the research simulator.
#' @keywords internal
read_public_field <- function(directory, year, games) {
    data <- read.csv(file.path(directory, "espn_pick_shares_combined_2012_2026.csv"))
    rows <- data[which(data$season == year), ]
    rounds <- c("Round of 64", "Round of 32", "Sweet 16", "Elite 8", "Final Four", "Championship")
    cols <- c("R64_pct", "R32_pct", "S16_pct", "E8_pct", "F4_pct", "NCG_pct")
    teams <- public_team_names(rows$team)
    stopifnot(year %in% c(2016:2019, 2021:2026), length(teams) == 64L,
              !anyDuplicated(teams), setequal(teams, games$teams), length(games$teams) == 64L,
              length(games$round) == 63L, all(games$round %in% rounds),
              length(unique(rows$quality)) == 1L, all(nzchar(rows$quality, keepNA = FALSE)))
    p <- as.matrix(rows[cols]) / 100
    if (year >= 2024) {
        env <- new.env(parent = emptyenv())
        key <- paste0("pred.pop.men.", year)
        stopifnot(identical(load(file.path(directory, "mrchmadness_raw", paste0(key, ".RData")),
                                 envir = env), key))
        raw <- env[[key]]
        stopifnot(nrow(raw) == 64L, setequal(raw$name, rows$team))
        full <- as.matrix(raw[match(rows$team, raw$name), paste0("round", 1:6)])
        stopifnot(max(abs(p - full)) <= 0.000005 + 1e-12)
        p <- full
    }
    index <- match(games$teams, teams)
    shares <- lapply(seq_along(games$round), function(i) {
        p[index[games$eligible[[i]]], match(games$round[i], rounds)]
    })
    original <- unlist(shares)
    if (year < 2024) shares <- reconcile_public_shares(games, shares, 0.0005)
    check_pick_shares(games, shares)
    list(shares = shares, quality = unique(rows$quality), season = year,
         max_change_pct = 100 * max(abs(unlist(shares) - original)))
}

#' Run the paired study with observed pick rates and retain source quality.
#' @keywords internal
run_public_pool_study <- function(directory, year, games, ...) {
    field <- read_public_field(directory, year, games)
    result <- run_pool_study(games = games, types = pool_person_types(games, field$shares), ...)
    result$public_input <- field[c("season", "quality", "max_change_pct")]
    result
}
