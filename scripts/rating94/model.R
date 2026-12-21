#' Gaussian regression with a flat global effect, scale prior 1/sigma^2,
#' and exchangeable team effects with variance sigma^2 / precision.
draw_effects <- function(x, y, w, n, precision, replicate_games = FALSE) {
    design <- x * sqrt(w)
    response <- y * sqrt(w)
    p <- ncol(x)
    r <- chol(crossprod(design) + diag(c(0, rep(precision, p - 1))))
    z <- forwardsolve(t(r), crossprod(design, response))
    scale <- sqrt((sum(response^2) - sum(z^2)) / rchisq(n, length(y) - 1))
    coefficients <- t(backsolve(r, outer(as.vector(z), rep(1, n)) +
        sweep(matrix(rnorm(n*p), p), 2, scale, "*")))
    if (!replicate_games) return(coefficients)
    noise <- matrix(rnorm(n*length(w)),nrow=length(w))
    x %*% t(coefficients) + sweep(noise/sqrt(w),2,scale,"*")
}

#' Split paired efficiencies into game average and half-margin.
#' This allows correlated scores and counts each game once.
rating_draws <- function(g, id, n, precision = 4) {
    g <- g[is.finite(g$poss) & g$poss >= 40 & g$poss <= 110, ]
    stopifnot(nrow(g) > 0, all(table(g$game_id) == 2), precision > 0)
    a <- g[g$team_id < g$opponent_team_id, ]
    b <- g[g$team_id > g$opponent_team_id, ]
    b <- b[match(a$game_id, b$game_id), ]
    stopifnot(nrow(a)*2 == nrow(g), all(a$team_id == b$opponent_team_id),
        all(b$team_id == a$opponent_team_id), all(a$poss == b$poss),
        all(a$location == -b$location), all(a$opponent_team_score == b$team_score),
        all(b$opponent_team_score == a$team_score))
    ids <- sort(unique(g$team_id))
    i <- match(id, ids)
    stopifnot(!anyNA(i), !anyDuplicated(i))
    left <- diag(length(ids))[match(a$team_id, ids), , drop = FALSE]
    right <- diag(length(ids))[match(b$team_id, ids), , drop = FALSE]
    # Rank of incidence matrix is teams minus schedule components.
    components <- length(ids) - qr(crossprod(left-right), tol = 1e-8)$rank
    if (components != 1) stop("Disconnected schedule")
    w <- a$poss / mean(a$poss)
    avg <- draw_effects(cbind(1, left+right), 50*(a$team_score+b$team_score)/a$poss, w, n, precision)
    gap <- draw_effects(cbind(a$location, left-right), 50*(a$team_score-b$team_score)/a$poss, w, n, precision)
    center <- avg[,1] + avg[,1+i,drop=FALSE] - rowMeans(avg[,-1])
    # Recenter average effects preserving fitted game totals.
    center <- center + 2*rowMeans(avg[,-1])
    strength <- gap[,1+i,drop=FALSE] - rowMeans(gap[,-1])
    stopifnot(all(center > abs(strength)))
    cross <- a$home_conference_id != a$away_conference_id
    links <- table(c(a$home_conference_id[cross], a$away_conference_id[cross]))
    colnames(center) <- as.character(id)
    list(joint = 11.5*log((center+strength)/(center-strength)),
        audit = data.frame(games = nrow(a), teams = length(ids), components,
            cross = sum(cross, na.rm=TRUE), unknown = sum(is.na(cross)),
            min_links = min(links)))
}

#' Break dependence across teams while retaining all marginal samples.
independent_draws <- function(joint) apply(joint, 2, sample)

#' Integrate a season's entire observed main bracket over shared rating draws.
season_likelihood <- function(d, grid) {
    vapply(grid, function(s) {
        ll <- rowSums(plogis(s*d, log.p = TRUE))
        max(ll) + log(mean(exp(ll-max(ll))))
    }, numeric(1))
}

#' Draw a single slope per tournament using earlier seasons only.
slope_draws <- function(history, grid, n) {
    scale <- sqrt(mean(unlist(lapply(history, function(h) h$mean_gap2))))
    logp <- Reduce("+", lapply(history, function(h) h$ll)) + dnorm(grid*scale, 0, 1.5, log=TRUE)
    p <- exp(logp-max(logp))
    p <- p/sum(p)
    stopifnot(max(p[c(1,length(p))]) < 1e-7)
    grid[findInterval(runif(n), c(0,cumsum(p)))]
}

#' Propagate probabilities exactly within each posterior draw and play one
#' independent outcome per draw for the entry optimizer.
play_tree <- function(node, eta, opening) {
    n <- nrow(eta)
    if (node$type == "slot") {
        team <- node$teams
        if (length(team) > 1) {
            team <- intersect(team, opening)
            stopifnot(length(team) == 1)
            node$resolved_winner <- team
        }
        node$sim <- rep(team, n)
        p <- matrix(1, n, 1, dimnames = list(NULL, team))
    } else {
        a <- play_tree(node$left, eta, opening)
        b <- play_tree(node$right, eta, opening)
        left <- if (!is.null(a$resolved_winner)) a$resolved_winner else colnames(a$win_draws)
        right <- if (!is.null(b$resolved_winner)) b$resolved_winner else colnames(b$win_draws)
        p <- matrix(0, n, length(left)+length(right), dimnames = list(NULL,c(left,right)))
        for (i in left) for (j in right) {
            meet <- a$win_draws[,i]*b$win_draws[,j]
            win <- meet*plogis(eta[,i]-eta[,j])
            p[,i] <- p[,i]+win
            p[,j] <- p[,j]+(meet-win)
        }
        rows <- seq_len(n)
        prob <- plogis(eta[cbind(rows,match(a$sim,colnames(eta)))] -
                       eta[cbind(rows,match(b$sim,colnames(eta)))])
        node$sim <- ifelse(runif(n) < prob, a$sim, b$sim)
        node$left <- a
        node$right <- b
    }
    stopifnot(all(abs(rowSums(p)-1) < 1e-10), all(node$sim %in% colnames(p)))
    node$win_draws <- p
    node$win_prob <- colMeans(p)
    if (!is.null(node$resolved_winner)) {
        node$win_draws <- matrix(as.numeric(node$teams == node$resolved_winner), n, 2, byrow=TRUE, dimnames=list(NULL,node$teams))
        node$win_prob <- colMeans(node$win_draws)
    }
    node
}

#' Align the one known workbook spelling difference with results before matching.
replay_names <- function(field) {
    field[field == "Gardner Webb"] <- "Gardner-Webb"
    stopifnot(!anyDuplicated(field), !anyNA(field))
    field
}

#' Verify the saved ID-to-field association independently from the cutoff games.
check_field <- function(x, year) {
    cutoff <- ratings_cutoff_date(as.integer(year))
    stopifnot(all(x$g$game_date <= cutoff), all(x$field$Year == year),
        length(x$id)==nrow(x$field), !anyDuplicated(x$id))
    rat <- compute_team_ratings(x$g, cutoff, espn_conference_names())
    ix <- match(x$id, rat$espn_team_id)
    stopifnot(!anyNA(ix),
        all(normalize_team_key(rat$Team[ix]) == normalize_team_key(x$field$Team)),
        max(abs(qlogis(rat$Barthag[ix])-x$field$barthag_logit)) < 1e-7)
}

#' Map posterior columns by team identifier, rejecting missing or extra IDs.
align_draws <- function(joint, id) {
    stopifnot(!anyNA(id), !anyDuplicated(id), !anyDuplicated(colnames(joint)),
        setequal(colnames(joint), as.character(id)))
    joint[,as.character(id),drop=FALSE]
}
