# Offline preview only. Arguments are replay RDS, study RDS and local JSON destinations for changes and results.
pkgload::load_all(".", quiet = TRUE)
args <- commandArgs(TRUE)
x <- readRDS(args[1])
s <- readRDS(args[2])$study
g <- x$g
stream <- s$provenance$outcome_streams$evaluation
y <- simulate_study_outcomes(g, x$byname, x$model, x$draws, stream$rows,
    stream$seed, posterior_seed = stream$posterior_seed)
stopifnot(identical(outcome_stream(y)$fingerprint, stream$fingerprint))
sizes <- c(small = 10L, medium = 50L, large = 500L)
m <- approved_pool_scenarios()$main
opp <- simulate_opponent_scores(g, y, s$provenance$types, m$mix, 499L,
    reuse = m$reuse, seed = 202604L)
fields <- nested_pool_fields(opp, sizes)
base <- x$app$vectors
out <- list()
for (key in names(sizes)) {
    pair <- s$proposed[[key]]
    field <- fields[[key]]
    credit <- function(p) summary_credit(pool_entry_scores(g, y, p), field)
    current <- credit(pair)
    for (strategy_name in c("current_app", "proposed")) {
        z <- if (strategy_name == "proposed") current else credit(base)
        ref <- subset(s$results, scenario == "main" & people == sizes[[key]] & strategy == strategy_name)
        stopifnot(nrow(ref) == 1, abs(mean(z) - ref$credit) < 1e-12,
            abs(sd(z) / sqrt(length(z)) - ref$credit_se) < 1e-12)
    }
    slots <- lapply(1:2, function(i) which(pair[[i]] != base[[i]] & g$round != "First Four"))
    n <- sum(lengths(slots))
    for (i in 1:2) for (j in slots[[i]]) {
        test <- pair
        test[[i]][j] <- base[[i]][j]
        v <- test[[i]]
        side <- function(idx, team) if (idx > 0L) v[idx] else team
        invalid <- which(vapply(seq_along(v), function(k) {
            g$round[k] != "First Four" && !v[k] %in% c(side(g$left[k], g$left_team[k]),
                side(g$right[k], g$right_team[k]))
        }, logical(1)))
        idx <- c(v[j], pair[[i]][j])
        a <- g$teams[idx[1]]
        b <- g$teams[idx[2]]
        at <- match(idx, g$eligible[[j]])
        stopifnot(!anyNA(at))
        row <- list(size = sizes[[key]], entry = i, id = g$id[j], back = a, pick = b,
            other = g$teams[pair[[3-i]][j]], model = g$win_prob[[j]][at],
            public = s$provenance$types$public[[j]][at], linked = as.list(g$id[invalid]))
        if (!length(invalid)) {
            z <- credit(test)
            delta <- current - z
            ci <- empirical_bernstein_interval(delta, 0.05 / (2 * n))
            draws <- calculate_win_probabilities(x$byname[[b]], x$byname[[a]],
                g$round[j], x$model, x$draws, deterministic = TRUE)$draws
            row$effect <- list(keep = mean(current), revert = mean(z), gain = mean(delta),
                lo = ci[1], hi = ci[2], better = sum(delta > 0), worse = sum(delta < 0),
                equal = sum(delta == 0), mean = mean(draws), interval = unname(quantile(draws, c(.05,.95))),
                bins = hist(draws, breaks = 28, plot = FALSE)[c("breaks","counts")])
        }
        out[[length(out)+1]] <- row
    }
    message(key, " verified")
}
jsonlite::write_json(out, args[3], auto_unbox = TRUE, digits = 12)
if (length(args) >= 4) {
    jsonlite::write_json(subset(s$results, scenario == "main"), args[4], digits = 12)
}
