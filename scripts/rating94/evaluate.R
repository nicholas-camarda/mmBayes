#' Evaluate team advancement and best realized score, masking unplayed slots.
evaluate <- function(x, year, eta, opening, seeds=NULL, verify=FALSE) {
    tree <- play_tree(build_bracket_tree(x$field, year), eta, opening$winner)
    tree <- annotate_best_values(tree, weights)
    games <- flatten_bracket_games(tree, weights)
    outcomes <- vapply(games$node, function(node) match(node$sim,games$teams),integer(nrow(eta)))
    baseline <- choose_pool_entries(tree,x$field)$picks
    starts <- entry_set_starts(tree,games,lapply(baseline,function(p) picks_to_vector(games,p)),2L)
    fits <- if (is.null(seeds)) list(search_entry_set(games,outcomes,starts)) else
        lapply(seeds,function(seed) {
            sim <- simulate94(games,eta,seed)
            fit <- fast_pair(games,sim,starts)
            if (verify && seed==seeds[1]) {
                reference <- search_entry_set(games,sim,starts)
                stopifnot(isTRUE(all.equal(fit,reference,check.attributes=FALSE,tolerance=1e-12)))
            }
            fit
        })
    stopifnot(all(vapply(fits,function(f) all(f$starts$converged),logical(1))))
    actual <- filter(x$actual, round != "First Four")
    played <- match(paste(actual$region,actual$round,actual$game_index,sep="|"),games$id)
    stopifnot(!anyNA(played), !anyDuplicated(played))
    rows <- lapply(seq_along(played),function(k) {
        g <- played[k]
        p <- games$node[[g]]$win_prob
        stopifnot(all(c(actual$teamA[k],actual$teamB[k]) %in% names(p)))
        data.frame(round=games$round[g],team=names(p),p=unname(p), y=as.integer(names(p)==actual$winner[k]))
    })
    best <- vapply(fits,function(fit) max(vapply(fit$set,function(pick)
        sum(games$weight[played]*(games$teams[pick[played]] == actual$winner)),numeric(1))),numeric(1))
    list(rows=bind_rows(rows),best=best, picks=lapply(fits[[1]]$set,function(pick) games$teams[pick]))
}
