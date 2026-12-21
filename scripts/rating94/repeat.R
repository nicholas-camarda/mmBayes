#' Keep production start ordering, move schedule, stopping and tie rules.
#' Specialize only the unweighted two-entry move for integer points.
fast_pair <- function(games,outcomes,starts) {
    stopifnot(is.integer(outcomes), nrow(outcomes)==4000, all(games$weight==as.integer(games$weight)),
              all(lengths(starts)==2))
    search <- search_entry_set
    local_move <- function(games,hits,pick,score,others_max,weights=NULL) {
        stopifnot(is.null(weights))
        candidate <- move94(outcomes,pick,as.integer(score),as.integer(others_max),
                            games$eligible,games$parent,games$leaf_game,as.integer(games$weight))
        new <- score_picks_on_outcomes(games,outcomes,candidate)
        list(gain=mean(pmax(new,others_max)-pmax(score,others_max)),pick=candidate,score=new)
    }
    environment(search) <- list2env(list(best_set_move=local_move),parent=environment(search))
    search(games,outcomes,starts)
}

#' Resample entire strength vectors and play each path with fresh game uniforms.
simulate94 <- function(games,eta,seed) {
    set.seed(seed)
    z <- eta[sample.int(nrow(eta),4000,replace=TRUE),games$teams]
    out <- matrix(0L,nrow(z),length(games$round))
    rows <- seq_len(nrow(z))
    for (g in seq_along(games$round)) {
        if (games$resolved[g]>0) {
            out[,g] <- games$resolved[g]
            next
        }
        a <- if(games$left[g]) out[,games$left[g]] else rep(games$left_team[g],length(rows))
        b <- if(games$right[g]) out[,games$right[g]] else rep(games$right_team[g],length(rows))
        p <- plogis(z[cbind(rows,a)]-z[cbind(rows,b)])
        out[,g] <- ifelse(runif(length(rows))<p,a,b)
        stopifnot(all(out[,g] %in% games$eligible[[g]]))
    }
    out
}
