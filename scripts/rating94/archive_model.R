#' Fit the existing possession-weighted offense and defense model to paired games.
archive_rating <- function(g, field_id, cutoff, adjust_ot=FALSE) {
    stopifnot(nrow(g)>0, all(as.Date(g$date)<=cutoff), all(g$ws>g$ls),
        all(g$w!=g$l), !anyDuplicated(g[c("date","w","l")]),
        all(g$location %in% -1:1), !anyDuplicated(field_id),
        all(is.finite(g$poss)), all(abs(g$poss-(g$WFGA+g$LFGA-g$WOR-g$LOR+
            g$WTO+g$LTO+.475*(g$WFTA+g$LFTA))/2)<1e-8))
    g <- g[if (adjust_ot) valid_pace(g$poss,g$ot) else g$poss>=40 & g$poss<=110,]
    first <- c(g$w,g$l)
    second <- c(g$l,g$w)
    ids <- sort(unique(first))
    at <- match(field_id,ids)
    stopifnot(!anyNA(at))
    fit <- fit_additive_team_effects(100*c(g$ws,g$ls)/rep(g$poss,2),
        match(first,ids),match(second,ids),length(ids),c(g$location,-g$location),rep(g$poss,2))
    result <- 11.5*log((fit$mu+fit$a[at])/(fit$mu+fit$b[at]))
    stopifnot(all(is.finite(result)))
    result
}

#' Screen regulation-equivalent pace while keeping complete game counts.
valid_pace <- function(poss, ot) {
    stopifnot(length(poss)==length(ot), all(is.finite(poss)), all(is.finite(ot)),
        all(ot>=0 & ot==floor(ot)))
    pace <- poss*40/(40+5*ot)
    pace>=40 & pace<=110
}
