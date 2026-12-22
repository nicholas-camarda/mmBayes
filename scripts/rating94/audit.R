#' Count conflicting keys before the standard import removes duplicates.
key_counts <- function(rows,keys) {
    distinct_rows <- unique(rows)
    c(repeats=nrow(rows)-nrow(distinct_rows),
      conflicts=sum(duplicated(distinct_rows[keys])))
}

#' Compare the observed schedule with replicated paired scores. These are
#' within-sample assumption checks, separate from tournament validation.
schedule_checks <- function(g,n=200L) {
    a <- g[g$team_id < g$opponent_team_id & is.finite(g$poss) & g$poss>=40 & g$poss<=110,]
    ids <- sort(unique(c(a$team_id,a$opponent_team_id)))
    left <- diag(length(ids))[match(a$team_id,ids),,drop=FALSE]
    right <- diag(length(ids))[match(a$opponent_team_id,ids),,drop=FALSE]
    w <- a$poss/mean(a$poss)
    gap <- 50*(a$team_score-a$opponent_team_score)/a$poss
    avg <- 50*(a$team_score+a$opponent_team_score)/a$poss
    simulated <- draw_effects(cbind(a$location,left-right),gap,w,n,4,TRUE)
    totals <- draw_effects(cbind(1,left+right),avg,w,n,4,TRUE)
    neutral <- a$location==0
    describe <- function(m,t) {
        margin <- 2*m*a$poss/100
        c(neutral_sd=sd(margin[neutral]),campus_sd=sd(margin[!neutral]),
          mean_home=mean((margin*a$location)[!neutral]),tail99=unname(quantile(abs(margin),.99)),
          total_sd=sd(2*t*a$poss/100),impossible=mean(t<abs(m)))
    }
    observed <- describe(gap,avg)
    sims <- vapply(seq_len(n),function(k) describe(simulated[,k],totals[,k]),observed)
    data.frame(metric=names(observed),observed,expected=rowMeans(sims),
        low=apply(sims,1,quantile,.025),high=apply(sims,1,quantile,.975),row.names=NULL)
}
