# Fit the original joint challenger on archived regular-season data.
library(dplyr)
pkgload::load_all(".",export_all=TRUE,helpers=FALSE,quiet=TRUE)
source("scripts/rating94/model.R")
Rcpp::sourceCpp("scripts/rating94/integrate.cpp")
root <- file.path(normalize_project_paths(load_project_config())$runtime$root,"validation","rating94")
args <- commandArgs(TRUE)
stopifnot(length(args)==2)
out <- file.path(root,args[2])
stopifnot(dir.create(out))
logger::log_appender(logger::appender_tee(file.path(out,paste0(args[2],".log"))))
g <- read.csv(file.path(root,"coverage",args[1],"games.csv"),colClasses=c(w="character",l="character"))
map <- read.csv(file.path(root,"coverage",args[1],"mapping.csv"),colClasses=c(espn_id="character"))
n <- 40000L
grid <- seq(-.2,5,.02)
h <- list()
for (year in as.character(setdiff(2008:2026,2020))) {
    logger::log_info("Joint archive {year}")
    x <- readRDS(file.path(root,paste0(year,".rds")))
    d <- g[g$year==year,]
    m <- map[map$year==year,]
    stopifnot(all(as.Date(d$date)<=ratings_cutoff_date(as.integer(year))),
        !anyDuplicated(m$espn_id),setequal(c(d$w,d$l),m$espn_id),all(x$id %in% m$espn_id))
    games <- data.frame(game_id=rep(seq_len(nrow(d)),2),team_id=c(d$w,d$l),
        opponent_team_id=c(d$l,d$w),team_score=c(d$ws,d$ls),opponent_team_score=c(d$ls,d$ws),
        poss=rep(d$poss,2),location=c(d$location,-d$location),
        home_conference_id=rep(m$conference[match(d$w,m$espn_id)],2),
        away_conference_id=rep(m$conference[match(d$l,m$espn_id)],2))
    set.seed(9403+as.integer(year))
    z <- align_draws(rating_draws(games,x$id,n,4)$joint,x$id)
    colnames(z) <- replay_names(x$field$Team)
    main <- filter(x$actual,round!="First Four")
    loser <- ifelse(main$teamA==main$winner,main$teamB,main$teamA)
    if(year>="2016") {
        set.seed(19403+as.integer(year))
        beta <- slope_draws(h,grid,n)
        eta <- z*beta
        loss <- -mean(log(colMeans(plogis(eta[,main$winner]-eta[,loser]))))
        scale <- sqrt(mean(unlist(lapply(h,function(v) v$mean_gap2))))
        lp <- Reduce("+",lapply(h,function(v) v$ll))+dnorm(grid*scale,0,1.5,log=TRUE)
        ess <- vapply(h,function(v) v$ess[which.max(lp)],0)
        saveRDS(list(eta=eta,beta=beta,loss=loss,ess=ess),
                file.path(out,paste0(year,"-joint.rds")),compress=FALSE)
    }
    if(year=="2026") next
    gap <- z[,main$winner]-z[,loser]
    ans <- integrate_grid(gap,grid[1],diff(grid)[1],length(grid))
    k <- c(1,51,101,151)
    stopifnot(max(abs(ans[k,1]-season_likelihood(gap,grid[k])))<1e-7)
    h[[year]] <- list(ll=ans[,1],ess=ans[,2],mean_gap2=colMeans(gap)^2)
}
saveRDS(h,file.path(out,"history.rds"))
