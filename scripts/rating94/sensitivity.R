# Run from repository root. Each stage saves separately for the optimizer.
library(dplyr)
pkgload::load_all(".", export_all = TRUE, helpers = FALSE, quiet = TRUE)
source("scripts/rating94/model.R")
Rcpp::sourceCpp("scripts/rating94/integrate.cpp")
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root, "validation", "rating94")
out <- file.path(root,commandArgs(TRUE)[1])
stopifnot(!is.na(commandArgs(TRUE)[1]),dir.create(out))
logger::log_appender(logger::appender_tee(file.path(out,paste0(basename(out),".log"))))
grid <- seq(-.2,5,.02)
n <- 40000L
history <- list()
for (year in as.character(setdiff(2008:2026,2020))) {
    logger::log_info("Integrating {year}")
    x <- readRDS(file.path(root,paste0(year,".rds")))
    check_field(x,year)
    field <- replay_names(x$field$Team)
    main <- filter(x$actual,round!="First Four")
    loser <- ifelse(main$teamA==main$winner,main$teamB,main$teamA)
    stopifnot(all(c(main$winner,loser) %in% field))
    for (precision in c(4,1,16)) {
        set.seed(9403 + as.integer(year))
        r <- align_draws(rating_draws(x$g,x$id,n,precision)$joint,x$id)
        arms <- if (precision == 4) list(fixed=matrix(x$field$barthag_logit,1),
            mean=matrix(colMeans(r),1),independent=independent_draws(r),joint=r) else
            setNames(list(r),paste0("prior",precision))
        for (arm in names(arms)) {
            z <- arms[[arm]]
            colnames(z) <- field
            if (year >= "2016") {
                h <- history[[arm]]
                set.seed(19403+as.integer(year))
                beta <- slope_draws(h,grid,n)
                scale <- sqrt(mean(unlist(lapply(h,function(v) v$mean_gap2))))
                lp <- Reduce("+",lapply(h,function(v) v$ll))+dnorm(grid*scale,0,1.5,log=TRUE)
                ess <- if (nrow(z)>1) vapply(h,function(v) v$ess[which.max(lp)],0) else NA_real_
                eta <- z[rep_len(seq_len(nrow(z)),n),,drop=FALSE]*beta
                loss <- -mean(log(colMeans(plogis(eta[,main$winner]-eta[,loser]))))
                if(year=="2026") {
                    p <- plogis(eta[,"Michigan State"]-eta[,"Connecticut"])
                    print(c(arm,mean(p),quantile(p,c(.05,.95))))
                }
                saveRDS(list(eta=eta,beta=beta,ess=ess,loss=loss),
                    file.path(out,paste0(year,"-",arm,".rds")),compress=FALSE)
            }
            if (year=="2026") next
            gap <- z[,main$winner,drop=FALSE]-z[,loser,drop=FALSE]
            ans <- integrate_grid(gap,grid[1],diff(grid)[1],length(grid))
            k <- c(1,51,101,151)
            stopifnot(max(abs(ans[k,1]-season_likelihood(gap,grid[k]))) < 1e-7)
            history[[arm]][[year]] <- list(ll=ans[,1],ess=ans[,2],mean_gap2=colMeans(gap)^2)
        }
    }
}
saveRDS(history,file.path(out,"history.rds"))
