library(dplyr)
pkgload::load_all(".", export_all = TRUE, helpers = FALSE, quiet = TRUE)
source("scripts/rating94/model.R")
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root, "validation", "rating94")
seed <- as.integer(commandArgs(TRUE)[1])
out <- file.path(root, paste0("run-",seed))
stopifnot(is.finite(seed), dir.create(out))
logger::log_appender(logger::appender_tee(file.path(out, paste0(seed,".log"))))
weights <- default_round_weights()
cuts <- historical_entry_cutoffs()
n <- 4000L
grid <- seq(-.2, 3.2, by=.02)
history <- list()

source("scripts/rating94/evaluate.R")

for (year in as.character(setdiff(2008:2026,2020))) {
    logger::log_info("Starting {year}")
    x <- readRDS(file.path(root,paste0(year,".rds")))
    check_field(x,year)
    set.seed(seed + as.integer(year))
    draws <- rating_draws(x$g,x$id,n)
    print(draws$audit)
    joint <- align_draws(draws$joint,x$id)
    arms <- list(fixed=matrix(x$field$barthag_logit,1),mean=matrix(colMeans(joint),1),
                 independent=independent_draws(joint),joint=joint)
    main <- filter(x$actual,round!="First Four")
    loser <- ifelse(main$teamA==main$winner,main$teamB,main$teamA)
    field <- x$field$Team <- replay_names(x$field$Team)
    stopifnot(all(c(main$winner,loser) %in% field))
    holdout <- as.integer(year)>=2016
    if (holdout) opening <- paired_replay_opening(year,x$field,x$actual,cuts[cuts$Year==year,])
    report <- list()
    for (arm in names(arms)) {
        r <- arms[[arm]]
        colnames(r) <- field
        if (holdout) {
            set.seed(seed + 10000 + as.integer(year))
            beta <- slope_draws(history[[arm]],grid,n)
            eta <- r[rep_len(seq_len(nrow(r)),n),,drop=FALSE]*beta
            ev <- evaluate(x,year,eta,opening)
            game_p <- colMeans(plogis(eta[,main$winner]-eta[,loser]))
            rounds <- ev$rows %>% group_by(round) %>% summarise(brier=mean((y-p)^2))
            ev$metrics <- data.frame(year,arm,brier=mean(rounds$brier),loss=-mean(log(game_p)),best=ev$best)
            print(ev$metrics)
            if (year=="2026") ev$example <- data.frame(msu=eta[,"Michigan State"],uconn=eta[,"Connecticut"],
                p=plogis(eta[,"Michigan State"]-eta[,"Connecticut"]))
            report[[arm]] <- ev
        }
        d <- r[,main$winner,drop=FALSE]-r[,loser,drop=FALSE]
        history[[arm]][[year]] <- list(ll=season_likelihood(d,grid),mean_gap2=colMeans(d)^2)
    }
    saveRDS(list(report=report,audit=draws$audit,history=history),file.path(out,paste0(year,".rds")))
}
