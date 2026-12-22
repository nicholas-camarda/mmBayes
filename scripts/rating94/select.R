library(dplyr)
pkgload::load_all(".", export_all = TRUE, helpers = FALSE, quiet = TRUE)
source("scripts/rating94/model.R")
source("scripts/rating94/evaluate.R")
source("scripts/rating94/repeat.R")
Rcpp::sourceCpp("scripts/rating94/moves.cpp")
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root, "validation", "rating94")
out <- file.path(root,commandArgs(TRUE)[1])
stopifnot(dir.exists(out))
logger::log_appender(logger::appender_tee(file.path(out,"selection.log")))
weights <- default_round_weights()
cuts <- historical_entry_cutoffs()
for (year in as.character(setdiff(2016:2026,2020))) {
    x <- readRDS(file.path(root,paste0(year,".rds")))
    x$field$Team <- replay_names(x$field$Team)
    opening <- paired_replay_opening(year,x$field,x$actual,cuts[cuts$Year==year,])
    arms <- commandArgs(TRUE)[-1]
    if (!length(arms)) arms <- c("fixed","joint","mean","independent","prior1","prior16")
    for (arm in arms) {
        logger::log_info("Selecting {year} {arm}")
        path <- file.path(out,paste0(year,"-",arm,".rds"))
        target <- paste0(path,".scores")
        stopifnot(!file.exists(target))
        s <- readRDS(path)
        stopifnot(nrow(s$eta)==40000,identical(colnames(s$eta),x$field$Team))
        ev <- evaluate(x,year,s$eta,opening,as.integer(year)*100+1:20,
                       verify=year=="2016" || (year=="2021" && arm=="joint"))
        rounds <- ev$rows %>% group_by(round) %>% summarise(error=mean((p-y)^2))
        stopifnot(nrow(rounds)==6,length(ev$best)==20)
        stats <- data.frame(year,arm,seed=1:20,brier=mean(rounds$error),loss=s$loss,
            best=ev$best,beta=mean(s$beta),min_ess=min(s$ess))
        print(head(stats,1))
        saveRDS(list(stats=stats,rows=ev$rows),target)
    }
}
