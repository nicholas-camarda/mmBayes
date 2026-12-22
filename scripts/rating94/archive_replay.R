library(dplyr)
pkgload::load_all(".",export_all=TRUE,helpers=FALSE,quiet=TRUE)
for (s in c("model","archive_model","repeat","evaluate")) source(paste0("scripts/rating94/",s,".R"))
Rcpp::sourceCpp("scripts/rating94/moves.cpp")
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root,"validation","rating94")
args <- commandArgs(TRUE)
stopifnot(length(args)==3)
input <- file.path(root,"coverage",args[1])
ref <- file.path(root,args[2])
out <- file.path(root,args[3])
stopifnot(dir.create(out))
logger::log_appender(logger::appender_tee(file.path(out,paste0(args[3],".log"))))
games <- read.csv(file.path(input,"games.csv"),colClasses=c(w="character",l="character"))
sizes <- read.csv(file.path(input,"yearly.csv"))
weights <- default_round_weights()
cuts <- historical_entry_cutoffs()
grid <- seq(-.2,5,.02)
history <- list()
results <- list()
for (year in as.character(setdiff(2008:2026,2020))) {
    logger::log_info("Replaying {year}")
    x <- readRDS(file.path(root,paste0(year,".rds")))
    check_field(x,year)
    g <- games[games$year==year,]
    stopifnot(sum(between(g$poss,40,110))==sizes$eligible[sizes$year==year])
    ratings <- list(ESPN=x$field$barthag_logit,
                    Archive=archive_rating(g,x$id,ratings_cutoff_date(as.integer(year))))
    field <- x$field$Team <- replay_names(x$field$Team)
    main <- filter(x$actual,round!="First Four")
    loser <- ifelse(main$teamA==main$winner,main$teamB,main$teamA)
    if(year>="2016") opening <- paired_replay_opening(year,x$field,x$actual,cuts[cuts$Year==year,])
    for (arm in names(ratings)) {
        r <- setNames(ratings[[arm]],field)
        d <- matrix(r[main$winner]-r[loser],1)
        stopifnot(all(is.finite(d)))
        if(year>="2016") {
            set.seed(19403+as.integer(year))
            beta <- slope_draws(history[[arm]],grid,40000)
            eta <- outer(beta,r)
            loss <- -mean(log(colMeans(plogis(eta[,main$winner]-eta[,loser]))))
            cached <- file.path(ref,paste0(year,"-fixed.rds"))
            previous <- readRDS(paste0(cached,".scores"))
            if(arm=="ESPN") {
                stopifnot(isTRUE(all.equal(readRDS(cached)$eta,eta,tolerance=1e-11)),
                    all(abs(previous$stats$loss-loss)<1e-11),identical(previous$stats$seed,1:20))
                ev <- list(rows=previous$rows,best=previous$stats$best)
            } else {
                ev <- evaluate(x,year,eta,opening,as.integer(year)*100+1:20,verify=year=="2016")
                stopifnot(identical(ev$rows[c("round","team","y")],previous$rows[c("round","team","y")]))
            }
            rounds <- ev$rows %>% group_by(round) %>% summarise(brier=mean((p-y)^2))
            brier <- mean(rounds$brier)
            stopifnot(nrow(rounds)==6,length(ev$best)==20)
            if(arm=="ESPN") stopifnot(all(abs(brier-previous$stats$brier)<1e-11))
            results[[paste(year,arm)]] <- data.frame(year,arm,seed=1:20,brier,loss,best=ev$best)
            saveRDS(ev,file.path(out,paste0(year,arm,".rds")))
        }
        history[[arm]][[year]] <- list(ll=season_likelihood(d,grid),mean_gap2=colMeans(d)^2)
    }
}
write.csv(bind_rows(results),file.path(out,"replay.csv"),row.names=FALSE)
