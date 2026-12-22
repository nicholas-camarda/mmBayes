library(dplyr)
pkgload::load_all(".", export_all=TRUE,helpers=FALSE,quiet=TRUE)
source("scripts/rating94/model.R")
source("scripts/rating94/audit.R")
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root,"validation","rating94")
out <- file.path(root,commandArgs(TRUE)[1])
stopifnot(dir.exists(out))
set.seed(9461)
checks <- lapply(setdiff(2008:2026,2020),function(year) {
    x <- readRDS(file.path(root,paste0(year,".rds")))
    paths <- setNames(names(x$hashes),c("team_box","schedule"))
    stopifnot(all(tools::md5sum(paths)==x$hashes))
    raw <- read_espn_season_files(paths)
    box <- filter(raw$team_box,as.Date(substr(game_date,1,10))<=ratings_cutoff_date(year))
    sched <- filter(raw$schedule,game_id %in% box$game_id)
    b <- key_counts(box,c("game_id","team_id"))
    s <- key_counts(sched,"game_id")
    g <- x$g
    missing <- sum(!distinct(box,game_id)$game_id %in% sched$game_id)
    data.frame(year,box_repeats=b[[1]],box_conflicts=b[[2]],schedule_repeats=s[[1]],
        schedule_conflicts=s[[2]],no_schedule=missing,missing_neutral=sum(is.na(g$neutral_site)),
        missing_location=sum(g$location==0 & !g$neutral_site,na.rm=TRUE),
        retained=nrow(g)/2,raw_games=n_distinct(box$game_id),schedule_checks(g))
})
a <- bind_rows(checks)
write.csv(a,file.path(out,"assumptions.csv"),row.names=FALSE)
print(colSums(unique(a[,2:10] %>% mutate(year=a$year))))
print(a %>% group_by(metric) %>% summarise(obs=mean(observed),model=mean(expected),
    below=sum(observed<low),above=sum(observed>high)))
