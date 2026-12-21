library(dplyr)
pkgload::load_all(".",export_all=TRUE,helpers=FALSE,quiet=TRUE)
source("scripts/rating94/model.R")
source("scripts/rating94/archive_model.R")
root <- file.path(normalize_project_paths(load_project_config())$runtime$root,"validation","rating94")
args <- commandArgs(TRUE)
stopifnot(length(args)==2)
out <- file.path(root,args[2])
stopifnot(dir.create(out))
logger::log_appender(logger::appender_tee(file.path(out,paste0(args[2],".log"))))
path <- file.path(root,"coverage",args[1])
read_archive <- function(name) read.csv(file.path(path,paste0(name,".csv")))
raw <- read_archive("MRegularSeasonDetailedResults")
dates <- read_archive("MSeasons")
tournament <- read_archive("MNCAATourneyCompactResults")
mapping <- read.csv(file.path(root,"coverage","audit07","mapping.csv"),colClasses=c(espn_id="character"))
history <- list()
grid <- seq(-.2,5,.02)
counts <- list()
for (y in setdiff(2003:2026,2020)) {
    year <- as.character(y)
    logger::log_info("Fitting {year}")
    cutoff <- as.Date(dates$DayZero[dates$Season==y],"%m/%d/%Y")+132
    g <- raw %>% filter(Season==y) %>% mutate(date=cutoff-132+DayNum,w=as.character(WTeamID),
        l=as.character(LTeamID),ws=WScore,ls=LScore,ot=NumOT,location=match(WLoc,c("A","N","H"))-2,
        poss=(WFGA+LFGA-WOR-LOR+WTO+LTO+.475*(WFTA+LFTA))/2)
    stopifnot(all(g$DayNum>=0 & g$DayNum<=132),all(g$ws==g$WFGM*2+g$WFGM3+g$WFTM),
              all(g$ls==g$LFGM*2+g$LFGM3+g$LFTM))
    counts[[year]] <- data.frame(y,raw=nrow(g),standard=sum(between(g$poss,40,110)),
        adjusted=sum(valid_pace(g$poss,g$ot)))
    if(y<2008) {
        # One opening game on day 134 precedes the 64-team bracket in these seasons.
        played <- filter(tournament,Season==y,DayNum>=136)
        winners <- as.character(played$WTeamID)
        losers <- as.character(played$LTeamID)
        ids <- field <- unique(c(winners,losers))
        stopifnot(length(ids)==64,nrow(played)==63,!anyDuplicated(losers))
    } else {
        x <- readRDS(file.path(root,paste0(year,".rds")))
        stopifnot(cutoff==ratings_cutoff_date(y))
        m <- filter(mapping,.data$year==y)
        ids <- as.character(m$archive_id[match(x$id,m$espn_id)])
        field <- replay_names(x$field$Team)
        main <- filter(x$actual,round!="First Four")
        winners <- main$winner
        losers <- ifelse(main$teamA==main$winner,main$teamB,main$teamA)
    }
    base <- archive_rating(g,ids,cutoff)
    adjusted <- if(all(valid_pace(g$poss,g$ot)==between(g$poss,40,110))) base else
        archive_rating(g,ids,cutoff,TRUE)
    for (arm in c("history","both",if(y>=2008) c("overtime","control"))) {
        r <- setNames(if(arm %in% c("history","control")) base else adjusted,field)
        gap <- matrix(r[winners]-r[losers],1)
        stopifnot(all(is.finite(gap)))
        if(y>=2016) {
            set.seed(19403+y)
            beta <- slope_draws(history[[arm]],grid,40000)
            eta <- outer(beta,r)
            loss <- -mean(log(colMeans(plogis(eta[,winners]-eta[,losers]))))
            saveRDS(list(eta=eta,beta=beta,loss=loss,ess=NA_real_),
                    file.path(out,paste0(year,"-",arm,".rds")),compress=FALSE)
        }
        history[[arm]][[year]] <- list(ll=season_likelihood(gap,grid),mean_gap2=colMeans(gap)^2)
    }
}
write.csv(bind_rows(counts),file.path(out,"counts.csv"),row.names=FALSE)
