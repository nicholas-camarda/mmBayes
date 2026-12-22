library(dplyr)
pkgload::load_all(".",export_all=TRUE,helpers=FALSE,quiet=TRUE)
config <- normalize_project_paths(load_project_config())
out <- file.path(config$runtime$root,"validation","rating94",commandArgs(TRUE)[1])
d <- read.csv(file.path(out,"replay.csv"))
stopifnot(nrow(d)==400,!anyDuplicated(d[c("year","arm","seed")]),
    setequal(d$year,setdiff(2016:2026,2020)),setequal(d$seed,1:20),
    setequal(d$arm,c("ESPN","Archive")),all(is.finite(as.matrix(d[c("best","brier","loss")]))))
annual <- d %>% group_by(year,arm) %>% summarise(across(c(best,brier,loss),mean),.groups="drop")
a <- filter(annual,arm=="Archive",year<2026)
b <- filter(annual,arm=="ESPN",year<2026)
stopifnot(identical(a$year,b$year))
delta <- data.frame(year=a$year,a[3:5]-b[3:5])
comparison <- bind_rows(lapply(names(delta)[-1],function(v) {
    x <- delta[[v]]
    h <- qt(.975,8)*sd(x)/3
    data.frame(metric=v,ESPN=mean(b[[v]]),Archive=mean(a[[v]]),difference=mean(x),
        low=mean(x)-h,high=mean(x)+h)
}))
print(comparison)
print(delta)
print(filter(annual,year==2026),width=Inf)
rows <- bind_rows(lapply(seq_len(nrow(annual)),function(i) {
    e <- readRDS(file.path(out,paste0(annual$year[i],annual$arm[i],".rds")))
    mutate(e$rows,year=annual$year[i],arm=annual$arm[i])
}))
calibration <- rows %>% filter(year<2026) %>%
    mutate(bin=cut(p,c(0,.05,.1,.25,.5,.75,1),include.lowest=TRUE)) %>%
    group_by(round,arm,bin) %>% summarise(n=n(),forecast=mean(p),actual=mean(y),.groups="drop")
for (name in c("annual","comparison","delta","calibration"))
    write.csv(get(name),file.path(out,paste0(name,".csv")),row.names=FALSE)
png(file.path(out,"comparison.png"),width=1440,height=1080,res=155)
par(mfrow=c(2,1),mar=c(3.7,4.5,3.1,1.3),las=1,fg="#31465A",col.axis="#31465A")
#' Plot paired differences with a common improvement color.
panel <- function(x,heading,caption,lower) {
    limit <- max(abs(x))*1.25
    bar <- barplot(x,names.arg=a$year,ylim=c(-limit,limit),main=heading,
        col=ifelse(if(lower) x<0 else x>0,"#00766C","#B95325"),border=NA)
    abline(h=0,col="#31465A")
    text(bar,x+ifelse(x<0,-1,1)*limit*.10,sprintf("%+.2f",x),cex=.81)
    mtext(caption,side=1,line=2.3,cex=.8)
}
panel(delta$brier*1000,"Advancement error  |  Archive minus ESPN",
    "Brier score x 1,000. Lower values favor the archive. Each round has equal weight.",TRUE)
panel(delta$best,"Better of two bracket scores  |  Archive minus ESPN",
    "Points averaged over 20 paired searches. Higher values favor the archive.",FALSE)
dev.off()
