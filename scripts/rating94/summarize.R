library(dplyr)
pkgload::load_all(".", export_all=TRUE,helpers=FALSE,quiet=TRUE)
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root,"validation","rating94")
args <- commandArgs(TRUE)
out <- file.path(root,args[1])
small <- file.path(root,args[2])
h4 <- readRDS(file.path(small,"2026.rds"))$history
h40 <- readRDS(file.path(out,"history.rds"))
arms <- c("fixed","mean","independent","joint","prior1","prior16")
years <- as.character(setdiff(2016:2026,2020))
labels <- c("Fixed","Mean","Independent","Joint (4)","Joint (1)","Joint (16)")
scores <- lapply(list.files(out,pattern="scores$",full.names=TRUE),readRDS)
dat <- bind_rows(lapply(scores,"[[","stats"))
stopifnot(nrow(dat)==1200,!anyDuplicated(dat[c("year","arm","seed")]),
    setequal(years,dat$year),setequal(arms,dat$arm),setequal(dat$seed,1:20),
    all(is.finite(dat$brier)),all(is.finite(dat$best)),all(is.finite(dat$loss)))
primary <- filter(dat,year!="2026")
annual <- dat %>% group_by(year,arm) %>% summarise(across(c(brier,loss,best),mean),.groups="drop")
summary <- annual %>% filter(year!="2026") %>% group_by(arm) %>% summarise(across(c(brier,loss,best),mean))
delta <- annual %>% group_by(year) %>% mutate(across(c(brier,loss,best),~.x-.x[arm=="fixed"])) %>% ungroup()
intervals <- delta %>% filter(year!="2026") %>% tidyr::pivot_longer(brier:best) %>%
    group_by(arm,name) %>% summarise(estimate=mean(value),half=qt(.975,8)*sd(value)/3,
        positive=sum(value>0),negative=sum(value<0),.groups="drop") %>%
    mutate(low=estimate-half,high=estimate+half)
seeds <- primary %>% group_by(year,seed) %>% mutate(change=best-best[arm=="fixed"]) %>%
    group_by(arm,seed) %>% summarise(gain=mean(change),.groups="drop")
rows <- bind_rows(lapply(scores,function(s) mutate(s$rows,year=s$stats$year[1],arm=s$stats$arm[1])))
calibration <- rows %>% filter(year!="2026") %>%
    mutate(bin=cut(p,c(0,.05,.1,.25,.5,.75,1),include.lowest=TRUE)) %>%
    group_by(round,arm,bin) %>% summarise(n=n(),predicted=mean(p),observed=mean(y),.groups="drop")
#' Deterministic fitted slope mean with Monte Carlo noise confined to rating integration.
slope_mean <- function(h,y,grid) {
    train <- h[names(h)<y]
    scale <- sqrt(mean(unlist(lapply(train,function(t)t$mean_gap2))))
    lp <- Reduce("+",lapply(train,function(t)t$ll))+dnorm(grid*scale,0,1.5,log=TRUE)
    weighted.mean(grid,exp(lp-max(lp)))
}
stability <- bind_rows(lapply(names(h4),function(a) bind_rows(lapply(years,function(y) {
    original <- slope_mean(h4[[a]],y,seq(-.2,3.2,.02))
    larger <- slope_mean(h40[[a]],y,seq(-.2,5,.02))
    data.frame(arm=a,year=y,original,larger,difference=larger-original)
}))))
example <- bind_rows(lapply(arms,function(a) {
    eta <- readRDS(file.path(out,paste0("2026-",a,".rds")))$eta
    p <- plogis(eta[,"Michigan State"]-eta[,"Connecticut"])
    data.frame(arm=a,avg=mean(p),low=quantile(p,.05),high=quantile(p,.95))
}))
for (v in c("annual","dat","intervals","stability","example","seeds","calibration","summary"))
    write.csv(get(v),file.path(out,paste0(v,".csv")),row.names=FALSE)
print(as.data.frame(summary))
print(as.data.frame(intervals))
print(example)
print(dat %>% filter(!is.na(min_ess)) %>% group_by(arm) %>% summarise(minimum=min(min_ess)))
print(stability %>% group_by(arm) %>% summarise(max_abs=max(abs(difference))))
print(seeds %>% group_by(arm) %>% summarise(min=min(gain),max=max(gain)))
print(filter(annual,year=="2026"))
png(file.path(out,"sensitivity.png"),width=1380,height=1450,res=155)
par(mfrow=c(3,1),mar=c(3.6,8.8,3.2,1.8),las=1,cex=.95,fg="#334155",col.axis="#334155",family="sans")
#' Pair each experimental strategy to the fixed baseline within year.
panel <- function(metric,unit,label,caption) {
    a <- filter(intervals,name==metric)
    a <- a[match(arms[-1],a$arm),]
    y <- 5:1
    plot(NA,xlim=range(c(a$low,a$high))*unit,ylim=c(.5,5.5),yaxt="n",bty="n",
        xlab="",ylab="",main=label)
    axis(2,y,labels[-1],tick=FALSE,cex.axis=.9)
    abline(v=0,lty=5,col="#64748B")
    segments(a$low*unit,y,a$high*unit,y,lwd=4,col="#6FBFB5")
    points(a$estimate*unit,y,pch=19,col="#113C53")
    mtext(caption,side=1,line=2.25,cex=.84)
}
panel("brier",1000,"Advancement error vs fixed ratings (Brier x 1,000)",
      "Left favors the challenger. Bars show approximate 95% paired intervals over nine seasons.")
panel("best",1,"Better of two scores vs fixed ratings (points)",
      "Right favors the challenger. Each season averages 20 searches before comparison.")
plot(NA,xlim=c(0,100),ylim=c(.5,6.5),axes=FALSE,xlab="",ylab="",
    main="Michigan State win chance against Connecticut (2026)")
axis(1,seq(0,100,20),paste0(seq(0,100,20),"%"))
axis(2,6:1,labels,tick=FALSE,cex.axis=.9)
abline(v=50,col="#64748B",lty=5)
segments(example$low*100,6:1,example$high*100,6:1,lwd=4,col="#6FBFB5")
points(example$avg*100,6:1,pch=19,col="#113C53")
mtext("Bars cover the middle 90% of win chances. Parentheses show prior weight in games.",side=1,line=2.25,cex=.84)
dev.off()
