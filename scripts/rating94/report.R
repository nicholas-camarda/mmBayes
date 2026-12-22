library(dplyr)
pkgload::load_all(".", export_all = TRUE, helpers = FALSE, quiet = TRUE)
config <- normalize_project_paths(load_project_config())
root <- file.path(config$runtime$root,"validation","rating94")
run <- file.path(root,paste0("run-",commandArgs(TRUE)[1]))
years <- as.character(setdiff(2008:2026,2020))
all_runs <- setNames(lapply(years,function(y) readRDS(file.path(run,paste0(y,".rds")))),years)
audit <- bind_rows(lapply(all_runs,"[[","audit"),.id="year")
hold <- all_runs[as.integer(years)>=2016]
metrics <- bind_rows(lapply(hold,function(x) bind_rows(lapply(x$report,"[[","metrics"))))
rows <- bind_rows(lapply(hold,function(x) bind_rows(lapply(x$report,"[[","rows"),.id="arm")),.id="year")
stopifnot(nrow(metrics)==40,all(is.finite(metrics$brier)),all(rows$p>=0 & rows$p<=1))
primary <- filter(metrics,year!="2026")
summary <- primary %>% group_by(arm) %>% summarise(across(c(brier,loss,best),mean))
calibration <- rows %>% filter(year!="2026") %>%
    mutate(bin=cut(p,c(0,.05,.1,.25,.5,.75,1),include.lowest=TRUE)) %>%
    group_by(round,arm,bin) %>% summarise(count=n(),estimate=mean(p),observed=mean(y),.groups="drop")
rounds <- rows %>% filter(year!="2026") %>% group_by(year,round,arm) %>%
    summarise(brier=mean((y-p)^2),.groups="drop") %>% group_by(round,arm) %>%
    summarise(error=mean(brier),.groups="drop")
contrasts <- list(c("joint","fixed"),c("independent","fixed"),c("mean","fixed"),
                  c("joint","independent"),c("independent","mean"))
paired <- bind_rows(lapply(contrasts,function(pair) {
    a <- filter(primary,arm==pair[1])
    b <- filter(primary,arm==pair[2])
    stopifnot(identical(a$year,b$year),nrow(a)==9)
    data.frame(year=a$year,compare=paste(pair,collapse=" minus "),a[3:5]-b[3:5])
}))
intervals <- tidyr::pivot_longer(paired,brier:best) %>% group_by(compare,name) %>%
    summarise(delta=mean(value),half=qt(.975,n()-1)*sd(value)/sqrt(n()),.groups="drop") %>%
    mutate(low=delta-half,high=delta+half)
example <- bind_rows(lapply(hold[["2026"]]$report,"[[","example"),.id="arm")
for (variable in c("audit","metrics","calibration","rounds","paired","intervals","example","summary"))
    write.csv(get(variable),file.path(run,paste0(variable,".csv")),row.names=FALSE)
print(audit)
print(summary)
print(intervals)
print(filter(metrics,year=="2026"))
print(example %>% group_by(arm) %>% summarise(avg=mean(p),lo=quantile(p,.05),hi=quantile(p,.95)))
print(filter(paired,compare=="joint minus fixed"))
print(rounds,n=24)

png(file.path(run,"comparison.png"),width=1300,height=1370,res=150)
par(mfrow=c(3,1),mar=c(3.8,6,3,1),cex=1,las=1,fg="#334155",col.axis="#334155",family="sans")
d <- filter(paired,compare=="joint minus fixed")
barplot(1000*d$brier,names.arg=d$year,col=ifelse(d$brier<0,"#00796B","#B45309"),border=NA,
    main="Change in advancement error (Brier score x 1,000)",cex.names=.85)
abline(h=0,col="#334155")
mtext("Joint minus fixed. Lower values favor joint ratings.",side=1,line=2.4)
barplot(d$best,names.arg=d$year,col=ifelse(d$best>0,"#00796B","#B45309"),border=NA,
    main="Change in the better of two bracket scores",cex.names=.85)
abline(h=0,col="#334155")
mtext("Joint minus fixed. Higher values favor joint ratings.",side=1,line=2.4)
arms <- c("fixed","mean","independent","joint")
plot(NA,xlim=c(0,100),ylim=c(.5,4.5),axes=FALSE,xlab="",ylab="",
    main="Michigan State win chance if it faces Connecticut (2026)")
axis(1,seq(0,100,20),paste0(seq(0,100,20),"%"))
axis(2,4:1,c("Fixed","Mean","Independent","Joint"),tick=FALSE,cex.axis=.74)
abline(v=50,col="#94A3B8",lty=5)
for (k in 1:4) {
    p <- 100*example$p[example$arm==arms[k]]
    segments(quantile(p,.05),5-k,quantile(p,.95),5-k,lwd=5,col="#63B6A9")
    points(mean(p),5-k,pch=19,col="#164E63")
}
mtext("Dots show average chances. Lines cover the middle 90% of estimates.",side=1,line=2.4)
dev.off()
