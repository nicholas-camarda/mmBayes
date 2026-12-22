library(dplyr)
pkgload::load_all(".",export_all=TRUE,helpers=FALSE,quiet=TRUE)
root <- file.path(normalize_project_paths(load_project_config())$runtime$root,"validation","rating94")
args <- commandArgs(TRUE)
out <- file.path(root,args[1])
old <- read.csv(file.path(root,args[3],"replay.csv"))
arms <- c("control","overtime","history","both","joint")
years <- setdiff(2016:2026,2020)
records <- list()
for (arm in arms) for (y in years) {
    folder <- if(arm=="joint") file.path(root,args[2]) else out
    s <- readRDS(file.path(folder,paste0(y,"-",arm,".rds.scores")))
    ref <- readRDS(file.path(root,args[3],paste0(y,"Archive.rds")))
    stopifnot(identical(s$rows[c("round","team","y")],ref$rows[c("round","team","y")]),
        identical(s$stats$seed,1:20),all(s$stats$year==y),all(s$stats$arm==arm))
    records[[paste(arm,y)]] <- s$stats
}
scores <- bind_rows(records) %>% select(year,arm,seed,brier,loss,best) %>% mutate(year=as.integer(year))
control <- filter(scores,arm=="control")
original <- filter(old,arm=="Archive")
stopifnot(identical(control$year,original$year),identical(control$seed,original$seed),
          all(control$best==original$best),max(abs(control$brier-original$brier))<1e-10,
          max(abs(control$loss-original$loss))<1e-10)
scores <- bind_rows(filter(old,arm=="ESPN"),scores)
annual <- scores %>% group_by(year,arm) %>% summarise(across(c(brier,loss,best),mean),.groups="drop")
primary <- filter(annual,year<2026)
summary <- primary %>% group_by(arm) %>% summarise(across(c(brier,loss,best),mean))
effects <- bind_rows(lapply(c("control","ESPN"),function(base) {
    primary %>% group_by(year) %>% mutate(across(c(brier,loss,best),~.x-.x[arm==base])) %>%
        ungroup() %>% filter(arm!=base) %>% tidyr::pivot_longer(brier:best) %>%
        group_by(arm,name) %>% summarise(reference=base,difference=mean(value),
            half=qt(.975,8)*sd(value)/3,lower_count=sum(value<0),.groups="drop") %>%
        mutate(low=difference-half,high=difference+half)
}))
for(v in c("summary","annual","effects")) write.csv(get(v),file.path(out,paste0(v,".csv")),row.names=FALSE)
print(as.data.frame(summary))
print(as.data.frame(filter(effects,name=="brier")))
png(file.path(out,"history.png"),width=1400,height=950,res=150)
par(mfrow=c(2,1),mar=c(3.5,11,3,2),las=1,fg="#334155",col.axis="#334155")
labels <- c("Archive","Overtime","Longer history","Both changes","Joint strengths")
for(metric in c("brier","best")) {
    z <- filter(effects,reference=="ESPN",name==metric)
    z <- z[match(arms,z$arm),]
    y <- 5:1
    k <- if(metric=="brier") 1000 else 1
    title <- if(metric=="brier") "Advancement error vs ESPN (Brier x 1,000)" else "Better of two scores vs ESPN (points)"
    plot(NA,xlim=range(c(0,z$low,z$high))*k,ylim=c(.5,5.5),yaxt="n",bty="n",xlab="",ylab="",main=title)
    axis(2,y,labels,tick=FALSE,cex.axis=.9)
    abline(v=0,lty=5,col="#64748B")
    segments(z$low*k,y,z$high*k,y,lwd=4,col="#62B5A4")
    points(z$difference*k,y,pch=19,col="#123D55")
    mtext(if(metric=="brier") "Left favors the archive. Lines show approximate 95% paired intervals over nine tournaments."
        else "Right favors the archive. Scores average 20 searches per season.",side=1,line=2.3,cex=.84)
}
dev.off()
