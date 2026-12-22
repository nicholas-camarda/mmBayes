# Run from the repository root using the completed audit directory.
library(dplyr)
pkgload::load_all(".",export_all=TRUE,helpers=FALSE,quiet=TRUE)
out <- normalizePath(commandArgs(TRUE)[1],mustWork=TRUE)
counts <- read.csv(file.path(out,"coverage.csv"))
g <- read.csv(file.path(out,"games.csv"),colClasses="character")
teams <- read.csv(file.path(out,"mapping.csv"),colClasses="character")
stopifnot(!anyDuplicated(counts$year),setequal(counts$year,setdiff(2008:2026,2020)),
    all(with(counts,raw==screened+outside+short)),
    all(with(counts,archive==screened-other+short+absent+disagreement)))
root <- file.path(normalize_project_paths(load_project_config())$runtime$root,"validation","rating94")
counts$baseline <- sapply(counts$year,function(y) {
    x <- readRDS(file.path(root,paste0(y,".rds")))
    rows <- filter(g,year==y)
    ids <- filter(teams,year==y)$espn_id
    stopifnot(all(as.Date(rows$date)<=ratings_cutoff_date(y)),all(x$id %in% ids),
        !anyDuplicated(ids),setequal(ids,c(rows$w,rows$l)),
        nrow(x$g)==2*counts$screened[counts$year==y],
        nrow(rows)==counts$archive[counts$year==y])
    sum(between(x$g$poss,40,110))/2
})
counts$net <- counts$eligible-counts$baseline
write.csv(counts,file.path(out,"yearly.csv"),row.names=FALSE)
png(file.path(out,"coverage.png"),width=1500,height=1080,res=150)
par(mar=c(4,4,2.8,1.7),las=1,fg="#34495E",col.axis="#34495E",family="sans")
layout(matrix(1:2,2),heights=c(1,1.05))
short <- sum(counts$short)
outside <- sum(counts$outside)
plot.new()
plot.window(xlim=c(0,1),ylim=c(0,1),xaxs="i",yaxs="i")
text(0,.95,"Which games did the 15-game rule remove?",adj=0,font=2,cex=1.35)
text(0,.77,sprintf("%s exclusions across 18 seasons",format(short+outside,big.mark=",")),adj=0)
p <- short/(short+outside)
rect(0,.44,p,.62,col="#007D74",border=NA)
rect(p,.44,1,.62,col="#D8E1EB",border=NA)
text(.98,.53,sprintf("%s outside the Division I comparison (%.1f%%)",format(outside,big.mark=","),100*(1-p)),adj=1,font=2)
segments(p/2,.43,p/2,.3,col="#007D74",lwd=2)
text(.025,.3,sprintf("%d confirmed Division I games (%.1f%%)",short,100*p),adj=0,font=2,col="#006C63")
text(0,.07,"A separate search found 341 archive games without a nearby team-box match.",adj=0)
par(mar=c(4.6,4,2,1.7))
v <- counts$net
x <- barplot(v,ylim=c(min(v)-16,max(v)+26),col=ifelse(v<0,"#B95325","#007D74"),border=NA,
    names.arg=counts$year,las=2,cex.names=.78,main="Net change in usable games by season")
abline(h=0,col="#34495E")
text(x,v+ifelse(v<0,-10,10),sprintf("%+d",as.integer(v)),cex=.76)
mtext("Single-source archive minus existing inputs, with the same possession limits. No 2020 tournament.",
      side=1,line=3.2,cex=.85)
dev.off()
print(counts[,c("year","baseline","eligible","net")])
