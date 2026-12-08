library(data.table)
x <- rbind(fread("placebo_pl_a2025.csv")[curva=="anno"&pct==99,.(Y,rr,se)], fread("placebo_repro.csv")[curva=="anno"&pct==99,.(Y,rr,se)])
x[,y:=log(rr)]
for (excl in list(c(), c(2011,2016))) {
 z <- x[!Y%in%excl]
 w<-1/z$se^2; mu<-sum(w*z$y)/sum(w); Q<-sum(w*(z$y-mu)^2); k<-nrow(z)
 tau2<-max(0,(Q-(k-1))/(sum(w)-sum(w^2)/sum(w)))
 w2<-1/(z$se^2+tau2); mu2<-sum(w2*z$y)/sum(w2)
 cat("escl:",paste(excl,collapse=","),"k",k,"Q",round(Q,1),"tau",round(sqrt(tau2),3),"media RE rr",round(exp(mu2),3),
     "PI95 rr",round(exp(mu2+c(-1,1)*1.96*sqrt(tau2+1/sum(w2))),3),"| 2026:",round(z[Y==2026,rr],3),"\n")
 cat(" mediana rr anni:",round(median(z[Y!=2026,rr]),3),"quantile 2026 tra gli altri:",mean(z[Y!=2026,rr]<z[Y==2026,rr]),"\n")
}
