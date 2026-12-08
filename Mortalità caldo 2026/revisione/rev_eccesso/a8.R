library(data.table)
P <- "../../"   # da lanciare da revisione/rev_eccesso
g <- fread(paste0(P,"output/eccesso_italia_giornaliero.csv")); g[, data:=as.IDate(data)]
ond <- list(c("2026-05-21","2026-06-01"),c("2026-06-17","2026-07-01"),c("2026-07-07","2026-07-19"),c("2026-07-28","2026-08-16"),c("2026-08-27","2026-08-31"))
g[, w:=Reduce(`|`, lapply(ond, function(o) data>=as.IDate(o[1]) & data<=as.IDate(o[2])))]
m <- g[data>="2026-05-01" & data<="2026-08-31"]
cat("giorni con anomalia>=2.5 fuori dalle ondate:\n"); print(m[w==FALSE & anomalia>=2.5, .(data, anomalia)])
cat("giorni nelle ondate con anomalia<2.5:\n"); print(m[w==TRUE & anomalia<2.5, .(data, anomalia)])
cat("n giorni ondata", sum(m$w), " anomalia media ond:", mean(m[w==TRUE]$anomalia), " fuori:", mean(m[w==FALSE]$anomalia), "\n")
print(m[, .(oss=sum(oss), att=sum(atteso), ecc=sum(eccesso), perc=100*(sum(oss)/sum(atteso)-1)), by=w])
# giorni con anomalia>=2.5 (definizione operativa)
print(m[, .(giorni=.N, oss=sum(oss), att=sum(atteso), ecc=sum(eccesso), perc=100*(sum(oss)/sum(atteso)-1)), by=.(caldo25=anomalia>=2.5)])
# bin di anomalia
m[, bin:=cut(anomalia, c(-Inf,0,1,2,3,4,Inf))]
print(m[, .(giorni=.N, perc=100*(sum(oss)/sum(atteso)-1), ecc=sum(eccesso)), by=bin][order(bin)])
# regressione giornaliera O/E ~ anomalia (quasi-poisson)
mm <- glm(oss ~ anomalia, offset=log(atteso), family=quasipoisson, data=m); print(summary(mm)$coefficients); 
# con anomalia ritardata (media 0-3 giorni)
m[, an_l := frollmean(anomalia, 4, align="right")]
mm2 <- glm(oss ~ an_l, offset=log(atteso), family=quasipoisson, data=m[!is.na(an_l)]); print(summary(mm2)$coefficients)
# componenti: prima parte spring: aprile-14 maggio
s <- g[data<="2026-05-14"]; cat("Aprile-14 maggio O/E:", sum(s$oss)/sum(s$atteso), "\n")
# O/E su giorni con anomalia<0 (freschi) in MA
print(m[anomalia<0, .(giorni=.N, perc=100*(sum(oss)/sum(atteso)-1))])
