library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
tp <- as.data.table(read_parquet(paste0(P,"input/derivati/giorni_caldi_provincia.parquet"))); tp[, data:=as.IDate(data)]
pop <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia.parquet")))[anno==2023, .(pop=as.numeric(sum(pop))), by=cod_prov]
print(tp[, .(n=.N, m=uniqueN(month(data))), by=year(data)][order(year)])
tp[, `:=`(anno=year(data), md=format(data,"%m-%d"))]
tp <- merge(tp, pop, by="cod_prov")
nat <- tp[, .(tm=weighted.mean(tmean,pop)), by=.(data,anno,md)]
clim <- nat[anno %between% c(2011,2025), .(clim=mean(tm)), by=md]
nat <- merge(nat, clim, by="md"); nat[, an:=tm-clim]
bt <- as.data.table(read_parquet(paste0(P,"input/derivati/backtest_strato_giorno.parquet"))); bt <- bt[startsWith(prova,"loyo")]
btd <- bt[, .(oss=sum(oss), att=sum(atteso)), by=data]; btd[, data:=as.IDate(data)]
d <- merge(btd, nat[,.(data,an,anno)], by="data")
d <- d[format(data,"%m-%d")>="05-01" & format(data,"%m-%d")<="08-31"]
d[, bin:=cut(an, c(-Inf,-1,0,1,2,3,4,Inf))]
past <- d[, .(giorni=.N, perc=100*(sum(oss)/sum(att)-1)), by=bin][order(bin)]
g <- fread(paste0(P,"output/eccesso_italia_giornaliero.csv")); g[, data:=as.IDate(data)]
g <- g[data>="2026-05-01" & data<="2026-08-31"]
g[, bin:=cut(anomalia, c(-Inf,-1,0,1,2,3,4,Inf))]
now <- g[, .(giorni26=.N, perc26=100*(sum(oss)/sum(atteso)-1)), by=bin][order(bin)]
print(merge(past, now, by="bin"), digits=3)
# per anno, giorni con an<=0.5
print(d[an<=0.5, .(giorni=.N, perc=100*(sum(oss)/sum(att)-1)), by=anno][order(anno)], digits=3)
cat("2026 an<=0.5:", g[anomalia<=0.5, 100*(sum(oss)/sum(atteso)-1)], g[anomalia<=0.5,.N], "\n")
# regressione tra anni pooled: O/E giornaliero su anomalia (quasi-poisson), con effetti anno
m <- glm(oss ~ factor(anno)+an, offset=log(att), family=quasipoisson, data=d); cat("pendenza passata:", coef(m)["an"], "\n")
m26 <- glm(oss ~ an, offset=log(att), family=quasipoisson, data=g[, .(oss, att=atteso, an=anomalia)]); cat("pendenza 2026:", coef(m26), "\n")
# intercetta (O/E a anomalia 0) per anno passato
ia <- d[, { mm <- glm(oss~an, offset=log(att), family=quasipoisson); .(int=100*(exp(coef(mm)[1])-1), sl=100*(exp(coef(mm)[2])-1)) }, by=anno]
print(ia, digits=3); cat("2026: int", 100*(exp(coef(m26)[1])-1), " sl", 100*(exp(coef(m26)[2])-1), "\n")
fwrite(ia, "a9_intercette_anno.csv")
