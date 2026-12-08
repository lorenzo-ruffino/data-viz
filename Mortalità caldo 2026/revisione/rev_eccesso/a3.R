library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
dec <- as.data.table(read_parquet(paste0(P,"input/derivati/decessi_provincia.parquet")))
dec[, data:=as.IDate(data)]
dec <- dec[month(data) %in% 4:9]
pop <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia.parquet")))
pop[, pop:=as.numeric(pop)]
# popolazione a meta anno (media tra 1 gen anno e anno+1), semplice
pm <- merge(pop, pop[, .(cod_prov, eta, sesso, anno=anno-1L, pop1=pop)], by=c("cod_prov","eta","sesso","anno"), all.x=TRUE)
pm[is.na(pop1), pop1 := pop*pop/ (pop[anno==2025][1])] # placeholder, fix below
# 2026 mid-year: extrapolate with 2025->2026 growth
p26 <- pop[anno==2026]; p25 <- pop[anno==2025]
g <- merge(p26[,.(cod_prov,eta,sesso,p26=pop)], p25[,.(cod_prov,eta,sesso,p25=pop)])
g[, p27 := p26*p26/p25]
pm <- merge(pop, pop[, .(cod_prov, eta, sesso, anno=anno-1L, pop1=pop)], by=c("cod_prov","eta","sesso","anno"), all.x=TRUE)
pm <- merge(pm, g[,.(cod_prov,eta,sesso,p27)], by=c("cod_prov","eta","sesso"))
pm[anno==2026, pop1:=p27]
pm[, popm := (pop+pop1)/2]
dec[, anno:=year(data)]
dec <- merge(dec, pm[,.(cod_prov,eta,sesso,anno,popm)], by=c("cod_prov","eta","sesso","anno"))
gc_ <- as.data.table(read_parquet(paste0(P,"input/derivati/giorni_caldi_provincia.parquet")))
gc_[, data:=as.IDate(data)]
dec <- merge(dec, gc_[,.(cod_prov,data,escluso)], by=c("cod_prov","data"), all.x=TRUE)
dec[is.na(escluso), escluso:=FALSE]
dec[, mese:=month(data)]
saveRDS(dec, "dec_pop.rds")
# 1) tassi standardizzati: per anno, mesi 5-8, giorni non esclusi, tassi per eta x sesso x prov x mese applicati a pop 2026 mid-year
rate <- dec[escluso==FALSE & mese %between% c(5,8), .(r=sum(n)/sum(popm), npd=.N), by=.(anno,cod_prov,eta,sesso,mese)]
d26 <- dec[anno==2026 & mese %between% c(5,8)]
# standardizza: atteso 2026 = sum rate_y * popm_2026 giorno
app <- function(yrs, trend=NULL) {
  rr <- rate[anno %in% yrs, .(r=sum(r*npd)/sum(npd)), by=.(cod_prov,eta,sesso,mese)]
  x <- merge(d26, rr, by=c("cod_prov","eta","sesso","mese"))
  x[, att := r*popm]
  x
}
res <- list()
for (nm in list(2014:2019, 2023:2025, 2025, 2024, 2023, 2018:2019)) {
  x <- app(nm)
  res[[paste(range(nm),collapse="-")]] <- x[, .(att=sum(att))]$att
}
oss <- d26[, sum(n)]
cat("Osservati grezzi mag-ago 2026:", oss, "\n"); print(unlist(res)); 
# per anno: atteso con tassi dell'anno y su pop 2026 (non esclusi)
sery <- rbindlist(lapply(c(2014:2019,2023:2025), function(y){ x<-app(y); data.table(anno=y, att=sum(x$att))}))
sery[, idx:=att/sery[anno==2025,att]]; print(sery)
# stessa cosa con tutti i giorni (anche caldi)
rate_all <- dec[mese %between% c(5,8), .(r=sum(n)/sum(popm), npd=.N), by=.(anno,cod_prov,eta,sesso,mese)]
sery2 <- rbindlist(lapply(c(2014:2019,2023:2025), function(y){ rr<-rate_all[anno==y]; x<-merge(d26, rr[,.(cod_prov,eta,sesso,mese,r)], by=c("cod_prov","eta","sesso","mese")); data.table(anno=y, att_all=sum(x$r*x$popm))}))
print(sery2)
