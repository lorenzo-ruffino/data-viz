library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
dec <- readRDS("dec_pop.rds")
dec[, escluso_proj := escluso]
tp <- as.data.table(read_parquet(paste0(P,"input/derivati/temperatura_provincia.parquet"))); tp[, data:=as.IDate(data)]
tp[, `:=`(anno=year(data), doy=yday(data))]; tp[, doy:=ifelse(anno%%4==0 & doy>59, doy-1L, doy)]
rif <- tp[anno %between% c(2011,2025)]
mk <- function(q, lag) {
  soglie <- rbindlist(lapply(121:243, function(g) rif[abs(doy-g)<=7, .(doy=g, soglia=quantile(tmean,q)), by=cod_prov]))
  x <- soglie[tp, on=.(cod_prov,doy)]; x[, caldo:=!is.na(soglia) & tmean>soglia]
  setorder(x, cod_prov, data)
  x[, esc := { r <- caldo; if (lag>0) for (l in 1:lag) { cons <- (data-shift(data,l))==l; r <- r | (shift(caldo,l,fill=FALSE) & !is.na(cons) & cons) }; r }, by=cod_prov]
  x[, .(cod_prov, data, esc)]
}
fat <- fread(paste0(P,"input/derivati/fattori_completezza.csv")); fat[, data:=as.IDate(data)]
comuni <- fread(paste0(P,"input/derivati/comuni.csv"), encoding="Latin-1", colClasses=list(character="cod_comune"))
prov <- unique(comuni[,.(cod_prov,cod_reg)])
ond <- list(c("2026-05-21","2026-06-01"),c("2026-06-17","2026-07-01"),c("2026-07-07","2026-07-19"),c("2026-07-28","2026-08-16"),c("2026-08-27","2026-08-31"))
res <- list()
for (v in list(c(.9,3), c(.9,0), c(.9,7), c(.8,3), c(.95,3), c(.75,7), c(1.0,0))) {
  if (v[1]==1.0) { d <- copy(dec); d[, esc:=FALSE] } else { e <- mk(v[1], v[2]); d <- merge(dec, e, by=c("cod_prov","data"), all.x=TRUE); d[is.na(esc), esc:=FALSE] }
  d <- d[mese %between% c(5,8)]
  rate <- d[esc==FALSE, .(r=sum(n)/sum(popm), npd=.N), by=.(anno,cod_prov,eta,sesso,mese)]
  d26 <- merge(d[anno==2026], prov, by="cod_prov"); d26 <- merge(d26, fat[,.(cod_reg,data,fattore)], by=c("cod_reg","data")); d26[, nc:=n*fattore]
  d26[, w:=Reduce(`|`, lapply(ond, function(o) data>=as.IDate(o[1]) & data<=as.IDate(o[2])))]
  for (ref in list(2023:2025, 2025L, 2014:2019)) {
    rr <- rate[anno %in% ref, .(r=sum(r*npd)/sum(npd)), by=.(cod_prov,eta,sesso,mese)]
    x <- merge(d26, rr, by=c("cod_prov","eta","sesso","mese")); x[, att:=r*popm]
    # per ref 2014-19 applico un fattore: rapporto 2025 tra tassi? no: solo livello grezzo (senza trend)
    res[[length(res)+1]] <- data.table(q=v[1], lag=v[2], ref=paste(range(ref),collapse="-"), frac_escl_2023_25=mean(d[anno %in% 2023:2025]$esc),
       att_MA=sum(x$att), ecc_MA=sum(x$nc)-sum(x$att), att_ond=sum(x[w==TRUE]$att), ecc_ond=sum(x[w==TRUE]$nc)-sum(x[w==TRUE]$att))
  }
}
o <- rbindlist(res); print(o[ref!="2014-2019"], digits=4)
fwrite(o, "a16_sens_definizione_caldo.csv")
