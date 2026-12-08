library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
comuni <- fread(paste0(P,"input/derivati/comuni.csv"), encoding="Latin-1", colClasses=list(character="cod_comune"))
prov <- unique(comuni[,.(cod_prov,cod_reg)])
prov[, rip:=fcase(cod_reg %in% c(1,2,3,7),"Nord-Ovest", cod_reg %in% c(4,5,6,8),"Nord-Est", cod_reg %in% 9:12,"Centro", cod_reg %in% 13:18,"Sud", default="Isole")]
bt <- as.data.table(read_parquet(paste0(P,"input/derivati/backtest_strato_giorno.parquet")))
bt[, md:=format(data,"%m-%d")]; bt <- merge(bt, prov, by="cod_prov")
f <- function(x) {
  sp <- x[md<="05-14", .(k=sum(oss)/sum(atteso)), by=.(rip,eta)]
  y <- merge(x[md>="05-01" & md<="08-31"], sp, by=c("rip","eta"))
  data.table(oe=sum(y$oss)/sum(y$atteso), oe_cal=sum(y$oss)/sum(y$atteso*y$k), ecc=sum(y$oss-y$atteso), ecc_cal=sum(y$oss-y$atteso*y$k), sp=sum(x[md<="05-14"]$oss)/sum(x[md<="05-14"]$atteso))
}
r <- bt[, f(.SD), by=prova]
r[, `:=`(pct=100*(oe-1), pct_cal=100*(oe_cal-1))]
print(r[order(prova)][, .(prova, sp=round(sp,3), pct=round(pct,1), pct_cal=round(pct_cal,1), ecc=round(ecc), ecc_cal=round(ecc_cal))])
fwrite(r, "a15_calibrato_anni.csv")
