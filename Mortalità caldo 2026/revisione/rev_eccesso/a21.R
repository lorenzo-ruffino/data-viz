library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
bt <- as.data.table(read_parquet(paste0(P,"input/derivati/backtest_strato_giorno.parquet"))); bt <- bt[startsWith(prova,"loyo")]
bt[, md:=format(data,"%m-%d")]
wv <- list(c("05-21","06-01"),c("06-17","07-01"),c("07-07","07-19"),c("07-28","08-16"),c("08-27","08-31"))
bt[, w:=Reduce(`|`, lapply(wv, function(o) md>=o[1] & md<=o[2]))]
x <- bt[w==TRUE & escluso==FALSE]
pv <- x[, .(e=sum(oss)/sum(atteso)-1, vp=sum(phi*atteso)/sum(atteso)^2), by=.(cod_prov,anno)]
ps <- pv[, .(v=var(e)-mean(vp), sd=sd(e), poi=sqrt(mean(vp))), by=cod_prov]
cat("provincia: sigma di livello (mediana su 110):", sqrt(max(0,median(ps$v))), "  sd osservata mediana:", median(ps$sd), "poisson mediano", median(ps$poi), "\n")
# intervalli usati: sigma_reg ondate(totale)=0.0325
cat("sigma_reg usato (ondate totale): 0.0325\n")
# confronto: eccesso_province ondate: ampiezza intervallo mediana
e <- fread(paste0(P,"output/eccesso_province.csv"))[periodo=="ondate (totale)"]
cat("ampiezza mediana IC95% (punti %):", median(e$ecc_perc_sup-e$ecc_perc_inf), "\n")
