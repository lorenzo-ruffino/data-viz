library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
comuni <- fread(paste0(P,"input/derivati/comuni.csv"), encoding="Latin-1", colClasses=list(character="cod_comune"))
prov <- unique(comuni[,.(cod_prov,cod_reg)])
prov[, rip:=fcase(cod_reg %in% c(1,2,3,7),"Nord-Ovest", cod_reg %in% c(4,5,6,8),"Nord-Est", cod_reg %in% 9:12,"Centro", cod_reg %in% 13:18,"Sud", default="Isole")]
pred <- as.data.table(read_parquet(paste0(P,"input/derivati/attesi_strato_giorno.parquet"))); pred[, data:=as.IDate(data)]
pred <- merge(pred, prov, by="cod_prov")
fat <- fread(paste0(P,"input/derivati/fattori_completezza.csv")); fat[, data:=as.IDate(data)]
pred <- merge(pred, fat[,.(cod_reg,data,fattore)], by=c("cod_reg","data")); pred[, oc:=oss*fattore]
ond <- list(c("2026-05-21","2026-06-01"),c("2026-06-17","2026-07-01"),c("2026-07-07","2026-07-19"),c("2026-07-28","2026-08-16"),c("2026-08-27","2026-08-31"))
pred[, w:=Reduce(`|`, lapply(ond, function(o) data>=as.IDate(o[1]) & data<=as.IDate(o[2])))]
sp <- pred[data<="2026-05-14", .(k=sum(oc)/sum(atteso)), by=.(rip,eta)]
pred <- merge(pred, sp, by=c("rip","eta")); pred[, atk:=atteso*k]
cat("Ondate per ripartizione: trend vs calibrato\n")
print(pred[w==TRUE, .(oss=sum(oc), att=sum(atteso), pct=100*(sum(oc)/sum(atteso)-1), ecc=sum(oc-atteso), pct_cal=100*(sum(oc)/sum(atk)-1), ecc_cal=sum(oc-atk)), by=rip], digits=3)
cat("Ondate per eta:\n")
print(pred[w==TRUE, .(pct=100*(sum(oc)/sum(atteso)-1), ecc=sum(oc-atteso), pct_cal=100*(sum(oc)/sum(atk)-1), ecc_cal=sum(oc-atk)), by=eta][order(eta)], digits=3)
cat("Ondate per sesso:\n")
print(pred[w==TRUE, .(pct=100*(sum(oc)/sum(atteso)-1), ecc=sum(oc-atteso), ecc_cal=sum(oc-atk)), by=sesso], digits=3)
cat("totale:", pred[w==TRUE, sum(oc-atteso)], pred[w==TRUE, sum(oc-atk)], "MA:", pred[data>="2026-05-01"&data<="2026-08-31", sum(oc-atteso)], pred[data>="2026-05-01"&data<="2026-08-31", sum(oc-atk)], "\n")
# persistenza regionale spring->summer nei LOYO
bt <- as.data.table(read_parquet(paste0(P,"input/derivati/backtest_strato_giorno.parquet"))); bt <- bt[startsWith(prova,"loyo")]
bt[, md:=format(data,"%m-%d")]; bt <- merge(bt, prov, by="cod_prov")
r <- bt[, .(sp=sum(oss[md<="05-14"])/sum(atteso[md<="05-14"]), su=sum(oss[md>="05-15"&md<="08-31"&escluso==FALSE])/sum(atteso[md>="05-15"&md<="08-31"&escluso==FALSE])), by=.(anno,rip)]
r[, `:=`(sp_d=sp-mean(sp), su_d=su-mean(su)), by=anno]  # scarto dal valore nazionale-anno (media semplice rip)
cat("corr regionale (entro anno) spring vs summer non-caldi:", cor(r$sp_d, r$su_d), " pendenza:", coef(lm(su_d~sp_d,r))[2], "\n")
# idem per rip x eta
r2 <- bt[, .(sp=sum(oss[md<="05-14"])/sum(atteso[md<="05-14"]), su=sum(oss[md>="05-15"&md<="08-31"&escluso==FALSE])/sum(atteso[md>="05-15"&md<="08-31"&escluso==FALSE])), by=.(anno,rip,eta)]
r2[, `:=`(sp_d=sp-mean(sp), su_d=su-mean(su)), by=anno]
cat("corr rip x eta (entro anno):", cor(r2$sp_d, r2$su_d), " pendenza:", coef(lm(su_d~sp_d,r2))[2], "\n")
# persistenza età (entro anno): scarto dalla media dell'anno
r3 <- bt[, .(sp=sum(oss[md<="05-14"])/sum(atteso[md<="05-14"]), su=sum(oss[md>="05-15"&md<="08-31"&escluso==FALSE])/sum(atteso[md>="05-15"&md<="08-31"&escluso==FALSE])), by=.(anno,eta)]
r3[, `:=`(sp_d=sp-mean(sp), su_d=su-mean(su)), by=anno]
cat("corr eta (entro anno):", cor(r3$sp_d, r3$su_d), " pendenza:", coef(lm(su_d~sp_d,r3))[2], "\n")
