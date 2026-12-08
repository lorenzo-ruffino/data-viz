library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
pred <- as.data.table(read_parquet(paste0(P,"input/derivati/attesi_strato_giorno.parquet"))); pred[, data:=as.IDate(data)]
comuni <- fread(paste0(P,"input/derivati/comuni.csv"), encoding="Latin-1", colClasses=list(character="cod_comune"))
prov <- unique(comuni[,.(cod_prov,cod_reg)])
pred <- merge(pred, prov, by="cod_prov")
pred[, rip:=fcase(cod_reg %in% c(1,2,3,7),"Nord-Ovest", cod_reg %in% c(4,5,6,8),"Nord-Est", cod_reg %in% 9:12,"Centro", cod_reg %in% 13:18,"Sud", default="Isole")]
fat <- fread(paste0(P,"input/derivati/fattori_completezza.csv")); fat[, data:=as.IDate(data)]
pred <- merge(pred, fat[,.(cod_reg,data,fattore)], by=c("cod_reg","data")); pred[, oc:=oss*fattore]
sp <- pred[data<="2026-05-14", .(O=sum(oc), E=sum(atteso)), by=.(rip,eta)]; sp[, k:=O/E]
print(dcast(sp, rip~eta, value.var="k"), digits=3)
print(pred[data<="2026-05-14", .(k=sum(oc)/sum(atteso)), by=rip], digits=3)
print(pred[data<="2026-05-14", .(k=sum(oc)/sum(atteso)), by=eta], digits=3)
# MA O/E per rip
print(pred[data>="2026-05-01" & data<="2026-08-31", .(oe=sum(oc)/sum(atteso)), by=rip], digits=3)
# set to check double count: duplicates in pred
print(pred[, .N, by=.(cod_prov,eta,sesso,data)][N>1])
# eccesso se calibrazione solo su eta 65+ o per età
