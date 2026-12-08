library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
tp <- as.data.table(read_parquet(paste0(P,"input/derivati/temperatura_provincia.parquet"))); tp[, data:=as.IDate(data)]
pop <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia.parquet")))[anno==2023, .(pop=as.numeric(sum(pop))), by=cod_prov]
tp <- merge(tp, pop, by="cod_prov"); tp[, `:=`(anno=year(data), md=format(data,"%m-%d"))]
tp <- tp[md>="05-01" & md<="08-31"]
nat <- tp[, .(tm=weighted.mean(tmean,pop)), by=.(data,anno,md)]
clim <- nat[anno<=2025, .(clim=mean(tm)), by=md]; nat <- merge(nat, clim, by="md"); nat[, an:=tm-clim]
print(nat[, .(an=mean(an), giorni_pos=sum(an>0), n=.N), by=anno][order(anno)], digits=3)
# climatologia 2011-2025 con 2026 escluso; con anni 2011-2025 includendo anomalie vs media dell'intero 2011-2025 anno medio
print(nat[, .(tm=mean(tm)), by=anno][order(anno)], digits=4)
