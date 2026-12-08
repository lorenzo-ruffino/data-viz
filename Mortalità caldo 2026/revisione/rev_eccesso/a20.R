library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
tp <- as.data.table(read_parquet(paste0(P,"input/derivati/temperatura_provincia.parquet"))); tp[, data:=as.IDate(data)]
pop <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia.parquet")))[anno==2023, .(pop=as.numeric(sum(pop))), by=cod_prov]
tp <- merge(tp, pop, by="cod_prov"); tp[, `:=`(anno=year(data), md=format(data,"%m-%d"))]
print(tp[, .(min=min(data), max=max(data)), by=anno][anno %in% c(2014,2020,2026)])
nat <- tp[, .(tm=weighted.mean(tmean,pop)), by=.(data,anno,md)]
clim <- nat[anno %between% c(2011,2025), .(clim=mean(tm)), by=md]; nat <- merge(nat, clim, by="md"); nat[, an:=tm-clim]
sp <- nat[md>="05-01" & md<="05-14", .(an_maggio1_14=mean(an)), by=anno]  # solo maggio disponibile per tutti gli anni
sp2 <- nat[anno>=2020 & md>="04-01" & md<="05-14", .(an_apr_mag=mean(an)), by=anno]
print(sp[order(anno)], digits=3); print(sp2[order(anno)], digits=3)
r <- fread("a1_spring_vs_summer.csv")[startsWith(prova,"loyo")][, anno:=as.integer(sub("loyo_","",prova))]
x <- merge(r, sp, by="anno"); print(x[, .(anno, sp, an_maggio1_14)], digits=3); cat("cor sp vs anomalia 1-14 maggio:", cor(x$sp, x$an_maggio1_14), "\n")
