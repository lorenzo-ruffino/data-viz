library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
ps <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia_eta_singola.parquet")))
n <- ps[, .(pop=sum(as.numeric(pop))), by=.(anno,eta,sesso)]
setorder(n, sesso, eta, anno)
# sopravvivenza di coorte: pop(a,anno)/pop(a-1,anno-1)
n[, prev := shift(pop), by=.(sesso,eta)]
n2 <- merge(n, n[, .(sesso, eta=eta+1L, anno=anno+1L, pop_prev=pop)], by=c("sesso","eta","anno"))
n2[, sv := pop/pop_prev]
w <- n2[eta %between% c(80,99) & anno>=2019, .(sv=sum(pop)/sum(pop_prev)), by=.(anno, grp=fcase(eta<85,"80-84",eta<90,"85-89",eta<95,"90-94",default="95-99"), sesso)]
print(dcast(w, grp+sesso~anno, value.var="sv"), digits=4)
