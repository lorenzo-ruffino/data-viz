library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
pop <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia.parquet")))
print(head(pop)); print(pop[, .(n=.N), by=anno][order(anno)])
pn <- pop[, .(pop=sum(pop)), by=.(anno,eta,sesso)]
w <- dcast(pn, anno ~ eta+sesso, value.var="pop"); print(w)
# yoy growth
setorder(pn, eta, sesso, anno)
pn[, g := pop/shift(pop)-1, by=.(eta,sesso)]
print(dcast(pn, anno ~ eta+sesso, value.var="g"), digits=3)
