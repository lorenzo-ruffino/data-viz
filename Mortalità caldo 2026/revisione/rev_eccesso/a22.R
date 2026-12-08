library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
ps <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia_eta_singola.parquet")))
n <- ps[, .(pop=sum(as.numeric(pop))), by=.(anno,eta,sesso)]
n[, cl:=fcase(eta<=64,"0-64",eta<=74,"65-74",eta<=84,"75-84",default="85+")]
m <- n[, .(eta_media=weighted.mean(eta+0.5, pop)), by=.(anno,cl)]
w <- dcast(m, anno~cl, value.var="eta_media"); print(w, digits=4)
# variazione annua dell'età media
w2 <- copy(w); for (c in c("0-64","65-74","75-84","85+")) w2[, (c):=get(c)-shift(get(c))]; print(w2, digits=3)
