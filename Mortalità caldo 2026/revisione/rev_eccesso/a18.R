library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
ps <- as.data.table(read_parquet(paste0(P,"input/derivati/popolazione_provincia_eta_singola.parquet")))
n <- ps[, .(pop=sum(as.numeric(pop))), by=.(anno,eta,sesso)]
dec <- as.data.table(read_parquet(paste0(P,"input/derivati/decessi_provincia.parquet")))
dd <- dec[eta=="85+" & year(data)<=2025, .(D=sum(n)), by=.(anno=year(data), sesso)]
p85 <- n[eta>=85, .(p85=sum(pop)), by=.(anno,sesso)]
p84 <- n[eta==84, .(p84=pop), by=.(anno,sesso)]
x <- Reduce(function(a,b) merge(a,b,by=c("anno","sesso")), list(p85,p84))
x <- merge(x, x[, .(anno=anno-1L, sesso, p85n=p85)], by=c("anno","sesso"))   # p85 anno+1
x <- merge(x, dd, by=c("anno","sesso"))
# decessi impliciti: p85(y) + p84(y)*s - p85(y+1) con s=0.955 (F) / 0.935 (M) costante
x[, s:=ifelse(sesso=="F",0.955,0.935)]
x[, impl := p85 + p84*s - p85n]
x[, rapp := D/impl]
print(x[anno>=2014, .(anno,sesso,D,impl=round(impl),rapp=round(rapp,3))][order(sesso,anno)])
