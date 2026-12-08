library(data.table)
P <- "../../"   # da lanciare da revisione/rev_eccesso
f <- fread(paste0(P,"input/derivati/fattori_completezza.csv")); f[, data:=as.IDate(data)]
print(f[cod_reg==1 & data %in% as.IDate(c("2026-05-01","2026-06-01","2026-07-01","2026-07-15","2026-08-01","2026-08-15","2026-08-31","2026-09-15","2026-09-30")), .(data,eta_dato,rev_naz)])
q <- fread(paste0(P,"output/qualita_rilasci_giornaliero.csv")); q[, data:=as.IDate(data)]
print(q[, .N, by=rilascio])
# ultimi 7 vs 7 precedenti per rilascio e ultimi 28
chius <- c("2025-08-05"="2025-06-30","2025-12-18"="2025-09-30","2026-03-31"="2025-12-31","2026-05-14"="2026-03-31","2026-08-25"="2026-06-30","2026-11-16"="2026-09-30")
for (r in names(chius)) {
  ch <- as.IDate(chius[r]); x <- q[rilascio==r]
  l7 <- x[data>ch-7, sum(n)]; p7 <- x[data<=ch-7 & data>ch-14, sum(n)]; p28 <- x[data<=ch-7 & data>ch-35, sum(n)]/4
  cat(r, " ult7/prec7:", round(l7/p7,3), " ult7/media4sett prec:", round(l7/p28,3), "\n")
}
# Rilascio 2025-12-18: giorni finali per vedere la forma, rispetto all'ultimo rilascio
fin <- q[rilascio=="2026-11-16", .(data, fin=n)]
x <- merge(q[rilascio=="2025-12-18", .(data,n)], fin, by="data")
x[, rev:=fin/n-1]; print(tail(x[data>="2025-09-01"], 30), digits=3)
# Anche per il rilascio 2025-08-05 e 2026-08-25
for (r in c("2025-08-05","2026-05-14","2026-08-25")) { x <- merge(q[rilascio==r, .(data,n)], fin, by="data"); x[, rev:=fin/n-1]; cat(r,"\n"); print(tail(x,14), digits=3) }
