library(data.table)
P <- "../../"   # da lanciare da revisione/rev_eccesso
q <- fread(paste0(P,"output/qualita_rilasci_giornaliero.csv")); q[, `:=`(data=as.IDate(data), rilascio=as.character(as.IDate(rilascio)))]
fin <- q[rilascio=="2026-11-16", .(data, n_att=n)]
info <- data.table(rilascio=c("2025-08-05","2025-12-18","2026-05-14","2026-08-25"), chius=as.IDate(c("2025-06-30","2025-09-30","2026-03-31","2026-06-30")))
x <- merge(q[rilascio %in% info$rilascio], fin, by="data")
x <- merge(x, info, by="rilascio")
x[, `:=`(age=as.integer(as.IDate(rilascio)-data), d=as.integer(chius-data), rev=n_att/n-1)]
x <- x[d>=0 & age<=200]
g26 <- q[rilascio=="2026-11-16" & data>=as.IDate("2026-05-01") & data<=as.IDate("2026-08-31"), .(data,n)]
g26[, age:=as.integer(as.IDate("2026-11-16")-data)]; g26[, d:=age-47L]
fit <- function(dt, var, span=0.5) { m <- loess(as.formula(paste("rev ~", var)), data=dt, weights=n, span=span); m }
pr <- function(m, var, vals) pmax(0, predict(m, newdata=setNames(data.frame(pmin(vals,200)), var)))
A <- x[rilascio!="2025-12-18"]; B <- x
mA <- fit(A,"age"); mB <- fit(B,"age"); mC <- fit(A,"d"); mD <- fit(x[rilascio %in% c("2026-05-14","2026-08-25")],"age"); mE <- fit(B,"d")
g26[, `:=`(rA=pr(mA,"age",age), rB=pr(mB,"age",age), rC=pr(mC,"d",d), rD=pr(mD,"age",age), rE=pr(mE,"d",d))]
tot <- g26[, .(n=sum(n), A=sum(n*rA), B=sum(n*rB), C=sum(n*rC), D=sum(n*rD), E=sum(n*rE))]
print(tot)
print(g26[, .(A=sum(n*rA), B=sum(n*rB), C=sum(n*rC), D=sum(n*rD)), by=.(mese=month(data))])
# andamento per eta e d
print(x[, .(rev=sum(n_att)/sum(n)-1), by=.(rilascio, dcl=cut(d, c(-1,6,13,27,60,90,200)))][order(rilascio,dcl)], digits=3)
