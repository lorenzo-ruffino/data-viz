library(data.table)
for (f in c("placebo_pl_a2025.csv","placebo_repro.csv")) {
 x <- fread(f); a <- x[curva=="anno"&pct==99,.(Y,rr_anno=rr,lo,hi,se)]; o <- x[curva=="altri"&pct==99,.(Y,rr_altri=rr,se_o=se)]
 m <- merge(a,o,by="Y"); m[,z:=(log(rr_anno)-log(rr_altri))/sqrt(se^2+se_o^2)]
 # p25 e p10
 c25 <- x[curva=="anno"&pct==2.5|FALSE]
 print(f); print(m[,.(Y,anno=round(rr_anno,3),lo=round(lo,3),hi=round(hi,3),altri=round(rr_altri,3),z=round(z,2))])
}
x <- fread("placebo_pl_a2025.csv"); print(x[curva=="anno"&Y%in%c(2022,2024,2025)][order(Y,pct),.(Y,pct,t=round(temp,1),rr=round(rr,3),lo=round(lo,3),hi=round(hi,3))])
