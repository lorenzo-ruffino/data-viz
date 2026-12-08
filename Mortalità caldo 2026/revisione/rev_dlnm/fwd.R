source("script/dlnm_funzioni.R")   # da lanciare dalla cartella del progetto
dec <- carica_decessi(); temp <- carica_temperature(); dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)
ps <- readRDS(file.path(DIR_DLNM, "primo_stadio_curva_2026.rds"))
cat("mediana SE coef_red 2026:", round(apply(sapply(ps$prov,function(r)sqrt(diag(r$vcov_red))),1,median),2), "\n")
# SE del rr a p99 vs p50 per provincia (curva 2026)
se99 <- sapply(ps$prov, function(r){ B<-do.call(onebasis,c(list(x=c(r$perc[991],r$perc[501])),r$argvar)); x<-B[1,]-B[2,]; sqrt(drop(t(x)%*%r$vcov_red%*%x)) })
cat("SE log-RR p99-vs-p50 per provincia 2026: quantili", round(quantile(se99,c(.1,.5,.9)),2), " (principale: ")
ps0 <- readRDS(file.path(DIR_DLNM, "primo_stadio_principale.rds"))
se99b <- sapply(ps0$prov, function(r){ B<-do.call(onebasis,c(list(x=c(r$perc[991],r$perc[501])),r$argvar)); x<-B[1,]-B[2,]; sqrt(drop(t(x)%*%r$vcov_red%*%x)) })
cat(round(quantile(se99b,c(.1,.5,.9)),2), ")\n")
# forward anomalia con le curve ridotte BLUP (4 coef) : AF(giorno) = 1-exp(-(f(T)-f(Tclim))), x media decessi t..t+21
fwd <- function(nm) {
  mt <- readRDS(file.path(DIR_DLNM, sprintf("meta_%s.rds", nm)))
  dts <- seq(as.IDate("2026-05-01"), as.IDate("2026-08-31"), by=1)
  tot <- sapply(names(mt$prov), function(p){
    r <- mt$prov[[p]]; dp <- dec_s[J(r$cod_prov)]; tp <- temp[cod_prov==r$cod_prov]
    x0 <- tp$tmean[match(dts, tp$data)]
    cl <- climatologia(tp, "tmean")[giorno_stagione(dts)+1]
    Bx <- do.call(onebasis, c(list(x=x0), r$argvar)); Bc <- do.call(onebasis, c(list(x=cl), r$argvar))
    lp <- drop((Bx-Bc) %*% r$coef_red_blup4)
    fut <- sapply(dts, function(d){ v <- dp$n[match(d+0:21, dp$data)]; mean(v, na.rm=TRUE)})
    c(all=sum(fut*(1-exp(-lp))), maggio=sum((fut*(1-exp(-lp)))[month(dts)==5]), ago=sum((fut*(1-exp(-lp)))[month(dts)==8]),
      lug=sum((fut*(1-exp(-lp)))[month(dts)==7]), giu=sum((fut*(1-exp(-lp)))[month(dts)==6]))
  })
  round(rowSums(tot))
}
for (nm in c("principale","curva_2026","senza_2026","tv_lin")) { cat(nm, "forward anomalia (22 gg di decessi attribuiti all'esposizione):\n"); print(fwd(nm)) }
