source("script/dlnm_funzioni.R")   # da lanciare dalla cartella del progetto
for (nm in c("principale","curva_2026")) {
  mt <- readRDS(file.path(DIR_DLNM, sprintf("meta_%s.rds", nm)))
  # media tra province (pesi uguali) del log-RR per lag a p99 vs p50
  L <- sapply(mt$prov, function(r) {
    C <- do.call(onebasis, c(list(x = 0:21), r$arglag))
    Bx <- do.call(onebasis, c(list(x = c(r$perc[991], r$perc[501])), r$argvar)); xb <- Bx[1,] - Bx[2,]
    nl <- ncol(C); cf <- matrix(r$coef, nl, length(xb))   # coefs ordinati: var piu' lento? verifica sotto
    # crossbasis: colonne v1.l1..v1.lk, v2.l1.. -> matrice nl x nv per colonna
    Mc <- matrix(r$coef, nrow = nl, ncol = length(xb))
    drop(C %*% (Mc %*% xb))
  })
  m <- rowMeans(L)
  cat(nm, "log-RR per lag (p99 vs p50, media province): lag0", round(m[1],4), "lag1", round(m[2],4), "lag3", round(m[4],4), "lag7", round(m[8],4), "lag14", round(m[15],4), "lag21", round(m[22],4),
      "| somma", round(sum(m),3), "=> RR cumulato", round(exp(sum(m)),3), " RR solo lag0", round(exp(m[1]),3), "\n")
}
