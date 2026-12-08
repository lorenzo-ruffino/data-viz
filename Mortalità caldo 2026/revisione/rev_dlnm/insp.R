suppressPackageStartupMessages({library(data.table)})
D <- "input/derivati/dlnm/"
for (nm in c("principale","curva_2026","tv_lin")) {
  ps <- readRDS(paste0(D,"primo_stadio_",nm,".rds"))
  pr <- ps$prov
  cat(nm, "n prov", length(pr), "err", sum(sapply(pr,function(r)!is.null(r$errore))), "NAcoef", sum(sapply(pr,function(r)isTRUE(r$na_coef))),
      "nonconv", sum(sapply(pr,function(r)isFALSE(r$conv))), "disp med", round(median(sapply(pr,function(r)r$disp)),2),
      "nobs med", median(sapply(pr,function(r)r$nobs)), "\n")
  cat("  SE medio coef_red (4):", round(rowMeans(sapply(pr,function(r)sqrt(diag(r$vcov_red)))),3), "\n")
  if (!is.null(pr[[1]]$coef_red_prima)) cat("  SE medio coef_red_prima:", round(rowMeans(sapply(pr,function(r)sqrt(diag(r$vcov_red_prima)))),3),"\n")
}
mt <- readRDS(paste0(D,"meta_curva_2026.rds"))
print(mt$stat)
print(summary(mt$m_red))
