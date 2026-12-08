source("script/dlnm_funzioni.R")   # da lanciare dalla cartella del progetto
OUT <- "revisione/rev_dlnm"
dec <- carica_decessi(); temp <- carica_temperature(); dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)
provs <- sort(unique(dec_s$cod_prov))
oos <- function(Yh, prev) {
  rbindlist(mclapply(provs, function(p) {
    spec <- modifica_spec("x", anno_max = Yh - 1)
    tp <- temp[cod_prov == p]; dp <- dec_s[J(p), .(data, n)]
    ds <- dati_stima_prov(dp, tp, spec)
    argvar <- argvar_prov(tp, "tmean", spec$pct_var); arglag <- arglag_spec(spec)
    cb <- crossbasis(ds$X, lag = 21, argvar = argvar, arglag = arglag)
    d <- ds$d; S <- base_stagione(d, spec)
    mod <- glm(d$n ~ cb + d$anno + S + d$dow + d$fest, family = quasipoisson())
    nd <- dp[year(data) == Yh & month(data) %in% 5:8 & data <= DATA_FINE]
    X2 <- matrice_lag(tp, "tmean", nd$data, 21); ok <- complete.cases(X2); nd <- nd[ok]; X2 <- X2[ok, , drop = FALSE]
    cb2 <- crossbasis(X2, lag = 21, argvar = argvar, arglag = arglag)
    S2 <- predict(S, giorno_stagione(nd$data)); colnames(S2) <- colnames(S)
    b <- coef(mod); dw <- wday(nd$data)
    lp <- b[1] + unclass(cb2) %*% b[grep("^cb", names(b))] + b[paste0("d$anno", prev)] +
      S2 %*% b[paste0("S", colnames(S2))] + ifelse(dw == 1, 0, b[paste0("d$dow", dw)]) + festivi(nd$data) * b["d$fest"]
    data.table(Yh = Yh, cod_prov = p, data = nd$data, n = nd$n, pred = exp(drop(lp)))
  }, mc.cores = 8))
}
res <- rbindlist(lapply(list(c(2013,2012),c(2014,2013),c(2015,2014),c(2016,2015),c(2017,2016),c(2018,2017),c(2019,2018),c(2021,2019),c(2022,2021),c(2023,2022),c(2024,2023),c(2025,2024),c(2026,2025)),
                  function(a) oos(a[1], a[2])))
res[, mese := month(data)]
t1 <- res[, .(oss = sum(n), pred = sum(pred)), by = .(Yh, mese)][, rapp := oss / pred]
print(dcast(t1, Yh ~ mese, value.var = "rapp"), digits = 3)
t2 <- res[mese %in% 6:8, .(oss = sum(n), pred = sum(pred)), by = Yh][, rapp := oss / pred]
print(t2, digits = 4)
fwrite(t1, file.path(OUT, "oos_mese_anno.csv"))
