source("script/dlnm_funzioni.R")   # da lanciare dalla cartella del progetto
dec <- carica_decessi(); temp <- carica_temperature(); dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)
provs <- sort(unique(dec_s$cod_prov))
res <- rbindlist(mclapply(provs, function(p) {
  spec <- modifica_spec("x", anno_max = 2025)
  tp <- temp[cod_prov == p]; dp <- dec_s[J(p), .(data, n)]
  ds <- dati_stima_prov(dp, tp, spec)
  argvar <- argvar_prov(tp, "tmean", spec$pct_var); arglag <- arglag_spec(spec)
  cb <- crossbasis(ds$X, lag = 21, argvar = argvar, arglag = arglag)
  d <- ds$d; S <- base_stagione(d, spec)
  mod <- glm(d$n ~ cb + d$anno + S + d$dow + d$fest, family = quasipoisson())
  nd <- dp[year(data) == 2026 & month(data) %in% 5:8 & data <= DATA_FINE]
  X2 <- matrice_lag(tp, "tmean", nd$data, 21)
  cb2 <- crossbasis(X2, lag = 21, argvar = argvar, arglag = arglag)
  S2 <- predict(S, giorno_stagione(nd$data)); colnames(S2) <- colnames(S)
  b <- coef(mod); dw <- wday(nd$data)
  base <- b[1] + unclass(cb2) %*% b[grep("^cb", names(b))] + S2 %*% b[paste0("S", colnames(S2))] +
    ifelse(dw == 1, 0, b[paste0("d$dow", dw)]) + festivi(nd$data) * b["d$fest"]
  ye <- b[grep("^d\\$anno", names(b))]; names(ye) <- sub("d\\$anno", "", names(ye)); ye <- c("2011" = 0, ye)
  out <- data.table(cod_prov = p, data = nd$data, n = nd$n, mese = month(nd$data),
    p25 = exp(drop(base) + ye["2025"]), p2425 = exp(drop(base) + mean(ye[c("2024","2025")])),
    p2325 = exp(drop(base) + mean(ye[c("2023","2024","2025")])), p2125 = exp(drop(base) + mean(ye[c("2021","2022","2023","2024","2025")])),
    nocalore = NA)
  attr(out, "ye") <- ye; out
}, mc.cores = 8))
t <- res[, lapply(.SD, sum), by = mese, .SDcols = c("n","p25","p2425","p2325","p2125")]
print(t[, .(mese, oss = n, r25 = n/p25, r2425 = n/p2425, r2325 = n/p2325, r2125 = n/p2125)], digits = 3)
print(res[, .(rapp25 = sum(n)/sum(p25), rapp2425 = sum(n)/sum(p2425), rapp2325 = sum(n)/sum(p2325), rapp2125 = sum(n)/sum(p2125))], digits = 3)
