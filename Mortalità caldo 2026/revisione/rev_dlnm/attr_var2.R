# Attribuibili forward 'anomalia' 2026 (curva ridotta BLUP) per varianti del controllo della stagionalita', curva 2026 e curva "altri"
source("script/dlnm_funzioni.R")   # da lanciare dalla cartella del progetto
dec <- carica_decessi(); temp <- carica_temperature(); dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)
provs <- sort(unique(dec_s$cod_prov)); Yy <- as.integer(commandArgs(TRUE)[1]); dts <- seq(as.IDate(sprintf("%d-05-22", Yy)), as.IDate(sprintf("%d-08-31", Yy)), by = 1)
run <- function(df_stag, own, Y = Yy, amax = ifelse(Yy==2026,2026,2025)) {
  fits <- mclapply(provs, function(p) {
    spec <- modifica_spec("x", anno_max = amax, df_stag = df_stag)
    dp <- dec_s[J(p), .(data, n)]; tp <- temp[cod_prov == p]
    ds <- dati_stima_prov(dp, tp, spec); d <- ds$d
    argvar <- argvar_prov(tp, "tmean", spec$pct_var); arglag <- arglag_spec(spec)
    cb <- crossbasis(ds$X, lag = 21, argvar = argvar, arglag = arglag)
    S <- base_stagione(d, spec); yy <- as.integer(as.character(d$anno))
    if (own) { S <- cbind(S, S * (yy == Y)); colnames(S) <- paste0("s", seq_len(ncol(S))) }
    zint <- unclass(cb) * as.numeric(yy != Y)
    mod <- glm(d$n ~ cb + zint + d$anno + S + d$dow + d$fest, family = quasipoisson())
    ind <- grep("^cb", names(coef(mod))); iz <- grep("^zint", names(coef(mod)))
    red <- riduci_cb(coef(mod)[ind], vcov(mod)[ind, ind], arglag, 21)
    M <- cbind(diag(length(ind)), diag(length(ind)))
    redo <- riduci_cb(drop(M %*% coef(mod)[c(ind, iz)]), M %*% vcov(mod)[c(ind, iz), c(ind, iz)] %*% t(M), arglag, 21)
    dist <- distr_temp(tp, "tmean")
    list(p = p, Y = red, O = redo, argvar = argvar, media = dist$media, range = dist$range)
  }, mc.cores = 8)
  out <- c()
  for (w in c("Y", "O")) {
    Yc <- t(sapply(fits, function(r) r[[w]]$coef)); S <- lapply(fits, function(r) r[[w]]$vcov)
    md <- data.frame(media = sapply(fits, `[[`, "media"), range = sapply(fits, `[[`, "range"))
    mm <- mixmeta(Yc ~ media + range, S = S, data = md, method = "reml", bscov = "unstr", control = list(maxiter = 500))
    bl <- blup(mm)
    tot <- sapply(seq_along(fits), function(i) {
      r <- fits[[i]]; p <- r$p; dp <- dec_s[J(p)]; tp <- temp[cod_prov == p]
      x0 <- tp$tmean[match(dts, tp$data)]; cl <- climatologia(tp, "tmean")[giorno_stagione(dts) + 1]
      Bx <- do.call(onebasis, c(list(x = x0), r$argvar)); Bc <- do.call(onebasis, c(list(x = cl), r$argvar))
      lp <- drop((Bx - Bc) %*% bl[i, ])
      fut <- sapply(dts, function(d) mean(dp$n[match(d + 0:21, dp$data)], na.rm = TRUE))
      a <- fut * (1 - exp(-lp)); c(sum(a), sum(a[month(dts) == 8]))
    })
    out <- c(out, setNames(round(rowSums(tot)), paste0(w, c("_tot", "_ago"))))
  }
  out
}
for (cfg in list(c(4,0),c(4,1),c(6,1))) {
  cat("Y", Yy, "df", cfg[1], "own", cfg[2], ": "); print(run(cfg[1], cfg[2] == 1))
}
