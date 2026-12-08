# Morti attribuibili al caldo anomalo del 2026 con la curva propria del 2026, al variare del
# controllo della stagionalità: quanto dipende la stima dal modo in cui il modello separa
# l'andamento normale dei decessi durante l'estate dall'effetto delle temperature.
#
# Per ogni variante: curva propria del 2026 (interazione tra crossbasis e "anno diverso dal
# 2026") e curva degli altri anni; stagionalità con 3, 4, 6 o 8 gradi di libertà, comune a
# tutti gli anni oppure propria del 2026 (`stag_propria`). Morti attribuibili all'anomalia
# rispetto alla climatologia 2011-2025, in avanti (forward: attribuiti al giorno di
# esposizione), con le stime provinciali BLUP della curva cumulata. Solo stime puntuali.
# La tabella output/attribuibili_sensibilita.csv usa invece la prospettiva all'indietro
# (backward): con stagionalità comune a 4 gdl dà 11.289, qui 10.358.
#
# Output: output/attribuibili_stagionalita_2026.csv  (circa 8 minuti)

# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/15_stagionalita_2026.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))
source("script/dlnm_funzioni.R")

dec <- carica_decessi(); temp <- carica_temperature(); dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)
provs <- sort(unique(dec_s$cod_prov)); dts <- seq(as.IDate("2026-05-01"), as.IDate("2026-08-31"), by = 1)
run <- function(df_stag, own, Y = 2026, amax = 2026) {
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
  }, mc.cores = N_CORE)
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
cfg <- CJ(stag_propria = c(FALSE, TRUE), df_stag = c(3L, 4L, 6L, 8L))[!(stag_propria & df_stag == 3L)]
tab <- rbindlist(lapply(seq_len(nrow(cfg)), function(k) {
  r <- run(cfg$df_stag[k], cfg$stag_propria[k])
  cat("gdl", cfg$df_stag[k], "stagionalità propria", cfg$stag_propria[k], ":", r, "\n")
  data.table(df_stag = cfg$df_stag[k], stag_propria = cfg$stag_propria[k],
             curva_2026_mag_ago = r[["Y_tot"]], curva_2026_agosto = r[["Y_ago"]],
             curva_altri_anni_mag_ago = r[["O_tot"]], curva_altri_anni_agosto = r[["O_ago"]])
}))
fwrite(tab, file.path(DIR_OUT, "attribuibili_stagionalita_2026.csv"))
print(tab)
