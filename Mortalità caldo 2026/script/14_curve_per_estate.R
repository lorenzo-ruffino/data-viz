# Curve temperatura-mortalità stimate per singola estate (grafico 05 dell'articolo).
#
# Per ogni estate Y il primo stadio stima una curva propria dell'anno (interazione tra la
# crossbasis e l'indicatore "anno diverso da Y"), con stagionalità comune a tutti gli anni
# (4 gradi di libertà); il secondo stadio combina le 110 province come nel modello principale.
# Le estati passate sono stimate senza i dati del 2026. Il rischio è cumulato sui 21 giorni
# successivi ed è espresso rispetto alla mediana estiva della provincia, su una griglia dal
# 50° al 99° percentile delle temperature provinciali di maggio-agosto. La colonna `temp` è
# la media tra le province (pesata per i decessi) della temperatura a quel percentile:
# 22,4 gradi alla mediana, 29,0 al 99° percentile.
# I margini (lo, hi) contengono solo l'errore di campionamento.
#
# Output: output/curve_rischio_per_estate.csv

# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/14_curve_per_estate.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))
source("script/dlnm_funzioni.R")

anni <- c(2012:2015, 2017:2019, 2021:2026)   # 2011 e 2016 non stimabili, 2020 fuori campione
df_stag <- 4L; own <- FALSE
dec <- carica_decessi(); temp <- carica_temperature(); ana <- carica_anagrafica()
dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)

fit_prov <- function(p, Y, amax) {
  spec <- modifica_spec("x", anno_max = amax, df_stag = df_stag)
  dp <- dec_s[J(p), .(data, n)]; tp <- temp[cod_prov == p]
  ds <- dati_stima_prov(dp, tp, spec); d <- ds$d
  argvar <- argvar_prov(tp, spec$tvar, spec$pct_var); arglag <- arglag_spec(spec)
  cb <- crossbasis(ds$X, lag = spec$lag, argvar = argvar, arglag = arglag)
  S <- base_stagione(d, spec)
  yy <- as.integer(as.character(d$anno))
  if (Y > amax) stop("Y>amax")
  if (own) { S <- cbind(S, S * (yy == Y)); colnames(S) <- paste0("s", seq_len(ncol(S))) }
  w <- as.numeric(yy != Y)
  zint <- unclass(cb) * w
  mod <- glm(d$n ~ cb + zint + d$anno + S + d$dow + d$fest, family = quasipoisson())
  ind <- grep("^cb", names(coef(mod))); iz <- grep("^zint", names(coef(mod)))
  cf <- coef(mod)[ind]; vc <- vcov(mod)[ind, ind]
  red <- riduci_cb(cf, vc, arglag, spec$lag)
  M <- cbind(diag(length(ind)), diag(length(ind)))
  cfo <- drop(M %*% coef(mod)[c(ind, iz)]); vco <- M %*% vcov(mod)[c(ind, iz), c(ind, iz)] %*% t(M)
  redo <- riduci_cb(cfo, vco, arglag, spec$lag)
  dist <- distr_temp(tp, spec$tvar)
  list(cod_prov = p, Y = red, O = redo, argvar = argvar, perc = dist$perc, media = dist$media,
       range = dist$range, ndec = sum(d$n), nY = sum(yy == Y), na = any(is.na(cf)))
}

meta_curva <- function(rs, which) {
  rs <- Filter(function(r) !r$na, rs)
  Y <- t(sapply(rs, function(r) r[[which]]$coef)); S <- lapply(rs, function(r) r[[which]]$vcov)
  md <- data.frame(media = sapply(rs, `[[`, "media"), range = sapply(rs, `[[`, "range"))
  mm <- mixmeta(Y ~ media + range, S = S, data = md, method = "reml", bscov = "unstr", control = list(maxiter = 500))
  w <- sapply(rs, `[[`, "ndec"); w <- w / sum(w)
  perc <- Reduce(`+`, Map(function(r, wi) r$perc * wi, rs, w))
  knots <- perc[c(101, 751, 901)]
  bk <- Reduce(`+`, Map(function(r, wi) r$argvar$Boundary.knots * wi, rs, w))
  nd <- data.frame(media = sum(md$media * w), range = sum(md$range * w))
  pred <- predict(mm, newdata = nd, vcov = TRUE)
  list(pred = pred, perc = perc, knots = knots, bk = bk)
}
curva_rr <- function(m, pctl_ref = 500, pcts = seq(500, 990, 5)) {
  # RR a ciascun percentile rispetto al percentile di riferimento (pctl_ref/10)
  x <- m$perc[pcts + 1]; xr <- m$perc[pctl_ref + 1]
  B <- onebasis(x, fun = "ns", knots = m$knots, Boundary.knots = m$bk)
  Br <- onebasis(xr, fun = "ns", knots = m$knots, Boundary.knots = m$bk)
  X <- scale(B, center = Br, scale = FALSE)
  est <- drop(X %*% m$pred$fit); se <- sqrt(rowSums((X %*% m$pred$vcov) * X))
  data.table(pct = pcts / 10, temp = x, rr = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se), se = se)
}
res <- list()
for (Y in anni) {
  t0 <- Sys.time()
  amax <- max(2025L, Y)   # gli anni passati sono stimati senza il 2026
  rs <- mclapply(sort(unique(dec_s$cod_prov)), function(p) tryCatch(fit_prov(p, Y, amax), error = function(e) list(err = conditionMessage(e), na = TRUE)),
                 mc.cores = N_CORE)
  nerr <- sum(sapply(rs, function(r) !is.null(r$err)))
  rs <- Filter(function(r) is.null(r$err), rs)
  mY <- meta_curva(rs, "Y"); mO <- meta_curva(rs, "O")
  cY <- curva_rr(mY, 500); cO <- curva_rr(mO, 500)
  cY[, `:=`(curva = "anno", Y = Y)]; cO[, `:=`(curva = "altri", Y = Y)]
  r <- rbind(cY, cO); r[, `:=`(df = df_stag, own = own, amax = amax, nprov_err = nerr)]
  res[[as.character(Y)]] <- r
  cat(Y, "tempo", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "err", nerr,
      " rischio al 99° percentile, anno:", round(cY[pct == 99, rr], 3),
      " altri anni:", round(cO[pct == 99, rr], 3), "\n")
}
fwrite(rbindlist(res)[curva == "anno"], file.path(DIR_OUT, "curve_rischio_per_estate.csv"))
