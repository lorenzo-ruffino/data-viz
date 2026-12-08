# Placebo: curva di un singolo anno Y (interazione crossbasis x (anno != Y)), stessa procedura di curva_2026
source("script/dlnm_funzioni.R")   # da lanciare dalla cartella del progetto
OUT <- "revisione/rev_dlnm"
args <- commandArgs(TRUE)
anni <- as.integer(strsplit(args[1], ",")[[1]])
df_stag <- as.integer(args[2]); own <- as.logical(args[3]); amax <- as.integer(args[4])
tag <- args[5]
dec <- carica_decessi(); temp <- carica_temperature(); ana <- carica_anagrafica()
dec_s <- decessi_strato(dec); setkey(dec_s, cod_prov, data)
fr <- fread(file.path(DIR_DER, "fattori_completezza.csv"))[, .(cod_reg, data = as.IDate(data), fattore)]
dec_s <- merge(dec_s, ana[, .(cod_prov, cod_reg)], by = "cod_prov")
dec_s <- merge(dec_s, fr, by = c("cod_reg", "data"), all.x = TRUE)
dec_s[!is.na(fattore), n := n * fattore]; setkey(dec_s, cod_prov, data)

fit_prov <- function(p, Y) {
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
curva_rr <- function(m, pctl_ref = 500, pcts = c(10, 25, 50, 75, 90, 975, 990)) {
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
  rs <- mclapply(sort(unique(dec_s$cod_prov)), function(p) tryCatch(fit_prov(p, Y), error = function(e) list(err = conditionMessage(e), na = TRUE)),
                 mc.cores = 8)
  nerr <- sum(sapply(rs, function(r) !is.null(r$err)))
  rs <- Filter(function(r) is.null(r$err), rs)
  mY <- meta_curva(rs, "Y"); mO <- meta_curva(rs, "O")
  cY <- curva_rr(mY, 500); cO <- curva_rr(mO, 500)
  cY[, `:=`(curva = "anno", Y = Y)]; cO[, `:=`(curva = "altri", Y = Y)]
  # contrasto a 99 pct relativo a p50: log-ratio (anno - altri), SE assumendo indipendenza (approssimazione)
  r <- rbind(cY, cO); r[, `:=`(df = df_stag, own = own, amax = amax, nprov_err = nerr)]
  res[[as.character(Y)]] <- r
  cat(Y, "tempo", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "err", nerr,
      " p99 anno:", round(cY[pct == 99, rr], 3), " altri:", round(cO[pct == 99, rr], 3),
      " p50-vs-MMT n/a\n")
}
fwrite(rbindlist(res), file.path(OUT, sprintf("placebo_%s.csv", tag)))
