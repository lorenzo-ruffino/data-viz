# Numeri citati nell'articolo che non escono dalle altre tabelle, più due controlli chiesti
# dalla revisione del codice del 7/12/2026.
#
# 1. Temperatura: scarto medio di maggio-agosto dalla media 2011-2025, estate per estate
#    (media nazionale pesata con la popolazione provinciale al 1° gennaio 2026), e numero di
#    giorni del 2026 sopra la norma, calcolato sul dato non arrotondato.
# 2. Ondate: le cinque ondate sono date fisse scritte negli script. Qui si confrontano con
#    regole automatiche sull'anomalia nazionale (soglia, durata minima, giorni più freschi
#    tollerati in mezzo) per vedere quanto cambia l'eccesso di decessi.
# 3. Decessi osservati, grezzi e corretti per la completezza, e relazione giornaliera tra
#    decessi e anomalia della temperatura.
# 4. Province nei giorni di ondata: decessi in più per grado di anomalia, con e senza
#    effetti fissi di ripartizione (Nord-Ovest, Nord-Est, Centro, Sud, Isole).
#
# Input:  input/derivati/temperatura_provincia.parquet, popolazione_provincia.parquet,
#         output/eccesso_italia_giornaliero.csv, output/geografia_province.csv
# Output: output/temperatura_estati.csv, output/sensibilita_ondate.csv,
#         output/numeri_articolo.csv

library(data.table)
library(arrow)

# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/28_numeri_articolo.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))

ONDATE <- data.table(
  periodo = c("ondata 21 maggio-1 giugno", "ondata 17 giugno-1 luglio", "ondata 7-19 luglio",
              "ondata 28 luglio-16 agosto", "ondata 27-31 agosto"),
  inizio = as.IDate(c("2026-05-21", "2026-06-17", "2026-07-07", "2026-07-28", "2026-08-27")),
  fine   = as.IDate(c("2026-06-01", "2026-07-01", "2026-07-19", "2026-08-16", "2026-08-31")))
ONDATE[, giorni := as.integer(fine - inizio) + 1L]
stopifnot(sum(ONDATE$giorni) == 65)

numeri <- list()
voce <- function(nome, valore, inf = NA_real_, sup = NA_real_, nota = "") {
  numeri[[length(numeri) + 1]] <<- data.table(voce = nome, valore = valore, inf = inf, sup = sup, nota = nota)
}
perc_grado <- function(m, v) {
  b <- coef(m)[[v]]; es <- sqrt(vcov(m)[v, v])
  100 * (exp(b + c(0, -1.96, 1.96) * es) - 1)
}

# ---- 1. Temperatura ---------------------------------------------------------------------

tp <- as.data.table(read_parquet("input/derivati/temperatura_provincia.parquet"))
tp[, data := as.IDate(data)]
tp <- tp[month(data) %between% c(5, 8)]
popw <- as.data.table(read_parquet("input/derivati/popolazione_provincia.parquet"))[
  anno == 2026, .(pop = sum(pop)), by = cod_prov]
naz <- popw[tp, on = "cod_prov"][, .(tmean = weighted.mean(tmean, pop)), keyby = data]
naz[, `:=`(anno = year(data), md = format(data, "%m-%d"))]
clim <- naz[anno %between% c(2011, 2025), .(tmean_clim = mean(tmean)), by = md]
naz <- clim[naz, on = "md"][, anomalia := tmean - tmean_clim]
stopifnot(naz[, .N, by = anno][, all(N == 123)])

estati <- naz[, .(tmean = mean(tmean), anomalia = mean(anomalia),
                  giorni_sopra_norma = sum(anomalia > 0)), keyby = anno]
fwrite(estati[, .(anno, tmean = round(tmean, 2), anomalia = round(anomalia, 2), giorni_sopra_norma)],
       "output/temperatura_estati.csv")
cat("Temperatura media di maggio-agosto, scarto dalla media 2011-2025:\n")
print(estati[, .(anno, tmean = round(tmean, 2), anomalia = round(anomalia, 2), giorni_sopra_norma)])
a26 <- naz[anno == 2026]
voce("Scarto della temperatura media dalla norma 2011-2025, maggio-agosto 2026 (gradi)", estati[anno == 2026, anomalia])
voce("Scarto della temperatura media dalla norma 2011-2025, maggio-agosto 2022 (gradi)", estati[anno == 2022, anomalia])
voce("Giorni del 2026 sopra la norma, su 123", sum(a26$anomalia > 0),
     nota = sprintf("%d con il dato arrotondato a un decimale; i giorni entro 0,05 gradi dalla norma sono %d",
                    sum(round(a26$anomalia, 1) > 0), sum(abs(a26$anomalia) < 0.05)))
voce("Posto del 2026 tra le estati dal 2011, per temperatura media", estati[, rank(-tmean)[anno == 2026]])

# ---- 2. Ondate: date fisse e regole automatiche -----------------------------------------

gg <- fread("output/eccesso_italia_giornaliero.csv")[, data := as.IDate(data)]
gg <- gg[data >= "2026-05-01" & data <= "2026-08-31"]
stopifnot(nrow(gg) == 123, max(abs(gg$anomalia - round(a26$anomalia, 1))) < 1e-9)
gg[, anomalia := a26$anomalia]   # non arrotondata
gg[, ondata := Reduce(`|`, Map(function(i, f) data >= i & data <= f, ONDATE$inizio, ONDATE$fine))]

riassunto <- function(h, definizione, soglia = NA_real_, durata_min = NA_integer_, buco = NA_integer_) {
  r <- rle(h); fine <- cumsum(r$lengths); ini <- fine - r$lengths + 1
  data.table(definizione, soglia, durata_min, buco, ondate = sum(r$values), giorni = sum(h),
             eccesso = round(sum(gg$eccesso[h])),
             ecc_perc = round(100 * sum(gg$eccesso[h]) / sum(gg$atteso[h]), 1),
             periodi = paste(format(gg$data[ini[r$values]], "%d/%m"),
                             format(gg$data[fine[r$values]], "%d/%m"), sep = "-", collapse = " "))
}
# giorni con anomalia >= soglia; i tratti più freschi lunghi fino a `buco` giorni tra due tratti
# caldi vengono uniti; i tratti caldi più corti di `durata_min` giorni vengono scartati
regola <- function(soglia, durata_min, buco) {
  h <- gg$anomalia >= soglia
  r <- rle(h); fine <- cumsum(r$lengths); ini <- fine - r$lengths + 1
  for (j in which(!r$values & r$lengths <= buco & ini > 1 & fine < length(h))) h[ini[j]:fine[j]] <- TRUE
  r <- rle(h); fine <- cumsum(r$lengths); ini <- fine - r$lengths + 1
  for (j in which(r$values & r$lengths < durata_min)) h[ini[j]:fine[j]] <- FALSE
  riassunto(h, "regola automatica", soglia, durata_min, buco)
}
griglia <- CJ(soglia = c(2, 2.5, 3), durata_min = c(3L, 5L), buco = 0:2)
sens <- rbind(riassunto(gg$ondata, "date dell'articolo"),
              rbindlist(Map(regola, griglia$soglia, griglia$durata_min, griglia$buco)))
fwrite(sens, "output/sensibilita_ondate.csv")
cat("\nOndate, date dell'articolo e regole automatiche:\n")
print(sens[, .(definizione, soglia, durata_min, buco, ondate, giorni, eccesso, ecc_perc)])
aut <- sens[definizione == "regola automatica"]
voce("Decessi in più nei giorni di ondata, date dell'articolo", sens[1, eccesso],
     nota = sprintf("%d giorni; con le regole automatiche da %s a %s (dal %s al %s per cento)",
                    sens[1, giorni], format(min(aut$eccesso), big.mark = ".", decimal.mark = ","),
                    format(max(aut$eccesso), big.mark = ".", decimal.mark = ","),
                    format(min(aut$ecc_perc), decimal.mark = ","), format(max(aut$ecc_perc), decimal.mark = ",")))
voce("Decessi in più al giorno nei giorni di ondata", sens[1, eccesso / giorni])
voce("Giorni di ondata con anomalia sotto 2,5 gradi", gg[ondata == TRUE, sum(anomalia < 2.5)],
     nota = paste(format(gg[ondata == TRUE & anomalia < 2.5, data], "%d/%m"), collapse = " "))
voce("Decessi in più tra il 20 e il 23 luglio, fuori dalle ondate",
     gg[data >= "2026-07-20" & data <= "2026-07-23", sum(eccesso)],
     nota = "Il caldo dura qualche giorno in più nelle Isole e al Sud")

# ---- 3. Decessi osservati e relazione giornaliera ---------------------------------------

voce("Decessi registrati, maggio-agosto 2026", sum(gg$oss_grezzi), nota = "Dato Istat al 30/9/2026")
voce("Decessi corretti per la completezza, maggio-agosto 2026", sum(gg$oss))
voce("Decessi registrati nei giorni di ondata", gg[ondata == TRUE, sum(oss_grezzi)])
voce("Decessi corretti per la completezza nei giorni di ondata", gg[ondata == TRUE, sum(oss)])
m <- glm(oss ~ anomalia + offset(log(atteso)), family = quasipoisson(), data = gg)
pg <- perc_grado(m, "anomalia")
voce("Decessi in più per grado di anomalia, giorni di maggio-agosto 2026 (per cento)", pg[1], pg[2], pg[3],
     "Quasi-Poisson sui 123 giorni, osservati corretti rispetto all'atteso")

# ---- 4. Province nei giorni di ondata ---------------------------------------------------

gp <- fread("output/geografia_province.csv")[ONDATE, on = "periodo", nomatch = 0]
stopifnot(nrow(gp) == 110 * 5)
pr <- gp[, .(anomalia = weighted.mean(an_tmean, giorni), oss = sum(oss), atteso = sum(atteso)),
         by = .(cod_prov, rip)]
pr[, ecc := 100 * (oss / atteso - 1)]
m0 <- glm(oss ~ anomalia + offset(log(atteso)), family = quasipoisson(), data = pr)
m1 <- glm(oss ~ anomalia + factor(rip) + offset(log(atteso)), family = quasipoisson(), data = pr)
p0 <- perc_grado(m0, "anomalia"); p1 <- perc_grado(m1, "anomalia")
voce("Province con decessi sopra l'atteso nei giorni di ondata, su 110", sum(pr$ecc > 0))
voce("Province: decessi in più per grado di anomalia nei giorni di ondata (per cento)", p0[1], p0[2], p0[3],
     sprintf("Correlazione pesata per i decessi attesi: %.2f",
             cov.wt(pr[, .(anomalia, ecc)], wt = pr$atteso, cor = TRUE)$cor[1, 2]))
voce("Province: lo stesso, dentro le ripartizioni (per cento)", p1[1], p1[2], p1[3],
     "Con effetti fissi di ripartizione la relazione non si distingue da zero: il gradiente è tra aree del paese")
cat("\nRipartizioni nei giorni di ondata:\n")
print(pr[, .(province = .N, anomalia = round(weighted.mean(anomalia, atteso), 2),
             ecc_perc = round(100 * (sum(oss) / sum(atteso) - 1), 1)), by = rip])

tab <- rbindlist(numeri)
tab[, c("valore", "inf", "sup") := lapply(.SD, function(v) round(v, 2)), .SDcols = c("valore", "inf", "sup")]
fwrite(tab, "output/numeri_articolo.csv")
cat("\n"); print(tab[, .(voce, valore, inf, sup)])
