# Due controlli sui decessi attesi, usati da 27_stime_a_confronto.R.
#
# 1) Primavera ed estate negli anni passati. Per ogni anno escluso a turno dalla stima
#    (prove "loyo" di 21_baseline_attesi.R) il rapporto tra decessi osservati e attesi:
#      sp      1 aprile - 14 maggio
#      sp_nc   1 aprile - 14 maggio, senza i giorni di caldo anomalo
#      su_nc   15 maggio - 31 agosto, senza i giorni di caldo anomalo
#      su_all  15 maggio - 31 agosto, tutti i giorni
#      ma_all  1 maggio - 31 agosto, tutti i giorni
#      fr_esc  quota di giorni esclusi per caldo tra il 15 maggio e il 31 agosto
#    Serve a vedere quanto dello scarto della primavera si ritrova in estate.
#
# 2) Atteso senza modello. I decessi attesi di maggio-agosto 2026 calcolati applicando alla
#    popolazione del 2026 i tassi di mortalità per provincia, età, sesso e mese di alcuni anni
#    di riferimento (giorni senza caldo anomalo), più una variante con la tendenza lineare
#    2023-2025 per età e sesso. Mostra quanto l'eccesso dell'intera estate dipende dal
#    riferimento scelto.
#
# Input: input/derivati/backtest_strato_giorno.parquet e giorni_caldi_provincia.parquet
#        (da 21_baseline_attesi.R), decessi_provincia.parquet, popolazione_provincia.parquet,
#        fattori_completezza.csv, comuni.csv
# Output: output/controllo_primavera_estate.csv, output/controllo_baseline_alternative.csv

library(data.table)
library(arrow)
# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/26b_controlli_baseline.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))

# ---- 1) Primavera ed estate negli anni passati ----------------------------------

bt <- as.data.table(read_parquet("input/derivati/backtest_strato_giorno.parquet"))
bt[, md := format(data, "%m-%d")]
oe <- function(x) sum(x$oss) / sum(x$atteso)
rapporti <- function(x) {
  sp <- x[md >= "04-01" & md <= "05-14"]
  su <- x[md >= "05-15" & md <= "08-31"]
  list(sp = oe(sp), sp_nc = oe(sp[escluso == FALSE]),
       su_nc = oe(su[escluso == FALSE]), su_all = oe(su),
       ma_all = oe(x[md >= "05-01" & md <= "08-31"]),
       fr_esc = mean(su$escluso))
}
r <- bt[, rapporti(.SD), by = prova]
print(r[order(prova)], digits = 4)
fwrite(r, "output/controllo_primavera_estate.csv")

# ---- 2) Atteso senza modello ----------------------------------------------------

dec <- as.data.table(read_parquet("input/derivati/decessi_provincia.parquet"))
dec[, data := as.IDate(data)]
dec <- dec[month(data) %in% 4:9]
dec[, anno := year(data)]

# popolazione a metà anno: media tra il 1° gennaio dell'anno e quello dell'anno dopo;
# per il 2026 il 1° gennaio 2027 è estrapolato con la variazione 2025-2026
pop <- as.data.table(read_parquet("input/derivati/popolazione_provincia.parquet"))
pop[, pop := as.numeric(pop)]
chiave <- c("cod_prov", "eta", "sesso")
g <- merge(pop[anno == 2026, c(chiave, "pop"), with = FALSE],
           pop[anno == 2025, c(chiave, "pop"), with = FALSE], by = chiave, suffixes = c("26", "25"))
g[, p27 := pop26 * pop26 / pop25]
pm <- merge(pop, pop[, .(cod_prov, eta, sesso, anno = anno - 1L, pop1 = pop)],
            by = c(chiave, "anno"), all.x = TRUE)
pm <- merge(pm, g[, c(chiave, "p27"), with = FALSE], by = chiave)
pm[anno == 2026, pop1 := p27]
pm[, popm := (pop + pop1) / 2]
dec <- merge(dec, pm[, c(chiave, "anno", "popm"), with = FALSE], by = c(chiave, "anno"))

gc_ <- as.data.table(read_parquet("input/derivati/giorni_caldi_provincia.parquet"))
gc_[, data := as.IDate(data)]
dec <- merge(dec, gc_[, .(cod_prov, data, escluso)], by = c("cod_prov", "data"), all.x = TRUE)
dec[is.na(escluso), escluso := FALSE]
dec[, mese := month(data)]

# osservati 2026 corretti per la completezza
fat <- fread("input/derivati/fattori_completezza.csv"); fat[, data := as.IDate(data)]
comuni <- fread("input/derivati/comuni.csv", encoding = "Latin-1",
                colClasses = list(character = "cod_comune"))
prov <- unique(comuni[, .(cod_prov, cod_reg)])
d26 <- dec[anno == 2026 & mese %between% c(5, 8)]
d26 <- merge(d26, prov, by = "cod_prov")
d26 <- merge(d26, fat[, .(cod_reg, data, fattore)], by = c("cod_reg", "data"))
d26[, nc := n * fattore]
ONDATE <- list(c("2026-05-21", "2026-06-01"), c("2026-06-17", "2026-07-01"),
               c("2026-07-07", "2026-07-19"), c("2026-07-28", "2026-08-16"),
               c("2026-08-27", "2026-08-31"))
d26[, ondata := Reduce(`|`, lapply(ONDATE, function(o) data >= as.IDate(o[1]) & data <= as.IDate(o[2])))]

# tassi giornalieri per strato e mese nei giorni senza caldo anomalo
tassi <- dec[escluso == FALSE & mese %between% c(5, 8), .(r = sum(n) / sum(popm), npd = .N),
             by = .(anno, cod_prov, eta, sesso, mese)]
attesi <- function(anni) {
  rr <- tassi[anno %in% anni, .(r = sum(r * npd) / sum(npd)), by = .(cod_prov, eta, sesso, mese)]
  x <- merge(d26, rr, by = c("cod_prov", "eta", "sesso", "mese"))
  x[, att := r * popm]
  x
}
riga <- function(nome, x, col = "att") {
  a <- x[[col]]; w <- x$ondata
  data.table(rif = nome, att_MA = sum(a), ecc_MA = sum(x$nc) - sum(a),
             pct_MA = 100 * (sum(x$nc) / sum(a) - 1),
             att_ond = sum(a[w]), ecc_ond = sum(x$nc[w]) - sum(a[w]),
             pct_ond = 100 * (sum(x$nc[w]) / sum(a[w]) - 1),
             ecc_nonwave = sum(x$nc[!w]) - sum(a[!w]))
}
RIF <- list("2023-25" = 2023:2025, "2025" = 2025, "2024" = 2024, "2023" = 2023, "2024-25" = 2024:2025)
out <- lapply(names(RIF), function(nm) riga(nm, attesi(RIF[[nm]])))

# tendenza lineare 2023-2025 del tasso (in logaritmo) per età e sesso, portata al 2026
x <- attesi(2023:2025)
ry <- dec[escluso == FALSE & mese %between% c(5, 8) & anno >= 2023 & anno <= 2025,
          .(r = sum(n) / sum(popm)), by = .(anno, eta, sesso)]
tr <- ry[, .(b = coef(lm(log(r) ~ anno))[2]), by = .(eta, sesso)]
x <- merge(x, tr, by = c("eta", "sesso"))
x[, att2 := att * exp(b * (2026 - 2024))]
out[[length(out) + 1]] <- riga("2023-25+trend lineare 3 anni", x, "att2")

o <- rbindlist(out)
print(o, digits = 4)
cat("Osservati corretti maggio-agosto:", sum(d26$nc), " ondate:", sum(d26[ondata == TRUE]$nc),
    " registrati:", sum(d26$n), "\n")
fwrite(o, "output/controllo_baseline_alternative.csv")
