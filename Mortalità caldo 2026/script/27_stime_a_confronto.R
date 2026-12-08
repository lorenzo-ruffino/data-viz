# Tutte le stime dei morti dovuti al caldo anomalo di maggio-agosto 2026 in una tabella,
# dopo la revisione avversaria del 2/12/2026 (vedi output/revisione_avversaria.md).
#
# Input: output/eccesso_italia_periodi.csv, output/attribuibili_sensibilita.csv,
#        output/attribuibili_stagionalita_2026.csv (15_stagionalita_2026.R),
#        revisione/rev_eccesso/a1_spring_vs_summer.csv, a5_baseline_alternativi.csv
#        (tabelle dei revisori, vedi revisione/README.md)
# Output: output/stime_a_confronto.csv

library(data.table)
# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/27_stime_a_confronto.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))

ep <- fread("output/eccesso_italia_periodi.csv")
# le prime 24 righe sono la baseline a tendenza, le successive quella calibrata sulla primavera
ep[, variante := rep(c("tendenza", "calibrata"), each = .N / 2)]
riga <- function(v, p) ep[variante == v & periodo == p]
ma_t <- riga("tendenza", "maggio-agosto"); ma_c <- riga("calibrata", "maggio-agosto")
on_t <- riga("tendenza", "ondate (totale)")
stopifnot(nrow(ma_t) == 1, nrow(ma_c) == 1, nrow(on_t) == 1, ma_c$atteso < ma_t$atteso)

# Calibrazione parziale: negli anni passati (residui leave-one-year-out) lo scarto di
# aprile-14 maggio si trasferisce ai giorni non caldi di metà maggio-agosto solo in parte.
sv <- fread("revisione/rev_eccesso/a1_spring_vs_summer.csv")[grepl("^loyo", prova)]
m <- lm(I(su_nc - 1) ~ I(sp - 1), sv)
sp26 <- riga("tendenza", "1 aprile-14 maggio")[, oss / atteso]
pr <- predict(m, data.frame(sp = sp26), interval = "prediction")
att_par <- ma_t$atteso * (1 + pr)
cat(sprintf("Pendenza primavera -> estate: %.2f (es %.2f, n = %d); fattore 2026: %.4f\n",
            coef(m)[2], summary(m)$coefficients[2, 2], nrow(sv), 1 + pr[1]))

ba <- fread("revisione/rev_eccesso/a5_baseline_alternativi.csv")
as_ <- fread("output/attribuibili_sensibilita.csv")[periodo == "2026 mag-ago" & livello == "Italia" & tipo == "anomalia"]
dl <- function(s) as_[specifica == s, .(an, an_lo, an_hi)]
# curva del solo 2026 con stagionalità propria del 2026: dipende dai gradi di libertà
st <- fread("output/attribuibili_stagionalita_2026.csv")[stag_propria == TRUE]
sp46 <- st[df_stag %in% c(4, 6), curva_2026_mag_ago]
sp8  <- st[df_stag == 8, curva_2026_mag_ago]
stopifnot(length(sp46) == 2, length(sp8) == 1)

tab <- rbind(
  data.table(famiglia = "Eccesso osservati-attesi", stima = "Baseline a tendenza (progetto)",
             valore = ma_t$eccesso, inf = ma_t$ecc_inf, sup = ma_t$ecc_sup,
             nota = "Intervallo di previsione al 95% con errore di anno"),
  data.table("Eccesso osservati-attesi", "Calibrazione parziale sulla primavera (pendenza stimata)",
             ma_t$oss - att_par[1], ma_t$oss - att_par[3], ma_t$oss - att_par[2],
             "Intervallo: solo errore della regressione primavera-estate, 9 anni"),
  data.table("Eccesso osservati-attesi", "Calibrazione piena sulla primavera (pendenza 1)",
             ma_c$eccesso, ma_c$ecc_inf, ma_c$ecc_sup, "Non validata sugli anni passati: limite superiore"),
  data.table("Eccesso osservati-attesi", "Solo giorni di ondata, baseline a tendenza",
             on_t$eccesso, on_t$ecc_inf, on_t$ecc_sup, "65 giorni su 123; il numero più solido"),
  ba[, .(famiglia = "Controllo indipendente (tassi per età)", stima = paste("Tassi di riferimento:", rif),
         valore = ecc_MA, inf = NA_real_, sup = NA_real_, nota = "Revisore, senza modello")],
  data.table("Modello decessi-temperature", "Curva del solo 2026, stagionalità comune",
             dl("curva_2026")$an, dl("curva_2026")$an_lo, dl("curva_2026")$an_hi,
             "Intervallo: solo errore di campionamento"),
  data.table("Modello decessi-temperature", "Curva del solo 2026, stagionalità propria del 2026 (4-6 gdl)",
             mean(sp46), min(sp46), max(sp46),
             sprintf("Media, minimo e massimo tra 4 e 6 gdl: non è un intervallo statistico; %s con 8 gdl",
                     format(sp8, big.mark = ".", decimal.mark = ","))),
  data.table("Modello decessi-temperature", "Curva 2011-2026 (specifica principale)",
             dl("principale")$an, dl("principale")$an_lo, dl("principale")$an_hi,
             "Sovrastima i decessi osservati di luglio e agosto"),
  data.table("Modello decessi-temperature", "Curva dei soli anni passati (senza 2026)",
             dl("senza_2026")$an, dl("senza_2026")$an_lo, dl("senza_2026")$an_hi,
             "Sovrastima i decessi osservati di luglio e agosto"),
  use.names = FALSE)
tab[, c("valore", "inf", "sup") := lapply(.SD, round), .SDcols = c("valore", "inf", "sup")]
fwrite(tab, "output/stime_a_confronto.csv")
print(tab[, .(stima, valore, inf, sup)])
