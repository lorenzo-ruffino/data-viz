# Grafici per l'articolo "Quanti morti ha fatto il caldo in Italia nell'estate 2026".
# Usa le tabelle già prodotte dagli script 14 e 21-23.
#
# Output: output/articolo/01_serie_giornaliera.png, 02_eta.png, 03_mappa_province.png,
#         04_caldo_province.png, 05_curve_rischio.png

library(tidyverse)
library(sf)
library(ggrepel)
library(showtext)
library(patchwork)

# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/grafici_articolo.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))
RADICE <- ".."   # cartella del repository data-viz (confini e griglie di altri progetti)
dir.create("output/articolo", showWarnings = FALSE)

font_add_google("Source Sans 3", "Source Sans Pro")
font_add_google("Source Sans 3", "Source Sans Pro SemiBold", regular.wt = 600)
showtext_auto()
showtext_opts(dpi = 300)
sf_use_s2(FALSE)

COL_NERO    <- "#1C1C1C"
COL_BLU     <- "#0478EA"
COL_ROSSO   <- "#F12938"
COL_GRIGIO  <- "#9A9A9A"
COL_TESTO2  <- "#5A5A5A"
COL_TESTO3  <- "#8A8A8A"
COL_GRIGLIA <- "#E8E8E8"
COL_SPENTO  <- "#C9C9C9"   # barre e punti non in evidenza
COL_FONDO   <- "#F3F3F3"   # fascia delle ondate
FAM <- "Source Sans Pro"
CAP <- "Elaborazione di Lorenzo Ruffino su dati Istat e Copernicus"

theme_linechart <- function(...) {
  theme_minimal() +
    theme(
      text = element_text(family = FAM, colour = COL_NERO),
      legend.position = "none",
      axis.line.x = element_line(linewidth = 0.4, colour = COL_NERO),
      axis.line.y = element_blank(),
      axis.text = element_text(size = 9.5, colour = COL_TESTO2),
      axis.text.y = element_text(margin = margin(r = 4)),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.35, colour = COL_GRIGLIA),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.border = element_blank(),
      plot.margin = margin(18, 22, 14, 18),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = element_text(family = "Source Sans Pro SemiBold", size = 14,
                                colour = COL_NERO, hjust = 0, margin = margin(b = 5)),
      plot.subtitle = element_text(size = 9.5, colour = COL_TESTO2, hjust = 0,
                                   lineheight = 1.3, margin = margin(b = 16)),
      plot.caption = element_text(size = 8.5, colour = COL_TESTO3, hjust = 0,
                                  margin = margin(t = 14))
    ) +
    theme(...)
}

fmt_num <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
fmt_dec <- function(x, d = 1) format(round(x, d), nsmall = d, decimal.mark = ",", trim = TRUE)
segno   <- function(x) ifelse(x > 0, "+", ifelse(x < 0, "−", ""))
salva   <- function(nome, p, h = 6.8, w = 8) ggsave(file.path("output/articolo", nome), p, width = w,
                                             height = h, units = "in", dpi = 220, bg = "white")

ONDATE <- tibble(inizio = as.Date(c("2026-05-21", "2026-06-17", "2026-07-07", "2026-07-28", "2026-08-27")),
                 fine   = as.Date(c("2026-06-01", "2026-07-01", "2026-07-19", "2026-08-16", "2026-08-31")))

# ---- 01 Serie giornaliera, maggio-agosto 2026 -----------------------------------------

gg <- read_csv("output/eccesso_italia_giornaliero.csv", show_col_types = FALSE) |>
  filter(data >= as.Date("2026-05-01"), data <= as.Date("2026-08-31"))
stopifnot(nrow(gg) == 123)
fondo <- geom_rect(data = ONDATE, aes(xmin = inizio - 0.5, xmax = fine + 0.5, ymin = -Inf, ymax = Inf),
                   inherit.aes = FALSE, fill = COL_FONDO)
asse_x <- scale_x_date(breaks = as.Date(c("2026-05-01", "2026-06-01", "2026-07-01", "2026-08-01")),
                       labels = c("1 maggio", "1 giugno", "1 luglio", "1 agosto"),
                       expand = c(0, 0), limits = as.Date(c("2026-04-30", "2026-09-01")))

p1a <- ggplot(gg, aes(data)) +
  fondo +
  geom_ribbon(aes(ymin = atteso, ymax = pmax(oss, atteso)), fill = COL_ROSSO, alpha = 0.16) +
  geom_line(aes(y = atteso), colour = COL_NERO, linewidth = 0.9) +
  geom_line(aes(y = oss), colour = COL_ROSSO, linewidth = 0.8) +
  annotate("text", x = as.Date("2026-05-02"), y = 1470, label = "Decessi osservati", hjust = 0,
           family = FAM, fontface = "bold", colour = COL_ROSSO, size = 3.6) +
  annotate("text", x = as.Date("2026-05-02"), y = 1845, label = "Decessi attesi\nsenza caldo\nanomalo",
           hjust = 0, family = FAM, fontface = "bold", colour = COL_NERO, size = 3.6, lineheight = 1.15) +
  annotate("text", x = ONDATE$inizio + (ONDATE$fine - ONDATE$inizio) / 2, y = 2085,
           label = c("1ª ondata", "2ª ondata", "3ª ondata", "4ª ondata", "5ª"),
           family = FAM, colour = COL_TESTO2, size = 3.1) +
  # Il picco del 20-23 luglio cade dopo la fine della terza ondata, che è definita sulla media
  # nazionale: al Nord le temperature erano già scese, nelle Isole e al Sud il caldo è durato di più.
  annotate("text", x = as.Date("2026-07-22"), y = 2003, lineheight = 1.1,
           label = "Nelle Isole e al Sud il caldo\ndura qualche giorno in più",
           family = FAM, colour = COL_TESTO2, size = 3.0) +
  annotate("segment", x = as.Date("2026-07-21"), xend = as.Date("2026-07-21"), y = 1972, yend = 1934,
           colour = COL_TESTO2, linewidth = 0.35) +
  asse_x +
  scale_y_continuous(breaks = seq(1400, 2000, 200), labels = fmt_num) +
  coord_cartesian(ylim = c(1400, 2090), clip = "off") +
  theme_linechart(axis.line.x = element_blank(), axis.text.x = element_blank(),
                  plot.margin = margin(18, 22, 4, 18)) +
  labs(title = "Nelle ondate di calore del 2026 in Italia sono saliti i morti",
       subtitle = paste0("Decessi giornalieri osservati e attesi senza caldo anomalo, Italia, maggio-agosto 2026\n",
                         "In grigio le ondate di calore. Sotto, scarto della temperatura dalla norma 2011-2025"))

p1b <- ggplot(gg, aes(data, anomalia)) +
  fondo +
  geom_col(aes(fill = anomalia > 0), width = 0.82) +
  geom_hline(yintercept = 0, linewidth = 0.4, colour = COL_NERO) +
  scale_fill_manual(values = c(`TRUE` = COL_ROSSO, `FALSE` = COL_BLU)) +
  asse_x +
  scale_y_continuous(breaks = c(-2, 0, 2, 4, 6),
                     labels = function(x) paste0(segno(x), abs(x), "°")) +
  theme_linechart(axis.line.x = element_blank(), plot.margin = margin(4, 22, 14, 18)) +
  labs(caption = CAP)

p1 <- p1a / p1b + plot_layout(heights = c(3, 1.15))
salva("01_serie_giornaliera.png", p1, h = 7.4)

# ---- 02 Età, giorni di ondata ---------------------------------------------------------

es <- read_csv("output/eccesso_eta_sesso.csv", show_col_types = FALSE) |>
  filter(periodo == "ondate (totale)", eta != "tutte", sesso == "entrambi") |>
  mutate(eta = factor(eta, levels = c("0-64", "65-74", "75-84", "85+"),
                      labels = c("Sotto i 65 anni", "65-74 anni", "75-84 anni", "85 anni e più")),
         evid = eta %in% c("75-84 anni", "85 anni e più"))
stopifnot(nrow(es) == 4)

p2 <- ggplot(es, aes(eta, eccesso)) +
  geom_col(aes(fill = evid), width = 0.62) +
  geom_text(aes(label = paste0("+", fmt_num(eccesso)), colour = evid), vjust = -1.75,
            family = FAM, fontface = "bold", size = 4.6) +
  geom_text(aes(label = paste0("+", fmt_dec(ecc_perc), "% sull’atteso")), vjust = -0.7,
            family = FAM, colour = COL_TESTO2, size = 3.3) +
  scale_fill_manual(values = c(`TRUE` = COL_ROSSO, `FALSE` = COL_SPENTO)) +
  scale_colour_manual(values = c(`TRUE` = COL_ROSSO, `FALSE` = COL_TESTO2)) +
  scale_y_continuous(limits = c(0, 5400), breaks = seq(1000, 5000, 1000), expand = c(0, 0),
                     labels = function(x) paste0("+", fmt_num(x))) +
  coord_cartesian(clip = "off") +
  theme_linechart(axis.text.x = element_text(size = 10.5, colour = COL_NERO, margin = margin(t = 6))) +
  labs(title = "In Italia il caldo del 2026 ha ucciso soprattutto gli over 75",
       subtitle = paste0("Decessi in più rispetto all’atteso nei giorni delle cinque ondate di calore, ",
                         "per classe di età,\nItalia, maggio-agosto 2026"),
       caption = "Elaborazione di Lorenzo Ruffino su dati Istat")
salva("02_eta.png", p2)

# ---- 03 Mappa per provincia, giorni di ondata ------------------------------------------

comuni <- read_csv("input/derivati/comuni.csv", locale = locale(encoding = "latin1"),
                   col_types = cols(cod_comune = "c"))
prov_geo <- readRDS(file.path(RADICE, "Temperature Copernicus/input/geo/geo_province_2025.rds")) |>
  st_transform(4326) |>
  mutate(cod_prov = ifelse(COD_UTS > 200, COD_UTS - 200L, COD_UTS)) |>
  filter(cod_prov %in% comuni$cod_prov) |>
  select(cod_prov)
com_geo <- read_sf(file.path(RADICE, "Referendum_Giustizia_2026/utilities/Com01012026_g_WGS84.json")) |>
  st_make_valid()
sardegna <- com_geo |>
  inner_join(comuni |> filter(cod_reg == 20) |> select(cod_comune, cod_prov),
             by = c("PRO_COM_T" = "cod_comune")) |>
  group_by(cod_prov) |>
  summarise(.groups = "drop")
province <- bind_rows(prov_geo, sardegna)
stopifnot(nrow(province) == 110)
regioni <- read_sf(file.path(RADICE, "Temperature Copernicus/input/geo/Reg01012025_g_WGS84.json")) |>
  st_make_valid()

bin_levels <- c("meno di \u22125%", "da \u22125 a 0%", "da 0 a +5%", "da +5 a +10%", "da +10 a +15%", "oltre +15%")
bin_colours <- setNames(c("#5C9CDE", "#D6E6F7", "#FCE4E7", "#F6A2AA", "#F12938", "#8E1622"), bin_levels)
ep <- read_csv("output/eccesso_province.csv", show_col_types = FALSE) |>
  filter(periodo == "ondate (totale)") |>
  mutate(bin = factor(bin_levels[findInterval(ecc_perc, c(-5, 0, 5, 10, 15)) + 1], levels = bin_levels))
stopifnot(nrow(ep) == 110)

p3 <- ggplot(province |> left_join(ep, by = "cod_prov")) +
  geom_sf(aes(fill = bin), colour = "white", linewidth = 0.15) +
  geom_sf(data = regioni, fill = NA, colour = COL_NERO, linewidth = 0.3) +
  scale_fill_manual(values = bin_colours, drop = FALSE) +
  guides(fill = guide_legend(nrow = 1, label.position = "bottom")) +
  coord_sf(ylim = c(36.6, 47.1), expand = FALSE, datum = NA) +
  theme_linechart(axis.line.x = element_blank(), axis.text.x = element_blank(),
                  axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
                  legend.position = "top", legend.justification = "left", legend.title = element_blank(),
                  legend.margin = margin(0, 0, 4, 0), legend.key.spacing.x = unit(0.08, "cm"),
                  legend.key.width = unit(2.1, "cm"), legend.key.height = unit(0.22, "cm"),
                  legend.text = element_text(size = 8.5, colour = COL_TESTO2, hjust = 0.5),
                  plot.subtitle = element_text(margin = margin(b = 10))) +
  labs(title = "Con il caldo del 2026 i morti salgono in quasi tutta Italia",
       subtitle = paste0("Decessi in più o in meno rispetto all’atteso nei giorni delle cinque ondate di calore,\n",
                         "per provincia, Italia, maggio-agosto 2026"),
       caption = "Elaborazione di Lorenzo Ruffino su dati Istat")
salva("03_mappa_province.png", p3, h = 10.3)

# ---- 04 Caldo e decessi in più, per provincia -----------------------------------------
# Per ogni provincia: scarto medio della temperatura dalla norma nei 65 giorni di ondata
# e decessi in più rispetto all'atteso negli stessi giorni.

GIORNI <- c("ondata 21 maggio-1 giugno" = 12, "ondata 17 giugno-1 luglio" = 15, "ondata 7-19 luglio" = 13,
            "ondata 28 luglio-16 agosto" = 20, "ondata 27-31 agosto" = 5)
stopifnot(sum(GIORNI) == 65)
cp <- read_csv("output/geografia_province.csv", show_col_types = FALSE) |>
  filter(periodo %in% names(GIORNI)) |>
  mutate(giorni = GIORNI[periodo]) |>
  group_by(cod_prov, provincia) |>
  summarise(anomalia = weighted.mean(an_tmean, giorni), oss = sum(oss), atteso = sum(atteso),
            n = n(), .groups = "drop") |>
  mutate(ecc = 100 * (oss / atteso - 1))
stopifnot(nrow(cp) == 110, all(cp$n == 5))
citta <- c("Roma", "Milano", "Napoli", "Torino", "Palermo", "Bari", "Firenze", "Genova", "Cagliari")
stopifnot(all(citta %in% cp$provincia))
retta <- lm(ecc ~ anomalia, data = cp, weights = atteso)

p4 <- ggplot(cp, aes(anomalia, ecc)) +
  geom_hline(yintercept = 0, colour = COL_GRIGIO, linewidth = 0.5) +
  geom_abline(intercept = coef(retta)[1], slope = coef(retta)[2], colour = COL_NERO, linewidth = 0.7,
              linetype = "dashed") +
  geom_point(aes(size = atteso), shape = 21, fill = COL_ROSSO, colour = "white", stroke = 0.7, alpha = 0.8) +
  geom_text_repel(data = filter(cp, provincia %in% citta), aes(label = provincia), family = FAM,
                  fontface = "bold", size = 3.4, colour = COL_NERO, seed = 7, box.padding = 0.9, force = 3,
                  point.padding = 0.5, min.segment.length = 0, segment.colour = COL_TESTO2,
                  segment.size = 0.35, bg.color = "white", bg.r = 0.15) +
  scale_size_area(max_size = 11) +
  scale_x_continuous(breaks = 2:5, labels = function(x) paste0("+", x, "°")) +
  scale_y_continuous(breaks = seq(-10, 20, 10), labels = function(x) paste0(segno(x), abs(x), "%")) +
  coord_cartesian(xlim = c(1.6, 5.5), ylim = c(-17, 24), clip = "off") +
  theme_linechart(panel.grid.major.x = element_line(linewidth = 0.35, colour = COL_GRIGLIA),
                  axis.line.x = element_blank(),
                  axis.title.x = element_text(size = 9.5, colour = COL_TESTO2, margin = margin(t = 8)),
                  axis.title.y = element_text(size = 9.5, colour = COL_TESTO2, angle = 90,
                                              margin = margin(r = 8))) +
  labs(title = "Nel 2026 in Italia i morti sono saliti di più dove ha fatto più caldo",
       subtitle = paste0("Province italiane nei giorni delle cinque ondate di calore, maggio-agosto 2026\n",
                         "I cerchi sono proporzionali ai decessi attesi, la linea tratteggiata indica la tendenza"),
       x = "Scarto della temperatura media dalla norma 2011-2025",
       y = "Decessi in più rispetto all’atteso",
       caption = CAP)
salva("04_caldo_province.png", p4, h = 7.4)

# ---- 05 Curve di rischio, estate per estate -------------------------------------------
# Una curva per estate (14_curve_per_estate.R): rischio cumulato su tre settimane rispetto alla
# mediana estiva. Le curve sono stimate sui percentili delle temperature di ogni provincia:
# 22,4° e 29,0° sono la media tra le province della mediana e del 99° percentile.
# 2011 e 2016 non sono stimabili, il 2020 è fuori dal campione.
# Il 2013 è stimato ma non viene disegnato: estate fresca, con pochi giorni molto caldi, e la sua
# curva sale e poi scende (a 29° +10%, intervallo da -10% a +35%), cosa che nel grafico confonde.

cu <- read_csv("output/curve_rischio_per_estate.csv", show_col_types = FALSE) |>
  transmute(anno = Y, temp, ecc = 100 * (rr - 1),
            gruppo = case_when(anno >= 2024 ~ "dopo", anno >= 2021 ~ "prima", TRUE ~ "vecchi"))
stopifnot(n_distinct(cu$anno) == 13, 2026 %in% cu$anno)
cu <- filter(cu, anno != 2013)
fine_cu <- cu |> group_by(anno) |> slice_max(temp, n = 1) |> ungroup()
T_MAX <- max(cu$temp)

p5 <- ggplot(cu, aes(temp, ecc, group = anno)) +
  geom_hline(yintercept = 0, colour = COL_GRIGIO, linewidth = 0.5) +
  geom_line(data = filter(cu, gruppo == "vecchi"), colour = COL_SPENTO, linewidth = 0.6) +
  geom_line(data = filter(cu, gruppo != "vecchi"), aes(colour = gruppo), linewidth = 1.1) +
  geom_point(data = filter(fine_cu, gruppo != "vecchi"), aes(fill = gruppo), shape = 21, colour = "white",
             stroke = 1.1, size = 3) +
  geom_text(data = filter(fine_cu, gruppo != "vecchi"),
            aes(label = paste0(anno, "  +", round(ecc), "%"), colour = gruppo), hjust = 0, nudge_x = 0.12,
            family = FAM, fontface = "bold", size = 3.5) +
  annotate("text", x = 26.1, y = 31, label = "Altre estati\ntra il 2012 e il 2019", family = FAM,
           colour = COL_TESTO3, size = 3.1, lineheight = 1.1, hjust = 1) +
  scale_colour_manual(values = c(dopo = COL_ROSSO, prima = COL_NERO), aesthetics = c("colour", "fill")) +
  scale_x_continuous(breaks = 23:29, labels = function(x) paste0(x, "°"), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 80, 20), labels = function(x) paste0(segno(x), abs(x), "%")) +
  coord_cartesian(xlim = c(min(cu$temp), T_MAX + 1.15), ylim = c(-6, 84), clip = "off") +
  theme_linechart(axis.title.x = element_text(size = 9.5, colour = COL_TESTO2, margin = margin(t = 8))) +
  labs(title = "In Italia dal 2024 lo stesso caldo fa aumentare meno i morti",
       subtitle = paste0("Decessi in più nelle tre settimane dopo un giorno con quella temperatura, ",
                         "rispetto a uno a 22°,\ncurve stimate per singola estate, Italia, 2012-2026"),
       x = "Temperatura media della giornata",
       caption = CAP)
salva("05_curve_rischio.png", p5)

# ---- Controlli -----------------------------------------------------------------------

in_ondata <- Reduce(`|`, map2(ONDATE$inizio, ONDATE$fine, ~ gg$data >= .x & gg$data <= .y))
cat("\nGiorni di ondata:", sum(in_ondata), " decessi in più:", fmt_num(sum(gg$eccesso[in_ondata])), "\n")
cat("Decessi in più 20-23 luglio:", fmt_num(sum(gg$eccesso[gg$data >= as.Date("2026-07-20") &
                                                             gg$data <= as.Date("2026-07-23")])), "\n")
cat("Quota over 75 nelle ondate:", round(100 * sum(es$eccesso[es$evid]) / sum(es$eccesso)), "%\n")
cat("Province con decessi sopra l'atteso nelle ondate:", sum(ep$ecc_perc > 0), "su 110\n")
print(table(ep$bin))
m4 <- glm(oss ~ anomalia + offset(log(atteso)), family = quasipoisson(), data = cp)
ic <- 100 * (exp(coef(m4)[2] + c(0, -1.96, 1.96) * sqrt(vcov(m4)[2, 2])) - 1)
cat("Province: decessi in più per grado di scarto:", fmt_dec(ic[1]), "% (", fmt_dec(ic[2]), ";", fmt_dec(ic[3]),
    ")  correlazione pesata:", fmt_dec(cov.wt(cp[, c("anomalia", "ecc")], wt = cp$atteso, cor = TRUE)$cor[1, 2], 2), "\n")
print(fine_cu |> transmute(anno, temp = round(temp, 1), ecc = round(ecc)), n = 12)
