# Grafici per il thread sui morti in più del caldo di maggio-agosto 2026.
# Usa le tabelle di 22_eccesso.R e 24_falsificazione.R (osservati corretti per
# completezza, attesi senza caldo anomalo).
# Il thread precedente, solo maggio-giugno, è in output/thread_maggio_giugno/.
#
# Output: output/thread/01_serie_giornaliera.png, 02_mappa_province.png,
#         03_eta.png, 04_estati_a_confronto.png, 05_rischio_per_estate.png

library(tidyverse)
library(sf)
library(showtext)
library(ggrepel)
library(patchwork)

# Da lanciare dalla cartella del progetto (data-viz/Mortalità caldo 2026):
#   Rscript script/grafici_thread.R
stopifnot("Lanciare dalla cartella del progetto" = file.exists("script/dlnm_funzioni.R"))
RADICE <- ".."   # cartella del repository data-viz (confini e griglie di altri progetti)
dir.create("output/thread", showWarnings = FALSE)

font_add_google("Source Sans 3", "Source Sans Pro")
font_add_google("Source Sans 3", "Source Sans Pro SemiBold", regular.wt = 600)
showtext_auto()
showtext_opts(dpi = 300)
sf_use_s2(FALSE)

COL_NERO   <- "#1C1C1C"
COL_BLU    <- "#0478EA"
COL_ROSSO  <- "#F12938"
COL_GRIGIO <- "#9A9A9A"
COL_FONDO  <- "#F2F2F2"
COL_VIOLA  <- "#A82DE3"
COL_VERDE  <- "#1B9E77"
CAP <- "Elaborazione di Lorenzo Ruffino su dati Istat e Copernicus"

theme_linechart <- function(...) {
  theme_minimal() +
    theme(
      text = element_text(family = "Source Sans Pro"),
      legend.position = "top",
      axis.line = element_line(linewidth = 0.3),
      axis.text = element_text(size = 9, color = COL_NERO, hjust = 0.5),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      panel.background = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.background = element_blank(),
      legend.background = element_blank(),
      legend.box.background = element_blank(),
      legend.key = element_blank(),
      panel.border = element_blank(),
      legend.title = element_blank(),
      plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"),
      plot.title.position = "plot",
      legend.text = element_text(size = 10, color = COL_NERO, hjust = 0),
      plot.title = element_text(family = "Source Sans Pro SemiBold",
                                size = 14, color = COL_NERO, hjust = 0,
                                margin = margin(b = 0.1, unit = "cm")),
      plot.subtitle = element_text(size = 9, color = COL_NERO, hjust = 0,
                                   lineheight = 1.35,
                                   margin = margin(b = 0.25, t = 0.1, unit = "cm")),
      plot.caption = element_text(size = 9, color = COL_NERO, hjust = 1,
                                  margin = margin(t = 0.5, unit = "cm"))
    ) +
    theme(...)
}

fmt_num <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
fmt_dec <- function(x, d = 1) format(round(x, d), nsmall = d, decimal.mark = ",", trim = TRUE)

# Ondate di calore nazionali 2026 (anomalia ponderata per popolazione, vedi 21_baseline_attesi.R)
ONDATE <- tibble(inizio = as.Date(c("2026-05-21", "2026-06-17", "2026-07-07", "2026-07-28", "2026-08-27")),
                 fine   = as.Date(c("2026-06-01", "2026-07-01", "2026-07-19", "2026-08-16", "2026-08-31")))

# ---- 01 Serie giornaliera, maggio-agosto -------------------------------------------

gg <- read_csv("output/eccesso_italia_giornaliero.csv", show_col_types = FALSE) |>
  filter(data >= as.Date("2026-05-01"), data <= as.Date("2026-08-31"))
fondo <- geom_rect(data = ONDATE, aes(xmin = inizio - 0.5, xmax = fine + 0.5,
                                      ymin = -Inf, ymax = Inf),
                   inherit.aes = FALSE, fill = COL_FONDO)
asse_x <- scale_x_date(breaks = as.Date(c("2026-05-01", "2026-06-01", "2026-07-01", "2026-08-01")),
                       labels = c("1 maggio", "1 giugno", "1 luglio", "1 agosto"),
                       expand = c(0, 0), limits = as.Date(c("2026-04-30", "2026-09-01")))

p1a <- ggplot(gg, aes(data)) +
  fondo +
  geom_ribbon(aes(ymin = att_inf, ymax = att_sup), fill = "#CDEBE2") +
  geom_line(aes(y = atteso), color = COL_VERDE, linewidth = 0.7) +
  geom_line(aes(y = oss), color = COL_VIOLA, linewidth = 0.6) +
  annotate("text", x = as.Date("2026-05-02"), y = 1985, label = "Decessi osservati",
           hjust = 0, family = "Source Sans Pro", fontface = "bold", color = COL_VIOLA, size = 3.6) +
  annotate("text", x = as.Date("2026-05-02"), y = 1450,
           label = "Decessi attesi senza caldo anomalo", hjust = 0,
           family = "Source Sans Pro", fontface = "bold", color = COL_VERDE, size = 3.6) +
  annotate("text", x = ONDATE$inizio + (ONDATE$fine - ONDATE$inizio) / 2, y = 2075,
           label = c("1ª ondata", "2ª", "3ª", "4ª ondata", "5ª"),
           family = "Source Sans Pro", color = "#5A5A5A", size = 3.1) +
  asse_x +
  scale_y_continuous(breaks = seq(1400, 2000, 200), labels = fmt_num) +
  coord_cartesian(ylim = c(1400, 2080), clip = "off") +
  theme_linechart(axis.line.x = element_blank()) +
  labs(title = "Con le ondate di calore sono saliti i morti",
       subtitle = paste0("Decessi giornalieri osservati e attesi senza caldo anomalo, Italia, maggio-agosto 2026\n",
                         "In grigio le ondate di calore. Sotto, anomalia della temperatura media ",
                         "rispetto agli stessi giorni del 2011-2025"))

p1b <- ggplot(gg, aes(data, anomalia)) +
  fondo +
  geom_col(aes(fill = anomalia > 0), width = 0.8) +
  geom_hline(yintercept = 0, linewidth = 0.3, color = COL_NERO) +
  scale_fill_manual(values = c(`TRUE` = COL_ROSSO, `FALSE` = COL_BLU), guide = "none") +
  asse_x +
  scale_y_continuous(breaks = c(-2, 0, 2, 4, 6),
                     labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "°")) +
  theme_linechart(axis.line = element_blank()) +
  labs(caption = paste0(CAP, " (dati 2026 provvisori)"))

p1 <- p1a / p1b + plot_layout(heights = c(3, 1.1))
ggsave("output/thread/01_serie_giornaliera.png", p1, width = 10, height = 6.5, dpi = 220, bg = "white")

# ---- 02 Mappa per provincia, giorni di ondata ----------------------------------------

comuni <- read_csv("input/derivati/comuni.csv", locale = locale(encoding = "latin1"),
                   col_types = cols(cod_comune = "c"))
ecc_prov <- read_csv("output/eccesso_province.csv", show_col_types = FALSE)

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

bin_levels <- c("meno di -5%", "da -5% a 0", "da 0 a +5%", "da +5% a +10%",
                "da +10% a +15%", "+15% e oltre")
bin_colours <- setNames(c("#5C9CDE", "#D6E6F7", "#FCE4E7", "#F6A2AA", "#F12938", "#8E1622"),
                        bin_levels)

d2 <- ecc_prov |>
  filter(periodo == "ondate (totale)") |>
  mutate(bin = factor(case_when(
    ecc_perc < -5 ~ bin_levels[1], ecc_perc < 0 ~ bin_levels[2],
    ecc_perc < 5 ~ bin_levels[3], ecc_perc < 10 ~ bin_levels[4],
    ecc_perc < 15 ~ bin_levels[5], TRUE ~ bin_levels[6]), levels = bin_levels))
stopifnot(nrow(d2) == 110)
md <- province |> left_join(d2, by = "cod_prov")

p2 <- ggplot() +
  geom_sf(data = md, aes(fill = bin), color = "white", linewidth = 0.12) +
  geom_sf(data = regioni, fill = NA, color = "#2B2B2B", linewidth = 0.4) +
  scale_fill_manual(values = bin_colours, drop = FALSE, name = NULL) +
  guides(fill = guide_legend(reverse = TRUE, keyheight = unit(0.6, "cm"),
                             keywidth = unit(0.45, "cm"))) +
  coord_sf(ylim = c(36.6, 47.1), expand = FALSE) +
  theme_linechart(axis.line = element_blank(), axis.text = element_blank(),
                  legend.position = c(0.99, 0.92), legend.justification = c(1, 1),
                  legend.text = element_text(size = 10, color = COL_NERO, hjust = 0)) +
  labs(title = "Nei giorni di caldo la mortalità è salita quasi ovunque",
       subtitle = paste0("Differenza tra decessi osservati e attesi senza caldo anomalo,\n",
                         "per provincia, somma delle cinque ondate di calore di maggio-agosto 2026"),
       caption = "Elaborazione di Lorenzo Ruffino su dati Istat (provvisori)")
ggsave("output/thread/02_mappa_province.png", p2, width = 8, height = 9, dpi = 220, bg = "white")

# ---- 03 Età, giorni di ondata --------------------------------------------------------

es <- read_csv("output/eccesso_eta_sesso.csv", show_col_types = FALSE) |>
  filter(periodo == "ondate (totale)", eta != "tutte", sesso == "entrambi") |>
  mutate(eta = factor(eta, levels = c("0-64", "65-74", "75-84", "85+"),
                      labels = c("Sotto i 65 anni", "65-74 anni", "75-84 anni", "85 anni e più")),
         etichetta = paste0("+", fmt_num(eccesso), "\n(+", fmt_dec(ecc_perc), "%)"))
stopifnot(nrow(es) == 4)

p3 <- ggplot(es, aes(eta, eccesso)) +
  geom_col(fill = COL_ROSSO, width = 0.65) +
  geom_text(aes(label = etichetta), vjust = -0.35, family = "Source Sans Pro",
            fontface = "bold", size = 3.8, color = COL_NERO, lineheight = 0.95) +
  scale_y_continuous(limits = c(0, 5300), breaks = seq(1000, 5000, 1000), expand = c(0, 0),
                     labels = function(x) paste0("+", fmt_num(x))) +
  coord_cartesian(clip = "off") +
  theme_linechart(axis.line.y = element_blank(), axis.text.x = element_text(size = 10)) +
  labs(title = "Quasi nove morti in più su dieci avevano più di 75 anni",
       subtitle = paste0("Differenza tra decessi osservati e attesi senza caldo anomalo, ",
                         "per classe di età, Italia,\nsomma delle cinque ondate di calore di maggio-agosto 2026"),
       caption = "Elaborazione di Lorenzo Ruffino su dati Istat (provvisori)")
ggsave("output/thread/03_eta.png", p3, width = 8, height = 6.5, dpi = 220, bg = "white")

# ---- 04 Estati a confronto: temperatura ed eccesso, maggio-agosto --------------------
# Per gli anni passati l'atteso viene dal modello stimato senza quell'anno (24_falsificazione.R).

fa <- read_csv("output/falsificazione_anni.csv", show_col_types = FALSE) |>
  filter(periodo == "maggio-agosto") |>
  mutate(ecc = 100 * (oe - 1), anno_lab = as.character(anno),
         col = ifelse(anno == 2026, COL_ROSSO, COL_NERO))
stopifnot(nrow(fa) >= 9, 2026 %in% fa$anno)

p4 <- ggplot(fa, aes(an_tmean, ecc)) +
  geom_hline(yintercept = 0, colour = COL_GRIGIO, linewidth = 0.4, linetype = "dashed") +
  geom_point(aes(color = col), size = 3.6) +
  geom_text_repel(aes(label = anno_lab, color = col), family = "Source Sans Pro",
                  fontface = "bold", size = 3.8, seed = 2, box.padding = 0.5,
                  min.segment.length = 1) +
  scale_color_identity() +
  scale_x_continuous(breaks = seq(-2, 2.5, 0.5), limits = c(-1.9, 2.4),
                     labels = function(x) paste0(ifelse(x > 0, "+", ""), fmt_dec(x), "°")) +
  scale_y_continuous(breaks = seq(-4, 8, 2), limits = c(-4, 8.5),
                     labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%")) +
  theme_linechart(axis.title.x = element_text(size = 10, color = COL_NERO, hjust = 0.5,
                                              margin = margin(t = 0.3, unit = "cm")),
                  axis.title.y = element_text(size = 10, color = COL_NERO, hjust = 0.5,
                                              angle = 90, margin = margin(r = 0.3, unit = "cm"))) +
  labs(title = "Mai così caldo, ma i morti in più sono simili ad altre estati",
       subtitle = paste0("Anomalia della temperatura media e differenza tra decessi osservati e attesi ",
                         "senza caldo anomalo, Italia, maggio-agosto\nEsclusi gli anni della pandemia (2020-2022). ",
                         "L'incertezza su ogni punto è di circa 2 punti percentuali in più o in meno"),
       x = "Anomalia della temperatura media rispetto al 2011-2025",
       y = "Decessi in più rispetto all'atteso",
       caption = paste0(CAP, " (dati 2026 provvisori)"))
ggsave("output/thread/04_estati_a_confronto.png", p4, width = 9, height = 6.5, dpi = 220, bg = "white")

# ---- 05 Rischio da caldo stimato estate per estate ---------------------------------
# Revisione avversaria del 2/12/2026 (revisione/rev_dlnm/placebo.R): la stessa specifica
# di curva_2026 applicata a ogni estate (curva propria dell'anno, stagionalità comune).
# Rischio cumulato su lag 0-21 al 99° percentile (29,0°) rispetto alla mediana (22,4°).
# 2011 e 2016 non sono stimabili (intervalli enormi), il 2020 è fuori dal campione.

ra <- bind_rows(
  read_csv("revisione/rev_dlnm/placebo_pl_a2025.csv", show_col_types = FALSE),
  read_csv("revisione/rev_dlnm/placebo_repro.csv", show_col_types = FALSE)) |>
  filter(curva == "anno", pct == 99, !Y %in% c(2011, 2016)) |>
  transmute(anno = Y, ecc = 100 * (rr - 1), lo = 100 * (lo - 1), hi = 100 * (hi - 1),
            col = ifelse(anno >= 2024, COL_ROSSO, COL_NERO))
stopifnot(nrow(ra) == 13, 2026 %in% ra$anno)

p5 <- ggplot(ra, aes(factor(anno), ecc, color = col)) +
  geom_hline(yintercept = 0, colour = COL_GRIGIO, linewidth = 0.4) +
  geom_linerange(aes(ymin = lo, ymax = hi), linewidth = 0.9, alpha = 0.45) +
  geom_point(size = 3.4) +
  geom_text(aes(label = paste0("+", round(ecc), "%")), nudge_x = 0.14, hjust = 0,
            family = "Source Sans Pro", fontface = "bold", size = 3.3) +
  scale_color_identity() +
  scale_y_continuous(breaks = seq(0, 80, 20),
                     labels = function(x) paste0(ifelse(x > 0, "+", ""), x, "%")) +
  coord_cartesian(ylim = c(-10, 92), clip = "off") +
  theme_linechart(axis.line.y = element_blank(), axis.text.x = element_text(size = 10)) +
  labs(title = "Dopo il picco del 2021-2023 il rischio da caldo è sceso",
       subtitle = paste0("Aumento della mortalità associato a un giorno a 29° di temperatura media, sommando gli ",
                         "effetti sulle tre settimane successive,\nrispetto a un giorno a 22,4° (la mediana estiva). ",
                         "Stima separata per ogni estate, intervalli di confidenza al 95%"),
       caption = paste0(CAP, "\nIl 2020 è escluso, 2011 e 2016 non sono stimabili. ",
                        "Gli intervalli non includono l'incertezza sulla specificazione del modello"))
ggsave("output/thread/05_rischio_per_estate.png", p5, width = 10, height = 6.5, dpi = 220, bg = "white")

# ---- Controlli -------------------------------------------------------------------

cat("Eccesso nei giorni di ondata (somma giornaliera):",
    fmt_num(sum(gg$eccesso[Reduce(`|`, map2(ONDATE$inizio, ONDATE$fine,
                                            ~ gg$data >= .x & gg$data <= .y))])), "\n")
print(es |> select(eta, eccesso, ecc_perc))
cat("Quota over 75:", round(100 * sum(es$eccesso[3:4]) / sum(es$eccesso)), "%\n")
cat("Province con eccesso positivo nelle ondate:", sum(d2$ecc_perc > 0), "su 110\n")
print(fa |> select(anno, an_tmean, oe))
