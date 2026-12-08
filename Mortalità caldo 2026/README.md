# Mortalità e caldo in Italia, maggio-agosto 2026

Codice e dati dell'analisi dietro l'articolo «Quanti morti ha fatto il caldo in Italia nell'estate 2026»
di Lorenzo Ruffino. L'analisi incrocia i decessi giornalieri per comune dell'Istat (rilascio del
16/11/2026, dati fino al 30/9/2026) con le temperature ERA5-Land di Copernicus, pesate per la
popolazione, per stimare quante persone in più sono morte per il caldo anomalo tra maggio e agosto.

## Risultati

| Stima | Valore | Margine |
|---|---|---|
| Decessi in più nei 65 giorni delle cinque ondate di calore | 7.482 (+6,9%) | da 1.981 a 12.982 |
| Decessi in più tra maggio e agosto, atteso a tendenza | 6.301 (+3,1%) | da -3.044 a 15.588 |
| Lo stesso, con correzione parziale sulla primavera | 8.835 | da -1.670 a 19.339 |
| Lo stesso, con correzione piena sulla primavera (limite superiore) | 11.765 | da 2.880 a 21.101 |
| Modello decessi-temperature, curva del solo 2026 | da 4.400 a 11.300 | secondo il controllo della stagionalità |
| Modello decessi-temperature, curva degli anni passati | da 19.600 a 23.900 | sovrastima i decessi osservati |

La sintesi dell'articolo è di circa 8 mila morti dovuti al caldo anomalo, con un intervallo plausibile
tra 4 e 12 mila. Il dato più solido è quello dei giorni di ondata. Tutte le stime sono in
`output/stime_a_confronto.csv`, gli altri numeri citati nell'articolo in `output/numeri_articolo.csv`,
i cinque grafici in `output/articolo/`.

## Metodo in breve

- **Decessi attesi** (`21_baseline_attesi.R`): un modello quasi-Poisson per ciascuno degli 880 gruppi
  (110 province, quattro classi d'età, due sessi) con tendenza, scalino dopo il Covid, stagionalità,
  giorno della settimana e popolazione residente. È stimato su aprile-settembre del 2014-2019 e del
  2023-2025, senza i giorni di caldo anomalo e i tre successivi. I margini tengono conto dell'errore
  commesso dal metodo su un anno lasciato fuori dalla stima.
- **Completezza** (`20_completezza.R`): gli ultimi mesi dei dati provvisori Istat vengono rivisti al
  rialzo nei rilasci successivi. I decessi del 2026 sono corretti con le revisioni osservate nei
  rilasci precedenti (circa +0,7% a luglio e +1% ad agosto).
- **Modello decessi-temperature** (`10`-`15`): modello a ritardi distribuiti (DLNM) in due stadi, una
  curva per provincia su maggio-agosto 2011-2026 con effetti ritardati fino a 21 giorni, combinate
  con una meta-regressione. Il caldo anomalo è la differenza tra la temperatura osservata e la
  climatologia 2011-2025 dello stesso giorno.
- **Ondate di calore**: cinque periodi scelti a mano guardando l'anomalia nazionale (intorno o sopra
  i 2,5 gradi): 21 maggio-1 giugno, 17 giugno-1 luglio, 7-19 luglio, 28 luglio-16 agosto,
  27-31 agosto. Con regole automatiche al posto delle date fisse l'eccesso va da 6.600 a 7.700
  decessi (`output/sensibilita_ondate.csv`).

## Dati

Nel repository ci sono i file che servono a rifare l'analisi dallo script 21 in poi
(`input/derivati/`, circa 9 MB):

| File | Contenuto | Fonte |
|---|---|---|
| `decessi_provincia.parquet` | decessi per provincia, giorno, classe d'età e sesso, 2011-30/9/2026 | Istat, decessi giornalieri dei comuni |
| `comuni.csv` | comuni con provincia e regione | Istat, stesso file |
| `popolazione_provincia.parquet` | residenti al 1° gennaio per provincia, classe d'età e sesso | Istat, demo.istat.it |
| `temperatura_provincia.parquet` | temperatura media, minima e massima giornaliera per provincia, pesata per la popolazione | ERA5-Land, Copernicus |
| `fattori_completezza.csv` | fattori di correzione dei decessi 2026 per regione e giorno | elaborazione sui rilasci Istat |

Non ci sono, perché troppo pesanti:

- il file Istat dei decessi giornalieri per comune (`input/istat/comuni_giornaliero_30settembre26.csv`,
  circa 800 MB), che si scarica dalla [pagina Istat sui dati di mortalità](https://www.istat.it/notizia/dati-di-mortalita-cosa-produce-listat/).
  Serve allo script 01 e alle tabelle per classi di comuni e città dello script 22;
- i cinque rilasci Istat precedenti (dal 5/8/2025 al 25/8/2026), usati dagli script 05 e 20 per la
  correzione di completezza. L'Istat sostituisce il file a ogni rilascio, quindi oggi non si
  riscaricano: nel repository c'è il risultato, `fattori_completezza.csv`;
- le temperature orarie ERA5-Land (file NetCDF) e la griglia Istat della popolazione a 1 km del 2021,
  usate dallo script 02. Si scaricano con gli script della cartella `Temperature Copernicus` di questo
  repository e dal sito Istat.

I confini di province, regioni e comuni usati per le mappe stanno in altre cartelle di questo
repository (`Temperature Copernicus/input/geo`, `Referendum_Giustizia_2026/utilities`): gli script
li leggono da lì, quindi il progetto va usato dentro il repository `data-viz` clonato per intero.

## Come rifare l'analisi

Serve R (qui 4.5.1) con i pacchetti `data.table`, `arrow`, `MASS`, `dlnm`, `mixmeta`, `sf`,
`readxl`, `tidyverse`, `ggrepel`, `showtext`, `patchwork` (e `ncdf4`, `Matrix` per lo script 02).
I grafici scaricano il font Source Sans 3 da Google Fonts, quindi serve la connessione.

Gli script si lanciano dalla cartella del progetto, in quest'ordine:

```bash
cd "Mortalità caldo 2026"
for s in 21_baseline_attesi 22_eccesso 23_geografia 24_falsificazione 25_mappe 26_grafico_serie \
         26b_controlli_baseline 10_dlnm_primo_stadio 11_dlnm_meta 12_attribuibili 13_validazione \
         14_curve_per_estate 15_stagionalita_2026 27_stime_a_confronto 28_numeri_articolo \
         grafici_articolo; do
  Rscript "script/$s.R" || break
done
```

In tutto circa mezz'ora su un portatile con 10 core: la parte sui decessi attesi (21-26) richiede
due minuti, il modello decessi-temperature (10-13) circa 18, lo script 15 circa 7. Partendo dai soli
file del repository si riottengono identici tutte le tabelle e i grafici di `output/` (verificato
il 8/12/2026); senza il file Istat dei comuni lo script 22 salta le tabelle per classi di comuni e
città, che restano quelle già presenti.

Gli script 21, 22 e 12 usano estrazioni casuali con seme fisso: rilanciati danno gli stessi numeri.

| Script | Cosa fa |
|---|---|
| `01_prepara_decessi.R` | dal file Istat ai decessi per comune e provincia (serve il file grezzo) |
| `02_prepara_temperature.R` | temperature giornaliere per provincia e comune dai file ERA5-Land (servono i NetCDF) |
| `03_scarica_popolazione.R` | scarica da demo.istat.it la popolazione per età e la riporta alle province attuali |
| `04_qualita_dati.R` | controlli sulla completezza di settembre e sul livello della mortalità 2026 |
| `05_confronto_rilasci.R`, `20_completezza.R` | revisioni tra rilasci Istat e fattori di correzione (servono i rilasci precedenti) |
| `21_baseline_attesi.R` | decessi attesi senza caldo anomalo, con verifica sugli anni passati |
| `22_eccesso.R` | decessi in più per periodo, età, sesso, territorio |
| `23_geografia.R` | relazione tra caldo e decessi in più tra le province |
| `24_falsificazione.R` | lo stesso metodo applicato agli anni passati e ai periodi senza caldo |
| `25_mappe.R`, `26_grafico_serie.R` | mappe e serie giornaliera |
| `26b_controlli_baseline.R` | primavera ed estate negli anni passati, decessi attesi calcolati senza modello |
| `10_dlnm_primo_stadio.R`, `11_dlnm_meta.R` | modello decessi-temperature, curve per provincia e nazionale |
| `12_attribuibili.R`, `13_validazione.R` | morti attribuibili alle temperature, validazione fuori campione, diagnostica |
| `14_curve_per_estate.R` | curva di rischio stimata per ogni estate dal 2012 al 2026 |
| `15_stagionalita_2026.R` | sensibilità della stima del 2026 al controllo della stagionalità |
| `27_stime_a_confronto.R` | tutte le stime in una tabella |
| `28_numeri_articolo.R` | numeri sulle temperature, controllo sulla definizione delle ondate, relazioni per grado |
| `grafici_articolo.R` | i cinque grafici dell'articolo |
| `grafici_thread.R` | grafici di una versione precedente, non usati nell'articolo |
| `dlnm_funzioni.R` | funzioni e specifiche del modello decessi-temperature |

## Revisioni

L'analisi è passata da due revisioni avversarie. La prima (2/12/2026) ha riguardato il metodo: i
controlli entrati nei risultati sono gli script 14, 15 e 26b. La seconda (7/12/2026) ha riguardato
il codice: un revisore ha riletto tutti gli script e rieseguito le parti calcolabili, un altro ha
ricalcolato i numeri dell'articolo con codice proprio partendo dal file Istat. I numeri coincidono.
Da quella revisione vengono lo script 28 e le precisazioni qui sotto.

## Cose da sapere quando si leggono i numeri

- L'atteso dell'intera estate dipende dalla tendenza stimata su nove anni. Con riferimenti diversi
  (tassi per età del 2023-2025, del solo 2024, del solo 2025) l'eccesso di maggio-agosto va da
  -2.800 a +9.400 (`output/controllo_baseline_alternative.csv`). Nei giorni di ondata resta
  positivo in tutte le varianti.
- La correzione di completezza vale circa 1.400 decessi su maggio-agosto (210.440 registrati,
  211.844 corretti) e circa 800 nei giorni di ondata. Si potrà verificare con il prossimo rilascio.
- Nel grafico delle curve per estate le temperature sono su una scala di percentili provinciali:
  «29 gradi» è la media tra le province della temperatura superata nell'1% dei giorni di
  maggio-agosto, «22 gradi» la media delle mediane. Una provincia fresca arriva al suo 99° percentile
  a temperature più basse, una calda più alte. I margini delle curve contengono solo l'errore di
  campionamento.
- Tra le province i decessi nelle ondate salgono dell'1,5% per grado di anomalia, ma dentro le
  ripartizioni (Nord-Ovest, Nord-Est, Centro, Sud, Isole) la relazione non si distingue da zero:
  la differenza è tra aree del paese e può dipendere anche da altro.
- I giorni del 2026 più caldi della norma sono 106 su 123 (105 con l'anomalia arrotondata a un
  decimale: il 25 luglio è a +0,03 gradi).

## Fonti

Istat, decessi giornalieri dei comuni e popolazione residente (licenza CC BY 4.0). Temperature:
ERA5-Land, Copernicus Climate Change Service (contiene informazioni modificate del servizio
Copernicus per i cambiamenti climatici, 2026). Elaborazioni di Lorenzo Ruffino.
