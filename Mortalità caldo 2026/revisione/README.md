# Materiale della revisione avversaria del 2/12/2026

Script di lavoro dei due revisori che hanno controllato il metodo, lasciati come sono stati usati:
servono a vedere che cosa è stato verificato, non sono una catena da rilanciare in ordine.

- `rev_eccesso/` (a1-a22): controlli sui decessi attesi e sull'eccesso. Si lanciano da questa
  cartella (`cd revisione/rev_eccesso; Rscript a1.R`) e leggono i dati del progetto con il
  percorso `../../`. Alcuni usano file intermedi creati da altri (per esempio `dec_pop.rds`, creato
  da `a3.R`) e file di `input/derivati` che non sono nel repository e vanno rigenerati con lo
  script 21. Le tabelle `a1_spring_vs_summer.csv` e `a5_baseline_alternativi.csv` sono lette da
  `script/27_stime_a_confronto.R`.
- `rev_dlnm/`: controlli sul modello decessi-temperature (previsioni fuori campione, curve stimate
  su una sola estate, forma dei ritardi). Si lanciano dalla cartella del progetto
  (`Rscript revisione/rev_dlnm/placebo.R`). I due controlli entrati nell'articolo sono diventati
  `script/14_curve_per_estate.R` e `script/15_stagionalita_2026.R`.
