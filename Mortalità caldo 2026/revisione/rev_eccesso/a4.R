library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
pr <- fread(paste0(P,"input/derivati/parametri_strato.csv"))
print(pr[, .(trend_medio=weighted.mean(trend, n_giorni), post_medio=weighted.mean(post,n_giorni), phi=mean(phi), ngiorni=mean(n_giorni)), by=eta])
print(pr[, .(trend=median(trend), post=median(post)), by=.(eta,sesso)])
