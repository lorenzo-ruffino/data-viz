library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
dec <- readRDS("dec_pop.rds")
fat <- fread(paste0(P,"input/derivati/fattori_completezza.csv")); fat[, data:=as.IDate(data)]
comuni <- fread(paste0(P,"input/derivati/comuni.csv"), encoding="Latin-1", colClasses=list(character="cod_comune"))
prov <- unique(comuni[,.(cod_prov,cod_reg)])
d26 <- dec[anno==2026 & mese %between% c(5,8)]
d26 <- merge(d26, prov, by="cod_prov"); d26 <- merge(d26, fat[,.(cod_reg,data,fattore)], by=c("cod_reg","data"))
d26[, nc := n*fattore]
ond <- list(c("2026-05-21","2026-06-01"),c("2026-06-17","2026-07-01"),c("2026-07-07","2026-07-19"),c("2026-07-28","2026-08-16"),c("2026-08-27","2026-08-31"))
d26[, wave := Reduce(`|`, lapply(ond, function(o) data>=as.IDate(o[1]) & data<=as.IDate(o[2])))]
rate <- dec[escluso==FALSE & mese %between% c(5,8), .(r=sum(n)/sum(popm), npd=.N), by=.(anno,cod_prov,eta,sesso,mese)]
base <- function(yrs, mult=1) {
  rr <- rate[anno %in% yrs, .(r=sum(r*npd)/sum(npd)), by=.(cod_prov,eta,sesso,mese)]
  x <- merge(d26, rr, by=c("cod_prov","eta","sesso","mese")); x[, att:=r*popm*mult]; x
}
out <- list()
for (nm in c("2023-25","2025","2024","2023","2024-25")) {
  yrs <- switch(nm, "2023-25"=2023:2025, "2025"=2025, "2024"=2024, "2023"=2023, "2024-25"=2024:2025)
  x <- base(yrs)
  out[[nm]] <- data.table(rif=nm, att_MA=sum(x$att), ecc_MA=sum(x$nc)-sum(x$att), pct_MA=100*(sum(x$nc)/sum(x$att)-1),
    att_ond=sum(x[wave==TRUE]$att), ecc_ond=sum(x[wave==TRUE]$nc)-sum(x[wave==TRUE]$att), pct_ond=100*(sum(x[wave==TRUE]$nc)/sum(x[wave==TRUE]$att)-1),
    ecc_nonwave=sum(x[wave==FALSE]$nc)-sum(x[wave==FALSE]$att))
}
# tendenza lineare 2023-25 per eta x sesso (log-rate lineare nell'anno), estrapolata al 2026 (nazionale, fattore per eta-sesso)
x <- base(2023:2025)
ry <- dec[escluso==FALSE & mese %between% c(5,8) & anno>=2023 & anno<=2025, .(r=sum(n)/sum(popm)), by=.(anno,eta,sesso)]
tr <- ry[, .(b=coef(lm(log(r)~anno))[2]), by=.(eta,sesso)]
print(tr)
x <- merge(x, tr, by=c("eta","sesso")); x[, att2 := att*exp(b*(2026-2024))]
out[["2023-25+trend lineare"]] <- data.table(rif="2023-25+trend lineare 3 anni", att_MA=sum(x$att2), ecc_MA=sum(x$nc)-sum(x$att2), pct_MA=100*(sum(x$nc)/sum(x$att2)-1),
    att_ond=sum(x[wave==TRUE]$att2), ecc_ond=sum(x[wave==TRUE]$nc)-sum(x[wave==TRUE]$att2), pct_ond=100*(sum(x[wave==TRUE]$nc)/sum(x[wave==TRUE]$att2)-1), ecc_nonwave=sum(x[wave==FALSE]$nc)-sum(x[wave==FALSE]$att2))
o <- rbindlist(out); print(o, digits=4)
cat("Osservati corretti MA:", sum(d26$nc), " ondate:", sum(d26[wave==TRUE]$nc), " grezzi:", sum(d26$n), "\n")
fwrite(o, "a5_baseline_alternativi.csv")
# progetto
ip <- fread(paste0(P,"output/eccesso_italia_periodi.csv"))[baseline=="trend" & periodo %in% c("maggio-agosto","ondate (totale)")]
print(ip[, .(periodo, oss, atteso, eccesso, ecc_perc)])
