library(data.table)
P <- "../../"   # da lanciare da revisione/rev_eccesso
d <- fread(paste0(P,"input/istat/comuni_giornaliero_30settembre26.csv"), select=c("REG","PROV","COD_PROVCOM","TIPO_COMUNE","CL_ETA","GE","T_25","T_26","T_24","T_23"), colClasses="character", encoding="Latin-1")
print(d[, .(righe=.N, comuni=uniqueN(COD_PROVCOM)), by=TIPO_COMUNE])
d[, `:=`(m=as.integer(substr(GE,1,2)), g=as.integer(substr(GE,3,4)))]
# n.d. in T_26 per tipo e mese (solo giorni <=30 set)
x <- d[(m<9) | (m==9 & g<=30)]
print(x[, .(nd=sum(T_26=="n.d."), tot=.N), by=.(TIPO_COMUNE)])
# comuni tipo 2: morti medi 2025 apr-set, e quota sul totale
x[, `:=`(t25=suppressWarnings(as.integer(T_25)), t24=suppressWarnings(as.integer(T_24)), t23=suppressWarnings(as.integer(T_23)))]
s <- x[m %between% c(4,9), .(d25=sum(t25,na.rm=TRUE), d24=sum(t24,na.rm=TRUE), d23=sum(t23,na.rm=TRUE)), by=TIPO_COMUNE]
s[, `:=`(q25=d25/sum(d25), q24=d24/sum(d24), q23=d23/sum(d23))]; print(s)
# nd per comune tipo 1 con T_26 n.d. in mesi apr-set?
y <- x[TIPO_COMUNE=="1" & m %between% c(4,9) & T_26=="n.d."]; cat("righe tipo1 con n.d. in apr-set:", nrow(y), "\n")
# elenco comuni tipo 2 per regione
t2 <- unique(x[TIPO_COMUNE=="2", .(COD_PROVCOM, REG, PROV)]); print(t2[, .N, by=REG])
# decessi medi mag-ago 2025 nei comuni tipo2 per regione
z <- x[TIPO_COMUNE=="2" & m %between% c(5,8), .(d25=sum(t25,na.rm=TRUE)), by=REG]; print(z); cat("tot tipo2 mag-ago 2025:", sum(z$d25), "\n")
fwrite(t2, "a13_comuni_tipo2.csv")
