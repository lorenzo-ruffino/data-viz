library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
d <- fread(paste0(P,"input/istat/comuni_giornaliero_30settembre26.csv"), select=c("CL_ETA","GE","M_26","F_26","T_26","T_25","T_24","T_23","T_19","T_15","M_25","F_25"), colClasses="character", encoding="Latin-1")
d[, m:=as.integer(substr(GE,1,2))]
num <- function(x) suppressWarnings(as.integer(x))
for (v in c("T_26","T_25","T_24","T_23","T_19","T_15")) d[, (v):=num(get(v))]
chk <- d[m %between% c(5,8), lapply(.SD, sum, na.rm=TRUE), .SDcols=c("T_26","T_25","T_24","T_23","T_19","T_15")]
print(chk)
dec <- as.data.table(read_parquet(paste0(P,"input/derivati/decessi_provincia.parquet"))); dec[, data:=as.IDate(data)]
print(dec[month(data) %between% c(5,8) & year(data) %in% c(2026,2025,2024,2023,2019,2015), .(n=sum(n)), by=year(data)][order(year)])
# controllo T = M+F in 2026
d[, `:=`(M=num(M_26), F=num(F_26))]
cat("T26 != M+F:", d[!is.na(T_26) & T_26 != M+F, .N], "\n")
# classi d'età: quota 85+ ecc 2026 mag-ago
d[, cl:=as.integer(CL_ETA)]
print(d[m %between% c(5,8), .(t26=sum(T_26,na.rm=T)), by=.(eta=fcase(cl<=13,"0-64",cl<=15,"65-74",cl<=17,"75-84",default="85+"))])
