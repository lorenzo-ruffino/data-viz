library(data.table); library(arrow)
P <- "../../"   # da lanciare da revisione/rev_eccesso
bt <- as.data.table(read_parquet(paste0(P,"input/derivati/backtest_strato_giorno.parquet")))
bt[, md := format(data,"%m-%d")]
print(bt[, unique(prova)])
f <- function(x) {
  sp <- x[md>="04-01" & md<="05-14"]
  su <- x[md>="05-15" & md<="08-31"]
  su_nc <- su[escluso==FALSE]
  su_all <- su
  list(sp=sum(sp$oss)/sum(sp$atteso), sp_nc=sum(sp[escluso==FALSE]$oss)/sum(sp[escluso==FALSE]$atteso),
       su_nc=sum(su_nc$oss)/sum(su_nc$atteso), su_all=sum(su_all$oss)/sum(su_all$atteso),
       ma_all=sum(x[md>="05-01"&md<="08-31"]$oss)/sum(x[md>="05-01"&md<="08-31"]$atteso),
       fr_esc=mean(su$escluso))
}
r <- bt[, f(.SD), by=prova]
print(r[order(prova)], digits=4)
l <- r[startsWith(prova,"loyo")]
cat("cor sp vs su_nc:", cor(l$sp,l$su_nc), " cor sp_nc:", cor(l$sp_nc,l$su_nc), " cor sp vs su_all", cor(l$sp, l$su_all),"\n")
print(summary(lm(su_nc~sp,l)))
print(summary(lm(su_all~sp,l)))
# calibrated: summer all-day O/E divided by spring O/E
l[, `:=`(cal_su_nc = su_nc/sp, cal_ma=ma_all/sp)]
print(l[, .(prova, sp, su_nc, cal_su_nc, ma_all, cal_ma)], digits=4)
cat("sd su_nc", sd(l$su_nc), " sd cal_su_nc", sd(l$cal_su_nc), "\n")
cat("sd ma_all", sd(l$ma_all), " sd cal_ma", sd(l$cal_ma),"\n")
fwrite(r, "a1_spring_vs_summer.csv")
