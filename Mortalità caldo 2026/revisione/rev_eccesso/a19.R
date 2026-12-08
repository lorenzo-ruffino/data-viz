library(data.table)
r <- fread("a1_spring_vs_summer.csv"); l <- r[startsWith(prova,"loyo")]
m <- lm(su_nc~sp, l); p <- predict(m, data.frame(sp=0.9732), se.fit=TRUE, interval="prediction"); print(p)
E <- 205543.1; O <- 211844.1
for (f in c(1, p$fit[1,1], p$fit[1,2], p$fit[1,3])) cat(sprintf("fattore %.4f -> eccesso MA %.0f\n", f, O - E*f))
# calibrazione con sp=1 -> intercetta: bias medio?
cat("media su_nc LOYO:", mean(l$su_nc), " media sp:", mean(l$sp), "\n")
# errore di previsione dell'anno 2026 se si usa 'nessuna calibrazione' (media zero) vs calibrazione regressione: rmse LOO
loo <- sapply(1:nrow(l), function(i){ mm <- lm(su_nc~sp, l[-i]); predict(mm, l[i]) - l$su_nc[i] })
cat("RMSE LOO regressione:", sqrt(mean(loo^2)), " RMSE (previsione=1):", sqrt(mean((1-l$su_nc)^2)), " RMSE calibrazione piena:", sqrt(mean((l$sp - l$su_nc)^2)), "\n")
