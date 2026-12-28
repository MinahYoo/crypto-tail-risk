# 자산 간 ΔCoVaR (q = 0.05)
library(quantreg)
source("R/functions.R")

rets <- load_returns()
crisis <- crisis_days(rets)
R <- coredata(rets[, ASSETS])

pairs <- subset(expand.grid(to = ASSETS, from = ASSETS, stringsAsFactors = FALSE), to != from)
full <- do.call(rbind, Map(function(to, from) {
  coefs <- summary(rq(R[, to] ~ R[, from], tau = 0.05), se = "ker")$coefficients
  data.frame(to, from, b = coefs[2, 1], delta_covar = delta_covar(R[, to], R[, from]), p_value = coefs[2, 4])
}, pairs$to, pairs$from))
full <- full[order(-abs(full$delta_covar)), ]
print(full, digits = 3, row.names = FALSE)
write.csv(transform(full, b = round(b, 4), delta_covar = round(delta_covar, 5), p_value = round(p_value, 4)),
          "results/delta_covar.csv", row.names = FALSE)

# 500일 rolling ΔCoVaR의 위기일 평균과 그 외 평균
main <- data.frame(to = c("BTC", "SPX", "BTC", "GOLD", "SPX", "BOND"),
                   from = c("SPX", "BTC", "GOLD", "BTC", "BOND", "SPX"))
by_regime <- do.call(rbind, Map(function(to, from) {
  d <- abs(rolling(nrow(R), 500, function(i) suppressWarnings(delta_covar(R[i, to], R[i, from]))))
  data.frame(to, from, crisis = mean(d[crisis], na.rm = TRUE), other = mean(d[!crisis], na.rm = TRUE))
}, main$to, main$from))
print(by_regime, digits = 3, row.names = FALSE)
write.csv(transform(by_regime, crisis = round(crisis, 5), other = round(other, 5)),
          "results/rolling_delta_covar.csv", row.names = FALSE)
