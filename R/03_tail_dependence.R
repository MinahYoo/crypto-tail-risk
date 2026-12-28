# t-copula 하방 꼬리의존도
source("R/functions.R")

crisis <- crisis_days(load_returns())
fit <- readRDS("data/regimes.rds")

# raw: 표준화 잔차를 그대로 t 분포함수에 넣은 보고서 방식
# scaled: 표준화 잔차의 분산은 1, t 분포의 분산은 df/(df-2)라서 척도를 맞춘 방식
to_uniform <- list(
  raw    = function(z, df) pt(z, df),
  scaled = function(z, df) pt(z * sqrt(df / (df - 2)), df))

out <- NULL
for (method in names(to_uniform)) for (a in PAIRS) {
  u <- to_uniform[[method]](fit$z[, "BTC"], fit$df[["BTC"]])
  v <- to_uniform[[method]](fit$z[, a], fit$df[[a]])
  days <- list(all = rep(TRUE, length(u)), normal = !crisis, high_corr = fit$state[, a] == 3)
  for (d in names(days)) {
    est <- tail_dependence(u[days[[d]]], v[days[[d]]])
    out <- rbind(out, data.frame(method, pair = paste0("BTC-", a), days = d,
                                 n = sum(days[[d]]), t(round(est, 3))))
  }
}
print(out)
write.csv(out, "results/tail_dependence.csv", row.names = FALSE)
