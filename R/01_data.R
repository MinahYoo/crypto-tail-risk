# Yahoo Finance 일별 수정종가, 2018-01-01 ~ 2026-02-13
library(quantmod)
options(HTTPUserAgent = "Mozilla/5.0")

tickers <- c(BTC = "BTC-USD", SPX = "^GSPC", GOLD = "GC=F", BOND = "TLT", VIX = "^VIX")

prices <- lapply(names(tickers), function(name) {
  x <- getSymbols(tickers[[name]], src = "yahoo", from = "2018-01-01",
                  to = "2026-02-14", auto.assign = FALSE, warnings = FALSE)
  setNames(Ad(x), name)
})
prices <- na.omit(do.call(merge, prices))  # 공통 거래일만

dir.create("data", showWarnings = FALSE)
write.csv(data.frame(date = index(prices), coredata(prices)), "data/prices.csv", row.names = FALSE)
