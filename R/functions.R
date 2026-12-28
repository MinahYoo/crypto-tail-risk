library(xts)

ASSETS <- c("BTC", "SPX", "GOLD", "BOND")
PAIRS  <- c("SPX", "GOLD", "BOND")  # BTC와 짝지을 자산

load_returns <- function() {
  prices <- read.csv("data/prices.csv")
  prices <- xts(prices[, -1], as.Date(prices$date))
  na.omit(diff(log(prices)))
}

# 위기일: VIX 상승률이 상위 10%이면서 SPX 수익률이 하위 10%인 날
crisis_days <- function(rets, q_vix = 0.90, q_spx = 0.10) {
  vix <- as.numeric(rets$VIX)
  spx <- as.numeric(rets$SPX)
  vix >= quantile(vix, q_vix) & spx <= quantile(spx, q_spx)
}

# 3-state HMM. EM이 지역해에 빠지기 쉬워 여러 번 시작해 우도가 가장 큰 해를 쓴다.
# 상태 번호는 평균 상관이 낮은 순서로 1(Normal), 2(Stress), 3(Crisis)
fit_regimes <- function(rho, n_start = 10) {
  model <- depmix(rho ~ 1, family = gaussian(), nstates = 3,
                            data = data.frame(rho = rho))
  fits <- lapply(seq_len(n_start), function(seed) {
    set.seed(seed)
    tryCatch(fit(model, verbose = FALSE), error = function(e) NULL)
  })
  fits <- Filter(Negate(is.null), fits)
  best <- fits[[which.max(sapply(fits, function(f) as.numeric(logLik(f))))]]
  state <- posterior(best, type = "viterbi")$state
  unname(rank(tapply(rho, state, mean))[as.character(state)])
}

# t-copula 적합 후 하방 꼬리의존도
tail_dependence <- function(u, v) {
  fit <- copula::fitCopula(copula::tCopula(dim = 2, df = 6), cbind(u, v),
                           method = "ml", optim.method = "BFGS")
  est <- unname(coef(fit))
  lambda <- copula::lambda(copula::tCopula(est[1], dim = 2, df = est[2]))
  c(rho = est[1], df = est[2], lambda_L = lambda[["lower"]])
}

# ΔCoVaR(Y|X): X가 하위 q 분위일 때와 중앙값일 때 Y의 q 분위 예측값 차이
delta_covar <- function(y, x, q = 0.05) {
  b <- coef(quantreg::rq(y ~ x, tau = q))[[2]]
  b * (quantile(x, q, names = FALSE) - median(x))
}

# 하위 5% 수익률의 평균 손실 (양수, 작을수록 좋음)
es_loss <- function(r, alpha = 0.05) {
  -mean(r[r <= quantile(r, alpha, names = FALSE)])
}

rolling <- function(n, window, f) {
  c(rep(NA_real_, window - 1),
    sapply(window:n, function(t) f((t - window + 1):t)))
}
