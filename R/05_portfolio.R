# 위기일의 평균 rolling ES가 가장 작은 포트폴리오를 Monte Carlo로 찾는다
library(ggplot2)
source("R/functions.R")

WINDOW <- 250
rets <- load_returns()
crisis <- which(crisis_days(rets))
crisis <- crisis[crisis >= WINDOW]
R <- coredata(rets[, ASSETS])

# 여러 포트폴리오(W의 행)의 위기일 평균 rolling ES
crisis_es <- function(W) {
  port <- R %*% t(W)
  rowMeans(sapply(crisis, function(t) apply(port[(t - WINDOW + 1):t, , drop = FALSE], 2, es_loss)))
}

# Dirichlet(1,1,1,1) 가중치, BTC 10%·금 30% 상한
set.seed(123)
W <- matrix(rgamma(20000 * 4, shape = 1), ncol = 4, dimnames = list(NULL, ASSETS))
W <- W / rowSums(W)
W <- W[W[, "BTC"] <= 0.10 & W[, "GOLD"] <= 0.30, ]
defensive <- W[which.min(crisis_es(W)), ]

ports <- rbind(Base = c(0, 0.30, 0.10, 0.60),
               `BTC 5%` = c(0.05, 0.30, 0.05, 0.60),
               Defensive = defensive)
out <- data.frame(portfolio = rownames(ports), round(ports, 3), crisis_es = round(crisis_es(ports), 5))
cat("후보", nrow(W), "개\n")
print(out, row.names = FALSE)
write.csv(out, "results/portfolio_es.csv", row.names = FALSE)

es <- do.call(rbind, lapply(rownames(ports), function(name) {
  r <- as.numeric(R %*% ports[name, ])
  data.frame(date = index(rets), portfolio = name, es = rolling(length(r), WINDOW, function(i) es_loss(r[i])))
}))
es$portfolio <- factor(es$portfolio, rownames(ports))
p <- ggplot(na.omit(es), aes(date, 100 * es, colour = portfolio)) +
  geom_line(linewidth = 0.6) +
  scale_colour_manual(values = c(Base = "#4A5560", `BTC 5%` = "#D9902F", Defensive = "#1F7A8C")) +
  labs(x = NULL, y = "250-day ES 95% (%)", colour = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
ggsave("results/rolling_es.png", p, width = 8, height = 4, dpi = 200, bg = "white")
