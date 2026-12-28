# DCC-GARCH 동적 상관과 HMM 레짐
library(rugarch)
library(rmgarch)
library(depmixS4)
library(ggplot2)
source("R/functions.R")

rets <- load_returns()
R <- rets[, ASSETS]

garch <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                    mean.model = list(armaOrder = c(0, 0)), distribution.model = "std")
fits <- lapply(ASSETS, function(a) ugarchfit(garch, R[, a], solver = "hybrid"))
names(fits) <- ASSETS
print(round(sapply(fits, coef), 5))

dcc <- dccfit(dccspec(multispec(replicate(4, garch)), dccOrder = c(1, 1), distribution = "mvt"), data = R)
print(round(tail(coef(dcc), 3), 4))

rho <- sapply(PAIRS, function(a) rcor(dcc)["BTC", a, ])
state <- apply(rho, 2, fit_regimes)

labels <- c("Normal", "Stress", "Crisis")
regimes <- do.call(rbind, lapply(PAIRS, function(a) data.frame(
  pair = paste0("BTC-", a), regime = labels,
  mean_rho = as.numeric(tapply(rho[, a], state[, a], mean)),
  sd_rho = as.numeric(tapply(rho[, a], state[, a], sd)),
  share = as.numeric(table(state[, a])) / nrow(rho))))
print(regimes, digits = 3)
write.csv(transform(regimes, mean_rho = round(mean_rho, 3), sd_rho = round(sd_rho, 3), share = round(share, 3)),
          "results/correlation_regimes.csv", row.names = FALSE)

saveRDS(list(z = sapply(fits, function(f) as.numeric(residuals(f, standardize = TRUE))),
             df = sapply(fits, function(f) coef(f)[["shape"]]),
             state = state), "data/regimes.rds")

long <- do.call(rbind, lapply(PAIRS, function(a) data.frame(
  date = index(R), pair = paste0("BTC-", a), rho = rho[, a], regime = labels[state[, a]])))
long$pair <- factor(long$pair, paste0("BTC-", PAIRS))
long$regime <- factor(long$regime, labels)
p <- ggplot(long, aes(date, rho)) +
  geom_tile(aes(y = 0, height = Inf, fill = regime), width = 4, alpha = 0.6) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey50") +
  geom_line(linewidth = 0.4) +
  facet_wrap(~pair, ncol = 1) +
  scale_fill_manual(values = c(Normal = "#EEF1F4", Stress = "#F3DDB3", Crisis = "#E3A08F")) +
  scale_x_date(expand = c(0, 0)) +
  labs(x = NULL, y = "DCC correlation", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
ggsave("results/correlation_regimes.png", p, width = 8, height = 6, dpi = 200, bg = "white")
