# 62. Lux-Marchesi Financial Market  (Lux & Marchesi 1999, Nature 397: 498-500)
#
# Interacting-agent asset market with three trader types: Fundamentalists (F),
# Optimistic Chartists (O), and Pessimistic Chartists (P). Price adjusts to
# excess demand (chartist imbalance plus fundamentalist mean-reversion plus
# small noise), while chartists herd via an opinion index and switch to/from
# fundamentalism based on realized profit differentials.
#
# Reported: stylized facts of financial returns — near-zero raw return
# autocorrelation, strong positive autocorrelation of |return| (volatility
# clustering), and heavy-tailed excess kurtosis (> 3 vs 0 for Gaussian).

library(tidyABM)

mkt <- abm_setup(
  agents  = abm_agents(n = 500L, kind = ~sample(c("F", "O", "P"), n, replace = TRUE)),
  globals = list(
    price = 10.0, p_fund = 10.0, ret = 0.0,
    x_op = 0.0, prev_imbal = 0.0, imbal = 0.0,
    n_F = 167, n_O = 167, n_P = 166,
    a1 = 2.0, a2 = 1.5, b_adj = 0.02, v1 = 0.12, v2 = 0.05, gamma_f = 0.20
  )
)

go <- abm_go(
  abm_global(
    p_fund ~ p_fund * exp(rnorm(1, 0, 0.004)),
    n_F    ~ sum(kind == "F"),
    n_O    ~ sum(kind == "O"),
    n_P    ~ sum(kind == "P"),
    x_op   ~ (n_O - n_P) / pmax(n_O + n_P, 1),
    imbal  ~ (n_O - n_P) / n(),
    ret    ~ b_adj * (imbal - prev_imbal) + gamma_f * (n_F / n()) * log(p_fund / price) +
             rnorm(1, 0, 0.002 + 0.06 * ((n_O + n_P) / n())^4),
    prev_imbal ~ imbal,
    price  ~ pmax(0.5, price * exp(ret))
  ),
  abm_rules(
    kind ~ case_when(
      kind == "P" & runif(n()) < v1 * exp(a1 * x_op + a2 * ret / 0.01) / (1 + exp(a1 * x_op + a2 * ret / 0.01)) ~ "O",
      kind == "O" & runif(n()) < v1 * exp(-a1 * x_op - a2 * ret / 0.01) / (1 + exp(-a1 * x_op - a2 * ret / 0.01)) ~ "P",
      kind == "F" & runif(n()) < v2 * (0.005 + (1 - exp(-abs(ret) / 0.006))) ~ if_else(ret >= 0, "O", "P"),
      kind != "F" & runif(n()) < v2 * (0.015 + (1 - exp(-abs(log(price / p_fund)) / 0.06))) ~ "F",
      TRUE ~ kind
    )
  )
)

res <- abm_run(
  mkt, go, ticks = 2500, seed = 1,
  measures = list(log_ret = ~ret, p = ~price, chartist = ~mean(kind != "F")),
  record   = "globals", progress = FALSE
)

r <- res$model$log_ret[res$model$tick > 500]
kurt <- mean((r - mean(r))^4) / (sd(r)^4) - 3
acf_raw <- cor(r[-length(r)], r[-1])
acf_abs <- cor(abs(r[-length(r)]), abs(r[-1]))

cat("500 traders, ticks 501-2500 (2000 trading steps)\n\n")
cat(sprintf("  excess kurtosis      : %.2f  (Gaussian = 0)\n", kurt))
cat(sprintf("  lag-1 acf(return)    : %.3f\n", acf_raw))
cat(sprintf("  lag-1 acf(|return|)  : %.3f  (volatility clustering)\n", acf_abs))

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

df <- res$model[res$model$tick > 500, ]
p <- ggplot(df, aes(tick, log_ret)) +
  geom_line(linewidth = 0.35, colour = "#0072B2") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Lux-Marchesi market: volatility clustering and fat-tailed returns",
       subtitle = sprintf("500 traders, excess kurtosis = %.1f, lag-1 acf(|r|) = %.2f",
                          kurt, acf_abs),
       x = "tick", y = "log return")
print(p)
ggsave(fig_file("ns-62-lux-marchesi.png"), p, width = 8, height = 4.2,
       dpi = 150, bg = "white")
