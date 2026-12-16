# 68. Maslov Limit Order Book  (Maslov 2000, Physica A 278(3-4): 571-578)
#
# Zero-intelligence continuous double auction with a live limit order book
# represented as a pool of 200 order slots. Each tick, with probability q_lim
# a new limit order is placed 1-4 ticks behind the last traded price; otherwise
# a market order executes against the best ask (buy) or best bid (sell) and
# updates last_p.
#
# Reported: Maslov's microstructure stylized facts — negative lag-1 return
# autocorrelation (bid-ask bounce) and heavy-tailed price changes (excess
# kurtosis >> 0) driven purely by order-book mechanics.

library(tidyABM)

lob <- abm_setup(
  agents = abm_agents(
    n      = 200L,
    active = ~seq_len(n) <= 40L,
    side   = ~rep(c("bid", "ask"), length.out = n),
    price  = ~if_else(side == "bid", 100 - sample.int(10L, n, replace = TRUE),
                                     100 + sample.int(10L, n, replace = TRUE))
  ),
  globals = list(
    last_p = 100.0, q_lim = 0.5, is_lim = TRUE, is_buy = TRUE,
    target_id = 0L, new_p = 100.0, best_bid = 99.0, best_ask = 101.0, spread = 2.0
  )
)

go <- abm_go(
  abm_global(
    is_lim    ~ (runif(1) < q_lim),
    is_buy    ~ (runif(1) < 0.5),
    best_bid  ~ max(if_else(active & side == "bid", price, -1e9)),
    best_ask  ~ min(if_else(active & side == "ask", price,  1e9)),
    spread    ~ if_else(best_ask < 1e8 & best_bid > -1e8, best_ask - best_bid, NA_real_),
    target_id ~ case_when(
      is_lim & any(!active) ~ .id[which(!active)[1]],
      !is_lim & is_buy & best_ask < 1e8   ~ .id[which.min(if_else(active & side == "ask", price, 1e9))],
      !is_lim & !is_buy & best_bid > -1e8 ~ .id[which.max(if_else(active & side == "bid", price, -1e9))],
      TRUE ~ 0L
    ),
    new_p  ~ if_else(is_buy, last_p - sample.int(4L, 1L), last_p + sample.int(4L, 1L)),
    last_p ~ case_when(
      !is_lim & is_buy & best_ask < 1e8   ~ best_ask,
      !is_lim & !is_buy & best_bid > -1e8 ~ best_bid,
      TRUE ~ last_p
    )
  ),
  abm_rules(
    active ~ if_else(is_lim, TRUE, FALSE),
    side   ~ if_else(is_lim, if_else(is_buy, "bid", "ask"), side),
    price  ~ if_else(is_lim, new_p, price),
    when   = target_id > 0L & .id == target_id
  )
)

res <- abm_run(
  lob, go, ticks = 4000, seed = 1,
  measures = list(p = ~last_p, sp = ~spread, depth = ~sum(active)),
  record   = "globals", progress = FALSE
)

df <- res$model[res$model$tick > 500, ]
dp <- diff(df$p)
nz <- dp[dp != 0]
kurt <- mean((nz - mean(nz))^4) / (sd(nz)^4) - 3
acf1 <- cor(nz[-length(nz)], nz[-1])

cat("Maslov limit order book: 200 slots, q_lim = 0.5, ticks 501-4000\n\n")
cat(sprintf("  trades (nonzero dp)  : %d\n", length(nz)))
cat(sprintf("  mean bid-ask spread  : %.2f\n", mean(df$sp, na.rm = TRUE)))
cat(sprintf("  lag-1 acf(dp)        : %.3f  (negative = bid-ask bounce)\n", acf1))
cat(sprintf("  excess kurtosis(dp)  : %.2f  (Gaussian = 0)\n", kurt))

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(df, aes(tick, p)) +
  geom_line(linewidth = 0.5, colour = "#0072B2") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Maslov limit order book: zero-intelligence price dynamics",
       subtitle = sprintf("mean spread = %.2f, lag-1 acf(dp) = %.2f, excess kurtosis = %.1f",
                          mean(df$sp, na.rm = TRUE), acf1, kurt),
       x = "tick", y = "last traded price")
print(p)
ggsave(fig_file("ns-68-limit-order-book.png"), p, width = 8, height = 4.2,
       dpi = 150, bg = "white")
