# 53. Random copying / the neutral model of cultural change
#     (Bentley, Hahn & Shennan 2004, Proc. R. Soc. B 271: 1443-1450)
library(tidyABM)

neutral_world <- abm_setup(
  agents  = abm_agents(n = N, variant = ~seq_len(n)),
  globals = list(N = 500, mu = 0.01, coined = 500)
)

go <- abm_go(
  abm_rules(copied   ~ sample(variant, n(), replace = TRUE),
            innovate ~ runif(n()) < mu),
  abm_rules(variant ~ if_else(innovate, coined + cumsum(innovate), copied)),
  abm_global(coined ~ coined + sum(innovate))
)

# Ewens: expected number of distinct variants in a sample of n,
# E[k] = sum_{i=0}^{n-1} theta / (theta + i), with theta = 2*n*mu
ewens_k <- function(n, mu) { th <- 2 * n * mu; sum(th / (th + seq_len(n) - 1)) }

# log-log slope of the complementary cumulative frequency distribution,
# pooled over the last 500 ticks
ccdf_slope <- function(r) {
  late <- r[r$tick > max(r$tick) - 500, ]
  f <- unlist(lapply(split(late$variant, late$tick), function(v) as.numeric(table(v))))
  f <- sort(f, decreasing = TRUE)
  d <- data.frame(x = log(f), y = log(seq_along(f) / length(f)))
  d <- d[f > 1, ]
  if (nrow(d) < 5) return(NA_real_)
  unname(-coef(stats::lm(y ~ x, d))[2])
}

if (sys.nframe() == 0L) {
  mus <- c(0.001, 0.005, 0.01, 0.05)
  res500 <- abm_run(neutral_world, go, ticks = 3000, seed = 1,
                    params   = list(mu = mus),
                    measures = list(k = ~length(unique(variant))),
                    record   = 5)
  res2000 <- abm_run(neutral_world, go, ticks = 3000, seed = 1,
                     params   = list(N = 2000, mu = 0.0025, coined = 2000),
                     measures = list(k = ~length(unique(variant))),
                     record   = 5)
  cat(sprintf("%6s %8s %10s %10s %10s\n", "N", "mu", "variants", "Ewens",
              "ccdf slope"))
  show_row <- function(n, mu, m, a) {
    k <- mean(m$k[m$tick > 2000])
    cat(sprintf("%6d %8.4f %10.1f %10.1f %10.2f\n", n, mu, k,
                ewens_k(n, mu), ccdf_slope(a)))
    data.frame(n = n, mu = mu, observed = k, ewens = ewens_k(n, mu))
  }
  sweep <- rbind(
    do.call(rbind, lapply(seq_along(mus), function(i) {
      show_row(500, mus[i],
               res500$model[res500$model$.run == i, ],
               res500$agents[res500$agents$.run == i, ])
    })),
    show_row(2000, 0.0025, res2000$model, res2000$agents)
  )

  # --- figure -------------------------------------------------------------
  # Parameter sweep: the standing variant count against Ewens's sampling
  # formula, which is the analytic result random copying is supposed to match.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  fig <- ggplot(sweep, aes(ewens, observed)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                colour = "grey50") +
    geom_point(size = 2) +
    theme_minimal() +
    labs(title = "Random copying lands on the Ewens sampling formula",
         subtitle = "five parameterisations, 3000 ticks; dashed line is equality",
         x = "Ewens expectation", y = "observed distinct variants")
  print(fig)
  ggsave(fig_file("ns-53-neutral-model.png"), fig, width = 6, height = 4,
         dpi = 120)
}
