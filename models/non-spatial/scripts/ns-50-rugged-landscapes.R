# 50. Adaptation on a rugged landscape (Kauffman 1993; Levinthal 1997)
library(tidyABM)

# Precompute the Kauffman NK fitness table for all 2^N bitstrings (encoded as
# integers 0 .. 2^N - 1), so search runs natively on integer states.
make_nk_fitness <- function(N = 10L, K = 0L) {
  n_forms <- as.integer(2L^N)
  g <- 0:(n_forms - 1L)
  bits <- vapply(seq_len(N), function(i) bitwAnd(bitwShiftR(g, i - 1L), 1L), integer(n_forms))
  out <- matrix(0, nrow = n_forms, ncol = N)
  for (i in seq_len(N)) {
    deps <- ((i - 1L + 0:K) %% N) + 1L
    tbl  <- runif(as.integer(2L^(K + 1L)))
    idx  <- 1L + as.integer(bits[, deps, drop = FALSE] %*% as.integer(2L^(0:K)))
    out[, i] <- tbl[idx]
  }
  rowMeans(out)
}

nk_world <- function(K = 0L, jump = 0, N = 10L, n_firms = 100L) {
  n_forms <- as.integer(2L^N)
  abm_setup(
    agents  = abm_agents(n = n_firms,
                         form = ~sample.int(n_forms, n, replace = TRUE) - 1L),
    globals = list(N = as.integer(N), n_forms = n_forms, jump = jump,
                   pow2 = as.integer(2L^(seq_len(N) - 1L)),
                   fit_tbl = make_nk_fitness(N = as.integer(N), K = as.integer(K)))
  )
}

go <- abm_go(
  abm_rules(bit ~ pow2[sample(N, n(), replace = TRUE)]),
  abm_rules(trial ~ if_else(
    runif(n()) < jump,
    sample(n_forms, n(), replace = TRUE) - 1L,
    if_else(bitwAnd(form, bit) > 0L, form - bit, form + bit))),
  abm_rules(form ~ if_else(fit_tbl[trial + 1L] > fit_tbl[form + 1L], trial, form))
)

if (sys.nframe() == 0L) {
  cat("N = 10 attributes, 100 organisations, 200 periods of search\n\n")
  cat(sprintf("%3s %12s %10s %12s %10s\n", "K", "fitness", "forms",
              "fit (jumps)", "forms"))
  ks <- c(0L, 1L, 3L, 5L, 9L)
  res <- abm_run(nk_world, go, ticks = 200, seed = 1,
                 params   = list(K = ks, jump = c(0, 0.1)), reps = 5,
                 measures = list(fit   = ~mean(fit_tbl[form + 1L]),
                                 forms = ~length(unique(form))),
                 record   = "globals")$model
  fin <- res[res$tick == 200, ]
  sweep <- do.call(rbind, lapply(ks, function(K) {
    a <- fin[fin$K == K & fin$jump == 0, ]
    b <- fin[fin$K == K & fin$jump == 0.1, ]
    row <- data.frame(
      K = K,
      local = mean(a$fit),
      jumps = mean(b$fit),
      forms_local = mean(a$forms),
      forms_jumps = mean(b$forms))
    cat(sprintf("%3d %12.3f %10.1f %12.3f %10.1f\n", K, row$local,
                row$forms_local, row$jumps, row$forms_jumps))
    row
  }))

  # --- figure -------------------------------------------------------------
  # Parameter sweep: attained fitness against ruggedness, with and without
  # long jumps. Local search wins on a smooth landscape and loses on a rugged
  # one, which is the Levinthal result.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  d <- rbind(
    data.frame(K = sweep$K, search = "local search only", fit = sweep$local),
    data.frame(K = sweep$K, search = "with 10% long jumps", fit = sweep$jumps))

  fig <- ggplot(d, aes(K, fit, colour = search)) +
    geom_line(linewidth = 0.7) + geom_point() +
    theme_minimal() +
    labs(title = "Rugged landscapes: ruggedness is what makes jumps pay",
         subtitle = "N = 10 attributes, 100 organisations, 200 periods, 5 seeds",
         x = "K (interdependence)", y = "mean fitness attained", colour = NULL)
  print(fig)
  ggsave(fig_file("ns-50-rugged-landscapes.png"), fig, width = 6, height = 4,
         dpi = 120)
}
