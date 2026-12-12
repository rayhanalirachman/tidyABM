# 18. Small Worlds  (Watts & Strogatz 1998, Nature 393: 440-442)
#
# A ring lattice, rewired a little. Path length collapses while clustering
# barely moves. The re-link must use `pair = "one_of"`, not `"random"`:
# `"random"` partitions the eligible agents among themselves, so R agents drop
# R edges and gain only R/2, and the network bleeds edges every tick.
library(tidyABM)

ring_edges <- function(n = 300) do.call(rbind, lapply(1:2, function(d)
  data.frame(from = 1:n, to = ((1:n + d - 1) %% n) + 1)))

sw <- abm_setup(agents  = abm_agents(n = 300, rewiring = FALSE),
                network = abm_network(type = "manual", edges = ring_edges()),
                globals = list(p = 0.01))

go <- abm_go(
  abm_rules(rewiring ~ runif(n()) < p),
  abm_match(pair = "network", eligible = rewiring, abm_unlink()),
  abm_match(pair = "one_of",  eligible = rewiring, abm_link())
)

# --- graph measures, base R -----------------------------------------------
adj <- function(n, e) {
  a <- vector("list", n)
  for (k in seq_len(nrow(e))) {
    a[[e$from[k]]] <- c(a[[e$from[k]]], e$to[k])
    a[[e$to[k]]]   <- c(a[[e$to[k]]],   e$from[k])
  }
  lapply(a, unique)
}
clustering <- function(a) {
  cc <- vapply(a, function(nb) {
    k <- length(nb)
    if (k < 2) return(NA_real_)
    links <- sum(vapply(nb, function(u) sum(a[[u]] %in% nb), integer(1))) / 2
    links / (k * (k - 1) / 2)
  }, numeric(1))
  mean(cc, na.rm = TRUE)
}
path_length <- function(a) {   # mean geodesic, BFS from every node
  n <- length(a)
  tot <- 0; cnt <- 0
  for (s in seq_len(n)) {
    dist <- rep(NA_integer_, n); dist[s] <- 0L
    frontier <- s
    while (length(frontier)) {
      nxt <- unique(unlist(a[frontier]))
      nxt <- nxt[is.na(dist[nxt])]
      if (!length(nxt)) break
      dist[nxt] <- dist[frontier[1]] + 1L
      frontier <- nxt
    }
    d <- dist[-s]; d <- d[!is.na(d)]
    tot <- tot + sum(d); cnt <- cnt + length(d)
  }
  tot / cnt
}
report <- function(e, label) {
  a <- adj(300, e)
  cat(sprintf("%-22s %8d %12.2f %14.1f\n", label, nrow(e), clustering(a),
              path_length(a)))
  data.frame(label = label, edges = nrow(e), clustering = clustering(a),
             path = path_length(a))
}

cat("300 nodes, ring lattice of degree 4, 20 ticks of rewiring\n\n")
cat(sprintf("%-22s %8s %12s %14s\n", "", "edges", "clustering", "path length"))
rows <- c(list(report(ring_edges(), "ring lattice")),
          lapply(c(0.001, 0.005, 0.02, 0.05), function(p) {
            sw_p <- sw; sw_p$globals$p <- p
            r <- abm_run(sw_p, go, ticks = 20, seed = 2, record = "final")
            report(abm_edges(r), sprintf("p = %.3f", p))
          }))
sweep <- do.call(rbind, rows)
cat("\nthe edge count holds at 600 throughout, which is what `one_of` buys;\n")
cat("`pair = \"random\"` here loses roughly half the rewired edges every tick\n")

# --- figure ---------------------------------------------------------------
# Parameter sweep: both measures normalised to the ring lattice, which is the
# figure Watts and Strogatz actually drew.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

s <- sweep[-1, ]
s$p <- c(0.001, 0.005, 0.02, 0.05)
d <- rbind(
  data.frame(p = s$p, measure = "clustering C(p)/C(0)",
             value = s$clustering / sweep$clustering[1]),
  data.frame(p = s$p, measure = "path length L(p)/L(0)",
             value = s$path / sweep$path[1]))

p <- ggplot(d, aes(p, value, colour = measure)) +
  geom_line() + geom_point() +
  scale_x_log10() + ylim(0, 1) +
  theme_minimal() +
  labs(title = "Small worlds: path length falls long before clustering does",
       subtitle = "300 nodes, degree 4, 20 ticks of rewiring at rate p",
       x = "rewiring probability per tick (log scale)",
       y = "relative to the ring lattice", colour = NULL)
print(p)
ggsave(fig_file("ns-18-small-worlds.png"), p, width = 6, height = 4, dpi = 120)
