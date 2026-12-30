# 70. Friedkin–Johnsen Influence with Stubbornness (Friedkin & Johnsen 1990)

**Concept**

- Setup: 200 agents on a 6-regular network, each remembering its first opinion $x_i(0)$
- Go: $x_i \leftarrow s \cdot \overline{x}_{\text{neighbours}} + (1 - s)\, x_i(0)$, with one susceptibility $s$ for everybody
- Output: the spread of final opinions across $s$, and the distance from the exact fixed point $(1 - s)(I - sW)^{-1} x(0)$

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 200L, x = ~runif(n), x0 = ~x, heard = 0),
  network = abm_network(type = "regular", degree = 6),
  globals = list(s = 0.5)
)

go <- abm_go(
  abm_neighbours(heard ~ mean(x)),
  abm_rules(x ~ s * heard + (1 - s) * x0)
)

fixed_point <- function(result, s) {
  a <- result$agents[result$agents$tick == max(result$agents$tick), ]
  e <- abm_edges(result)
  w <- matrix(0, nrow(a), nrow(a))
  w[cbind(match(e$from, a$.id), match(e$to, a$.id))] <- 1
  w <- pmax(w, t(w))
  w <- w / rowSums(w)
  exact <- solve(diag(nrow(a)) - s * w, (1 - s) * a$x0)
  data.frame(s = s, sd_start = sd(a$x0), sd_end = sd(a$x),
             max_error = max(abs(a$x - exact)))
}

one_run <- function(s) {
  fixed_point(abm_run(world, go, ticks = 400, params = list(s = s), seed = 1,
                      record = "final", progress = FALSE), s)
}
```

The model is two steps. `fixed_point()` is not part of it: it solves the linear system on the same network, read back with `abm_edges()`.

**Replication**

200 agents, 6-regular network, 400 ticks:

| s | sd_start | sd_end | max_error |
|---:|---:|---:|---:|
| 0.00 | 0.269 | 0.269 | 0.0e+00 |
| 0.25 | 0.269 | 0.206 | 1.2e-15 |
| 0.50 | 0.269 | 0.145 | 8.9e-16 |
| 0.75 | 0.269 | 0.080 | 7.8e-16 |
| 0.90 | 0.269 | 0.035 | 8.9e-16 |
| 0.99 | 0.269 | 0.004 | 9.2e-15 |

Every agent sits on the exact fixed point to rounding error. Disagreement shrinks with $s$ and vanishes only as $s$ approaches 1, where nobody remembers their first opinion ([69](ns-69-degroot.md)).

![70. Friedkin–Johnsen Influence](figures/ns-70-friedkin-johnsen.png)

**Reproduce:** [`ns-70-friedkin-johnsen.R`](scripts/ns-70-friedkin-johnsen.R)

---

← [69. DeGroot Learning](ns-69-degroot.md) · [all models](README.md) · [71. Relative Agreement and Extremism](ns-71-relative-agreement.md) →
