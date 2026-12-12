# 11. Daisyworld (Daisyworld, NetLogo Models Library, after Watson & Lovelock 1983)

**Concept**

- Setup: a 40×40 torus, each patch bare or holding a black or a white daisy
- Go: albedo sets each patch's local temperature, temperature diffuses to
  neighbours, daisies age and die, and an empty patch is seeded from a random
  daisy neighbour with a probability that peaks at 22.5°
- Output: the planet's mean temperature stays far flatter across a range of
  luminosities than the bare physics would give, because the black/white mix
  shifts to hold it there

**Package**

```r
run_one <- function(lum, w = 40, ticks = 300, seed = 1) {
  d <- abm_setup(
    agents = abm_agents(
      kind = ~sample(c("white", "black", "none"), n, TRUE, c(0.2, 0.2, 0.6)),
      age  = 0L, temperature = NA_real_),
    space = abm_space(type = "grid", dims = c(w, w),
                      diagonals = TRUE, torus = TRUE),
    globals = list(luminosity = lum), seed = seed)

  go <- abm_go(
    abm_rules(albedo ~ case_when(kind == "white" ~ 0.75,
                                 kind == "black" ~ 0.25,
                                 TRUE            ~ 0.40)),
    abm_rules(local_t ~ luminosity * (1 - albedo) * 40 - 5),
    abm_neighbours(t_in ~ mean(local_t)),
    abm_rules(temperature ~ 0.5 * local_t + 0.5 * t_in),

    abm_rules(age  ~ if_else(kind != "none", age + 1L, 0L),
              kind ~ if_else(age > 25L, "none", kind)),

    abm_match(pair = "network", eligible = kind == "none"),
    abm_rules(kind ~ if_else(
      !is.na(partner_kind) & partner_kind != "none" &
        runif(n()) < pmax(0, 1 - ((temperature - 22.5) / 17.5)^2),
      partner_kind, kind)))

  g <- abm_run(d, go, ticks = ticks, seed = seed,
               record = "globals", progress = FALSE,
               measures = list(global_temp = ~mean(temperature),
                               white_f     = ~mean(kind == "white"),
                               black_f     = ~mean(kind == "black"),
                               bare_t      = ~mean(luminosity * (1 - 0.40) * 40 - 5)))$model
  tail(g, 1)
}

result <- run_one(1.0)
```

*L0, and it needs nothing past the lattice constructor — which is the useful
proof that "patch-only" is not the same as "simple". A two-way global/lattice
feedback loop, age structure and neighbour-seeded reproduction all fall out of
steps that already exist: seeding an empty patch from a random daisy neighbour
is just `abm_match(pair = "network")`.*

*Note the two separate `abm_rules()` calls for `albedo` and `local_t`. Every
rule in one call sees the state at the **start** of the step, so a rule cannot
read a column another rule in the same call has just written. The design probe's
sketch put them in one call; that is the third of its three corrections, and
again it is the grammar behaving as documented.*

**Replication**

Across luminosity 0.7 to 1.4 the planetary temperature spans 12.6 degrees while
bare rock over the same range spans 16.8. The white daisy fraction climbs from
0.34 at *L* = 0.7 to 0.66 at *L* = 1.1 while the black fraction falls 0.55 →
0.22, which is what holds the middle of the range flat; past *L* = 1.2 the
planet warms with the sun.

![11. Daisyworld](figures/sp-11-daisyworld.png)

**Reproduce:** [`sp-11-daisyworld.R`](scripts/sp-11-daisyworld.R)

---

← [10. Ising](sp-10-ising.md) · [all spatial models](README.md) · [13. Rebellion](sp-13-rebellion.md) →
