# 58. Pólya Urn & Increasing Returns (Pólya 1930; Arthur, Ermoliev & Kaniovski 1987; Arthur 1989)

**Concept**

- Setup: 100 sequential adopters choosing between technologies A and B,
  starting from initial counts $(n_A, n_B) = (1, 1)$
- Go: each adopter chooses A with probability
  $\frac{n_A^\alpha}{n_A^\alpha + n_B^\alpha}$ and B otherwise, immediately
  incrementing the chosen technology's tally for the next adopter
- Output: the final market-share distribution across three feedback regimes —
  diminishing returns ($\alpha = 0.5$: concentrates at $0.50$), linear Pólya
  urn ($\alpha = 1.0$: $\text{Uniform}(0, 1)$ with $\text{sd} = 1/\sqrt{12}
  \approx 0.289$), and increasing returns ($\alpha = 2.0$: path-dependent
  lock-in to near-monopoly)

**Package**

```r
urn <- abm_setup(
  agents  = abm_agents(n = 100L, choice = NA_character_),
  globals = list(nA = 1, nB = 1, alpha_exp = 1)
)

go <- abm_go(
  abm_sequential(
    choice ~ if_else(runif(1) < nA^alpha_exp / (nA^alpha_exp + nB^alpha_exp), "A", "B"),
    nA ~ nA + (choice == "A"),
    nB ~ nB + (choice == "B")
  )
)

sweep <- abm_run(
  urn, go, ticks = 1,
  params   = list(alpha_exp = c(0.5, 1.0, 2.0)),
  reps     = 300, seed = 1,
  measures = list(share_A = ~nA / (nA + nB)),
  record   = "globals"
)
```

*One `abm_sequential()` step captures the entire non-linear Pólya urn: each
agent reads and updates the shared tallies `nA` and `nB` in sequence, and
sweeping `alpha_exp` spans all three classic path-dependence regimes in a
single `abm_run()` call.*

**Replication**

100 sequential adopters from $(1, 1)$, 300 seeds per exponent (`lock_in` =
share of runs ending with `share_A < 0.1` or `> 0.9`):

| $\alpha$ | mean | sd | lock-in |
|---:|---:|---:|---:|
| 0.5 | 0.510 | 0.101 | 0.000 |
| 1.0 | 0.501 | 0.287 | 0.177 |
| 2.0 | 0.469 | 0.471 | 0.947 |

![58. Pólya Urn & Increasing Returns](figures/ns-58-polya-urn.png)

**Reproduce:** [`ns-58-polya-urn.R`](scripts/ns-58-polya-urn.R)

---

← [57. Bass Diffusion](ns-57-bass-diffusion.md) · [all models](README.md) · [59. Kuramoto Coupled Oscillators](ns-59-kuramoto.md) →
