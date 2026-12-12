# 36. Information cascade (Bikhchandani, Hirshleifer & Welch 1992)

**Concept**

- Setup: an unknown true state, and agents each holding a private signal that is
  right with probability `p`
- Go: agents decide **one at a time**, seeing every predecessor's decision but
  none of their signals. Follow your own signal unless the public tally already
  leads by two, in which case follow the crowd
- Output: once two decisions agree, everybody afterwards copies, and the herd is
  wrong a fixed fraction of the time no matter how many agents there are

**Package**

```r
setup <- abm_setup(
  agents  = abm_agents(n = 50, signal = "B", decision = NA_character_),
  globals = list(p = 0.7, nA = 0, nB = 0)
)

go <- abm_go(
  # the truth is A: everyone starts on "B", and with probability p is told "A"
  abm_rules(signal ~ "A", when = runif(n()) < p),
  abm_sequential(
    decision ~ case_when(nA - nB >= 2  ~ "A",
                         nA - nB <= -2 ~ "B",
                         TRUE          ~ signal),
    nA ~ nA + (decision == "A"),
    nB ~ nB + (decision == "B")
  )
)

result <- abm_run(setup, go, ticks = 1, seed = 1, reps = 400,
                  params   = list(p = c(0.55, 0.6, 0.7, 0.8, 0.9)),
                  measures = list(share_A = ~mean(decision == "A")),
                  record   = "globals")
```

**Result.** 400 runs at each signal accuracy, share of runs ending in a correct
cascade against the closed form `p² / (p² + (1-p)²)`:

| `p` | 0.55 | 0.60 | 0.70 | 0.80 | 0.90 |
|---|---|---|---|---|---|
| simulated | 0.595 | 0.642 | 0.840 | 0.943 | 0.983 |
| analytic | 0.599 | 0.692 | 0.845 | 0.941 | 0.988 |

Four of five are within sampling error; at `p` = 0.60 the simulated share sits
about two standard errors below the closed form. Alongside Hawks and Doves, this
is the tightest quantitative validation in the corpus.

*Needed nothing new, and it is the clearest test of `abm_sequential()` so far.*
The public tally is a global that each agent reads and then adds to, which is
exactly the depletion semantics the step exists for. Rules inside one
`abm_sequential()` step cascade within the agent, so `nA` and `nB` read the
`decision` just made. The signals are drawn in the go block, with `p` a global,
so one `setup` serves the whole sweep.

**Replication**

![36. Information cascade (Bikhchandani, Hirshleifer & Welch 1992)](figures/ns-36-information-cascade.png)

**Reproduce:** [`ns-36-information-cascade.R`](scripts/ns-36-information-cascade.R)

---

← [35. Simple Genetic Algorithm](ns-35-simple-genetic-algorithm.md) · [all models](README.md) · [37. Virus on a Network](ns-37-virus-on-a-network.md) →
