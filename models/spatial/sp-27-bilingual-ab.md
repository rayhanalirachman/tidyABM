# 27. Bilinguals and Language Competition: the AB Model (Castelló, Eguíluz & San Miguel 2006)

**Concept**

- Setup: a 150×150 torus with four neighbours, each cell speaking A or B at random
- Go: a speaker of one language becomes bilingual with probability half the share of neighbours who speak only the other, and a bilingual drops a language with probability half the share of neighbours who speak the other one at all
- Output: the share of neighbouring pairs that differ, against the plain voter model on the same lattice

**Package**

```r
world <- abm_setup(
  agents = abm_agents(lang = ~sample(c("A", "B"), n, replace = TRUE),
                      a = 0, b = 0, border = 0),
  space  = abm_space(type = "grid", dims = c(150, 150), diagonals = FALSE)
)

go <- abm_go(
  abm_neighbours(a ~ mean(lang == "A"), b ~ mean(lang == "B")),
  abm_rules(lang ~ case_when(
    lang == "A"  & runif(n()) < b / 2 ~ "AB",
    lang == "B"  & runif(n()) < a / 2 ~ "AB",
    lang == "AB" ~ {
      u <- runif(n())
      if_else(u < (1 - a) / 2, "B", if_else(u > 1 - (1 - b) / 2, "A", "AB"))
    },
    .default = lang
  )),
  abm_neighbours(border ~ mean(lang != own_lang))
)

go_voter <- abm_go(
  abm_neighbours(b ~ mean(lang == "B")),
  abm_rules(lang ~ if_else(runif(n()) < b, "B", "A"), when = runif(n()) < 0.5),
  abm_neighbours(border ~ mean(lang != own_lang))
)

run <- function(steps, model) {
  r <- abm_run(world, steps, ticks = 1000, reps = 5, seed = 1, record = "globals",
               measures = list(border = ~mean(border), bilingual = ~mean(lang == "AB")),
               progress = FALSE)$model
  cbind(aggregate(cbind(border, bilingual) ~ tick, data = r, FUN = mean), model = model)
}
```

`go_voter` is a second schedule for the same world, so the two runs differ only in their rules.

**Replication**

150×150 torus, 5 seeds; share of neighbouring pairs that differ:

| tick | ab_model | voter_model |
|---:|---:|---:|
| 10 | 0.4148 | 0.3324 |
| 30 | 0.2883 | 0.2897 |
| 100 | 0.1779 | 0.2518 |
| 300 | 0.1121 | 0.2252 |
| 1000 | 0.0622 | 0.2087 |

The borders of the AB model shorten as $t^{-0.45}$ between ticks 30 and 1,000, near the $t^{-1/2}$ of growth driven by curvature, which is what the paper reports. The voter model's exponent over the same ticks is 0.08. Bilinguals are 6% of the population at tick 100 and live on the borders.

![27. Bilinguals and Language Competition](figures/sp-27-bilingual-ab.png)

**Reproduce:** [`sp-27-bilingual-ab.R`](scripts/sp-27-bilingual-ab.R)

---

← [26. Lévy Flight Foraging](sp-26-levy-foraging.md) · [all spatial models](README.md)
