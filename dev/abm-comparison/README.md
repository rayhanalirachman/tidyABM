# ABM framework comparison

Six standard models (three spatial, three without space), each written in four
frameworks, timed the same way.
A simpler cut of [JuliaDynamics/ABMFrameworksComparison](https://github.com/JuliaDynamics/ABMFrameworksComparison)
(which also has MASON and NetLogo).

```
bench.jl  bench.py  bench.R     # the timing rule, one per language
run.sh                          # runs everything -> results.csv, results.md
wolfsheep/  flocking/  schelling/   # spatial (from upstream)
wealth/  deffuant/  sir/           # non-spatial (tidyABM corpus models 01, 28, 34)
  agents.jl  ark.jl  mesa_model.py  tidyabm.R   # model + its two benchmark sizes
```

**Rule:** each run builds the model and steps it (Schelling 20 steps, the
others 100). One untimed run first, then 100 runs with seeds from a
generator seeded 42; the median is reported. Process start-up is not timed.

| Model | small | large |
|---|---|---|
| WolfSheep | 25x25 grid, 60 sheep, 40 wolves | 100x100, 1000 sheep, 500 wolves |
| Flocking | 100x100, 200 birds, vision 5 | 150x150, 400 birds, vision 15 |
| Schelling | 40x40, 1000 agents | 100x100, 8000 agents |
| Wealth | 1000 agents | 10000 agents |
| Deffuant | 1000 agents | 10000 agents |
| SIR | 1000 agents | 10000 agents |

The non-spatial models, each tick:
* **Wealth** (random money exchange, NetLogo's Simple Economy): agents are shuffled
  into pairs; a coin flip picks a giver among the members with money, who hands
  one unit (of 10 at the start) to the other.
* **Deffuant** (bounded confidence): random pairs; partners whose opinions (uniform
  at the start) differ by less than 0.3 each move half way toward the other.
* **SIR** (well mixed): every agent meets one random other agent; a susceptible
  meeting an infected one is infected with probability 0.4 (1% start infected);
  an infected agent recovers with probability 0.5 once sick longer than its own
  recovery time (normal, mean 30, sd 7.5, at least 1).

All four versions of each were checked to agree on outcomes (money conserved and
the share at zero, the spread of opinions, the final S/R shares; 20 seeds).

**Run:** `./run.sh` (needs `julia` with this folder's `Project.toml`, a Python
with `mesa` 3.5 in `PY` (default `python3`), and R with tidyABM installed). One model in one
framework: `julia --project=. flocking/ark.jl`, `Rscript flocking/tidyabm.R`, ...

The Agents.jl, Ark.jl and Mesa models are copied from the upstream repository
(MIT, see `LICENSE-models.md`); Mesa's two files per model are merged into one
(`mesa_model.py`: a file named `mesa.py` would hide the mesa package).

## Latest results

From `results.md` (rewritten by `run.sh`); earlier runs are in `history/`.

Run 2026-12-05 18:21, arm64. Time relative to Agents.jl (median ms); lower is faster.

| Model | Agents.jl | Ark.jl | Mesa | tidyABM |
|---|---|---|---|---|
| WolfSheep small | 1.00 (2.04 ms) | 0.32 (0.661 ms) | 21.71 (44.2 ms) | 2.56 (5.21 ms) |
| WolfSheep large | 1.00 (107 ms) | 0.19 (19.8 ms) | 17.39 (1.86e+03 ms) | 0.36 (38.3 ms) |
| Flocking small | 1.00 (5.97 ms) | 0.66 (3.93 ms) | 102.24 (610 ms) | 1.10 (6.57 ms) |
| Flocking large | 1.00 (55.2 ms) | 0.26 (14.2 ms) | 32.97 (1.82e+03 ms) | 0.49 (27.3 ms) |
| Schelling small | 1.00 (1.02 ms) | 0.95 (0.975 ms) | 39.67 (40.5 ms) | 1.81 (1.84 ms) |
| Schelling large | 1.00 (16.2 ms) | 1.03 (16.7 ms) | 35.38 (572 ms) | 0.45 (7.34 ms) |
| Wealth small | 1.00 (0.621 ms) | 1.59 (0.988 ms) | 41.20 (25.6 ms) | 3.04 (1.89 ms) |
| Wealth large | 1.00 (7 ms) | 1.55 (10.8 ms) | 36.75 (257 ms) | 1.34 (9.35 ms) |
| Deffuant small | 1.00 (0.608 ms) | 1.36 (0.828 ms) | 39.99 (24.3 ms) | 2.41 (1.47 ms) |
| Deffuant large | 1.00 (6.69 ms) | 1.46 (9.77 ms) | 37.03 (248 ms) | 0.95 (6.39 ms) |
| SIR small | 1.00 (0.373 ms) | 1.84 (0.687 ms) | 30.03 (11.2 ms) | 6.91 (2.58 ms) |
| SIR large | 1.00 (3.94 ms) | 1.88 (7.4 ms) | 28.57 (112 ms) | 3.48 (13.7 ms) |

tidyABM ran Schelling large with 8 worker threads (grid neighbour sums; the default is now two); the other frameworks and models run on one thread. With `options(tidyABM.threads = 1)` Schelling large is about 12.4 ms (0.77).

