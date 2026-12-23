# Engines and performance

`tidyABM` runs every model under the same declarative R grammar, using a
compiled Rust engine by default with the original pure-R engine kept
alongside it as an automatic fallback and reference.

## Choosing an engine

Set `options(tidyABM.engine = ...)` before calling
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md):

| Option | Behaviour |
|----|----|
| `"auto"` (default) | Uses the Rust tick loop and expression evaluator whenever at least one step has a native kernel, otherwise runs directly on the R engine. |
| `"r"` | Runs purely on the R reference engine. |
| `"rust"` | Uses the Rust engine for every registered kernel. |
| `"both"` | Runs every step on both engines from the same state and `.Random.seed` and stops immediately (`tidyABM_engine_mismatch`) if any value, attribute, condition, or RNG state differs. Intended for testing and bug reports (user code with side effects runs twice). |

``` r

# Default: automatic Rust acceleration with R fallback
res <- abm_run(setup, go, ticks = 100, seed = 1)

# Force the pure-R reference engine
options(tidyABM.engine = "r")
res_r <- abm_run(setup, go, ticks = 100, seed = 1)

# The default engine draws from its own generator, so the two runs are different
# draws of the same model. With R's generator they are identical:
options(tidyABM.engine = "auto", tidyABM.rng = "r")
identical(abm_run(setup, go, ticks = 100, seed = 1)$agents, res_r$agents)
#> [1] TRUE
```

## Random numbers

Set `options(tidyABM.rng = ...)` to choose where the Rust tick loop
draws from:

| Option | Behaviour |
|----|----|
| `"fast"` (default) | tidyABM’s own generator (xoshiro256++), seeded from R’s random stream when each run starts. [`set.seed()`](https://rdrr.io/r/base/Random.html) and `abm_run(seed =)` still reproduce a run exactly, but the draws differ from the R engine’s. Draw-heavy models run 1.5 to 2.3 times as fast as with R’s generator (Deffuant 39 to 17 ms, Wealth 50 to 27 ms). |
| `"r"` | R’s own generator, draw for draw as the R engine draws, so results are [`identical()`](https://rdrr.io/r/base/identical.html) to the `"r"` engine’s (see below). |

Under `"fast"`, [`runif()`](https://rdrr.io/r/stats/Uniform.html),
[`rnorm()`](https://rdrr.io/r/stats/Normal.html),
[`rlnorm()`](https://rdrr.io/r/stats/Lognormal.html),
[`rexp()`](https://rdrr.io/r/stats/Exponential.html),
[`sample()`](https://rdrr.io/r/base/sample.html) and the shuffles and
partner draws of
[`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
come from tidyABM’s generator.
[`rbinom()`](https://rdrr.io/r/stats/Binomial.html),
[`rpois()`](https://rdrr.io/r/stats/Poisson.html),
[`rgamma()`](https://rdrr.io/r/stats/GammaDist.html),
[`rbeta()`](https://rdrr.io/r/stats/Beta.html) and
[`rgeom()`](https://rdrr.io/r/stats/Geometric.html), and every step the
loop hands to R, still draw from R’s generator. The `"r"` and `"both"`
engines always use R’s generator.

## Threads

Some work in the Rust loop splits cleanly across threads: grid neighbour
sums (as in Schelling) and pair neighbour sums, once the work is above a
threshold. `options(tidyABM.threads = n)` sets how many threads it may
use. The default is two, the most CRAN allows a package to use, and one
in each worker of a sweep on several `cores`; `1` turns threads off.
Results are identical for any thread count. This is separate from
`cores` below, which shares the runs of a sweep between processes.

## Bit-for-bit identity

With `options(tidyABM.rng = "r")`, results under `"auto"` and `"r"` are
[`identical()`](https://rdrr.io/r/base/identical.html) on the same
machine, R version, and dependency versions — including `.Random.seed`,
column attributes, `NA` payloads, warnings, and classed error messages:

- With `tidyABM.rng = "r"`, all random draws call R’s own C RNG API on
  the main thread, so mixing native Rust steps with R steps consumes the
  exact same random stream (the default `"fast"` gives up this one
  guarantee).
- Floating-point sums and means match R’s accumulator width
  (`long double` on x86_64, `double` on arm64).
- Whenever a compiled formula or native step encounters a case that
  would warn, error, or depend on R-only semantics (such as integer
  overflow, `log(-1)`, non-ASCII collation, or a user-defined R
  function), it declines before mutating state and replays the step on
  the R engine from the saved `.Random.seed`.

One exception, made for speed: the elementary functions
([`exp()`](https://rdrr.io/r/base/Log.html),
[`log()`](https://rdrr.io/r/base/Log.html),
[`sin()`](https://rdrr.io/r/base/Trig.html) and the like) are computed
with the platform’s math library. For some arguments of
[`exp()`](https://rdrr.io/r/base/Log.html),
[`log1p()`](https://rdrr.io/r/base/Log.html),
[`expm1()`](https://rdrr.io/r/base/Log.html),
[`sin()`](https://rdrr.io/r/base/Trig.html),
[`cos()`](https://rdrr.io/r/base/Trig.html) and
[`tan()`](https://rdrr.io/r/base/Trig.html) (seen on macOS near zero),
and possibly of the inverse and hyperbolic functions and
[`atan2()`](https://rdrr.io/r/base/Trig.html), the result differs from
R’s in the last bit, so
[`identical()`](https://rdrr.io/r/base/identical.html) can be `FALSE`
(compare with [`all.equal()`](https://rdrr.io/r/base/all.equal.html)),
and `"both"` stops with a mismatch. A difference that small can still
grow in a model that feeds it back over many ticks or compares it with a
threshold.

## What runs natively vs in R

Most grammar steps run natively inside the Rust tick loop:
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
(including `when =`, `.by`, match scope, empty-match narrowing,
`cell_<col>`, `.cost`, `.tick`, relation reads/writes, and mixed
native/R rules),
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
(including `.by`),
[`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
(network folds, pair views with `own_`, edge draws, and double
`sum`/`mean`, `within =` equijoins, cross products with `.dist` and
torus-aware spatial cell bucketing, `within = .R` / `.R_back`, lattice
`.where =`, `.default =`, and `via = "space" | "network"`),
[`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
(`"random"`, `"one_of"` with `among = .R` / `.R_back` and candidate
`weight =`, `"opposite_group"` with `sides`/`.by`, `"network"`,
`"nearest"` with 1-D/multi-coordinate `coords`, continuous torus
defaults, or `cost` with `.dist` emitting `.cost`, `role`, and scoped
`abm_match(..., <steps>)`),
[`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
(including `group =` and
`attach = "parent" | "random_edge" | "neighbour"`),
[`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
(including edge and relation pruning),
[`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
(`"stay"`, `"random_neighbour"`, `"random_empty_neighbour"`,
`"random_empty"`, `"random_cell"`, `direction`, scalar or per-agent
`range =`, `axes_only`, `when =`, wired and patchless
`uphill`/`downhill` with `.dist`, and continuous
[`offset()`](https://rdrr.io/r/stats/offset.html)/`forward()`),
[`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
(including `partner_<col>`, `.resolve = "add"`/`"collect"`, `.order =`,
and `via =`),
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
(including `when =`, `.scope = "population"`, `cell_<col>`, `.cost`, and
relations),
[`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md)
(including `via =`), network and relation
[`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)/[`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md)
(`via =`),
[`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md),
[`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md),
and
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
measures, checks, and `until =`.

A step or individual rule stays on the R engine when it uses:

- [`Map()`](https://rdrr.io/r/base/funprog.html)/[`lapply()`](https://rdrr.io/r/base/lapply.html)
  in the formula itself, or list-column manipulation
- Your own R functions, except as described below
- Pair-level `abm_match(weight =)` / `among =` expressions (other than
  bare `.R`/`.R_back`), or tied candidate weights in
  `abm_match(pair = "one_of", weight =)`
- Non-default [`RNGkind()`](https://rdrr.io/r/base/Random.html)
  combinations outside the verified set
- Relation writes that introduce brand-new columns on `rel$edges`

### Your own functions

Short functions of vectors are compiled with the formula that calls
them. A function with a loop (`for`, `while`, `repeat`,
[`sapply()`](https://rdrr.io/r/base/lapply.html),
[`vapply()`](https://rdrr.io/r/base/lapply.html),
[`lapply()`](https://rdrr.io/r/base/lapply.html),
[`apply()`](https://rdrr.io/r/base/apply.html),
[`replicate()`](https://rdrr.io/r/base/lapply.html)), called from
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
or
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
is run by the Rust engine statement by statement: vectors, matrices,
lists, strings, [`switch()`](https://rdrr.io/r/base/switch.html),
`x$a[i] <- v`, functions inside functions, the usual arithmetic,
sorting, set and matrix functions, and draws with
[`sample()`](https://rdrr.io/r/base/sample.html),
[`runif()`](https://rdrr.io/r/stats/Uniform.html),
[`rnorm()`](https://rdrr.io/r/stats/Normal.html),
[`rexp()`](https://rdrr.io/r/stats/Exponential.html),
[`rpois()`](https://rdrr.io/r/stats/Poisson.html),
[`rbinom()`](https://rdrr.io/r/stats/Binomial.html),
[`rbeta()`](https://rdrr.io/r/stats/Beta.html) and
[`rlnorm()`](https://rdrr.io/r/stats/Lognormal.html). The numbers and
the draws are R’s.

R runs the whole function instead if it uses anything else: data frames,
`...`, functions of other packages, text functions such as
[`paste()`](https://rdrr.io/r/base/paste.html),
[`print()`](https://rdrr.io/r/base/print.html), or a value whose names
would be part of the result. A function without a loop also stays on R,
whose vector functions already do its work in C.

For profiling,
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
steps that mix native and R rules run compiled rules natively and call R
only for the uncompiled rules.

## Parallel sweeps (`cores`)

[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
shares the parameter combinations and replicates of a sweep between CPU
cores. One run always uses one core.

- On Unix (macOS and Linux), workers are forked via
  [`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html).
- On Windows, a
  [`parallel::makePSOCKcluster()`](https://rdrr.io/r/parallel/makeCluster.html)
  worker pool is started once per sweep.

Every run receives its own deterministic seed derived from `seed`, so
parallel sweeps return results
[`identical()`](https://rdrr.io/r/base/identical.html) to `cores = 1`.
The runs’ warnings, messages and first error are raised in run order
once the workers are done. With a progress bar the runs go out in
batches of about half a second, and the bar moves after each.

The default is two cores, the most CRAN allows a package to use. It is
one core on Windows and in an R GUI such as RStudio. To choose once for
a session:

``` r

options(tidyABM.cores = 4)
```

More cores are not always faster: with unequal cores (Apple Silicon) or
a busy machine, eight workers can be slower than four.

## Measured speed

Median time of one run, Apple Silicon macOS (arm64), from
`dev/abm-comparison/results.md`, run 2026-12-05. The same six models are
written for each framework; the table gives the time relative to
Agents.jl (lower is faster) and in brackets the milliseconds.

| Model | Agents.jl | Ark.jl | Mesa | tidyABM |
|----|----|----|----|----|
| WolfSheep large | 1.00 (107 ms) | 0.19 (19.8 ms) | 17.39 (1,860 ms) | 0.36 (38.3 ms) |
| Flocking large | 1.00 (55.2 ms) | 0.26 (14.2 ms) | 32.97 (1,820 ms) | 0.49 (27.3 ms) |
| Schelling large | 1.00 (16.2 ms) | 1.03 (16.7 ms) | 35.38 (572 ms) | 0.45 (7.34 ms) |
| Wealth large | 1.00 (7 ms) | 1.55 (10.8 ms) | 36.75 (257 ms) | 1.34 (9.35 ms) |
| Deffuant large | 1.00 (6.69 ms) | 1.46 (9.77 ms) | 37.03 (248 ms) | 0.95 (6.39 ms) |
| SIR large | 1.00 (3.94 ms) | 1.88 (7.4 ms) | 28.57 (112 ms) | 3.48 (13.7 ms) |

The small sizes, the model code and how to rerun are in
[`dev/abm-comparison`](https://github.com/rayhanalirachman/tidyABM/tree/main/dev/abm-comparison).
tidyABM ran Schelling large on 8 threads (the default is now two); the
other frameworks and models run on one thread. With
`options(tidyABM.threads = 1)` Schelling large takes about 12.4 ms.

Models with steps that stay on R (such as functions that use data
frames) or many tiny per-pair groups gain less from the Rust engine than
models written in the built-in grammar. `NEWS.md` lists the before and
after of each speed-up.
