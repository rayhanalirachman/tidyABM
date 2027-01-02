# Run a model

`abm_run()` is the last of the three functions a model is made of –
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
then
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md),
then `abm_run()`. It is the scheduler: it takes the model and the
behavioural block, replays the block `ticks` times, and records the
whole population after every tick.

## Usage

``` r
abm_run(
  model,
  go,
  ticks,
  params = NULL,
  reps = 1,
  measures = NULL,
  checks = NULL,
  until = NULL,
  seed = NULL,
  record = "all",
  progress = NULL,
  cores = NULL,
  scenarios = NULL
)
```

## Arguments

- model:

  An `abm_model` from
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
  built again for every run of a sweep or replicates, or a function that
  builds one from a run's `params` and is called once per run. See *A
  world per run*.

- go:

  An `abm_go` sequence.

- ticks:

  Number of ticks to run.

- params:

  Optional named list of values overriding the model's `globals`, one
  run per combination. An entry holding several values is swept; a
  global that is itself a vector is held fixed by wrapping it in a
  [`list()`](https://rdrr.io/r/base/list.html), the same way a
  non-scalar global is written into the log. See *Many runs* below.

- reps:

  Number of replicates of each parameter combination. Each builds its
  world again: with
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)'s
  `seed` they start from the same population and differ in what the run
  draws; without it they draw their own.

- measures:

  Optional named list of one-sided formulas, each evaluated over the
  whole population once per tick and recorded as a column of `$model`. A
  measure cannot be read by any step. See *Measures* below.

- checks:

  Optional named list of one-sided formulas, evaluated like `measures`
  at tick 0 and after every tick, each of which must return a single
  `TRUE`. The first that does not stops the run. See *Checks* below.

- until:

  Optional one-sided formula evaluated after each tick over the whole
  population (with globals and `.tick` in scope). When it evaluates to
  `TRUE`, the run stops early at that tick, keeping the stopping tick in
  the recorded output.

- seed:

  Optional integer seed. Set locally, so the caller's random state is
  left untouched. With more than one run this seeds the experiment and a
  seed per run is derived from it, so the whole thing reproduces at
  once. A starting population drawn at random is drawn from it too,
  unless
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  has a `seed` of its own, which pins the population.

- record:

  Which ticks' populations to keep. `"all"` (the default) keeps every
  one; a positive whole number keeps every `record`-th tick, plus tick 0
  and the last; `"final"` keeps only the last; `"globals"` keeps none,
  leaving `$agents` without rows. `$model` is recorded every tick
  whatever this says, since it is one row each. A model whose population
  grows needs this: recording every agent of every tick is what makes
  such a run die of memory rather than merely take a while. It applies
  to each run, so its cost multiplies by how many there are.

- progress:

  Whether to show a progress bar with an ETA while the run is going.
  `NULL` (the default) follows the session: a bar at an interactive
  console once the run has been going long enough to be worth reporting,
  and nothing while knitr, pkgdown or `R CMD check` is running the code,
  so it never turns up in a rendered page. `TRUE` forces it on from the
  first tick, `FALSE` off. The bar counts ticks for a single run and
  runs for many.

- cores:

  How many CPU cores share the runs of a sweep (`params =` or `reps =`):
  `NULL` (the default), a whole number, or `"max"` for all of them. One
  run always uses one core. The result is identical whatever the number,
  and the runs' warnings, messages and first error arrive in run order,
  once the workers are done. Anything else a rule does outside the
  model, such as assigning to a variable of yours, stays in the worker
  process. With a progress bar the runs go out in batches of about half
  a second, and the bar moves after each.

  `NULL` takes the option `tidyABM.cores`, else `mc.cores`, else two.
  Without either option it is one core on Windows and in an R GUI such
  as RStudio (where forking is unsafe). Use `cores = 1` inside workers
  of your own.

  Each worker is forked with
  [`parallel::mclapply()`](https://rdrr.io/r/parallel/mclapply.html) and
  holds its own memory. On Unix, the first run stays in this session to
  time whether forking pays; short sweeps finish on one core. Windows
  cannot fork: there the runs go to a pool of R sessions started for the
  sweep
  ([`parallel::makePSOCKcluster()`](https://rdrr.io/r/parallel/makeCluster.html)),
  each with the caller's attached packages, `tidyABM` options and global
  workspace, which costs a second or two to start.

- scenarios:

  Optional named list of scenarios to compare, each `NULL` (no change),
  an
  [`abm_shock()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_shock.md)
  or a list of them. Every scenario runs the whole experiment – each
  `params` combination, `reps` times – under the same `seed`. See
  *Scenarios* below.

## Value

An `abm_result` holding two tibbles. `$agents` has one row per agent per
recorded tick; with several agent groups it holds the union of their
columns, so a column one group does not have is `NA` on the other
group's rows. `$model` has one row per tick and one column per global
and measure; a global that is not a single value is a list column. The
final network and relations are read with
[`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
and
[`abm_relations()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relations.md).

## Details

The result holds two tables, which is what you want for plotting and
summarising. `$agents` is one long tibble, `tick`, `.id`, `.group`, then
every agent column. `$model` is one row per tick: every global and every
measure. Tick 0 is the state produced by
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
before any step has run, so a run of `n` ticks returns `n + 1`
snapshots.

Agent-based models are stochastic, so `seed` is a first-class argument
rather than something to arrange yourself: it makes the run reproducible
without touching the global random state.

Every tick's whole population is recorded by default, which is right for
a fixed population and wrong for a growing one – a run that ends with
fifty thousand agents has been keeping every one of them, every tick,
since the start. `record` says how much to keep.

It fixes the starting world too, as one seed covers setup and run in
NetLogo, Mesa and Agents.jl: a world
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
drew at random, with no `seed` of its own, is drawn again from this seed
when the run starts. The world printed after
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
is then not the one the run starts from. To pin the population, and look
at it before running, give
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
a `seed` as well; runs then differ only in what they draw:

    m <- abm_setup(agents = abm_agents(n = 100, x = ~runif(n)), seed = 1)
    r <- abm_run(m, go, ticks = 100, seed = 1)

A world changed by hand after
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
runs as it stands.

## Many runs

`params` and `reps` turn one call into several runs. `params` is a named
list whose entries override the model's `globals` before each run; an
entry holding more than one value is swept, one run per value, and
several entries give every combination of them. `reps` repeats each of
those combinations.

    abm_run(m, go, ticks = 500, params = list(d = c(0.1, 0.2, 0.3)), reps = 20,
            seed = 1)

is sixty runs. Their results come back stacked into one `abm_result`,
with `.run`, `.rep` and one column per parameter in front of the
ordinary columns of `$agents` and `$model`, and
[`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
and
[`abm_relations()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relations.md)
carry the same identifying columns. A single run has no `.run` or
`.rep`.

A parameter is a global, and only a global. To sweep `n`,
[`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)'s
`degree` or a space's `dims`, make it a global and name it where
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
is called: `abm_agents(n = N)` with `globals = list(N = 500)`. Such an
argument reads an R variable of the same name if there is one, so
sweeping a name it read that way is an error rather than a sweep that
changes nothing in setup.A world per run

A sweep or replicates build every run's world again from what
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
was given, as NetLogo's BehaviorSpace reruns `setup`, Mesa's `batch_run`
constructs a new model and Agents.jl's `paramscan` calls the initializer
again. The run's parameters are already in the globals while the world
is built, so a starting column such as `sick = ~seq_len(n) <= p0 * n`, a
formula global, `n`, `degree` and `dims` all follow a swept value. Every
other value setup read, an R variable or a function it called, is the
one it had when
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
was called, so a world rebuilt here is the world a single run starts
from even if those variables changed since.

If
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
was given a `seed`, every world is built with it, so every run starts
from the same population except for what the parameters change, and
replicates differ only in what the run draws. Without one, each run
draws its own world, starting columns and random network included, from
the run's seed, so `seed` here reproduces the worlds as well as the
runs. A single run (no `params`, `reps = 1`) does the same when it has a
`seed`; it is handed the world as it was built when it has none, when
setup drew nothing at random, or under a setup seed, and so is a sweep
under a setup seed of globals the setup never reads, since rebuilding it
would give the same world. A world changed by hand after
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
(`m$globals$x <- 1`) is an error where it would be rebuilt, since
rebuilding it would lose the change.

`model` can also be a *function* that builds the world. It is called
once per run, with that run's `params` as its arguments, under the run's
seed, which is the way to build or change a world in steps
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)'s
arguments cannot express.

    world <- function(net, qo) {
      m <- abm_setup(agents  = abm_agents(n = 441, income = ~runif(n, 0, 100)),
                     network = abm_network(net, degree = 4),
                     globals = list(qo = qo))
      m$groups$agents$income[1] <- 1000  # one rich agent, placed by hand
      m
    }
    abm_run(world, go, ticks = 40, reps = 25, seed = 1, record = "globals",
            params = list(net = c("random", "ring", "scale_free"),
                          qo = c(0.02, 0.1)))

A world drawn from the run's seed, by a function or by a rebuild without
a setup seed, leaves the run a stream that continues after the world's,
not the same seed again, so a rule's random numbers are independent of
the setup's. A function given a single run gets `seed` for the world,
and the run uses a seed derived from it, which is not `seed`: a model
pinned to a number with a built world will not return that number if it
is rebuilt as a function, nor as a one-value sweep without a setup seed.

## Scenarios

A scenario is one version of the experiment, made of the shocks
([`abm_shock()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_shock.md))
that change globals partway through a run. The model in
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
is the same in all of them, which is what makes them comparable:

    abm_run(m, go, ticks = 400, reps = 50, seed = 1,
            scenarios = list(
              baseline = NULL,
              zakat    = abm_shock(zakat ~ 1, start = 200),
              both     = list(abm_shock(zakat ~ 1, start = 200),
                              abm_shock(G0 ~ 25, start = 250, end = 270))))

The results are stacked with a `.scenario` column in front. Every
scenario uses the same seed (one is drawn if `seed` is `NULL`), so run
`.run` of each draws the same numbers and the runs are paired: up to the
first shock they are identical, and afterwards the difference between
two of them is the effect of the shocks rather than of different draws.
That pairing lasts as long as the shocks leave the number of draws per
tick unchanged; a shock that changes, say, how many agents draw a random
number moves the later draws.

## Measures

`measures` records a summary of the population once per tick, without
keeping the population. Each entry is a one-sided formula evaluated the
way an
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
right-hand side is – the globals are in scope,
[`n()`](https://dplyr.tidyverse.org/reference/context.html) is the
population size – and must collapse to one value.

    abm_run(m, go, ticks = 500, record = "globals",
            measures = list(gini = ~gini(money), broke = ~mean(money == 0)))

A measure is an observation, not model state, and the difference is not
cosmetic: writing the same summary with
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
would put it where every rule in the model can read it. A measure is
written to its column of `$model` and to nowhere else, so nothing in the
model can see it. A measure cannot share a name with a global or a
parameter. Together with `record = "globals"` this is what makes a sweep
affordable: the whole trajectory of every run, at a few thousand rows
rather than a few million.

## Checks

`checks` is the same shape as `measures`, one-sided formulas over the
whole population with the globals in scope, but each must return a
single `TRUE`. They are evaluated at tick 0 and after every tick, and
the first one that returns `FALSE` or `NA` stops the run with an error
of class `tidyABM_check_failed` naming the check and the tick (the
condition carries them as `check` and `tick`). That is what an
accounting identity wants: a stock-flow consistent model that leaks
money should stop where it leaks, not finish and leave the leak to be
found in a plot.

    abm_run(m, go, ticks = 500, seed = 1,
            checks = list(money = ~abs(sum(m) - total) < 1e-9 * total))

The tolerance is part of the formula, because what counts as zero
depends on the scale of the ledger. A check is never recorded and no
step can read it, so a run with checks returns exactly what the same run
without them does. In a sweep the error also names the run, with its
parameters and the seed it ran on: a single run with that seed and those
`params` reproduces it.

## Options

Four [`options()`](https://rdrr.io/r/base/options.html) change how a run
is carried out, none of them what the model means:

- `tidyABM.engine` picks the engine: `"auto"` (the default) runs
  everything it can in compiled Rust and hands the rest to R, `"r"` is
  the pure-R reference engine, `"rust"` insists on Rust where a step has
  a native version, and `"both"` runs every step on both engines and
  stops if they differ (for tests and bug reports; user code in a step
  runs twice).

- `tidyABM.rng` picks where the Rust loop draws from: `"fast"` (the
  default) is tidyABM's own generator, seeded from R's stream at the
  start of each run, so
  [`set.seed()`](https://rdrr.io/r/base/Random.html) and `seed` still
  reproduce a run; `"r"` is R's generator, draw for draw, so a run is
  [`identical()`](https://rdrr.io/r/base/identical.html) to the R
  engine's.

- `tidyABM.threads` is how many threads the Rust loop may use, for work
  that splits cleanly, such as grid neighbour sums. The default is two,
  or one in each worker of a sweep on several `cores`, so that no more
  than two cores are used unless you ask; `1` turns threads off. Results
  do not depend on it.

- `tidyABM.cores` is the default for `cores` below.

See
[`vignette("engines")`](https://rayhanalirachman.github.io/tidyABM/articles/engines.md).

## Examples

``` r
economy <- abm_setup(agents = abm_agents(n = 50, money = 100))
go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1))
)
result <- abm_run(economy, go, ticks = 10, seed = 1)
result
#> <abm_result> 10 ticks, 50 distinct agents
#> 
#> $agents
#> # A tibble: 550 × 4
#>     tick   .id .group money
#>    <int> <int> <chr>  <dbl>
#>  1     0     1 agents   100
#>  2     0     2 agents   100
#>  3     0     3 agents   100
#>  4     0     4 agents   100
#>  5     0     5 agents   100
#>  6     0     6 agents   100
#>  7     0     7 agents   100
#>  8     0     8 agents   100
#>  9     0     9 agents   100
#> 10     0    10 agents   100
#> # ℹ 540 more rows
#> 
#> $model
#> # A tibble: 11 × 1
#>     tick
#>    <int>
#>  1     0
#>  2     1
#>  3     2
#>  4     3
#>  5     4
#>  6     5
#>  7     6
#>  8     7
#>  9     8
#> 10     9
#> 11    10

# ten replicates, summarised as they go and keeping no populations
many <- abm_run(economy, go, ticks = 10, reps = 10, seed = 1,
                record = "globals",
                measures = list(richest = ~max(money)))
many$model
#> # A tibble: 110 × 4
#>     .run  .rep  tick richest
#>    <int> <int> <int>   <dbl>
#>  1     1     1     0     100
#>  2     1     1     1     101
#>  3     1     1     2     102
#>  4     1     1     3     103
#>  5     1     1     4     104
#>  6     1     1     5     105
#>  7     1     1     6     106
#>  8     1     1     7     105
#>  9     1     1     8     106
#> 10     1     1     9     107
#> # ℹ 100 more rows
```
