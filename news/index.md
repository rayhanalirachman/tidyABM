# Changelog

## tidyABM (development version)

- Mistakes that used to pass silently now stop
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  before the first tick. Breaking, for a model that has one: a rule that
  fits no agent group, also when it has a `when`
  (`abm_rules(money ~ cash[boss], when = .group == "workers")` with
  `cash` the firms’ column paid nobody); a group name the model does not
  have; an
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  or
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  rule that writes a global or `partner_<col>`; one name for a column
  and a global; and two rules for one column in one
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md).
- New `who =` in
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md),
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md),
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md),
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  and
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md),
  as
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  has: `who = "firms"` is short for `when = .group == "firms"`.
- New warnings: when
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  with no `.resolve` drops a message that differs from the one it keeps;
  when
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  or
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  skips a group because `when` reads a column the group lacks
  (`eaten | energy <= 0`, where wolves have no `eaten`); and when a step
  makes a column or global that no step reads and whose name is nearly
  one the model has.
- Fixed: an
  [`abm_shock()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_shock.md)
  with an `end` above 2147483647, such as `1e10`, stopped the run.
- New
  [`abm_shock()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_shock.md)
  and `abm_run(scenarios =)`: change globals partway through a run
  without writing the change into
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md),
  as `sfcr_shock()` does in sfcr. Each named scenario is a list of
  shocks; every scenario runs the whole experiment under the same seed,
  so its runs are paired with the others’, and the results come back
  stacked with a `.scenario` column.
- `abm_run(seed =)` now reproduces a single run end to end, its starting
  world included, as one seed does in NetLogo, Mesa and Agents.jl. A
  world that
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  drew at random, with no `seed` of its own, is drawn again from the
  run’s seed, as it already was for `reps` and `params`. Before, the
  same script gave a different starting population on every run unless
  both seeds were set. `abm_setup(seed =)` still pins the population.
  Breaking: a single seeded run of such a world gives different numbers
  than in 0.9.0.
- Fixed: a run whose
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  is followed by a step R evaluates could crash R now and then (a match
  table freed while still in use).
- The Rust loop uses two threads by default, not up to eight, and one in
  each worker of a sweep on several `cores`, so a run stays within the
  two cores CRAN allows. Set `options(tidyABM.threads = 8)` for more;
  results do not depend on it.
- Fixed: in a rule’s own function or
  [`{ }`](https://rdrr.io/r/base/Paren.html) block, the Rust engine
  worked out the index of `x[i] <- value` before the value, and R does
  it the other way round. A value that changes `i` went to the wrong
  place, and where both sides draw, as in
  `x[sample(n, k)] <- sample(m, k)`, a seeded run gave other numbers
  than the R engine (from the same distribution). Seeded results of such
  models change.
- New [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method
  for the result of
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md):
  a panel for each global and measure that changes, a line for each run,
  and a colour for each setting of a sweep or scenario.
  `plot(result, c("gini", "output"))` picks the columns.
- Fixed:
  [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  drew the runs of a sweep, of `reps` or of `scenarios` on top of each
  other, so only the last was seen. Each now has its own panel.
  [`abm_view_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_view_lattice.md)
  mixed scenarios in the same way; it now asks for one, as it already
  did for runs.
- [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  and
  [`abm_view_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_view_lattice.md)
  share their default colours, and keep the cells behind the agents: a
  logical `fill` is grey and blue, a number near-white to blue, both
  paler under agents, and agents coloured by a number are orange to
  brown. A level keeps its colour at a tick where another has died out,
  and a ninth level no longer repeats the first one’s. Colours you set
  yourself are unchanged. (The cells’ defaults in
  [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  need ggplot2 4.0.0.)
- The plots share one quiet style with the viewer: small legends,
  hairlines, plain grey labels (`tick 10`, not **tick: 10**), and a thin
  edge around a lattice. A
  [`theme()`](https://ggplot2.tidyverse.org/reference/theme.html) of
  your own still wins.
- [`abm_view_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_view_lattice.md)
  fits the lattice to the window, so the controls stay on screen, and
  its page is plainer: no boxes, and icons for the playback buttons.
  Space plays after the slider was used, and presses a button that has
  the focus.
- Whole-number keys held as decimals, with `NA` for “none”, now run
  natively in `abm_rules(.by =)` and
  `abm_neighbours(within = .id == own_key)`, as integer keys do.
- Fixed: on Windows with an Intel/AMD processor, sums and means in the
  Rust engine could differ from R’s in the last digit, as they did not
  use the extended precision R uses.
- Fixed: built with Rust 1.101 or later and Rtools45 on Windows
  (Intel/AMD), every
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  ended the R session. The package is then linked with Rust’s own
  linker.
- Fixed: on Windows with an Intel/AMD processor, an R error inside the
  Rust engine could end the R session.
  [`cor()`](https://rdrr.io/r/stats/cor.html) in a rule now gives R’s
  last digit on Intel/AMD machines too.
- Fixed: `R CMD INSTALL` after
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  installed the unoptimised debug build of the Rust engine.
- Fixed: printing a step whose formula contains braces stopped with a
  parse error, and a rule with an empty index, such as `m[[1]][, j]`,
  could not be used in
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md).
- Fixed: under the default generator, a seeded run with a rule such as
  `x ~ if_else(state == "S" & runif(n()) < p, new, x)` could give
  different numbers depending on whether the same
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  had been run before in the session, so one set of parameters could
  give one result alone and another within a sweep. Such a model gives
  different numbers for the same seed than before (with
  `options(tidyABM.rng = "r")` it does not).
- Faster:
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  with `within =` (an equality such as `g == own_g`, or a band such as
  `abs(x - own_x) <= r`), with
  [`n()`](https://dplyr.tidyverse.org/reference/context.html), `own_`
  columns or draws in the formula; `abm_match(pair = "one_of")` with a
  pairwise `among =` or `weight =`; a named
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) in a global or a
  measure; `abm_network("complete")`; recording a list global;
  `within = x > own_x` (and `>=`, `<`, `<=`) with sums, means, counts,
  [`any()`](https://rdrr.io/r/base/any.html) and
  [`all()`](https://rdrr.io/r/base/all.html) of the neighbours’ columns;
  and `abm_match(pair = "nearest", cost =)` where the cost is a
  distance, such as `abs(x - own_x) + abs(y - own_y)`. Under the default
  generator a one-sided sum or mean of decimals can differ from R’s in
  the last digits, as its rounding is corrected. Steps of these kinds
  that draw at random and used to run in R give different numbers for
  the same seed under the default generator (with
  `options(tidyABM.rng = "r")` they do not).
- Faster: a model’s own functions with loops (`for`, `while`, `repeat`,
  [`sapply()`](https://rdrr.io/r/base/lapply.html),
  [`vapply()`](https://rdrr.io/r/base/lapply.html),
  [`lapply()`](https://rdrr.io/r/base/lapply.html),
  [`apply()`](https://rdrr.io/r/base/apply.html),
  [`replicate()`](https://rdrr.io/r/base/lapply.html)), such as a market
  that matches buyers and sellers one at a time, now run in Rust when
  called from
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  or
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
  matrices, lists, strings and random draws included. They give R’s
  numbers, with the same draws for a seed. R runs the function itself
  where it uses something the Rust engine does not know. See
  [`vignette("engines")`](https://rayhanalirachman.github.io/tidyABM/articles/engines.md).
- Faster: rules that draw one number per agent after
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  or with `.by`, such as `x ~ x + rnorm(n(), 0, k)`, no longer draw pair
  by pair or group by group (5 to 18 times as fast), and
  [`rnorm()`](https://rdrr.io/r/stats/Normal.html) is about 4 times as
  fast (the ziggurat method). Models that use them give different
  numbers for the same seed under the default generator (with
  `options(tidyABM.rng = "r")` they do not).
- Faster: `reps`, `params` and `scenarios` with every tick recorded (the
  default) run 1.6 to 2.8 times as fast. Text columns such as `.group`
  are kept as whole numbers into their distinct strings until something
  reads them; results are the same.
- Faster, with the same seeded results: random pairs, one partner from a
  network, `uphill()` moves along the axes, ring networks, `any(x == k)`
  and `all(x == k)` on a grid, and sums over the neighbours within a
  distance (1.3 to 1.6 times as fast in the Voter, Sugarscape, Wealth,
  Fire and Flocking models).
- Faster, with the same seeded results: births and deaths change the
  agents’ columns in place (with R 4.6 or later) and two-group matches
  no longer sort, which makes the Wolf-Sheep model twice as fast;
  several sums in one
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  take one pass over the agents; rules that draw only for some agents;
  grid neighbours; and
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  (1.1 to 1.4 times as fast in small models).
- Faster, with the same seeded results: rules that only R can evaluate,
  such as `m ~ list(market(p, q))` or `x ~ rowSums(m[[1]])`, are called
  straight from the Rust loop; a model’s own functions with loops;
  matrix products; `.by` groups that stay the same from tick to tick;
  `%in%` with many values,
  [`order()`](https://rdrr.io/r/base/order.html) and
  [`cor()`](https://rdrr.io/r/stats/cor.html); and formulas that read
  values from the script around them (large macro models run 1.4 to 3
  times as fast, the Ising model 1.2 to 1.6 times).
- Fixed: two
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  run one after the other on the same model object, whose network or
  grid
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  steps differed only in the column they set or in
  [`sum()`](https://rdrr.io/r/base/sum.html) against
  [`mean()`](https://rdrr.io/r/base/mean.html), could both run the first
  one’s rules: `x ~ sum(y)` after `x ~ mean(y)` gave the mean.
- Fixed: under the Rust engine,
  [`sum()`](https://rdrr.io/r/base/sum.html) of a single-value global in
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
  such as `total ~ sum(k)` with `globals = list(k = 3)`, gave the value
  times the number of agents in models with more than a few dozen
  agents.
- Fixed: on a grid, rules of one
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  that read each other’s whole-number columns, such as
  `a ~ sum(b), b ~ sum(a)`, could read the new `a` instead of the old
  one.
- Fixed: in `abm_neighbours(within = id2 == own_ref)`, where no two
  agents share an `id2`, an agent whose `own_ref` is `NA` had an agent
  whose `id2` is `NA` as a neighbour. It now has none, as with keys that
  repeat.
- Fixed: an aggregate over a pair column in `abm_match(among =)`, such
  as `x > max(own_x, 0.5)`, is taken over all pairs, as the R engine
  does.
- Faster: `abm_match(pair = "nearest")` (1-D/2-D spatial index and
  low-memory `cost =`), `abm_match(pair = "one_of", weight =)`
  (including tied weights under the default `fast` generator, keeping
  row order; `options(tidyABM.rng = "r")` still matches R’s tie order),
  and radius
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  (parallelised for large populations).
- Faster: `for` loops ([`break`](https://rdrr.io/r/base/Control.html),
  [`next`](https://rdrr.io/r/base/Control.html)), local helper functions
  and random draws inside helpers, two-key `order(x, y)`, `c(x, y)` on
  non-literals, and list-valued globals (`g[[1]]`, `g$f`,
  `g ~ list(...)`) now run in Rust. A model that draws in a newly
  compiled helper or list-global step gives different numbers for the
  same seed than before (with `options(tidyABM.rng = "r")` it does not).
- Faster: steps with more than one group where a column exists in only
  some of them (`.by` rules) or is integer in one and double in another,
  [`rnorm()`](https://rdrr.io/r/stats/Normal.html)/[`runif()`](https://rdrr.io/r/stats/Uniform.html)
  with a parameter per agent, and a model’s own helper called inside
  [`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html) now
  run in Rust. A model that draws in such a step gives different numbers
  for the same seed than before (with `options(tidyABM.rng = "r")` it
  does not).
- Faster: rules evaluated per pair or per `.by` group, rules with
  [`{ }`](https://rdrr.io/r/base/Paren.html) blocks,
  [`pmin()`](https://rdrr.io/r/base/Extremes.html)/[`pmax()`](https://rdrr.io/r/base/Extremes.html)
  of columns with missing values, vector-valued globals, and sweeps of
  many short runs (compiled measures are kept between runs).
- Faster: a model’s own helper functions, such as
  `gini <- function(x) ...`, are compiled when they are written with
  functions the engine knows. One that draws, reads a variable from
  outside itself or takes `...` is evaluated by R, as before.
- Faster: births that attach to the network, deaths that drop edges,
  network matches,
  [`any()`](https://rdrr.io/r/base/any.html)/[`all()`](https://rdrr.io/r/base/all.html)
  and sums over neighbours, and
  [`mean()`](https://rdrr.io/r/base/mean.html) of integer or logical
  columns. Rules with `runif(1)` under a network match are evaluated for
  all agents at once; under the default generator such a model gives
  different numbers for the same seed (with `options(tidyABM.rng = "r")`
  it does not).

## tidyABM 0.9.0

- tidyABM is available as prebuilt binaries from R-universe
  (`https://rayhanalirachman.r-universe.dev`).

### Fused rules, threaded neighbours, faster draws

- Elementwise rules are evaluated in chunks of 256 rows by one compiled
  program instead of one vector per expression node, and a rule of the
  form `x ~ if_else(cond, new, x)` writes only the rows that change.

- Grid neighbour sums (as in Schelling) run on several threads above a
  work threshold; results are identical for any thread count.
  `options(tidyABM.threads = 1)` turns this off; the default is the
  number of cores, at most 8.

- The fast generator draws in four lanes for bulk draws, and shuffles,
  role coin flips and `one_of` partner draws use it; random pairings
  write their output and each agent’s partner row in one pass. Under
  `options(tidyABM.rng = "r")` every draw is the same as before; under
  the default generator the stream differs from the previous version.

- Less R work per run before and after the loop
  ([`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)).

- Fixed: on a grid, an
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  step whose `within` reads `.dist` but whose rules do not stopped the
  run loop with a Rust panic (the Rebellion model). Neighbour sums and
  means over pairs again match the R engine on x86_64 and do not depend
  on the thread count on Windows.

  | Model (large) | before  | after  |
  |---------------|---------|--------|
  | SIR           | 22 ms   | 14 ms  |
  | Wealth        | 13 ms   | 9.4 ms |
  | Deffuant      | 8.3 ms  | 6.4 ms |
  | Schelling     | 12.5 ms | 7.3 ms |
  | Flocking      | 31 ms   | 27 ms  |
  | WolfSheep     | 42 ms   | 38 ms  |

### Faster matching models

- A native
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  now records each agent’s match row and partner once, so the rules that
  follow read `partner_*`, `.role` and `.group_id` without looking ids
  up again. Shuffles run in place, role assignment and
  [`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html)
  avoid unpredictable branches, `one_of` matches skip grouping when
  every group is one agent, and string columns are compared without a
  call into R per element. Same draws as before.

  | Model (large) | before  | after  |
  |---------------|---------|--------|
  | Wealth        | 27 ms   | 13 ms  |
  | Deffuant      | 17.5 ms | 8.3 ms |
  | SIR           | 49 ms   | 22 ms  |

### Own random number generator

- The Rust tick loop now draws from tidyABM’s own generator
  (xoshiro256++, no new dependency) instead of R’s. It is seeded from
  R’s stream at the start of each run, so
  [`set.seed()`](https://rdrr.io/r/base/Random.html) and
  `abm_run(seed =)` reproduce a run exactly, but the draws are no longer
  the R engine’s. [`runif()`](https://rdrr.io/r/stats/Uniform.html),
  [`rnorm()`](https://rdrr.io/r/stats/Normal.html),
  [`rlnorm()`](https://rdrr.io/r/stats/Lognormal.html),
  [`rexp()`](https://rdrr.io/r/stats/Exponential.html),
  [`sample()`](https://rdrr.io/r/base/sample.html) and
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)’s
  shuffles and partner draws use it; the other Rmath variates and steps
  the loop hands to R still use R’s generator. Benchmarks against the
  previous release:

  | Model (large) | before | after |
  |---------------|--------|-------|
  | WolfSheep     | 63 ms  | 42 ms |
  | Wealth        | 50 ms  | 27 ms |
  | Deffuant      | 39 ms  | 17 ms |
  | SIR           | 83 ms  | 49 ms |

  Flocking and Schelling draw nothing inside the loop and are unchanged.

- `options(tidyABM.rng = "r")` restores R’s generator, draw for draw, so
  results are [`identical()`](https://rdrr.io/r/base/identical.html) to
  the R engine’s again; the test suite runs this way. See
  [`vignette("engines")`](https://rayhanalirachman.github.io/tidyABM/articles/engines.md).

### Faster spatial and multi-group models

- Grid `abm_neighbours(within = .dist <= r)` indexes cells directly in a
  CSR table and scans integer stencil rows without square roots, sorting
  or pair materialisation for
  [`n()`](https://dplyr.tidyverse.org/reference/context.html), column
  summaries and `col == own_<col>` / `!=` (Schelling-large: 192 to 13.6
  ms, faster than Agents.jl).
- Continuous `abm_neighbours(within = .dist <= r)` pre-filters pairs by
  squared distance, sorts only kept hits when floating-point summation
  order requires it, evaluates pair chunks in a single pass, and shares
  pure duplicate subtrees across rules via common subexpression
  elimination (Flocking-large: 68 to 31.6 ms).
- `abm_match(.by =)` prunes ineligible groups statically, partitions
  bounded integer keys in linear time, fast-paths two-group
  `sides = .group` matches without stacking (now also when one side’s
  eligibility is a bare logical column, which fell back to the stacked
  match before), and keeps scoped matches in Rust (`NativeMatch`)
  without building an R tibble unless an R step reads it.
- Grid
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  flattens cell adjacency into a CSR table (handling bounded non-torus
  grids without per-mover allocations), tracks `random_empty` free cells
  in a two-level bitmap, syncs `.x`/`.y` only on groups that moved, and
  commits changed columns and
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  frames in a single protected call (WolfSheep-large: 273 to 77 ms).
- An
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  rule after an
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  whose only grouped part is `runif(n())` is evaluated once over all
  agents, the draws laid out as the per-pair evaluation takes them,
  instead of once per pair; other grouped rules that draw load the
  random number generator once per step instead of once per pair (a
  well-mixed SIR model with `pair = "one_of"`, 10,000 agents: 1.65 s to
  87 ms).
- Steps nested in
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  no longer stop the steps after them from writing columns in place
  (every rule write of WolfSheep allocated a new column before),
  character columns are written in place too,
  [`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)
  selects column by column, and deaths skip the scan of a lattice’s
  edges when the dead cannot be on them (WolfSheep-large: 81 to 63 ms).
- [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  caches built lattices, lattice edge tables and
  [`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md)
  objects, and
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  reuses its `RunLoop` and two-slot compiled plans across runs while
  pre-interning standard symbols and tracking bare state columns.

### Faster small models

- `abm_neighbours(within =)` whose rules are all
  [`sum()`](https://rdrr.io/r/base/sum.html),
  [`mean()`](https://rdrr.io/r/base/mean.html),
  [`any()`](https://rdrr.io/r/base/any.html),
  [`all()`](https://rdrr.io/r/base/all.html) of an elementwise argument
  or [`n()`](https://dplyr.tidyverse.org/reference/context.html)
  evaluates each argument once over every (agent, neighbour) pair
  instead of once per agent, then summarises per agent in the same
  order: same values, many times faster when each agent has few
  neighbours (the comparison benchmark’s Flocking: 95 to 20 ms).
- `round(x)` without digits runs in Rust (half to even, as `?Round`
  says) instead of calling R once per agent and neighbour.
- `abm_move(to = "random_empty")` keeps its list of free cells up to
  date move by move instead of rebuilding it for every mover; same draws
  and cells.
- Grids are built without a loop over cells (40 x 40: 7 to 1 ms per
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)).
- The Rust side’s protection around calls into R no longer saves the
  signal mask, two system calls per call on macOS.
- `abm_match(.by =)` partitions by sorting instead of hashing and reuses
  its buffers; agents’ setup builds plain lists and one tibble per group
  (no
  [`dplyr::relocate()`](https://dplyr.tidyverse.org/reference/relocate.html));
  the Rust loop saves `.Random.seed` itself before a native step that
  draws, instead of calling R.
- Fixed: a continuous-space `abm_move(to = offset()/forward())` declined
  to R in every run after the first one with the same
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  (sweeps and replicates); it now stays native.
- Fixed: the Rust engine reused a step’s compiled plan from an earlier
  run in a world of other dims, so `abm_neighbours(within = .dist <= r)`
  on a torus measured `.dist` across the edge with the old dims and gave
  wrong values (seen with the same
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  run on a 12 x 12 and then a 5 x 5 torus). The plan cache now keys on
  the world’s geometry.

### More base functions compile to Rust

- [`rev()`](https://rdrr.io/r/base/rev.html),
  [`head()`](https://rdrr.io/r/utils/head.html)/[`tail()`](https://rdrr.io/r/utils/head.html)
  (any whole `n`, negative included),
  [`diff()`](https://rdrr.io/r/base/diff.html) (`lag`, `differences`),
  [`sort()`](https://rdrr.io/r/base/sort.html) (`decreasing`; values
  without `NA`), [`order()`](https://rdrr.io/r/base/order.html) (one
  vector, `decreasing`, `na.last`),
  [`prod()`](https://rdrr.io/r/base/prod.html) (`na.rm`) and
  [`min()`](https://rdrr.io/r/base/Extremes.html)/[`max()`](https://rdrr.io/r/base/Extremes.html)
  with `na.rm` now run natively in the Rust evaluator.
  [`var()`](https://rdrr.io/r/stats/cor.html) (`na.rm`, or `var(x, y)`),
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) (`probs`,
  `na.rm`, `names`) and `log(x, base)` compile too.
- No compiled formula calls back into R functions any more: `^`, `%%`,
  `%/%`, [`sign()`](https://rdrr.io/r/base/sign.html),
  [`floor()`](https://rdrr.io/r/base/Round.html),
  [`ceiling()`](https://rdrr.io/r/base/Round.html),
  [`trunc()`](https://rdrr.io/r/base/Round.html),
  [`round()`](https://rdrr.io/r/base/Round.html),
  [`signif()`](https://rdrr.io/r/base/Round.html), the cumulative
  functions, [`log2()`](https://rdrr.io/r/base/Log.html),
  [`log10()`](https://rdrr.io/r/base/Log.html),
  [`median()`](https://rdrr.io/r/stats/median.html),
  [`sd()`](https://rdrr.io/r/stats/sd.html),
  [`var()`](https://rdrr.io/r/stats/cor.html),
  [`quantile()`](https://rdrr.io/r/stats/quantile.html),
  [`which()`](https://rdrr.io/r/base/which.html),
  [`which.min()`](https://rdrr.io/r/base/which.min.html),
  [`which.max()`](https://rdrr.io/r/base/which.min.html),
  [`unique()`](https://rdrr.io/r/base/unique.html),
  [`isTRUE()`](https://rdrr.io/r/base/Logic.html),
  [`bitwAnd()`](https://rdrr.io/r/base/bitwise.html),
  [`rank()`](https://rdrr.io/r/base/rank.html) and `max(table(x))` are
  computed natively, with R’s result bit for bit (`^`,
  [`round()`](https://rdrr.io/r/base/Round.html) and
  [`signif()`](https://rdrr.io/r/base/Round.html) by R’s Rmath code).
- [`match()`](https://rdrr.io/r/base/match.html) (`nomatch`),
  [`duplicated()`](https://rdrr.io/r/base/duplicated.html) (`fromLast`),
  [`union()`](https://generics.r-lib.org/reference/setops.html),
  [`intersect()`](https://generics.r-lib.org/reference/setops.html) and
  [`setdiff()`](https://generics.r-lib.org/reference/setops.html)
  (base’s, or the ones dplyr exports),
  [`tabulate()`](https://rdrr.io/r/base/tabulate.html) (`nbins`),
  [`as.logical()`](https://rdrr.io/r/base/logical.html),
  [`rep()`](https://rdrr.io/r/base/rep.html) (`times`, `each`,
  `length.out`),
  [`numeric()`](https://rdrr.io/r/base/numeric.html)/[`integer()`](https://rdrr.io/r/base/integer.html)
  and
  [`pnorm()`](https://rdrr.io/r/stats/Normal.html)/[`qnorm()`](https://rdrr.io/r/stats/Normal.html)/[`plogis()`](https://rdrr.io/r/stats/Logistic.html)
  (`mean`/`sd`, `location`/`scale`, `lower.tail`, `log.p`; R’s Rmath
  code) run natively too, for numbers
  ([`rep()`](https://rdrr.io/r/base/rep.html) also for strings).
- [`exp()`](https://rdrr.io/r/base/Log.html),
  [`log()`](https://rdrr.io/r/base/Log.html),
  [`sqrt()`](https://rdrr.io/r/base/MathFun.html),
  [`log1p()`](https://rdrr.io/r/base/Log.html),
  [`expm1()`](https://rdrr.io/r/base/Log.html),
  [`sin()`](https://rdrr.io/r/base/Trig.html),
  [`cos()`](https://rdrr.io/r/base/Trig.html),
  [`tan()`](https://rdrr.io/r/base/Trig.html) and
  [`tanh()`](https://rdrr.io/r/base/Hyperbolic.html) are computed
  natively with the platform’s math library.
  [`exp()`](https://rdrr.io/r/base/Log.html),
  [`log1p()`](https://rdrr.io/r/base/Log.html),
  [`expm1()`](https://rdrr.io/r/base/Log.html),
  [`sin()`](https://rdrr.io/r/base/Trig.html),
  [`cos()`](https://rdrr.io/r/base/Trig.html) and
  [`tan()`](https://rdrr.io/r/base/Trig.html) can differ from the R
  engine’s in the last bit for some arguments (seen on macOS near zero),
  which `options(tidyABM.engine = "both")` reports as a difference.
- More common functions compile:
  [`asin()`](https://rdrr.io/r/base/Trig.html),
  [`acos()`](https://rdrr.io/r/base/Trig.html),
  [`atan()`](https://rdrr.io/r/base/Trig.html),
  [`atan2()`](https://rdrr.io/r/base/Trig.html) and the hyperbolic ones;
  [`gamma()`](https://rdrr.io/r/base/Special.html),
  [`lgamma()`](https://rdrr.io/r/base/Special.html),
  [`digamma()`](https://rdrr.io/r/base/Special.html),
  [`factorial()`](https://rdrr.io/r/base/Special.html),
  [`lfactorial()`](https://rdrr.io/r/base/Special.html),
  [`beta()`](https://rdrr.io/r/base/Special.html),
  [`lbeta()`](https://rdrr.io/r/base/Special.html),
  [`choose()`](https://rdrr.io/r/base/Special.html),
  [`lchoose()`](https://rdrr.io/r/base/Special.html); the density,
  distribution and quantile functions of the normal, logistic, uniform,
  exponential, binomial, Poisson, geometric, log-normal and gamma
  distributions, with [`dbeta()`](https://rdrr.io/r/stats/Beta.html) and
  [`pbeta()`](https://rdrr.io/r/stats/Beta.html) (not
  [`qbeta()`](https://rdrr.io/r/stats/Beta.html)); `:`,
  [`seq()`](https://rdrr.io/r/base/seq.html),
  [`range()`](https://rdrr.io/r/base/range.html),
  [`cor()`](https://rdrr.io/r/stats/cor.html),
  [`cov()`](https://rdrr.io/r/stats/cor.html),
  [`weighted.mean()`](https://rdrr.io/r/stats/weighted.mean.html),
  [`IQR()`](https://rdrr.io/r/stats/IQR.html),
  [`mad()`](https://rdrr.io/r/stats/mad.html),
  [`anyNA()`](https://rdrr.io/r/base/NA.html),
  [`anyDuplicated()`](https://rdrr.io/r/base/duplicated.html),
  [`findInterval()`](https://rdrr.io/r/base/findInterval.html),
  [`xor()`](https://rdrr.io/r/base/Logic.html), `round(digits =)`,
  `signif(digits =)`; and dplyr’s
  [`lag()`](https://dplyr.tidyverse.org/reference/lead-lag.html),
  [`lead()`](https://dplyr.tidyverse.org/reference/lead-lag.html),
  [`first()`](https://dplyr.tidyverse.org/reference/nth.html),
  [`last()`](https://dplyr.tidyverse.org/reference/nth.html),
  [`nth()`](https://dplyr.tidyverse.org/reference/nth.html),
  [`na_if()`](https://dplyr.tidyverse.org/reference/na_if.html),
  [`n_distinct()`](https://dplyr.tidyverse.org/reference/n_distinct.html),
  [`cumany()`](https://dplyr.tidyverse.org/reference/cumall.html),
  [`cumall()`](https://dplyr.tidyverse.org/reference/cumall.html),
  [`cummean()`](https://dplyr.tidyverse.org/reference/cumall.html),
  [`row_number()`](https://dplyr.tidyverse.org/reference/row_number.html),
  [`min_rank()`](https://dplyr.tidyverse.org/reference/row_number.html),
  [`dense_rank()`](https://dplyr.tidyverse.org/reference/row_number.html),
  [`percent_rank()`](https://dplyr.tidyverse.org/reference/percent_rank.html)
  and
  [`cume_dist()`](https://dplyr.tidyverse.org/reference/percent_rank.html).
  Results are R’s bit for bit, except that the inverse and hyperbolic
  functions, [`atan2()`](https://rdrr.io/r/base/Trig.html), and
  [`cor()`](https://rdrr.io/r/stats/cor.html) (on x86_64) may differ in
  the last bit (seen for [`atan()`](https://rdrr.io/r/base/Trig.html)
  and [`cor()`](https://rdrr.io/r/stats/cor.html)). Where R would warn
  or error, R computes the step.
- [`rbeta()`](https://rdrr.io/r/stats/Beta.html),
  [`rgamma()`](https://rdrr.io/r/stats/GammaDist.html) (`rate` or
  `scale`) and [`rgeom()`](https://rdrr.io/r/stats/Geometric.html) draw
  natively, with R’s Rmath code and R’s generator, parameters recycled
  as R recycles them
  ([`rgeom()`](https://rdrr.io/r/stats/Geometric.html) integer while
  every value fits). [`rbeta()`](https://rdrr.io/r/stats/Beta.html) with
  `ncp`, [`rgamma()`](https://rdrr.io/r/stats/GammaDist.html) with both
  `rate` and `scale`, a first argument other than
  [`n()`](https://dplyr.tidyverse.org/reference/context.html) or 1, and
  parameters where R warns stay with R.
- Under the “Box-Muller” normal kind no compiled formula draws natively:
  it keeps a second normal outside `.Random.seed`, so a native step that
  drew normals and was then handed back to R replayed a different stream
  (seen with [`rnorm()`](https://rdrr.io/r/stats/Normal.html) followed
  by a rule that warns; now R’s own result).
- [`numeric()`](https://rdrr.io/r/base/numeric.html),
  [`integer()`](https://rdrr.io/r/base/integer.html),
  [`rep()`](https://rdrr.io/r/base/rep.html),
  [`tabulate()`](https://rdrr.io/r/base/tabulate.html) and
  [`seq_len()`](https://rdrr.io/r/base/seq.html) lengths too large to
  allocate are handed to R, which raises its error, instead of ending
  the session.
- Faster in the Rust evaluator: `x[i]`, writing a result to its column,
  [`max()`](https://rdrr.io/r/base/Extremes.html)/[`min()`](https://rdrr.io/r/base/Extremes.html),
  [`length()`](https://rdrr.io/r/base/length.html) (no longer copied
  into R) and the checks before
  [`log()`](https://rdrr.io/r/base/Log.html) and the draws. In a run of
  one or two ticks that mixes measures that compile with measures that
  do not, R takes them all (quicker).
- Other results are R’s bit for bit; any other form or data (strings,
  `NA`s in [`sort()`](https://rdrr.io/r/base/sort.html), a fractional
  `n`, [`quantile()`](https://rdrr.io/r/stats/quantile.html) with
  `type =`, `sort(na.last = TRUE)`, a
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) whose names R
  would keep in a list global,
  [`match()`](https://rdrr.io/r/base/match.html) of strings or with
  `incomparables`, a fractional
  [`rep()`](https://rdrr.io/r/base/rep.html) count, a `nomatch` or flag
  that is not a literal, `sin(Inf)` and other values where R warns)
  stays with R.

### `abm_run()` returns two tables

- A result holds `$agents` (one row per agent per recorded tick, what
  the result itself used to be) and `$model` (one row per tick: every
  global and every measure, with the same run columns).
- `abm_globals()` and `abm_measures()` are removed; read `$model`.
- A measure may no longer share a name with a global or a parameter.
- [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  and
  [`abm_view_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_view_lattice.md)
  take a result or its `$agents`.
  [`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md),
  [`abm_relations()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relations.md)
  and
  [`n_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/n_agents.md)
  are unchanged.
- Asking a result for anything else, such as `result$money`, is an error
  rather than a silent `NULL`.

### Sweeps and replicates rebuild the world

- A sweep (`params =`, even one value) or `reps > 1` on a model from
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  now builds every run’s world again from
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)’s
  arguments, with the run’s parameters already in the globals, as
  NetLogo’s BehaviorSpace reruns `setup`. Setup formulas and formula
  globals follow a swept global; before, only the rules saw it.
- `n`, `degree`, `dims` and the other arguments written inside the
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  call can read a plain global (`abm_agents(n = N)`), so they can be
  swept without a function model. An R variable of the same name still
  wins there, and sweeping such a name is an error
  (`tidyABM_shadowed_param`).
- A rebuild uses the values of the R variables and functions setup read
  as they were when
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  was called, so changing or removing one afterwards does not change it.
- With `abm_setup(seed =)` every rebuild uses that seed, and results are
  unchanged unless a swept global is read by setup. Without it, each run
  now draws its own population and random network from the run’s seed,
  as a function model does, so those replicates and sweeps give new
  numbers.
- A world changed by hand after
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  is an error (`tidyABM_edited_model`) where it would be rebuilt, rather
  than silently lost. Under a setup seed, a world swept only on globals
  its setup never reads is not rebuilt, as it would come out the same.

### Sweeps use two cores by default

- `abm_run(cores =)` now defaults to `NULL`: a sweep (`params =` or
  `reps =`) uses the option `tidyABM.cores`, else `mc.cores`, else two
  cores, the most CRAN allows. It stays at one core on Windows and in an
  R GUI such as RStudio. Results are unchanged, but what a rule assigns
  outside the model stays in the worker. Use `cores = 1` for the old
  behaviour.
- A parallel sweep now shows the progress bar too, moving after each
  batch of runs.
- Parallel sweeps now raise the runs’ warnings and messages, which were
  lost, and report the same failing run as `cores = 1`.

### Grammar refinements: spaces, `cell_<col>`, `when =`, `.tick`, and scoped matches

Twenty targeted grammar refinements informed by the model corpus, all
synced with the Rust engine and verified bit-for-bit against the R
reference engine:

- **Spatial geometry separated from networks:** New
  `abm_space(type = "grid" | "continuous", dims, diagonals, torus, on)`
  passed via `abm_setup(space = ...)` separates spatial geometry from
  undirected graphs in
  `abm_network(type = "regular" | "random" | ..., on = ...)`. Supports
  patchless grids, 1-D/2-D continuous spaces with
  `abm_move(to = offset(...) | forward(...))`, simultaneous `space` +
  `network` models disambiguated with `via = "space" | "network"` on
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md),
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md),
  and
  [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md),
  `at = "unique"` on grids and `at = list(x = ~..., y = ~...)` in 2-D
  continuous space, torus-aware `.dist` across pair views and
  `uphill()`/`downhill()`, and AST cell bucketing for `.dist <= r` /
  `.dist < r`. `abm_network(type = "grid" | "line")` remains supported
  as a backward-compatible alias.
- **Read-only `cell_<col>` patch access &
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  ergonomics:** Mobile agents read their current patch’s columns
  directly as `cell_<col>` (replacing 1-to-1
  `abm_neighbours(within = .group == "patches" & .id == own_.cell)`
  boilerplate while keeping writes explicit via
  `abm_tell(..., to = .cell)`).
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  now defaults `along =` to the model’s space/lattice when unambiguous
  and adds `when =`, per-agent `range = <col/expr>`, and global
  relocation `to = "random_empty"` / `"random_cell"`.
- **Row-level `when =` and built-in `.tick`:**
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  and
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  gain `when =` (narrowing rows before evaluation so
  [`n()`](https://dplyr.tidyverse.org/reference/context.html) and
  `runif(n())` match the filtered subset) and
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  gains `.scope = c("match", "population")`. Every step, measure, check,
  and `until` formula now sees read-only `.tick` (`0L` at tick 0,
  `1L..ticks` during ticks, fixed inside
  [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md)).
- **Matching & relation cleanups:**
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  splits `by =` into `sides =` (`"opposite_group"`) and `coords =`
  (`"nearest"`, defaulting to `.x`/`c(.x, .y)` on continuous space;
  `by =` kept as a deprecated alias), exposes read-only `.cost` for
  `pair = "nearest"` (`size = 2`), accepts optional child steps
  `abm_match(..., <steps>)` that automatically restore outer match state
  on exit, and narrows empty standing matches in
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  so `.scope = "match"` writes nobody (consistent with
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)).
  [`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md)
  renames `.when` to `when` (`.when` kept as a deprecated alias).
- **Demography, messages, setup, and run ergonomics:**
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  adds `attach = c("none", "parent", "random_edge", "neighbour")`
  shorthand, `group =` for `n =` in multi-group models, and patch-group
  guards on
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  /
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md).
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  adds `.resolve = "add"` (`+=`),
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  adds `.default =`, setup formulas accept both `n` and
  [`n()`](https://dplyr.tidyverse.org/reference/context.html),
  `abm_setup(globals =)` supports tick-0 `~expr` formulas,
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  adds early-stopping `until = ~expr` and a once-per-session hint when
  `reps > 1` reuses a stochastic built model, and
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  /
  [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md)
  / scoped
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  recursively splice plain step lists.

### Setup formulas read globals

- Column formulas and `at =` in
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  now see the plain values in `globals`, so a model’s constants can be
  declared there instead of as R variables outside it. A global takes
  precedence over an R variable of the same name; formula globals are
  still computed after the agents are built, and `abm_run(params =)`
  does not rebuild the starting population.

### Rust engine (now the default)

The simulation engine now runs in compiled Rust under the unchanged R
grammar, producing bit-for-bit identical results (`.Random.seed`, column
attributes, `NA` payloads, warnings and errors) to the pure-R reference
engine.

- `options(tidyABM.engine = )` chooses the engine: `"auto"` (now the
  default), `"r"` (the pure-R reference engine), `"rust"`, or `"both"`
  (developer differential mode comparing both engines after every step).
  Under `"auto"`, any run with native steps executes inside the Rust
  tick loop and expression evaluator, seamlessly handing unsupported
  steps, user R functions, or warning/error edge cases back to the R
  engine.
- Native Rust coverage includes
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  (including `when =`, `.by`, match scope, `cell_<col>`, `.cost`,
  `.tick`, relation reads/writes, and mixed native/R rules),
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  (including `.by`),
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  (network fast folds, pair views with `own_`, edge draws, and double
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
  (with `group =` and
  `attach = "parent" | "random_edge" | "neighbour"`),
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  (including edge and relation pruning),
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  (`"stay"`, random/empty neighbour, `"random_empty"`, `"random_cell"`,
  `direction`, scalar and per-agent `range =`, `axes_only`, `when =`,
  wired and patchless `uphill`/`downhill` with `.dist`, and continuous
  [`offset()`](https://rdrr.io/r/stats/offset.html)/`forward()`),
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  (including `partner_<col>`, `"add"`/`"collect"`, `.order =`, and
  `via =`),
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  (including `when =`, `.scope = "population"`, `cell_<col>`, `.cost`,
  and relations),
  [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md)
  (including `via =`), network and relation
  [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)/[`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md)
  (`via =`),
  [`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md),
  [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md),
  and native tick logging, measures, checks, and `abm_run(until =)`,
  with `Ctrl-C` interruption honoured inside the loop.
- A measure the Rust loop cannot take (a user function such as `gini()`,
  or one that draws) is evaluated by R on its own; the other measures of
  the tick stay native, where before one such measure sent them all
  to R. A progress bar no longer sends every tick’s measures to R, and
  the measures table is built column by column when every value is a
  plain scalar.
- Parallel sweeps (`abm_run(cores = k)`) now also work on Windows via a
  PSOCK worker pool (Unix continues to use forks), giving results
  identical to `cores = 1`.
- Random draws and powers call R’s own C API (keeping the package MIT
  licenced); sums and means match R’s platform accumulator width
  (`long double` on x86_64).
- tidyABM requires R \>= 4.2, and installing from source requires Rust’s
  `cargo` and `rustc >= 1.81` (`SystemRequirements`). Dependency crates
  are vendored in the source tarball for offline builds and listed with
  their licences (MIT / Apache-2.0 / Unicode-3.0) in `inst/AUTHORS`.
- See
  [`vignette("engines")`](https://rayhanalirachman.github.io/tidyABM/articles/engines.md)
  for engine selection and measured speedups, and
  `dev/CONTRIBUTING-rust.md` / `src/rust/ARCHITECTURE.md` for
  contributor internals.

### Checks: an accounting identity that stops the run

`abm_run(checks = list(bank = ~abs(bL - bDEP - bNW) < 1e-9 * max(1, bL)))`
evaluates each one-sided formula the way a measure is, at tick 0 and
after every tick, and stops the run with a `tidyABM_check_failed` error
(carrying `tick` and `check`) the first time one is not `TRUE`. `NA`
fails. A check is never recorded and no step can read it, so a checked
run returns what the unchecked one does. In a sweep the error names the
run, its parameters and its seed. A stock-flow consistent model used to
log its residual as a global and leave it to be read after the run; now
a leak stops the run at the tick it happens. `models/grammar.md` gains a
section on writing stock-flow consistent models in the grammar, and
corrects its claim that globals are `NA` on the tick-0 row: they hold
the values
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
declared.

### The grammar, read by a newcomer

A syntax audit (`dev/syntax-audit.md`) of what a first-time modeller is
told when a model is written wrongly. No function or argument changed
name, and every model script in `models/` prints the same numbers as
before.

- **A failing rule says where it failed.** An error inside a step used
  to surface as R’s bare `object 'monney' not found`, with no call. It
  is now a `tidyABM_step_error` naming the step’s position and kind, the
  tick, the rule that read the name, the agent columns and globals in
  scope, and a “did you mean” for a near miss. `partner_<col>` with no
  match standing or under a group match, `own_<col>` in a plain rule,
  `role` for `.role` and `n` for
  [`n()`](https://dplyr.tidyverse.org/reference/context.html) get their
  own hint. A failing
  [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md)
  formula says which column, what was declared before it, and that `n`
  is a number there. The package’s own errors pass through untouched.
- **A qualifier without its dot is named.**
  `abm_rules(x ~ 1, scope = "population")` and `by = firm` now say “did
  you mean `.scope`/`.by`?”; `when = money > 0` inside
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  says how to write a conditional update; `abm_rules(money = money - 1)`
  says to use `~`.
- **Silent traps closed.** A rule can no longer target `.id`, `.group`,
  `.group_id`, `.partner` or `.role` (`tidyABM_reserved_column`):
  `.id ~ 99` gave every agent the same id. A quoted condition
  (`eligible = "money > 0"`) is refused with the unquoted form
  (`tidyABM_bad_condition`). `pair = "nearest"` refuses a character or
  factor `by` and points at `cost`. `abm_agents(N = 10)` is told that
  `N` became a column.
- **`pair = "opposite_group"` counts its two values among the agents
  taking part**, so `by = side, eligible = side != "none"` works instead
  of failing on the `"none"` agents.
- `print(abm_go)` lists what each step writes (`rules money, payoff`,
  `death when energy < 0`) rather than a rule count, and
  `print(abm_result)` says “distinct agents” rather than “agents seen”.
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)’s
  refusal of a non-step says what the thing is.
- New
  [`vignette("grammar")`](https://rayhanalirachman.github.io/tidyABM/articles/grammar.md):
  the grammar on one page. `.partner` is documented in
  [`?abm_match`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md),
  and the README says that `abm_run(seed =)` does not seed the world.
- **Documented, not changed:** a match that pairs *nobody* does not
  narrow the following
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  step: every agent is written, with `NA` partner columns
  ([`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  writes nobody).
  [`?abm_rules`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
  [`?abm_match`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  and the vignette say so and give the safe form.
- The
  [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  and
  [`abm_view_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_view_lattice.md)
  examples run, and four help pages whose code blocks rendered as one
  garbled line (`abm_go`, `abm_global`, `abm_neighbours`, `abm_run`) are
  fixed.

### Seeing a spatial model

- New
  `abm_view_lattice(result, fill, file, agents, colour, mark, hover, ...)`
  writes a recorded run (`abm_run(record = "all")` or a number) to a
  single self-contained HTML file that plays it back in the browser: a
  canvas of the lattice with the mobile agents on it, play / pause, a
  tick slider, a speed control, keyboard stepping, a legend with the
  counts at the current tick, and a readout of the cell or agent under
  the pointer. Nothing is fetched, so the file opens from disk, travels
  as an attachment and works on a phone, in light or dark mode. Cell
  values are quantised to at most 64 levels and run-length encoded, so a
  50 x 50 lattice over 200 frames is a few hundred kilobytes. No new
  dependency: the JSON is written by hand.
- [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  gains `colour`, `shape`, `size` and `colours` for the agent layer, so
  one frame can show the whole world: the patches shaded by a value and
  the agents on top coloured by their own (Ants carrying food or not,
  Rebellion’s quiet / active / jailed / cop). The agents’ default
  palette is now Okabe-Ito rather than ggplot2’s hue scale, and several
  ticks are laid out as a single-row strip when there are six or fewer.
  Existing calls draw the same frame; only the default point colours
  changed.
- The spatial corpus shows it: Wolf-Sheep’s grass is shaded by how far
  it has regrown, Sugarscape’s by the sugar standing on each cell,
  Rebellion has a lattice figure, and Life, Fire, Schelling, Wolf-Sheep,
  Ants and Sugarscape have strips of the world through the run. Each of
  those seven has a viewer on the pkgdown site, under `viewers/`.

### The spatial grammar, audited

- **A torus one or two cells wide double-counted its neighbours.** With
  `dims = c(2, 2)` a cell’s east and west neighbours are the same cell,
  and the lattice listed it twice (and, one cell wide, listed the cell
  as its own neighbour):
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  summed a neighbour twice and a random walk landed on it twice as
  often. A neighbourhood is a set of other cells, so each is listed
  once; the directional lookups `.where = "north"` and
  `abm_move(direction =)` are unchanged, since “the cell to the north”
  on a one-high torus genuinely is the cell itself.
- **A rule may write `.cell`, and `.x` / `.y` now follow.** Writing the
  location column from
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md),
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  or `abm_birth(inherit =)` moved the agent but left its coordinates
  where they were. They are re-derived after any of those steps, a value
  that is not a cell id is an error (`tidyABM_bad_cell`), and writing
  `.x` or `.y` themselves is refused (`tidyABM_reserved_column`): they
  are derived.
- `abm_agents(at =)` refuses a logical mask or a fractional value
  instead of truncating it to a cell id;
  [`abm_grid()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_grid.md)
  refuses `n` and `at` in `...` instead of making them patch columns;
  `abm_move(direction =)` refuses a heading name the lattice has no side
  for (`tidyABM_bad_heading`) instead of leaving the agent where it is;
  and
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  in a model where nothing stands on a lattice says so instead of doing
  nothing.
- New `abm_plot_lattice(result, fill, tick, agents)` draws a frame of a
  lattice model as a ggplot
  ([`geom_raster()`](https://ggplot2.tidyverse.org/reference/geom_tile.html),
  fixed aspect, no axes, the mobile agents as points on top). It is the
  start every spatial figure shared, and needs the ggplot2 package,
  which stays in Suggests. An empty cell (`NA` fill) under a scale with
  `na.translate = FALSE` is left blank without the “Removed n rows
  containing missing values” warning.
- Sugarscape (model 8) has a page and a script of its own in
  `models/spatial/`, which also shows the idiom for per-agent vision:
  `range` is the model’s maximum reach and the agent’s own `vision`
  masks the candidates inside `uphill()`.

### Faster lattices, same answers

`abm_move(to = uphill())` with an elementwise expression is evaluated
once over every mover’s candidate cells rather than once per mover
(Sugarscape 5.7x faster); the co-location join
`within = .id == own_.cell` is a
[`match()`](https://rdrr.io/r/base/match.html) when the key is unique
rather than a sort of the whole lattice, and the rest of the condition
is evaluated without a dplyr mask (Langton 1.6x); an attribute-space
`within =` copies only the columns its rules read (Rebellion 1.7x); and
the network view skips the id lookup when the ids are the row numbers,
which is every patch-only model (Life 1.5x, Ising 1.4x). Every model in
the corpus returns bit-identical results under the same seed.

### Faster ticks, same answers

The per-tick bookkeeping around a step was costing more than the step.
The match table, the neighbour table, each tick’s snapshot and global
row, and the `.partner` / `partner_<col>` columns a rule sees were all
built through
[`tibble()`](https://tibble.tidyverse.org/reference/tibble.html) and
`$<-.tbl_df`, which re-validate the whole table on every call; they are
now assembled as bare columns and wrapped once.
[`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)’s
`uphill()` / `downhill()` expression and
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)’s
`measures` take the same `eval_tidy()` shortcut
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
already takes, and the [`rowsum()`](https://rdrr.io/r/base/rowsum.html)
fast path in
[`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
now also covers [`sum()`](https://rdrr.io/r/base/sum.html),
[`mean()`](https://rdrr.io/r/base/mean.html),
[`any()`](https://rdrr.io/r/base/any.html) and
[`all()`](https://rdrr.io/r/base/all.html) written with a literal
`na.rm = TRUE`. Every model in the corpus returns bit-identical results
under the same seed; the representative models run between 1.1x (a model
whose time is its own
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
rule) and 6x faster, and an `uphill()` model five times faster.

### Fixes

- `abm_match(pair = "opposite_group")` paired a real agent with a
  phantom `NA` agent whenever the `by` column held `NA` for somebody. An
  agent with no value now sits the step out, as the documentation says.
- A seeded
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  or
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  left `.Random.seed` set in a session that had drawn nothing yet, so
  the caller’s next draw was on a fixed stream. The seed is now removed
  again, as it was always restored when there was one.
- `abm_network(type = "manual")` refuses an edge list whose ids are
  `NA`, below 1 or not whole numbers (`tidyABM_bad_edges`), instead of
  accepting them and failing later or silently naming no agent.
- `ticks`, `seed`, `size`, `max`, `degree` and
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)’s
  `n` reject `NA` with their own message rather than a bare “missing
  value” error.
- The
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  mode table now lists `weight` under `"one_of"`, which the function has
  always accepted there.

### Relations: state that belongs to a pair of agents

A quantity that lives between two named agents – how much this seller
has rationed *this* household, what this bank owes *that* one, how
highly I rank *you* – had no home in the grammar. It had to be mirrored
into agent list columns kept aligned by position, by hand, and nothing
checked the alignment. Lengnick (2013) shipped with `sellers` and
`unmet` out of step for exactly this reason; an interbank stub written
to probe it went 327 units off on a two-line reorder while cash stayed
perfectly conserved. The network could not hold it: one per model,
undirected, and its only per-edge values are
[`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md)’s
fresh coin per tick.

A **relation** is a directed, valued table of agent pairs. A model
declares several, by name, alongside the network, which is unchanged:

``` r

abm_setup(agents = ..., relations = list(
  sellers = abm_relation(edges = seller_edges, unmet = 0)))
```

For a relation `R` with value `v`, everywhere the grammar looks at a
*pair* now also sees `.R` (the row `(me -> them)` exists), `.R_back`,
`R_v` (its value) and `R_v_back`:

- `abm_match(among = .group == "firms" & !.sellers, weight = n_emp)` is
  “a firm I do not buy from”; `weight = sellers_unmet` draws in
  proportion to how much *this* seller has rationed *me*. Either makes
  the condition pairwise, as `own_<col>` does. `cost` sees them too.
- `abm_neighbours(PI ~ mean(price), within = .sellers)` aggregates over
  the relation’s rows directly – linear in its size, not quadratic in
  the population – and the aggregate can read `sellers_unmet`.
- Under a pairing of two,
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  and
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  read `R_v` for `(me -> .partner)` and **write** it:
  `sellers_unmet ~ sellers_unmet + (demand - got)` records a shortfall
  on the pair it happened to, in the same step as the sale. The pair
  must exist; an agent with no partner is skipped.
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
  measures and
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  evaluate over the bare population and do not see relations.
- `abm_link(via = "sellers", to = cand, when = swap)` and
  `abm_unlink(via = , to = , when = )` add and remove rows. With `to =`
  no pairing is needed: the other agent is read from a column. A
  relation is directed, so `via` skips the network’s canonicalisation.
  Rules in `...` set value columns on the rows a link creates, and a
  pair that already exists is left alone, so “add to an existing
  balance” is a link followed by a write.
- New step `abm_pairs(via, ...)` updates every pair of a relation at
  once, `abm_pairs(via = "loans", balance ~ balance * (1 + r))`, seeing
  `from_<col>` and `to_<col>` for the two agents and honouring `.when`.
- `abm_relations(result)` reads the tables back, with `.run`/`.rep`
  under a sweep.
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  drops the rows of a dead agent on either side.
  [`abm_odd()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_odd.md)
  lists a relation as an entity with its value columns.

The point is that the number has one home. Lengnick loses `unmet_at()`,
`swap_seller()`, `swap_unmet()` and a five-line
[`Map()`](https://rdrr.io/r/base/funprog.html) closure, and there is no
version of the file in which `sellers` and `unmet` can disagree, because
there is no `unmet` apart from `sellers`. The interbank stub’s four
hand-aligned list columns become one relation, and the reorder that
broke it has nothing to reorder. `models/open-items.md`, which had
carried this as its one entry, is empty again.

What a relation is not: it is not sweepable through `params`, not
recorded per tick (final state only, like the network), and a draw rule,
a `.by` rule and
[`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
cannot write one. Nothing in the corpus changes; every existing model
runs identically.

### Two silent edge failures made loud

- **A draw is retired once the edge set changes.**
  [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md)
  attaches one value per edge that exists when it runs. An edge added
  later in the same tick, by
  [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)
  or by `abm_birth(attach_via =)`, had no such value:
  [`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
  gave it `NA`, and [`sum()`](https://rdrr.io/r/base/sum.html) carried
  that `NA` into every neighbourhood the new edge touched. A model that
  drew on its edges and grew the network in the same tick returned `NA`
  aggregates with nothing to say so. The drawn columns are now dropped
  when edges are added, and an
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  that still asks for one fails with `tidyABM_stale_draw` and the fix –
  put the draw after the step that adds edges. The valid orderings are
  untouched: draw then read then link, or a second draw after the link,
  both work as before.
- **A manual edge list with columns beyond `from` and `to` is refused**
  rather than having them silently dropped, with `tidyABM_bad_edges`.
  The message says where such a value belongs: drawn per tick with
  [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md),
  or kept in an agent column if it has to persist. This is the same rule
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  already applies to an argument its mode does not use.

Neither changes any model in the corpus; no model draws and then grows
its network inside one tick. Both came out of asking what per-edge state
the grammar can and cannot hold, prompted by the Lengnick (2013) model
in `work in progress/`.

### `abm_odd()`: an ODD protocol skeleton from the model itself

ODD (Grimm et al. 2006; 2010; 2020) is the template a paper describes an
ABM in, and writing one by hand means restating from memory what the
code already says – the entities, the state variables, the schedule, the
equations. A tidyABM model is data rather than code, so
`abm_odd(model, go, ticks)` reads that half off the two objects and
returns it as an `abm_odd` object that
[`print()`](https://rdrr.io/r/base/print.html) renders as markdown:

``` r

abm_odd(economy, go, ticks = 1000)
```

Element 2 (entities, state variables and scales), element 3 (process
overview and scheduling), element 5 (initialisation) and element 7
(submodels) are derived in full, as are three of element 4’s design
concepts – sensing, interaction and stochasticity – which are
mechanical: which columns each expression reads, which steps carry one
agent’s state to another, and where each draw enters.

Two things it deliberately does not do. Expressions are printed
verbatim, never paraphrased, because element 7 wants the equations and
an equation restated in prose is a different claim about the model. And
it never writes that a concept is absent: purpose, emergence,
adaptation, objectives, learning, prediction, collectives, observation
and each submodel’s justification are statements about what the modeller
meant, so they come back marked `[author input required]` for you to
fill in.

### `%in%` reads a set-valued column

A set-valued agent column is a list column, and until now `%in%` could
not ask about one. In a pair view `own_sellers` arrives as a list with
one element per (chooser, candidate) row; base `%in%` coerces that side
with [`as.character()`](https://rdrr.io/r/base/character.html), compares
`"4"` against `"4:5"`, and returns `FALSE` for every row. So

``` r

abm_match(pair = "one_of", among = .group == "firms" & .id %in% own_sellers)
```

– the form
[`?abm_match`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
documented – built a match that paired nobody, with no error and no
warning to say so. The condition type-checked, the step ran, every
chooser sat it out, and the model carried on. The workaround was
`mapply(`%in%`, .id, own_sellers)`, which says the same thing far less
clearly.

`%in%` now asks the question row by row when its right-hand side is a
list, in
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
`abm_match(among =, weight =, cost =)`, `abm_neighbours(within =)` and
`abm_move(to = uphill())` alike, so a formula means the same thing
wherever it is written. With an atomic right-hand side it is base’s
`%in%` unchanged, so no formula that already worked changes, and `NA`
matches `NA` as it does in base.

It is also faster than the
[`mapply()`](https://rdrr.io/r/base/mapply.html) it replaces: one
comparison over the unlisted sets rather than a
[`match()`](https://rdrr.io/r/base/match.html) per row. The Lengnick
(2013) model, which leans on this in six places, runs about 35% quicker.

### Experiments: `params`, `reps` and `measures`

[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
gains three arguments, and everything about a single run is unchanged:
the same columns, the same numbers, the same seed used the same way.

- `abm_run(params =)` takes a named list overriding the model’s
  `globals`, one run per value and every combination of several. Their
  results come back stacked into one `abm_result` with `.run`, `.rep`
  and a column per parameter in front of the ordinary columns; `$model`
  and
  [`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
  carry the same identifying columns. A parameter is a global and only a
  global — `n`, `abm_network(degree =)` and a lattice’s `dims` are fixed
  when the world is built, and the error says so rather than failing
  later. A global that is itself a vector is held fixed by wrapping it
  in a [`list()`](https://rdrr.io/r/base/list.html), the same rule
  `global_row()` already uses for a non-scalar global.
- `abm_run(reps =)` repeats each combination. It replicates the *run*,
  not the population:
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  is handed a world that has already been built, so a starting column
  drawn with `~runif(n)` was drawn once, before this function saw it.
  What varies across replicates is what the run draws — who is matched
  with whom, which agent acts first, what a rule samples.
- `abm_run(measures =)` records a named summary of the population once
  per tick, read back as a column of `$model`. A measure is evaluated
  the way an
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  right-hand side is and must collapse to one value, but it is written
  to the log and nowhere else: no step can read it. That is the point of
  it. Writing the same summary as an
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  puts an observation where every rule in the model can read it, which
  is a modelling error the grammar used to have no way of avoiding. With
  `record = "globals"` it is also what makes a sweep affordable — the
  whole trajectory of every run, at a few thousand rows rather than a
  few million.

Two smaller things came with them:

- `seed` is validated. It was the only argument to
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  that was not, and `seed = 1:20` — the obvious way to ask for twenty
  replicates — silently ran once, on seed 1. It is now an error that
  points at `reps`.
- With more than one run the progress bar counts runs rather than ticks,
  since “tick 340 of 500” says little when there are sixty of them.

One run still uses `seed` exactly as given, so every number pinned in
the model corpus before these arguments existed is unchanged. More than
one run derives a seed per run from it, so an experiment reproduces as a
unit.

### The spatial grammar

A lattice is now a network type, which is the whole idea:
`abm_network(type = "grid")` produces the same `from`/`to` edge tibble
every other type produces, so patches are ordinary agents and
[`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md),
`abm_match(pair = "network")`,
[`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)
and
[`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
work on a grid unchanged. A mobile agent’s location is a patch `.id`
held in a reserved `.cell` column, and moving is writing that column.
There is no second medium and no patch-specific rule syntax. Every
addition is additive: no existing signature changes meaning.

- [`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)
  gains `type = "grid"` and `type = "line"`, with `dims`, `diagonals`,
  `torus` and `on`. The wired group is given `.x` / `.y` (a line gets
  `.x` only) and **inherits its count** from `prod(dims)`, so it omits
  `n`. The lattice is built before the agent columns are materialised,
  so `.x` and `.y` are in scope in setup formulas as well as in the go
  block.
- [`abm_grid()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_grid.md)
  is sugar for a patch group plus the grid network wired to it.
- `abm_neighbours(.where =)` restricts the aggregate to the single
  lattice neighbour in a named direction (`"north"` / `"south"` /
  `"east"` / `"west"`, or `"left"` / `"right"` on a line), which is what
  an ordered-neighbour rule such as a 1-D cellular automaton needs.
- `abm_neighbours(within =)` now recognises a `<col> == own_<col>`
  condition and resolves it as a hash join, so the co-location lookup
  `within = .group == "patches" & .id == own_.cell` is linear in the
  population rather than quadratic.
- Every group that is not the wired one gets `.cell`, plus `.x` / `.y`
  kept in sync with it. `abm_agents(at =)` places them; the default is
  uniform random.
- `abm_match(.by =)` confines a match to a partition, so
  `abm_match(pair = "opposite_group", by = .group, .by = .cell)` gives
  each predator one prey *from its own cell* and never pairs one prey
  with two.
- [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  is the one new step: it reassigns `.cell` to a cell reachable from the
  current one. `to = "random_neighbour"`, `"random_empty_neighbour"`,
  `"stay"`, or `uphill(<expr>)` / `downhill(<expr>)`; `who` says which
  groups move. `direction`, `range`, `axes_only` and `avoid_occupied`
  cover the models that force them (Langton’s Ant, Sugarscape,
  Rebellion).

Validated in `tests/testthat/test-spatial.R` and reproduced at full size
by `models-spatial/scripts/`: Game of Life’s blinker and glider, rule 90
against Pascal’s triangle mod 2, fire percolation, Schelling,
Wolf–Sheep–Grass, Ants, Langton’s Ant against a reference
implementation, the Ising transition at *T*_(c), Daisyworld and
Rebellion.

### A count of nobody is nought

[`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
gave `NA` to an agent with no neighbours, whatever the aggregate. That
is right for [`mean()`](https://rdrr.io/r/base/mean.html), whose value
over nobody is genuinely unknown, and wrong for
[`n()`](https://dplyr.tidyverse.org/reference/context.html): the size of
a neighbourhood is never unknown. It propagated quietly – in the
Lengnick stress model a firm that lost its last worker got `n_emp = NA`,
which ate its inventory and collapsed the economy ninety months later,
and three `coalesce(n_emp, 0)` calls exist to guard it.

A rule that is exactly
[`n()`](https://dplyr.tidyverse.org/reference/context.html) now gives
`0` over an empty neighbourhood. Every other aggregate keeps `NA`, and
so does [`n()`](https://dplyr.tidyverse.org/reference/context.html)
inside a larger expression: `sum(on) / n()` over nobody is `0 / 0`, and
answering `0` there would be a different claim than the arithmetic
makes.

The wider version of this – evaluating every aggregate over no rows, so
that [`sum()`](https://rdrr.io/r/base/sum.html) is `0` and
[`any()`](https://rdrr.io/r/base/any.html) is `FALSE` by R’s own
semantics – was written, measured and backed out. A
[`sum()`](https://rdrr.io/r/base/sum.html) over a neighbourhood of one
is how a model looks up the single agent a column points at, and `NA` is
how it asks whether there is one at all: Lengnick reads
`employed ~ !is.na(income)` against
`income ~ sum(wage_f), within = .id == own_employer`, and under
empty-set semantics every household is employed and unemployment is
identically zero. The package cannot tell a count from a lookup, so only
the case that cannot be a lookup changed.

`.where` is untouched and still gives `NA`. It names one neighbour
rather than a set, and a bounded lattice edge has no cell there at all.

### Faster ticks

No model changes and no result does: the five benchmark models (simple
economy, SIR on a network, Life on a 100x100 torus, wolf-sheep on a
40x40 lattice, a sequential bank) return byte-identical results under
the same seed and run two to seventeen times faster. Four shortcuts in
the engine, each falling back to the old path whenever it cannot prove
itself equivalent:

- `abm_match(.by = )` evaluates `eligible` once over the population
  rather than once per partition, and skips a partition with nobody to
  pair before building anything for it. On a lattice most cells are such
  a partition.
- An
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  rule built only from elementwise functions
  ([`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html),
  arithmetic, comparison,
  [`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html),
  [`coalesce()`](https://dplyr.tidyverse.org/reference/coalesce.html)
  and the like) is evaluated once under a standing match rather than
  once per pair. A rule that draws, counts, indexes or aggregates keeps
  the per-pair evaluation.
- An ungrouped expression – a condition, a population-scope rule, a
  birth’s `inherit` – is evaluated with
  [`rlang::eval_tidy()`](https://rlang.r-lib.org/reference/eval_tidy.html)
  instead of through a
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  mask, which costs a hundred times more per call.
  [`n()`](https://dplyr.tidyverse.org/reference/context.html) still
  means the number of rows; an expression using another dplyr context
  helper, or returning the wrong length, goes back through
  [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).
- [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  folds [`sum()`](https://rdrr.io/r/base/sum.html),
  [`mean()`](https://rdrr.io/r/base/mean.html),
  [`any()`](https://rdrr.io/r/base/any.html),
  [`all()`](https://rdrr.io/r/base/all.html) and
  [`n()`](https://dplyr.tidyverse.org/reference/context.html) of an
  elementwise expression with
  [`rowsum()`](https://rdrr.io/r/base/rowsum.html) over the whole view
  instead of
  [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
  evaluating the aggregate once per agent. Exact for integer and logical
  input; a double [`sum()`](https://rdrr.io/r/base/sum.html) or
  [`mean()`](https://rdrr.io/r/base/mean.html) keeps
  [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html).
  The view itself now carries only the columns the rules read, and the
  neighbour table is rebuilt only when the edges change.

### Also

- [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  and
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  now skip a group whose columns the `when` condition does not
  mention-match, the way
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  already routed itself to the groups its columns exist in. Before this,
  one `abm_death(when = ... & energy < 0)` in a model whose patches have
  no `energy` was an error rather than a step that did not apply to
  patches.
- Strict single-site Ising remains out of reach:
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  processes agents one at a time but can read only its own row and the
  globals, never a neighbour. The checkerboard formulation is the
  supported one.
- [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md)
  gains `at` as a named argument, and its `n` is now optional (it has to
  be, for a grid-wired group to inherit its count). Two things follow. A
  column called `at` is no longer possible — it binds to the placement
  argument instead, though a model with no lattice then fails loudly
  rather than silently. And a missing `n` is now reported by
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  rather than by
  [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md),
  since only
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  knows whether the model has a lattice for the group to inherit from.

## tidyABM 0.0.0.9000

First working version. The package implements the grammar developed
against thirteen reference models.

- [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md),
  [`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)
  and
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  declare the world.
- [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  takes an ordered sequence of steps, dispatched by type and position,
  and validates the sequence once at construction rather than on every
  tick.
- [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  supports four pairing modes (`"random"`, `"opposite_group"`,
  `"nearest"`, `"network"`), generalised to groups of `size` where that
  is well defined. Passing an argument a mode does not use is an error.
- [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  updates agents simultaneously.
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  updates them one at a time so that writes to globals are visible
  within the step.
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  updates population-level values.
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  and
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  change the size of the population.
- [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  takes a `seed` and restores the caller’s random state. It seeds the
  run, not the model: a randomly drawn starting population also needs
  `abm_setup(seed =)`, and both are documented together.

Three points where the implementation departs from the design notes:

- The role column is `.role`, not `role`, so that it cannot collide with
  a user’s own column. Package-managed columns are all dot-prefixed
  (`.id`, `.group`, `.role`).
- `abm_birth(cost =)` takes `column ~ expression` formulas rather than
  the string `"halve"`, since which column reproduction costs is
  model-specific. `cost = resource ~ resource / 2` reproduces the
  intended behaviour.
- `abm_match(resolve = "negotiate")` needs `positions` and `limits` to
  name the bid/ask and reservation columns. There is no way to infer
  them.

`abm_match(pair = "network", from = "parent")` links a newborn to the
agent it was cloned from, which is the only way to put offspring near
their kin. It exists because Hammond and Axelrod’s ethnocentrism model
does not work without it. See
[`vignette("corrections")`](https://rayhanalirachman.github.io/tidyABM/articles/corrections.md).

`abm_birth(links =)` says how many edges a newborn gets, one by default.
One edge makes a newborn a leaf, so a population that also dies erodes
whatever network it started with: every
[`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
prunes a full degree’s worth of edges and every birth puts back a single
link. The ethnocentrism model consumed its own 4-regular graph within
twenty-five ticks that way and finished with a mean degree of 0.97 and
27% of agents joined to nobody, while still reporting a plausible
result. With `from = "parent"` the newborn takes the parent *and* a
sample of the parent’s own neighbours, which is what settling in a site
next to your parent means; with `from = "random_edge"` it is the *m*
edges per node that preferential attachment is defined with. Same model,
same seed, `links = 1` gives the run the old behaviour exactly.

`abm_birth(when =)` and `abm_death(when =)` conditions are evaluated
through the same data-masking path as
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
so [`n()`](https://dplyr.tidyverse.org/reference/context.html),
[`if_else()`](https://dplyr.tidyverse.org/reference/if_else.html) and
friends mean the same thing in a condition as in a rule.

Two open questions from the design notes are now resolved:

- [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  prunes the removed agents’ network edges by default
  (`prune_edges = TRUE`), because leaving them would let
  `abm_match(pair = "network")` draw partners that no longer exist.
- `abm_match(pair = "nearest")` is defined for pairs only.
  Nearest-neighbour groups of three or more overlap, so they cannot
  serve as the grouping for
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md).

### Steps added by the second round of models (Part 3)

Ten more models (Giant Component, Small Worlds, Fireflies, network SIR,
genetic drift, Hawks and Doves, Divide the Cake, Sex Ratio Equilibrium,
Axelrod’s cultural dissemination and PD N-Person Iterated) were ported
as a stress test. Five of them needed something the grammar did not
have:

- [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)
  and
  [`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md)
  turn a standing pairing into edges, or remove them. Until now a
  network could only grow through `abm_birth(attach_via =)`, so a graph
  process with a fixed population was inexpressible (Giant Component,
  Small Worlds).
- `abm_neighbours(col ~ aggregate)` summarises an agent’s whole network
  neighbourhood into a column. A match gives one partner. Plenty of
  models need “how many of my neighbours are infected” (Fireflies, SIR).
- `abm_match(pair = "one_of")` draws each agent a partner from the whole
  population, the way NetLogo’s `one-of other turtles` does. It is
  directional, unlike `"random"`, which partitions the eligible agents
  among themselves (Small Worlds).
- `abm_rules(..., .scope = "population")` evaluates a rule across every
  agent, ignoring the standing match. Without it, a fitness-proportional
  resampling step inherited the pair grouping and resampled within each
  pair (Hawks and Doves).
- `abm_birth(inherit =)` applies expressions to the newborn only: a
  reset age, a mutated trait, a sex drawn at birth. Evaluated in the
  parent’s row with the match standing, so `partner_*` is available and
  two-parent inheritance is a one-liner (Sex Ratio Equilibrium).

Three consistency fixes came with them:

- `abm_birth(when =)`, `abm_death(when =)` and `cost` see `partner_*`
  and `.role` when a match is standing, as
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  always has (Divide the Cake).
- A match that runs and pairs nobody now supplies `partner_*` columns
  full of `NA` instead of omitting them, so a tick where nobody meets
  anyone does not crash rules written for the ticks where they do.
- `pair = "opposite_group"` treats a population that is briefly all one
  kind as a step where nobody pairs up. Three or more distinct values is
  still an error.

### Steps added by the third round of models (Part 4)

Ten more (Granovetter’s threshold crowd, Deffuant and Hegselmann–Krause
bounded confidence, Axelrod’s norms and metanorms, Simple Birth Rates,
Team Assembly, Language Change, epiDEM Basic, the Simple Genetic
Algorithm and the Bikhchandani–Hirshleifer–Welch information cascade)
were ported as a second stress test. Three of them needed something new:

- [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  rules now also see the focal agent’s own columns, prefixed `own_`. A
  neighbourhood aggregate could previously only read the neighbours, so
  a *comparison* such as `sum(wealth > own_wealth)`, “how many of my
  neighbours are richer than me”, was inexpressible. Axelrod’s norms
  game forced it: “how many of the others punished me” weighs my own
  chance of being seen against each neighbour’s vengefulness.
- `abm_network(type = "complete")` joins every pair of agents. That is
  the well-mixed population written as a graph, and it is what lets
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  mean “over everybody else” in a model with no structure at all
  (Axelrod).
- [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)
  after a match with `size > 2` links the group as a clique rather than
  erroring. A team, a committee or a coalition is a complete subgraph
  (Team Assembly).

Four idioms came out of the round that needed no code change, and are
written up in the model notes under `models/` because none of them is
obvious: drawing a resampling index once and indexing every trait by it
(a multi-trait genome otherwise gets shuffled apart); a `parent` flag
that makes
[`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
repeatable for fertility above one; building steps and rules
programmatically with [`rep()`](https://rdrr.io/r/base/rep.html),
[`do.call()`](https://rdrr.io/r/base/do.call.html) and
[`rlang::new_formula()`](https://rlang.r-lib.org/reference/new_formula.html);
and feeding
[`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
of one run into `abm_network(type = "manual")` of the next.

`models/` documents all forty-six models with their code, results and
sources, and `models/open-items.md` lists what is still out of reach,
most of all a neighbourhood in attribute space and pairwise-consistent
randomness.

### Steps added by the fourth round of models (Part 5)

Ten more models (Virus on a Network, Watts’s global cascades, the Sznajd
model, the Naming Game, the Minority Game, Kirman’s ants, Gode &
Sunder’s zero-intelligence traders, the ultimatum game with reputation,
Hotelling’s Law and the Beer Distribution Game) were ported as a third
stress test. This round was chosen against the *Open items* list rather
than against the grammar: each model was picked because something on
that list said it could not be written.

Four of them needed something new:

- `abm_tell(col ~ expr, to =, when =, .resolve =)` writes into **another
  agent’s** row. The right-hand side is evaluated in the sender’s row
  and the value lands in the recipient’s column of that name.
  `to = "neighbours"` broadcasts along the network. `to = <expression>`
  names one recipient by `.id`, so `to = .partner` writes to a match
  partner and `to = best_bid_id` writes to whoever a global names.
  `.resolve` combines several senders addressing one recipient
  (`"last"`, `"first"`, `"sum"`, `"mean"`, `"max"`, `"min"`, or
  `"error"`). This closes three separate open items at once: no agent
  could write to another agent,
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  could read but not write, and the order book was the model the corpus
  could not reach (Sznajd, Gode & Sunder, the beer game).
- `abm_match(..., among =)` names the agents that may be *picked*, for
  the directional modes `"one_of"` and `"nearest"`. `eligible` says who
  takes part, `among` says who may be chosen, and the two only come
  apart when choosing is one-way. Without it, `pair = "nearest"` was
  unusable in a model with two agent groups, because a buyer’s nearest
  agent is another buyer (Hotelling).
- [`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)
  gained `type = "poisson"` (Erdős–Rényi, mean degree `degree`),
  `type = "scale_free"` (Barabási–Albert) and `type = "ring"` (the
  one-dimensional lattice). `"random"` remains the `degree`-regular
  graph. The degree *distribution* turns out to be part of the model
  rather than part of the setup: on a regular graph, Watts’s cascade
  never starts (cascades, Sznajd).
- Rules inside
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  now **cascade**, so the second rule sees what the first one wrote, to
  the agent’s own row and to the globals alike. This is what “one agent
  at a time” always implied, and it is what lets an agent draw a quote
  and then decide whether the quote crosses the book, in one step.
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  is unchanged and still simultaneous, so the difference between the two
  steps is now exactly the difference between the two update semantics
  (Gode & Sunder).

Two fixes came with them:

- [`n()`](https://dplyr.tidyverse.org/reference/context.html) works
  inside
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md).
  Globals were evaluated outside dplyr’s data mask while rules were
  evaluated inside it, so `sum(x) < n() / 2` worked in a rule and failed
  in a global (Minority Game).
- A rule inside
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  whose target is a global is now routed by the columns on its
  right-hand side, like any other rule. It used to be applied to every
  agent regardless, so a rule written for one group was evaluated in
  another group’s row (Gode & Sunder).

Two entries came off *Open items* with no code change at all:

- **List columns already worked.** “No set-valued agent state” had been
  the first open item for two rounds and was simply wrong:
  [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md)
  takes a list column, an
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  right-hand side may return one, `partner_<col>` carries one, and
  snapshots record one. The Naming Game holds a growing inventory of
  names per agent and the Minority Game a 2^m × S strategy table, both
  written directly. What was missing was the idiom, not the capability.
- **A push is often a pull.** NetLogo’s contagion, with every infected
  node rolling a die at every neighbour, is exactly `1 - (1 - p)^k` for
  a susceptible node with `k` infected neighbours, so
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  plus one rule says it without any outward write.
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  is for the cases where what is transmitted depends on *which* agent
  sent it.

The models reference is now a folder, `models/`, with one page per
model, an index, the grammar, the open items, the history of what each
stress test changed, the full source table, and the reproduction
scripts.

### Notes

`R CMD check` takes around nine minutes, almost all of it in
[`vignette("corrections")`](https://rayhanalirachman.github.io/tidyABM/articles/corrections.md),
which runs three full experiments. If that becomes awkward in CI,
precompute that vignette rather than shrinking the models. The
ethnocentrism result is drift-dominated below a few hundred agents and
stops being reliable.

### Known model issues, not package issues

Three of the reference models run correctly and do not reproduce the
behaviour they are known for, because the short form of each leaves out
the mechanism that produces it: El Farol needs agents that switch
between candidate predictors, ethnocentrism needs tag-conditional
strategies *and* local reproduction, and the zakah model needs a risk
process or nobody is ever poor.
[`vignette("corrections")`](https://rayhanalirachman.github.io/tidyABM/articles/corrections.md)
diagnoses and fixes all three.

### Steps added by the fourth round of models (Part 6)

Ten more models (response thresholds and the division of labour, the
garbage can model, the emergence of firms, adaptation on a rugged
landscape, imitation dynamics of vaccination, bank runs, random copying,
image scoring, deferred acceptance and predator–prey without space) were
ported as a stress test. Six of them needed something the grammar did
not have. Four did not.

- `abm_repeat(..., until =, max =)` replays a block of steps inside a
  tick until a condition holds. A tick was the only loop there was, so a
  phase that has to run to completion before the next phase starts, such
  as an epidemic that burns out before anyone reconsiders vaccinating, a
  round of proposals that continues until nobody is rejected, could once
  only be written as a fixed number of repetitions, which is either
  wrong or wasteful. `until` is evaluated the way an
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  right-hand side is and is checked after each pass, so the block always
  runs at least once. `max` is required, because a condition that never
  becomes true would hang the run. It also answers the *no early
  stopping* entry from the other end: a block wrapped in
  [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md)
  and run for one tick stops at the model’s absorbing state (models 51
  and 55).
- `abm_match(pair = "nearest", cost = <expression>)` replaces the single
  Euclidean metric with a number the chooser is minimising, evaluated
  once per (chooser, candidate) pair with the candidate’s columns under
  their own names and the chooser’s under `own_<col>`, which is the
  convention
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  already used, extended to include `.id` and `.group`. `NA` means the
  candidate is not acceptable to that chooser. `by =` is the special
  case `cost = (x - own_x)^2`. An energy deficit, a delivered price and
  a position in a preference list are not distances at all (models 48
  and 55).
- `abm_rules(..., .by = <column>)` evaluates rules once per distinct
  value of an agent column, across the whole population, and writes the
  result back to every member. It is the third grouping a rule can have,
  alongside the standing match and the whole population, and it is the
  only one the agents themselves control: an agent that writes a new
  value into the `.by` column has moved to a different group. Firms,
  households, teams and cohorts are all this shape (model 49).
- `abm_sequential(..., .order = <expression>)` processes agents in a
  named order rather than a fresh shuffle. The shuffle is right when the
  order is meant to be arbitrary and wrong when it is part of the model:
  a queue at a counter, a sequential-service constraint. The same
  bank-run model under the two orderings gives different answers, which
  is the point (model 52).
- `abm_tell(to = <list column>)` writes to a *set* of recipients rather
  than one, so a sender can address an audience that is neither its
  partner nor its network neighbourhood, such as the onlookers who
  happened to see this interaction, or the problems a choice opportunity
  has collected (models 48 and 54).
- `abm_tell(.resolve = "collect")` hands the recipient the list of
  everything it was told and lets its own rule decide what to make of
  it, which is strictly more general than any fixed collision policy and
  is the beginning of an answer to
  *[`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  resolves collisions but does not order them* (models 48 and 54).

Two fixes came with them:

- **A group of one is a group of one.** `sample(x)` reinterprets a
  length-1 numeric `x` as `seq_len(x)`, so a matching pool holding a
  single agent id silently became a pool of `.id` agents:
  `abm_match(pair = "opposite_group")` with four wolves and one sheep
  paired the sheep with all four, and `pair = "one_of"` with a single
  candidate drew partners that did not exist. Every shuffle and every
  with-replacement draw in the package now goes through helpers that do
  not have this behaviour. Found by model 56, where the populations
  routinely cross.
- **A global need not be a scalar.** The globals log assumed every
  global was a single value and wrote one row per tick. A matrix-valued
  global, whether an NK landscape or a payoff table, produced one row
  per matrix row and a tick column that repeated. Non-scalar globals are
  now stored in a list column (model 50).

[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
on an empty population is now a quiet no-op rather than an error, so a
model whose agents all die reports the extinction rather than a message
about columns no group has.

### The maintenance round (Part 7)

No new models. Seven of the nine entries on *Open items* were closed
instead, each of which had been left there by an earlier round with a
model naming the shape it wanted.

- `abm_neighbours(..., within = <condition>)` aggregates over a
  neighbourhood in **attribute space** rather than over the network,
  meaning everybody whose columns satisfy the condition, whether or not
  the model has a network. The condition is evaluated once per (focal,
  candidate) pair with the candidate’s columns under their own names and
  the focal agent’s under `own_<col>`, which is the view
  `abm_match(cost =)` minimises over. Hegselmann–Krause (model 29) is
  now a step rather than a hand-rolled O(n²)
  [`vapply()`](https://rdrr.io/r/base/lapply.html), and produces the
  same path through the run, agent for agent. An agent is inside its own
  attribute neighbourhood whenever the condition holds of it, where it
  is never inside its own network one. `within = ... & .id != own_.id`
  excludes it.
- `abm_global(..., .by = <keys or column>)` makes a global a **named
  vector** indexed by a category (a stimulus per task, a price per good,
  a queue length per counter) and evaluates the rule once per key.
  `.key` is the key being written and the global’s own name is bound to
  that key’s current value, so the update reads exactly as the scalar
  version does. An ordinary rule reads the table back with
  `price[good]`. Each key sees the whole population. Give `.by` a vector
  to declare the index (a task nobody is working on still has its
  stimulus rise) or an agent column to derive it (model 47).
- `abm_draw(name ~ expression, .each =)` is a new step that attaches a
  value to every **edge**, readable under that name inside every later
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  rule from either endpoint. Two neighbourhood passes over the same
  network used to draw independently, so a model that has to see one
  encounter from both sides could only get the payoffs to balance on
  average. `.each = "edge"` gives the pair one value between them.
  `.each = "endpoint"` gives them one each, read as `name` from an
  agent’s own side and `name_back` from the other. Axelrod’s metanorms
  (model 30) is the case, and its test is now an identity rather than a
  comparison of means.
- `abm_tell(..., .order = <expression>)` fixes the order messages are
  considered in, evaluated in the sender’s row. `"first"`, `"last"` and
  the list `"collect"` hands over were all arbitrary for the same
  reason. All three become determinate at once, so *the first person to
  reach the counter* is `.resolve = "first", .order = arrived_at`. `NA`
  sits a sender out, as in `abm_sequential(.order =)`.
- `abm_birth(..., times = <expression>)` gives a parent more than one
  offspring, from a column, a draw such as `rpois(n(), 2)`, or a number,
  replacing the flag column and repeated step that any fertility above
  one used to need. Each offspring is a row of its own before `inherit`
  is evaluated, so a mutation drawn there differs between siblings.
  `cost` is still evaluated once, in the parent’s row: reproduction is
  paid for per parent, not per child.
- `abm_run(..., record =)` says how much to keep: `"all"` (the default
  and the old behaviour), a whole number for every *n*th tick plus the
  two ends, `"final"` for the last tick only, or `"globals"` for none of
  the populations. Globals are recorded every tick whatever it says.
  Nothing about the run changes, since the same seed gives the same
  final state at every setting, but a model whose population grows now
  slows down rather than running out of memory.
- [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  is between one and two orders of magnitude faster. It was a
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  on a one-row tibble per agent per rule, plus a whole-column write per
  assignment, which made the step quadratic in the population. It now
  evaluates its rules against a plain data mask built from the agent’s
  scalars and holds the group’s columns as bare vectors for the duration
  of the loop. The bank run (model 52) at 200 depositors × 50 days went
  from 77.6 s to 1.75 s and the result is bit-identical. The order book
  (model 43), whose sequential step is twenty-six rules, is identical
  too. The semantics are unchanged: rules still cascade within an agent,
  writes to globals are still visible to the next agent, and other
  agents’ columns are still deliberately invisible.

Two fixes came with them. A value looked up out of a keyed global
(`price[good]`) arrives carrying the global’s names, and an agent column
is not a lookup table, so the names are dropped on assignment rather
than travelling through the run and into the result. And printing a step
with a qualifier (`.by`, `.order`, `.scope = "population"`) showed the
qualifier’s cli markup rather than the qualifier, because cli does not
interpolate a second time. It is formatted before it is handed over now.

Two entries stayed open on purpose. There is still no spatial primitive,
that is a different project, and `pair = "nearest"` with a `cost`
expression plus `abm_neighbours(within =)` covers the similarity-space
models. And `resolve = "negotiate"` is still one bargaining protocol. An
argument general enough to take a protocol would be an argument that
takes a function, and at that point the model may as well write the
steps, which is what model 43 does.
