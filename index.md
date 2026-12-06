# tidyABM

Agent-based models, written as a specification rather than a loop.

tidyABM keeps NetLogo’s `setup` / `go` division but replaces the
imperative `ask turtles` body with an ordered sequence of typed steps.
Agents live in a tibble, rules are dplyr-style formulas, and the output
is tidy data.

## Installation

``` r

# prebuilt binaries, no Rust toolchain needed
install.packages("tidyABM", repos = c("https://rayhanalirachman.r-universe.dev",
                                       "https://cloud.r-project.org"))
```

Or from GitHub source:

``` r

# install.packages("pak")
pak::pak("rayhanalirachman/tidyABM")
```

Building from GitHub source needs Rust (cargo, rustc \>= 1.81).

## Three parts

Every tidyABM model is the same three functions, written as three
statements:

| part | function | what it holds |
|----|----|----|
| 1\. the world | [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md) | the agents, space, network, relations, and globals |
| 2\. the tick | [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md) | the ordered steps replayed once per tick |
| 3\. the run | [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md) | the two above, plus `ticks`, `until`, `seed` and `record` |

``` r

world  <- abm_setup(...)                                # 1
go     <- abm_go(...)                                   # 2
result <- abm_run(world, go, ticks = ..., seed = ...)   # 3
```

[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
and
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
return objects, not arguments. Build each on its own line and you can
print it, check what it holds, and reuse it: one go block run against
several worlds, or one world run through several go blocks.

Everything else in the grammar sits inside one of the three. You hand
[`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md)
and
[`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)
to
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md).
Every other `abm_*()` function is a step inside
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md).

## A whole model

Wilensky and Rand’s *Simple Economy*: 500 agents start with \$100 each,
and every tick anyone with money gives \$1 to someone else. Nobody is
doing anything clever, and inequality shows up anyway: the starting
spike spreads, and run far enough past the thousand ticks below it
relaxes into an exponential.

``` r

library(tidyABM)

# 1. the world
economy <- abm_setup(agents = abm_agents(n = 500, money = 100))

# 2. the tick
go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1))
)

# 3. the run
result <- abm_run(economy, go, ticks = 1000, seed = 1)
result
#> <abm_result> 1000 ticks, 500 distinct agents
#> 
#> $agents
#> # A tibble: 500,500 x 4
#>     tick   .id .group money
#>    <int> <int> <chr>  <dbl>
#>  1     0     1 agents   100
#>  2     0     2 agents   100
#>  ...
#> 
#> $model
#> # A tibble: 1,001 x 1
#>     tick
#>    <int>
#>  1     0
#>  2     1
#>  ...
```

A result holds two plain tibbles, so the analysis is ordinary dplyr and
ggplot2: `result$agents` has one row per agent per tick, and
`result$model` one row per tick with every global and measure. The
network and relations at the end of the run are read with
[`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
and
[`abm_relations()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relations.md).

The rest of this page is the map.
[`vignette("tidyABM")`](https://rayhanalirachman.github.io/tidyABM/articles/tidyABM.html)
is the walkthrough, and works the same example line by line.
[`vignette("grammar")`](https://rayhanalirachman.github.io/tidyABM/articles/grammar.html)
is the cheat sheet: every step, every special name a rule can use, and
the five things that trip people up, on one page.

## The grammar

[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
declares the world, out of specifications and a list:

| argument | built with | what it declares |
|----|----|----|
| `agents =` | [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md) / [`abm_grid()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_grid.md) | how many agents, and what columns they start with |
| `space =` | [`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md) | spatial geometry: discrete 1-D/2-D grids or continuous boxes |
| `network =` | [`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md) | a persistent undirected graph between agents |
| `relations =` | [`abm_relation()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relation.md) | directed, valued tables of agent pairs: state that belongs to two agents together |
| `globals =` | a plain [`list()`](https://rdrr.io/r/base/list.html) | values (or tick-0 `~expr` formulas) the whole population can read |

[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
declares what happens each tick, as a sequence of steps dispatched by
type and position rather than by argument name. Plain lists of steps
passed into
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
are spliced automatically. There are fourteen steps, in seven groups.
The [reference
index](https://rayhanalirachman.github.io/tidyABM/reference/index.html)
uses the same groups, in the same order, which is the order a tick works
through them.

**1. Interaction and matching.** Who interacts with whom this tick. It
comes first, because everything below reads the pairing it leaves
standing — or pass child steps directly inside `abm_match(..., <steps>)`
to scope the match to those steps alone.

| step | what it does |
|----|----|
| [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md) | decides who interacts with whom this tick |

**2. Updating agents.** All five write a value somewhere, and the only
thing separating them is *whose row* gets written. They are listed by
reach: the agent itself, the agent itself in an order you control, its
neighbourhood, one other agent, everybody.

| step | what it does |
|----|----|
| [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md) | updates agent columns, all agents simultaneously (with optional `when =`) |
| [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md) | updates them one at a time, in shuffled order or `.order` (with `when =`, `.scope =`) |
| [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md) | summarises each agent’s neighbourhood, over `space`/`network` (`via =`) or `within =` (with `.default =`) |
| [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md) | writes a value into *another* agent’s row (with `.resolve = "add"`, `"sum"`, etc.) |
| [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md) | updates a value shared by the whole population, or a table of them indexed by a category |

**3. Movement.** Where agents sit in space.

| step | what it does |
|----|----|
| [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md) | moves mobile agents across a grid (`random_neighbour`, `random_empty`, `uphill()`, `range =`) or continuous space ([`offset()`](https://rdrr.io/r/stats/offset.html), `forward()`), with optional `when =` |

**4. Network topology.** What is connected to what.

| step | what it does |
|----|----|
| [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md) | adds an edge between matched agents, or with `via =` a pair of a relation |
| [`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md) | removes one |

**5. Edge data.** A value carried by edges that already exist. The
topology is left alone, which is why this is not part of the group
above.

| step | what it does |
|----|----|
| [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md) | attaches a value to every edge, readable from both ends |
| [`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md) | updates the values on every pair of a relation at once (with `when =`); a rule under a match writes one pair as `R_v ~ expr` |

**6. Demographics.** The only steps that change how many agents there
are.

| step | what it does |
|----|----|
| [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md) | adds agents, one or `times` many (with `attach = "parent" | "random_edge" | "neighbour"` and `group =`) |
| [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md) | removes them |

**7. Control flow.** Replaying a block of the steps above inside a
single tick.

| step | what it does |
|----|----|
| [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md) | replays a block of steps until a condition holds |

So a two-phase model (play, then imitate) is written flat and in order:

``` r

go <- abm_go(
  abm_match(pair = "random"),
  abm_rules(payoff ~ case_when(...)),
  abm_match(pair = "random"),
  abm_rules(strategy ~ if_else(partner_payoff > payoff, partner_strategy, strategy))
)
```

The sequence is checked when
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
is called, not on every tick. Once, and then never again.

## What the matching modes give you

After `abm_match(pair = ..., size = 2)` every rule can see
`partner_<col>` for each of the partner’s columns, and `.partner`, the
partner’s `.id` (`NA` for an agent the match left out). With `size > 2`
rules are grouped instead, so `sum(contribution)` inside a rule means
“sum across this agent’s group”. A rule can also be grouped by an
ordinary agent column with `.by =`, which is how a firm, a household or
a team becomes a thing the model can add up.

| mode | partner is… |  |
|----|----|----|
| `"random"` | drawn from a fresh random partition of the population | mutual |
| `"opposite_group"` | from the other side of a two-valued split | mutual |
| `"one_of"` | drawn from the whole population (NetLogo’s `one-of other turtles`) | directional |
| `"nearest"` | the closest agent in the space you name, or the one that minimises a `cost` you write | directional |
| `"network"` | one of the agent’s neighbours in the model network | directional |

*Mutual* modes partition the eligible agents, so being matched is
symmetric. *Directional* modes give each agent a partner of its own, and
your partner need not have picked you.

Which one you want is rarely a matter of taste. A mutual mode guarantees
exclusion, so two wolves cannot eat the same sheep. A directional one
gives you no such promise. Where matching stands in for a rate rather
than a rule, the mode *is* the model.

## Reproducibility

`abm_run(..., seed =)` sets the seed for the whole run and restores your
session’s random state afterwards, so a model is reproducible without
you having to arrange it. It seeds the *run*, not the world: a starting
column drawn at random (`x = ~runif(n)`) was drawn when
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
was called, so such a model also wants `abm_setup(..., seed =)`. One
seed fixes who the agents are, the other what happens to them.

`abm_run(..., record =)` controls how much of that to keep: every tick,
every *n*th tick, only the last one, or none of the populations at all.
`result$model` is kept every tick whatever you pass. A fixed population
can ignore the argument. A growing one can’t, because keeping every
agent of every tick is what turns a slow run into one the kernel stops.

## Many runs

An experiment is the same third statement with two more arguments.
`params` overrides the model’s globals, one run per value and every
combination of several; `reps` repeats each of those.

``` r

result <- abm_run(economy, go, ticks = 500, seed = 1,
                  params = list(step = c(1, 5, 10)),
                  reps   = 20)
```

Sixty runs, stacked into one result with `.run`, `.rep` and a `step`
column in front of the ordinary ones in both tables. A single run has no
`.run` or `.rep`. One seed covers the whole thing, a seed per run being
derived from it, so an experiment reproduces at once rather than run by
run.

A parameter is a global, and every run builds its world again with it.
To sweep `n`, `degree` or `dims`, make it a global and name it in the
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
call (`abm_agents(n = N)`). Without `abm_setup(seed =)` each run draws
its own starting columns and random network.
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
also accepts `until = ~expr` to stop early once a population/global
condition is reached.

`measures` is how you get numbers out of sixty runs without keeping
sixty populations. Each one is a one-sided formula evaluated over the
whole population once per tick:

``` r

result <- abm_run(economy, go, ticks = 500, seed = 1, reps = 20,
                  record   = "globals",
                  measures = list(gini = ~gini(money), broke = ~mean(money == 0)))

result$model
#> # A tibble: 10,020 x 5
#>    .run  .rep  tick   gini broke
```

A measure is an observation, not model state, and that is not a cosmetic
distinction: writing the same summary with
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
would put it where every rule in the model can read it. A measure goes
to its column of `result$model` and nowhere else.

## Status

Experimental. The API is shaped by what porting models turns up, and it
is still moving. Build on it now and expect to edit that code later.

Fifty-four models are implemented and documented in
[`models/`](https://github.com/rayhanalirachman/tidyABM/blob/main/models/README.md),
each on its own page with its code, the result it reproduces and its
source: thirteen the grammar was designed against, two of those rebuilt
because the short version does not show what the model is known for, and
four rounds of ten ported as stress tests.

Every feature in the package that is not in the founding thirteen exists
because one of those forty models asked for it:
[`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md),
[`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md),
[`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md),
[`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md),
[`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md),
the `one_of` pairing mode, `among =`, `cost =`, `within =`, `.by =`,
`.order =`, `times =`, `record =`, `.scope = "population"`, clique
linking, the Poisson and scale-free and ring networks, and the cascading
semantics of
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md).
[`models/what-changed.md`](https://github.com/rayhanalirachman/tidyABM/blob/main/models/what-changed.md)
is the history.
[`models/open-items.md`](https://github.com/rayhanalirachman/tidyABM/blob/main/models/open-items.md)
is what is still out of reach, and is currently empty.

Several of the validations are quantitative rather than qualitative.
Hawks and Doves matches the analytic evolutionarily stable frequency
`V/C` to three decimals across a twelve-fold range of the cost
parameter. The information cascade matches `p² / (p² + (1-p)²)` at five
values of the signal accuracy, and Deffuant’s cluster count matches
`floor(1/(2d))` at six values of the threshold. Watts’s cascade window
comes out at its closed-form boundaries on both ends. The Minority Game
reproduces the σ²/α curve with its minimum at the reported critical
value, and the Naming Game’s two scaling exponents land at 1.45 and 1.39
against a reported 3/2.

The fourth round added three more. Division of labour settles at δ/α to
two decimals whatever the thresholds are. The neutral model’s variant
counts land on the Ewens sampling formula across two orders of magnitude
in the innovation rate. Deferred acceptance reproduces Pittel’s `ln n`
and `n / ln n` on the nose at n = 200, which for a model this simple
still surprises me.

See
[`vignette("tidyABM")`](https://rayhanalirachman.github.io/tidyABM/articles/tidyABM.html)
to get started,
[`vignette("grammar")`](https://rayhanalirachman.github.io/tidyABM/articles/grammar.html)
for the one-page cheat sheet,
[`vignette("models")`](https://rayhanalirachman.github.io/tidyABM/articles/models.html)
for a tour of the grammar, and
[`vignette("corrections")`](https://rayhanalirachman.github.io/tidyABM/articles/corrections.html)
for the three models whose short form runs but is wrong.
