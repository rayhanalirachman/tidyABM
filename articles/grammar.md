# The grammar on one page

A cheat sheet. Every name the grammar uses, what it means, and the five
things that trip people up.
[`vignette("tidyABM")`](https://rayhanalirachman.github.io/tidyABM/articles/tidyABM.md)
is the walkthrough.

## Three statements

``` r

world  <- abm_setup(agents  = abm_agents(n = 100, money = 100),   # 1. who
                    space   = abm_space(type = "grid", dims = c(20, 20)),
                    network = abm_network(type = "regular", degree = 4),
                    globals = list(price = 1, total = ~sum(money)), seed = 1)
go     <- abm_go(abm_match(...), abm_rules(...), ...)             # 2. what happens each tick
result <- abm_run(world, go, ticks = 100, until = ~all(money > 0), seed = 1)  # 3. run it
```

[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
builds the world,
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
lists the tick’s steps in order (plain lists of steps are spliced
automatically), and
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
replays them. Nothing else is called at top level:
[`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md),
[`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md),
[`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md),
[`abm_grid()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_grid.md)
and
[`abm_relation()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relation.md)
are *specifications* handed to
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
and every other `abm_*()` function is a *step* handed to
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md).

## Declaring the world

| write | meaning |
|----|----|
| `abm_agents(n = 100, money = 100)` | 100 agents; a plain value is recycled |
| `abm_agents(n = 100, x = ~runif(n))` | a one-sided formula, evaluated once, sees `n` (or [`n()`](https://dplyr.tidyverse.org/reference/context.html)), earlier columns and plain `globals` |
| `abm_agents(n = 50, at = "unique")` | grid placement on distinct cells; `at = list(x = ~..., y = ~...)` in 2-D continuous space |
| `list(buyers = abm_agents(...), sellers = abm_agents(...))` | several kinds; each row carries its kind in `.group` |
| `abm_space(type = "grid", dims = c(40, 40), on = "patches")` | 1-D or 2-D discrete grid (omit `on` with explicit `n` for a patchless grid) |
| `abm_space(type = "continuous", dims = c(100, 100), torus = c(TRUE, FALSE))` | continuous 1-D or 2-D coordinate box `[0, dims)` |
| `abm_grid(dims = c(40, 40), alive = ~runif(n) < 0.3)` | patches plus their grid space, in one call |
| `abm_network(type = "regular", degree = 4)` | a fixed undirected graph; also `"poisson"`, `"scale_free"`, `"ring"`, `"complete"`, `"manual"`, `"empty"` (`on =` for multi-group) |
| `globals = list(price = 1, total = ~sum(money))` | values (or tick-0 formulas) every rule can read; plain values are readable in setup formulas too; [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md) writes them |
| `relations = list(owes = abm_relation(edges, amount = 0))` | a directed, valued table of agent pairs |

## The steps, in the order a tick uses them

| step | one line | key arguments |
|----|----|----|
| `abm_match(pair =, ...)` | who meets whom this tick (optional child steps in `...` scope the match) | `"random"`, `"one_of"`, `"opposite_group"`, `"nearest"`, `"network"`; `size`, `sides`, `coords`, `role`, `eligible`, `among`, `weight`, `cost`, `who`, `.by` |
| `abm_rules(col ~ expr)` | update agent columns, all at once | `when`, `who = "firms"`, `.scope = "population"`, `.by = firm` |
| `abm_sequential(col ~ expr)` | update agents one at a time; later agents see earlier writes | `when`, `who`, `.order = place`, `.scope = "population"` |
| `abm_neighbours(col ~ aggregate)` | summarise the agents around each agent | `within = <condition>`, `.where = "north"`, `.default = 0`, `via = "space" \| "network"` |
| `abm_tell(col ~ expr, to =)` | write into *another* agent’s row | `to = .partner`, `to = "neighbours"`, `to = .cell`, `when`, `who`, `.resolve = "add" \| "sum" \| ...`, `.order`, `via` |
| `abm_global(name ~ aggregate)` | update a shared value | `.by = task` for a table of them |
| `abm_move(to =)` | move an agent in grid or continuous space | `"random_neighbour"`, `"random_empty"`, `"random_cell"`, `uphill(expr)`, `offset(dx, dy)`, `forward(by, heading)`, `along`, `who`, `when`, `direction`, `range`, `axes_only`, `avoid_occupied` |
| [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md) / [`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md) | add or remove edges between matched agents | `when`; `via = "R"` for a relation |
| `abm_draw(name ~ expr)` | attach a fresh value to every edge | `.each = "endpoint"`, `via = "space" \| "network"` |
| `abm_pairs(via = "R", v ~ expr)` | update every pair of a relation | `when` |
| `abm_birth(when =)` | clone agents | `times`, `cost`, `inherit`, `attach = "parent" \| "random_edge" \| "neighbour"`, `links`; or `n =, group =` for strangers |
| `abm_death(when =)` | remove agents | `who`, `prune_edges` |
| `abm_repeat(..., until =, max =)` | replay a block inside the tick |  |

A bare
[`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
stands until the next match or the end of the tick; two bare matches in
a row, or a tick ending on one, is an error at
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
time. Passing child steps inside `abm_match(..., <steps>)` scopes the
match to those steps and restores any outer match on exit.

## Names a rule can use

| name | where | meaning |
|----|----|----|
| `money`, `state`, … | everywhere | the agent’s own columns |
| `price` | everywhere | a global, by its name |
| [`n()`](https://dplyr.tidyverse.org/reference/context.html) | everywhere | how many agents the rule is evaluated over: the pair, the group, the `when =` subset, the partition, or everybody. (In setup formulas, both `n` and [`n()`](https://dplyr.tidyverse.org/reference/context.html) work.) |
| `.id`, `.group`, `.tick` | everywhere | who the agent is, which kind, and the current tick (`0L` at setup, `1L..ticks` during ticks); read-only |
| `partner_<col>` | after a match of pairs | the partner’s column |
| `.partner` | after a match | the partner’s `.id`; `NA` when the agent was left out |
| `.role` | after a match with `role =` | which role the agent was given |
| `.cost` | after `pair = "nearest"` (`size = 2`) | the winning `cost =` value or Euclidean distance (`NA_real_` when unmatched) |
| `own_<col>` | `within =`, `cost =`, `among =`, `weight =`, `uphill()` | the *focal* agent’s column, while the candidate’s columns keep their names |
| `.dist` | `within =`, `among =`, `cost =`, `weight =`, `uphill()`/`downhill()` on a space | torus-aware Euclidean distance between focal and candidate (`.dist <= r` uses cell bucketing) |
| `.cell`, `.x`, `.y` | on a space | where the agent stands; `.x` / `.y` are read-only ([`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md) updates them) |
| `cell_<col>` | mobile agents on a grid with patches | read-only columns of the patch the agent stands on (writes still go through `abm_tell(..., to = .cell)`) |
| `.key` | `abm_global(.by =)` | the key being written |
| `<edge value>` | [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md) after [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md) | the value drawn on the edge; `<name>_back` from the other end |
| `.R`, `R_v`, `R_v_back` | wherever a pair is in view | whether the pair exists in relation `R`, and its value `v` each way |
| `from_<col>`, `to_<col>` | [`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md) | the two agents of the pair |

Package-managed columns are dot-prefixed (`cell_` is also reserved);
yours never are.

## Five things that trip people up

1.  **Conditions and expressions are unquoted.** `eligible = money > 0`,
    not `"money > 0"`. Only a mode or a name is a string:
    `pair = "random"`, `to = "neighbours"`, `via = "owes"`.
2.  **[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
    is simultaneous.** Every rule in one call reads the state at the
    start of the step, so `abm_rules(a ~ b, b ~ a)` swaps. To let a rule
    see another’s result, use two calls, or
    [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md).
3.  **A match decides who is written.** After a match, a rule runs only
    for the agents that were paired (and if the match paired *nobody*,
    nobody is written); the rest keep their values. For a rule meant for
    everyone, say `.scope = "population"`, or wrap the matched steps in
    a scoped `abm_match(..., <steps>)` block so the match ends
    automatically.
4.  **Two seeds — and replicates of a stochastic world.**
    `abm_setup(seed =)` pins who the agents are (any `~runif(n)`
    column); `abm_run(seed =)` fixes what happens to them, and who they
    are too when setup has no seed. `abm_run(..., reps = k)` builds the
    world again for every replicate: with a setup seed all `k` start
    from the same population, without one each draws its own starting
    columns and random network.
5.  **A parameter is a global.**
    `abm_run(params = list(price = c(1, 2)))` builds each run’s world
    with that value in the globals, so setup formulas follow it. To
    sweep `n`, `degree` or `dims`, make it a global and name it in the
    [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
    call: `abm_agents(n = N)` with `globals = list(N = 100)`.

## Reading the result

``` r

result$agents               # one row per agent per tick; tick 0 is the start
result$model                # one row per tick: globals and `measures =`
abm_edges(result)           # the network at the end
abm_relations(result)       # the relations at the end
abm_odd(world, go, ticks)   # an ODD protocol skeleton read off the model
```

Under `params =` or `reps =`, every table carries `.run`, `.rep` and one
column per parameter in front.
