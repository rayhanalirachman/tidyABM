# Update agent columns

`abm_rules()` is the step that changes agents. Every rule is a two-sided
formula: the left-hand side names the column to write, the right-hand
side is an expression evaluated against the agent tibble, exactly as it
would be inside
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html).

## Usage

``` r
abm_rules(
  ...,
  when = NULL,
  who = NULL,
  .scope = c("match", "population"),
  .by = NULL
)
```

## Arguments

- ...:

  One or more `column ~ expression` rules. The expression can use any
  column of the agent tibble, any global, any `partner_<col>` produced
  by a preceding
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md),
  `.role`, and anything visible where the rule was written.

- when:

  Optional row-level filter condition evaluated before the rules. Rows
  where `when` is `FALSE` or `NA` are left unchanged, and
  [`n()`](https://dplyr.tidyverse.org/reference/context.html) reflects
  the filtered subset.

- who:

  Optional names of the agent groups the step is for, as strings:
  `who = "firms"` is short for `when = .group == "firms"`. With `when`
  too, both must hold.

- .scope:

  `"match"` (the default) evaluates the rules within whatever grouping
  the preceding
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  produced. `"population"` ignores it and evaluates across all agents,
  so aggregates like [`sum()`](https://rdrr.io/r/base/sum.html) and
  draws like `sample(x, n())` see everybody.

- .by:

  A column naming a partition of the agents, a firm, a household, a
  team, a cohort. The rules are evaluated once per distinct value,
  across the whole population, so `sum(effort)` means "the total effort
  of my firm" and the answer is written back to every member of it. This
  is the third grouping a rule can have, alongside the standing match
  and the whole population, and it is the only one the *agents
  themselves* can change: an agent that writes a new value into the
  `.by` column has moved to a different group. Cannot be combined with
  `.scope = "population"`.

## Value

An `abm_rules` step object.

## Details

All rules in a single `abm_rules()` call are evaluated
**simultaneously**, against the state at the start of the step. So in
`abm_rules(a ~ b, b ~ a)` both sides see the old values, this is the
synchronous update that agent-based models normally assume, and it is
the one place where `abm_rules()` deliberately departs from `mutate()`'s
sequential semantics. Write two `abm_rules()` calls if you want one rule
to see the other's result.

In a model with several agent groups, a rule is applied to a group only
if every agent column it mentions exists in that group. That is how the
market example routes `offer ~ ...` to buyers and `ask ~ ...` to sellers
without any explicit test on agent type. `who = "firms"` names the group
outright. A rule that fits no group is an error when the run starts.

With no match standing, a rule is evaluated over a whole group at once,
not agent by agent, so `runif(1)` is *one* draw that every agent shares.
Write `runif(n())` for a draw each.

While a match is standing, rules are evaluated group by group, per pair,
per group, or per agent depending on the pairing mode. That is usually
what you want, and it is what makes `sample(x, 1)` mean "once per pair".
Occasionally a step in the middle of a tick is about the whole
population instead, drawing the next generation from this one, say, and
`.scope = "population"` evaluates it against every agent at once,
ignoring the standing match.

A match stands until the next one or until the tick ends, and it decides
*who is written* as well as how the rules are grouped: an agent the
match left out keeps the value it had, silently. If a standing match
paired *nobody*, an `abm_rules()` step with `.scope = "match"` (the
default) writes nobody either, consistent with partial matches and
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md).
When a rule sits after a match and is meant for everybody, pass
`.scope = "population"` (or scope the match to its own child steps with
`abm_match(..., <steps>)`).

Inside a rule,
[`n()`](https://dplyr.tidyverse.org/reference/context.html) is the
number of agents the rule is being evaluated over: the pair, the group,
the `.by` partition, the `when =` subset, or the whole population. The
bare [`n()`](https://dplyr.tidyverse.org/reference/context.html) and
[`dplyr::n()`](https://dplyr.tidyverse.org/reference/context.html) mean
the same thing. Every rule also sees `.tick` (read-only integer tick
number), `cell_<col>` (read-only columns of the patch a mobile agent
stands on), and `.cost` after `abm_match(pair = "nearest", size = 2)`.

Under a pairing of two, a rule also sees the pair's
[`abm_relation()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relation.md)
values, `R_<col>` for `(me -> .partner)` and `R_<col>_back` for the
reverse row, and a rule whose *target* is one of those writes the pair
rather than an agent column:
`sellers_unmet ~ sellers_unmet + (demand - got)` records a shortfall on
the pair it happened to. The pair must exist – creating it is
[`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)'s
job – and an agent with no partner this step is skipped, as a
`partner_<col>` write is. Not available with `.by`.

## See also

[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md),
which lists every step and fixes the order they run in.

Other agent update steps:
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
[`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md),
[`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md),
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md),
[`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)

## Examples

``` r
abm_rules(money ~ ifelse(.role == "giver", money - 1, money + 1))
#> <abm_rules> 1 rule
#> • `money ~ ifelse(.role == "giver", money - 1, money + 1)`
abm_rules(opinion ~ partner_opinion)
#> <abm_rules> 1 rule
#> • `opinion ~ partner_opinion`

# the next generation, drawn from this one in proportion to fitness
abm_rules(strategy ~ sample(strategy, n(), replace = TRUE, prob = fitness),
          .scope = "population")
#> <abm_rules> 1 rule (population scope)
#> • `strategy ~ sample(strategy, n(), replace = TRUE, prob = fitness)`

# every member of a firm is paid an equal share of what the firm produces
abm_rules(pay ~ output(sum(effort)) / n(), .by = firm)
#> <abm_rules> 1 rule (by firm)
#> • `pay ~ output(sum(effort))/n()`
```
