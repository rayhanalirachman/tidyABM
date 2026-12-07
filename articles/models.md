# Model gallery

``` r

library(tidyABM)
```

These are the models tidyABM was designed against. Each one is here
because it demanded something the previous ones did not, so read them as
a sequence: the grammar grew to fit them, not the other way round.

## Simple economy

*Wilensky & Rand, ch. 2.* Money moves at random and inequality appears
anyway.

``` r

economy <- abm_setup(agents = abm_agents(n = 500, money = 100))

go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1))
)

result <- abm_run(economy, go, ticks = 500, seed = 1)

round(quantile(result$agents$money[result$agents$tick == 500]))
#>   0%  25%  50%  75% 100% 
#>   32   86  100  114  164
```

**What it introduced:** `role`. A transfer needs a direction, and the
two conditions in `role = list(giver = money > 0, receiver = TRUE)` say
which agent in each pair can take which side. A pair where neither can
give is dropped.

## El Farol

*Arthur, 1994, simplified.* Everyone wants to go to the bar unless it is
crowded, and their decisions are what make it crowded.

``` r

elfarol <- abm_setup(
  agents  = abm_agents(n = 100, threshold = ~runif(n, 40, 80)),
  globals = list(last_attendance = 60)
)

go <- abm_go(
  abm_rules(go_today ~ last_attendance < threshold),
  abm_global(last_attendance ~ sum(go_today))
)

result <- abm_run(elfarol, go, ticks = 20, seed = 2)

result$model$last_attendance
#>  [1]  60  45  90   0 100   0 100   0 100   0 100   0 100   0 100   0 100   0 100
#> [20]   0 100
```

**What it introduced:**
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
and the fact that matching is optional. This is the first model with no
pairing at all.

**A warning about this version.** With one shared predictor, the model
collapses into a two-cycle: attendance overshoots, everyone stays home,
attendance undershoots, everyone goes. Arthur’s result needs agents that
hold several candidate forecasts and switch to whichever has been
working. The mechanism above is the scaffolding, not the result.
[`vignette("corrections")`](https://rayhanalirachman.github.io/tidyABM/articles/corrections.md)
builds the working version.

## Prisoner’s dilemma, well mixed

Play, then copy whoever did better. Cooperation does not survive it.

``` r

pd <- abm_setup(agents = abm_agents(
  n = 100,
  strategy = ~sample(c("cooperate", "defect"), n, replace = TRUE),
  payoff = 0
))

go <- abm_go(
  abm_match(pair = "random"),
  abm_rules(payoff ~ case_when(
    strategy == "cooperate" & partner_strategy == "cooperate" ~ 3,
    strategy == "defect"    & partner_strategy == "defect"    ~ 1,
    strategy == "defect"    & partner_strategy == "cooperate" ~ 5,
    strategy == "cooperate" & partner_strategy == "defect"    ~ 0
  )),
  abm_match(pair = "random"),
  abm_rules(strategy ~ if_else(partner_payoff > payoff, partner_strategy, strategy))
)

result <- abm_run(pd, go, ticks = 100, seed = 3)

mean(result$agents$strategy[result$agents$tick == 100] == "cooperate")
#> [1] 0
```

**What it introduced:** multiple match phases in one tick. Playing and
imitating are two different pairings, written one after the other.

## Ethnocentrism

Cooperation with a cost of living, and agents that reproduce and die.

``` r

ethno <- abm_setup(agents = abm_agents(
  n = 100,
  tag      = ~sample(c("red", "blue"), n, replace = TRUE),
  strategy = ~sample(c("cooperate", "defect"), n, replace = TRUE),
  resource = 10
))

go <- abm_go(
  abm_match(pair = "random"),
  abm_rules(resource ~ case_when(
    strategy == "cooperate" & partner_strategy == "cooperate" ~ resource + 2,
    strategy == "defect"    & partner_strategy == "cooperate" ~ resource + 4,
    strategy == "cooperate" & partner_strategy == "defect"    ~ resource - 1,
    TRUE ~ resource
  ) - 1),
  abm_birth(when = resource > 20, cost = resource ~ resource / 2),
  abm_death(when = resource <= 0)
)

result <- abm_run(ethno, go, ticks = 30, seed = 4)

as.integer(table(result$agents$tick))[c(1, 11, 21, 31)]
#> [1] 100 128 104  52
```

**What it introduced:**
[`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
and
[`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md),
as two more flat steps in the sequence rather than a special population
mechanism.

**A warning about this version.** The tag does no work: strategies are
unconditional, so cooperating is simply dominated and the population
runs itself down. Hammond and Axelrod’s agents decide *separately*
whether to cooperate with their own tag and with others, and even that
is not enough without local reproduction.
[`vignette("corrections")`](https://rayhanalirachman.github.io/tidyABM/articles/corrections.md)
builds both variants and shows why the second one matters.

## Rumour mill

A three-state diffusion where the rumour burns out before everyone hears
it.

``` r

rumour <- abm_setup(agents = abm_agents(
  n = 200, state = ~c("spreader", rep("ignorant", n - 1))
))

go <- abm_go(
  abm_match(pair = "random"),
  abm_rules(state ~ case_when(
    state == "ignorant" & partner_state == "spreader" ~ "spreader",
    state == "spreader" & partner_state == "spreader" ~ "stifler",
    state == "spreader" & partner_state == "stifler"  ~ "stifler",
    TRUE ~ state
  ))
)

result <- abm_run(rumour, go, ticks = 100, seed = 5)

table(result$agents$state[result$agents$tick == 100])
#> 
#> ignorant  stifler 
#>       31      169
```

**What it introduced:** nothing new. Which was the point. Pairwise state
comparison through `partner_*` columns is self-consistent by
construction, so it needs no `role`. Transfers of a conserved quantity
need `role`. Symmetric state changes do not.

## Party

Segregation with no geography: agents move in opinion space until their
nearest neighbour is close enough.

``` r

party <- abm_setup(agents = abm_agents(n = 200, opinion = ~runif(n, 0, 1)))

go <- abm_go(
  abm_match(pair = "nearest", coords = opinion),
  abm_rules(opinion ~ if_else(.cost > 0.05, runif(1), opinion))
)

result <- abm_run(party, go, ticks = 100, seed = 6)

mean_gap <- function(x) mean(diff(sort(x)))
c(start = mean_gap(result$agents$opinion[result$agents$tick == 0]),
  end   = mean_gap(result$agents$opinion[result$agents$tick == 100]))
#>       start         end 
#> 0.005006993 0.005006993
```

**What it introduced:** `pair = "nearest"`. Note that this pairing is
*directional*, since your nearest neighbour need not have you as theirs,
so each agent gets its own `.group_id`. `runif(1)` in the rule above is
therefore drawn once per agent rather than once for the population.

## Market

One seller, two buyers, each with a private reservation price and an
opening `expected_price`. They trade at the midpoint when the buyer’s
position has caught up to the seller’s, then adjust for the next tick
depending on whether they traded.

``` r

market <- abm_setup(agents = list(
  seller = abm_agents(n = 1, limit_price = 20, expected_price = 20,
                      transacted = FALSE, deal_price = NA_real_),
  buyer  = abm_agents(n = 2, limit_price = c(40, 35), expected_price = c(30, 25),
                      transacted = FALSE, deal_price = NA_real_)
))

go <- abm_go(
  abm_rules(transacted ~ FALSE, deal_price ~ NA_real_),

  abm_match(pair = "opposite_group", sides = .group),

  abm_rules(transacted ~ if_else(.group == "seller",
                                 partner_expected_price >= expected_price,
                                 expected_price >= partner_expected_price)),
  abm_rules(deal_price ~ if_else(
    transacted, (expected_price + partner_expected_price) / 2, NA_real_)),

  abm_rules(
    expected_price ~ case_when(
      .group == "seller" &  transacted ~ expected_price + 2,
      .group == "seller" & !transacted ~ pmax(expected_price - 1, limit_price),
      .group == "buyer"  &  transacted ~ expected_price - 1,
      .group == "buyer"  & !transacted ~ pmin(expected_price + 1, limit_price)
    ),
    .scope = "population"
  )
)

result <- abm_run(market, go, ticks = 50, seed = 123)

deals <- result$agents$deal_price[result$agents$.group == "seller"]
round(c(trades = sum(!is.na(deals)),
        first  = deals[!is.na(deals)][1],
        last   = tail(deals[!is.na(deals)], 1)), 2)
#> trades  first   last 
#>   23.0   22.5   38.5
```

``` r

library(dplyr)
library(ggplot2)

result$agents |>
  filter(.group == "seller") |>
  select(tick, deal_price) |>
  ggplot(aes(x = tick, y = deal_price)) +
  geom_point() +
  theme_minimal()
```

**What it introduced:** several agent groups, rule routing by `.group`
(the column
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
writes from the list names), and `.scope = "population"`.
`opposite_group` matching pairs the two groups, and with one seller and
two buyers it forms one pair per tick, so one buyer sits out, and a rule
after the match touches only the matched pair, so the idle buyer keeps
the `FALSE` and `NA` from the first step. Clearing `transacted` and
`deal_price` there keeps a no-trade tick reading as `NA` rather than
stale. `deal_price` is its own step so that it reads the `transacted`
the step before it wrote. The price step needs `.scope = "population"`
because the match is still standing: by default
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
would touch only the matched pair, freezing the idle buyer’s
`expected_price` until it is paired again; `"population"` runs the step
over every agent, so the waiting buyer keeps bidding up toward its
`limit_price`. The seller’s `+2` against the buyers’ `-1` is the rest of
the model: a seller that never lacks a counterparty gives ground more
slowly than it takes it, and the deal price climbs.

## Voter model

Opinions spread along fixed connections rather than through the whole
population.

``` r

voter <- abm_setup(
  agents  = abm_agents(n = 100, opinion = ~sample(c(0, 1), n, replace = TRUE)),
  network = abm_network(type = "random", degree = 4)
)

go <- abm_go(
  abm_match(pair = "network"),
  abm_rules(opinion ~ partner_opinion)
)

result <- abm_run(voter, go, ticks = 200, seed = 8)

round(c(start = mean(result$agents$opinion[result$agents$tick == 0]),
        end   = mean(result$agents$opinion[result$agents$tick == 200])), 2)
#> start   end 
#>  0.54  0.54
```

**What it introduced:**
[`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)
and `pair = "network"`. The network is a separate edge list stored
alongside the agent tibble, not a list-column on it.

## Public goods game

Groups of four, a pot that grows and is split evenly whoever paid in.

``` r

pgg <- abm_setup(agents = abm_agents(
  n = 100, contribution = ~sample(c(0, 1), n, replace = TRUE), payoff = 0
))

go <- abm_go(
  abm_match(pair = "random", size = 4),
  abm_rules(payoff ~ sum(contribution) * 2 / 4)
)

result <- abm_run(pgg, go, ticks = 20, seed = 9)

table(result$agents$payoff[result$agents$tick == 20])
#> 
#>   0 0.5   1 1.5 
#>  20  28  24  28
```

**What it introduced:** `size`, generalising pairs to groups. Rules
reuse dplyr’s grouped-mutate semantics rather than adding
group-aggregate functions of their own, so `sum(contribution)` just
means what you would expect.

## Iterated prisoner’s dilemma

Same game, same partner every round, tit for tat. Cooperation survives.

``` r

ipd <- abm_setup(
  agents  = abm_agents(n = 100, move = "cooperate", payoff = 0),
  network = abm_network(type = "random", degree = 1)
)

go <- abm_go(
  abm_match(pair = "network"),
  abm_rules(payoff ~ case_when(
    move == "cooperate" & partner_move == "cooperate" ~ 3,
    move == "defect"    & partner_move == "defect"    ~ 1,
    move == "defect"    & partner_move == "cooperate" ~ 5,
    move == "cooperate" & partner_move == "defect"    ~ 0
  )),
  abm_rules(move ~ partner_move)
)

result <- abm_run(ipd, go, ticks = 50, seed = 10)

table(result$agents$move[result$agents$tick == 50])
#> 
#> cooperate 
#>       100
```

**What it introduced:** nothing. It is a composition of
`abm_network(degree = 1)` for fixed partnerships and the `partner_*`
convention, which already carries a partner’s previous move forward.
Memory of one round comes free. Anything longer needs an explicit
column.

## Preferential attachment

*Wilensky & Rand, ch. 5.* The network grows, and hubs appear.

``` r

pa <- abm_setup(
  agents  = abm_agents(n = 2),
  network = abm_network(type = "manual", edges = data.frame(from = 1, to = 2))
)

go <- abm_go(
  abm_birth(n = 1, attach = "random_edge")
)

result <- abm_run(pa, go, ticks = 300, seed = 11)

deg <- table(c(abm_edges(result)$from, abm_edges(result)$to))
c(max_degree = max(deg), median_degree = median(deg))
#>    max_degree median_degree 
#>            42             1
```

**What it introduced:** the only way the network changes during a run.
One edge per new node here; `abm_birth(links = m)` gives the general
form, *m* edges per node, each drawn degree-proportionally.
`attach = "random_edge"` reuses NetLogo’s trick. Pick an edge uniformly,
then one of its endpoints, and selection comes out degree-proportional
without anyone storing a degree.

## Bank reserves

*Wilensky, NetLogo Sample Models.* A bank can only lend what it has, and
whoever asks first gets it.

``` r

bankres <- abm_setup(
  agents  = abm_agents(n = 100, wallet = ~runif(n, 0, 50), savings = 0, loan = 0,
                       draw = 0),
  globals = list(bank_deposits = 0, bank_loans = 0, bank_reserves = 0,
                 reserve_ratio = 0.1)
)

go <- abm_go(
  abm_match(pair = "random", role = list(giver = TRUE, receiver = TRUE)),
  abm_rules(gift ~ sample(c(0, 2, 5), 1)),
  abm_rules(wallet ~ if_else(.role == "giver", wallet - gift, wallet + partner_gift)),
  abm_rules(
    savings ~ if_else(wallet > 0, savings + wallet, savings - pmin(savings, abs(wallet))),
    wallet  ~ if_else(wallet > 0, 0, wallet + pmin(savings, abs(wallet)))
  ),
  abm_global(bank_deposits ~ sum(savings)),
  abm_sequential(
    draw          ~ if_else(wallet < 0 & bank_reserves > 0,
                            pmin(-wallet, bank_reserves), 0),
    loan          ~ loan + draw,
    wallet        ~ wallet + draw,
    bank_reserves ~ bank_reserves - draw
  ),
  abm_global(bank_loans    ~ sum(loan)),
  abm_global(bank_reserves ~ bank_deposits * reserve_ratio - bank_loans)
)

result <- abm_run(bankres, go, ticks = 100, seed = 13)

round(tail(result$model, 3), 2)
#> # A tibble: 3 × 5
#>    tick bank_deposits bank_loans bank_reserves reserve_ratio
#>   <dbl>         <dbl>      <dbl>         <dbl>         <dbl>
#> 1    98         3118        312.         -0.35           0.1
#> 2    99         3127        312.          0.55           0.1
#> 3   100         3154.       313.          2.65           0.1
```

**What it introduced:**
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md).
Every earlier model works fine with simultaneous updates, because a
shared pool that is only ever *divided* (the public goods pot) gives the
same answer either way. Lendable reserves are different: they are
*depleted*, so the first borrower has to change what the second one
sees. The step is scoped narrowly to that case: during the loop a rule
reads and writes its own agent’s columns and any global, and nothing
else.

Note that the last
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
rule writes to a global. That is what makes the depletion visible to the
next agent. Without it the reserve would only be recomputed at the end
of the tick and every agent would borrow against the same balance.

The first rule is doing something too. Rules inside
[`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
cascade, each one seeing what the rule above it wrote, so the amount
actually drawn is worked out once, into `draw`, and the three rules that
move money all refer to it. Writing the condition out three times would
not work: the second rule brings `wallet` back to zero, and the third
would then find nothing left to test.

## How closely the models reproduce

The full corpus, with a page per model, is in
[`models/`](https://github.com/rayhanalirachman/tidyABM/blob/main/models/README.md).
Several of its validations are quantitative rather than qualitative:

- Hawks and Doves matches the analytic evolutionarily stable frequency
  `V/C` to three decimals across a twelve-fold range of the cost
  parameter.
- The information cascade matches `p² / (p² + (1-p)²)` at five values of
  the signal accuracy.
- Deffuant’s cluster count matches `floor(1/(2d))` at six values of the
  threshold.
- Watts’s cascade window comes out at its closed-form boundaries on both
  ends.
- The Minority Game reproduces the σ²/α curve, with its minimum at the
  reported critical value.
- The Naming Game’s two scaling exponents land at 1.45 and 1.39, against
  a reported 3/2.
- Division of labour settles at δ/α to two decimals whatever the
  thresholds are.
- The neutral model’s variant counts land on the Ewens sampling formula
  across two orders of magnitude in the innovation rate.
- Deferred acceptance reproduces Pittel’s `ln n` and `n / ln n` at n =
  200.
