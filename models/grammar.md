# The grammar

A tidyABM model is three parts, written as three statements:

```r
world  <- abm_setup(...)                                # 1. who is in the model
go     <- abm_go(...)                                   # 2. what happens each tick
result <- abm_run(world, go, ticks = ..., seed = ...)   # 3. run it
```

`abm_setup()` declares the world: who the agents are, what network joins them,
what values everyone shares. `abm_go()` declares the tick, an ordered sequence
of typed steps. `abm_run()` takes both and produces two tidy tibbles. The first two
follow NetLogo's `setup` / `go`. What is different is that they are data rather
than loops, so a model reads as a specification.

Everything else in this reference sits inside one of the three. `abm_agents()`,
`abm_network()` and `abm_space()` are specifications you hand to `abm_setup()`. Every other
`abm_*()` function is a step inside `abm_go()`.

Every model here is written that way, and none of them builds `abm_go()` inside
the call to `abm_run()`. The setup and the go block are objects: they are
validated once when you build them, they print, and either can be reused while
the other varies.

## 1. `abm_setup()`: the world

- `abm_setup(agents =, network =, space =, relations =, globals =, seed =)` builds the model itself.
  `agents` is one `abm_agents()` or a named list of them. `globals` is a plain
  list (a `~expr` entry is a formula global, computed at tick 0), and `seed`
  fixes the draws that build the population. Column formulas, `at =` and the
  `n`, `degree` and `dims` arguments can read the plain values in `globals`, so a
  model's constants live there rather than as R variables outside it.
- `abm_agents(n, col = value_or_formula, ...)` declares one group. A plain value
  recycles. A one-sided formula is evaluated once and sees `n` and the columns
  before it. A column may be a **list column**, which is how an agent holds a
  set, a vector or a matrix rather than a number.
- `abm_network(type =, degree =, edges =)` builds a persistent edge list.
- `abm_space(type = "grid" | "continuous", dims =, diagonals =, torus =, on =)`
  gives agents a place: a 1-D/2-D lattice or a continuous box, passed as
  `space =`. It is separate from the network, so a model can have both (steps
  then say `via = "space"` or `"network"` when it is ambiguous).
  `abm_network(type = "grid" | "line")` still works as an alias. See the
  [spatial grammar](spatial/grammar-spec.md).
- `abm_relation(edges, v = default, ...)` declares a **relation**: a directed,
  valued table of agent pairs, for state that belongs to two agents together.
  Several per model, named, alongside the network. See *State that belongs to
  a pair* below.

| `type` | what it builds |
|---|---|
| `"regular"` (alias `"random"`) | a `degree`-regular random graph, so every agent has *exactly* `degree` neighbours |
| `"poisson"` | Erdős–Rényi `G(n, p)` with mean degree `degree`, giving a spread of degrees |
| `"scale_free"` | Barabási–Albert, `degree` edges per new agent, giving a heavy tail |
| `"ring"` | the one-dimensional lattice, `degree / 2` neighbours each side |
| `"complete"` | every pair, which is the well-mixed population written as a graph |
| `"manual"` | edges you supply |
| `"empty"` | no edges, for a network that grows during the run |

The degree *distribution* is part of the model, not part of the setup. A
threshold model on a regular graph behaves quite differently from the same model
on a graph with the same mean degree and a spread of degrees, because the
low-degree agents are the ones a cascade can start on and a regular graph has
none. Model 38 is that difference.

Globals are not required to be scalars. A lookup table, a payoff matrix or a
vector of prices is a perfectly good global. `$model` keeps it in a list
column so that the table stays one row per tick.

## 2. `abm_go()`: the tick

`abm_go(...)` takes steps in order, dispatched by type and position (plain lists
of steps are spliced automatically). Validated once at construction: not empty,
no two bare `abm_match()` adjacent, not ending on a bare `abm_match()` (scoped
`abm_match(..., <steps>)` blocks may appear anywhere).

| step | what it does |
|---|---|
| `abm_match(pair =, ..., size =, sides =, coords =, cost =, role =, eligible =, among =, weight =, .by =)` | decides who meets whom (optional child steps in `...` scope the match) |
| `abm_rules(col ~ expr, ..., when =, .scope =, .by =)` | updates agent columns, simultaneously |
| `abm_sequential(col ~ expr, ..., when =, .order =, .scope =)` | updates them one agent at a time, cascading |
| `abm_neighbours(col ~ agg, within =, .where =, .default =, via =)` | summarises each agent's neighbourhood, in space/network or in attribute space |
| `abm_draw(name ~ expr, .each =, via =)` | attaches a value to every edge, readable from both ends |
| `abm_tell(col ~ expr, to =, when =, .resolve =, .order =, via =)` | writes into *another* agent's row (including `.resolve = "add"` for `+=`) |
| `abm_global(name ~ agg, .by =)` | updates a population-level value, or a table of them |
| `abm_move(to =, along =, who =, when =, direction =, range =, axes_only =, avoid_occupied =)` | moves mobile agents across grid or continuous space |
| `abm_birth(when =, n =, times =, cost =, inherit =, attach =, attach_via =, links =, group =)` | adds agents |
| `abm_death(when =, prune_edges =)` | removes them |
| `abm_link(when =, via =, to =, ...)` / `abm_unlink(when =, via =, to =)` | adds / removes network edges, or with `via` the pairs of a relation |
| `abm_pairs(via =, v ~ expr, ..., when =)` | updates every pair of a relation at once |
| `abm_repeat(..., until =, max =)` | replays a block of steps inside the tick |

### Matching modes

Two are *mutual*. They partition the eligible agents, so being matched is
symmetric:

- `"random"` shuffles into groups of `size` (default 2)
- `"opposite_group"` pairs across a two-valued split named by `sides` (alias `by`)

Three are *directional*. Each agent gets a partner of its own, and your partner
need not have picked you:

- `"one_of"` draws a partner uniformly from the candidates (NetLogo's
  `one-of other turtles`)
- `"nearest"` takes the closest candidate in the space named by `coords` (alias
  `by`, defaulting to `.x`/`c(.x, .y)` on continuous space), or the one that
  minimises `cost`; exposes the winning distance/value as `.cost` when `size = 2`
- `"network"` takes a neighbour from the model's network. Inside `abm_birth()`,
  `attach = "parent" | "random_edge" | "neighbour"` is shorthand for
  `attach_via = abm_match(pair = "network", from = ...)`

A newborn gets one edge unless `abm_birth(links =)` says otherwise, and one edge
makes it a leaf. In a model that also kills agents that is not a detail: deaths
prune whatever degree the network started with and births replace it with a
single link, so a 4-regular graph erodes into a forest of parent-child pairs
within a few dozen ticks. `links` is the degree the model means. With
`from = "parent"` the newborn takes the parent *and* a sample of the parent's
own neighbours, which is what "the offspring settles in a site next to its
parent" means on a lattice, and with `from = "random_edge"` it is the *m* edges
per node that preferential attachment is defined with. Model 15 is the model
that forced it.

Each mode uses a fixed set of the other arguments and errors on one it does not
use, rather than ignoring it.

Which one you want is not a matter of taste. A mutual mode guarantees exclusion,
so two wolves cannot eat the same sheep. A directional one gives no such
guarantee. Where matching stands in for a rate rather than a rule, the mode *is*
the model: `"opposite_group"` makes `min(A, B)` encounters and a directional
draw makes as many as there are choosers, and in a predator–prey model those are
ratio-dependent and mass-action predation respectively (model 56).

**`eligible` and `among`** ask different questions, and the difference only has
teeth in the directional modes. `eligible` says who *takes part*. `among` says
who may be *picked*. A buyer choosing the nearest shop wants
`among = .group == "shops"`, or it will find that the nearest agent to it is
another buyer.

`among` is evaluated over the population, once per candidate, until it mentions
an `own_<col>`. Then it is a question about the *pair* rather than about the
candidate, evaluated over the same (chooser, candidate) view `cost` minimises
over, so every chooser gets a candidate set of its own. `among = .id %in%
own_sellers` is "one of the firms I buy from", which no population condition can
say. A set-valued column is a list column, and `%in%` reads one row by row, so
that condition says what it looks like it says.

**`weight`** is a draw probability per candidate, for `"one_of"`, and is
evaluated the same way: over the population unless it mentions an `own_<col>`.
Non-positive and `NA` weights make a candidate unpickable, and a chooser whose
candidates all weigh nothing sits the step out. "Noticed in proportion to its
size" is a `weight`, and so is preferential attachment written as a step rather
than as a network type.

**`coords` and `cost`** are the two ways to say what "nearest" means. `coords` (formerly `by`) names
coordinates and compares them by Euclidean distance. `cost` names a number the
chooser is minimising, evaluated once per (chooser, candidate) pair with the
candidate's columns under their own names and the chooser's under `own_<col>`,
`.id` and `.group` included. `NA` means the candidate is not acceptable to that
chooser, and a chooser with no acceptable candidate sits the step out. A
delivered price, an energy deficit and a position in a preference list are all
`cost`, and none of them is a distance.

### What a match gives a rule

For pairs, `partner_<col>` for every column of the partner, list columns
included. For groups, grouped evaluation, so `sum(x)` inside a rule means "across
this agent's group". Always `.role` when `role` was supplied and `.partner` (the
partner's `.id`, `NA` if unmatched). `.scope = "population"` on an `abm_rules()`
step ignores the standing match and evaluates across everybody.

Inside a `size = 2` match a rule is evaluated over a two-row group, so
`which(.role == "speaker")[[1]]` picks out one member's row and `rep(x, n())`
broadcasts a single value back to both. That is how a rule says "the pair agrees
on this" rather than "each of them decides separately".

A rule after a match is evaluated only for agents the match placed in a group,
so **an unmatched agent keeps whatever the column held before**. That is what
you want for state an agent carries across a tick where nobody met anyone, and
it is a trap for anything that describes the encounter rather than the agent:
reset such a column with a population-scope rule before the match, or it will
still be true next tick.

### A global with an index

`abm_global(name ~ agg)` writes one shared value. `.by` writes a shared *table*:
a stimulus per task, a price per good, a queue length per counter. The global
becomes a named vector, the rule is evaluated once per key, and an ordinary rule
reads it back with `price[good]`.

Two things are in scope during that evaluation and nowhere else. `.key` is the
key being written, so `sum(task == .key)` is "how many agents are on *this*
task". And the global's own name means **this key's** value, not the whole
vector, so the update reads exactly as the scalar version does. Each key still
sees the whole population, meaning `n()` is everybody, because a colony-level
balance is about the colony.

`.by = 1:2` declares the index, which is what you want when the categories are
fixed and a key with nobody in it still has to be updated. `.by = task` derives
it from an agent column, which is what you want when they come and go. Keys the
global already has stay in the index and are still evaluated.

### Three groupings

A rule can be grouped three ways, and they answer different questions:

| grouping | written | means |
|---|---|---|
| the standing match | the default | per pair, per group, or per agent |
| the whole population | `.scope = "population"` | everybody at once |
| a column | `.by = firm` | per distinct value of that column |

`.by` is the only one the agents themselves control. It partitions the whole
population by an ordinary agent column, evaluates the rules once per value, and
writes the answer back to every member. So `sum(effort)` means "my firm's total
effort", and an agent that writes a new value into `firm` has joined a different
one. Firms, households, teams and cohorts are all this shape (model 49).

### Simultaneous, sequential, and cascading

`abm_rules()` is **simultaneous**: every rule reads the state at the start of the
step, so `abm_rules(a ~ b, b ~ a)` swaps them. That is the synchronous update
agent-based models normally assume, and it is what makes a pipeline shuffle
(`ship_in1 ~ ship_in2, ship_in2 ~ 0`) come out right. It is also what makes the
novelty idiom work: `variant ~ if_else(new, counter + cumsum(new), copied)`
hands out distinct fresh identifiers because every innovator sees the same
counter.

`abm_sequential()` is the order-dependent sibling. Agents are processed one at a
time, each agent's writes to globals are visible to every agent after it, **and
rules cascade within the agent**, so the second rule sees what the first one
just wrote. That is what "one agent at a time" implies, and it is what lets an agent
draw a quote and then decide whether the quote crosses the book, in one step.

The order is a fresh shuffle unless you name one. `.order =` takes an expression
evaluated over the population and processes agents in its ascending order, which
is what a queue at a counter or a sequential-service constraint needs. `NA` sits
an agent out. The difference is not cosmetic. Run the same bank-run model under
the two orderings and you get different answers, because a fixed queue is
information an agent has about itself (model 52).

### Writing to other agents

`abm_neighbours()` reads: for every agent, an aggregate over the agents around
it, with the focal agent's own columns visible as `own_<col>` so that comparisons
like `sum(wealth > own_wealth)` are expressible.

The neighbourhood is the network by default. `within =` makes it a neighbourhood
in **attribute space** instead: everybody whose columns satisfy a condition,
network or no network, evaluated once per (focal, candidate) pair over the same
view `abm_match(cost =)` minimises over. `mean(opinion)` over
`within = abs(opinion - own_opinion) <= eps` is Hegselmann–Krause's confidence
set, written as a step rather than as a `vapply()` over the population. The two
differ in one respect beyond how they find the neighbours: an agent is inside its
own *attribute* neighbourhood whenever the condition holds of it, and never
inside its own *network* one. Write `within = ... & .id != own_.id` to exclude
it.

Two `abm_neighbours()` passes over the same network draw independently, which is
right when each is a separate event and wrong when it is one event seen from two
sides. `abm_draw(name ~ expr)` puts the draw on the **edge**: it is evaluated
once per edge, with `n()` being the number of edges, and every later
`abm_neighbours()` rule in the tick reads it under that name from either
endpoint. Because both ends read the same number, two aggregates over it describe
the same events, and "how many punished me" and "how much punishing did I do"
sum to the same total rather than agreeing in distribution. `.each = "edge"` is
one value the pair shares. `.each = "endpoint"` is one value each, read as `name`
from your own side and `name_back` from the other, which is what an asymmetric
interaction needs.

`abm_tell()` writes, and it is the only step that touches a row other than the
one it is evaluated on. The right-hand side is evaluated in the **sender's** row,
and the value lands in the **recipient's** column of that name. `to =
"neighbours"` broadcasts to everyone the sender is joined to. `to = <expression>`
names one recipient by `.id`, so `to = .partner` writes to your match partner and
`to = best_bid_holder` writes to whoever a global names. And if the expression
returns a **list column**, each element is a set of `.id`s and the sender writes
to all of them, which is how you address an audience that is neither its partner
nor its network.

`.resolve` says what happens when two senders address the same recipient:
`"last"`, `"first"`, `"sum"`, `"mean"`, `"max"`, `"min"`, `"collect"`, or
`"error"` to stop. `"collect"` hands the recipient the list of everything it was
told and lets its own rule decide. An agent nobody wrote to keeps what it had.

Three of those pick out a message rather than combining them all, so they only
mean something once the messages have an order. `.order =` gives them one: an
expression evaluated in the *sender's* row whose ascending order the messages are
considered in. `.resolve = "first", .order = arrived_at` is the first person to
reach the counter, and `"collect"` hands over a list already in that order. `NA`
sits a sender out.

### State that belongs to a pair

A **relation** is a directed, valued table of agent pairs, declared by name in
`abm_setup(relations = list(sellers = abm_relation(edges, unmet = 0)))`. It is
where a quantity lives when it belongs to neither agent alone -- how much this
seller has rationed *this* household, what this bank owes *that* one. Several
per model; they sit alongside the network, which is unchanged. The network is
not this: it is one per model, undirected, and its only edge values are
`abm_draw()`'s fresh coin per tick, which cannot accumulate.

For a relation `R` with value `v`, every place that looks at a *pair* sees
`.R` (the row `(me -> them)` exists), `.R_back` (the reverse row), `R_v` (the
value on `(me -> them)`, `NA` if no row) and `R_v_back`. "Them" is the
candidate in `among`, `weight`, `cost` and `within`, and the `.partner` under a
standing match.

| step | what a relation gives it |
|---|---|
| `abm_match(among = !.sellers, weight = sellers_unmet)` | a candidate set and a draw weight per pair; either makes the condition pairwise |
| `abm_neighbours(PI ~ mean(price), within = .sellers)` | the neighbourhood *is* the relation: linear in its rows, and the aggregate reads `sellers_unmet` |
| `abm_rules()` / `abm_sequential()`, pairing of two | read `R_v`; a rule *targeting* `R_v` **writes the pair**, `sellers_unmet ~ sellers_unmet + (demand - got)` |
| `abm_link(via = "R", to = , when = , v ~ expr)` | add `(me -> to)` rows -- `to` defaults to `.partner`; with `to =` no pairing is needed. Rules set the new rows' values; an existing pair is left alone |
| `abm_unlink(via = "R", to = , when = )` | remove rows; `when` can read `R_v` |
| `abm_pairs(via = "R", v ~ expr, when = )` | update every pair at once, seeing `from_<col>` and `to_<col>` |
| `abm_relations(result)` | the tables at the end of the run |

The point is one home for the number. Before relations, Lengnick held
`sellers` and `unmet` as two list columns aligned by position, and shipped with
them out of step: a price swap wrote one and not the other. On a relation the
swap is an `abm_unlink()` and an `abm_link()`, the new pair starts at the
declared default, and there is no second column to forget.

What it is not: `abm_global()`, measures and `abm_tell()` evaluate over the
bare population and cannot see a relation -- aggregate it into an agent column
with `abm_neighbours(within = .R)` first. A `.by` rule cannot write one.
Writing a pair that does not exist is an error, not a creation; `abm_link()`
creates. A dead agent's rows go on either side. A single-valued pointer such as
`employer` is still a column: a relation is for a *set* of counterparts with a
value on each.

### Repeating a block

`abm_repeat(..., until =, max =)` holds a block of steps and replays it until
`until` is true or `max` times, whichever comes first. `until` is evaluated the
way an `abm_global()` right-hand side is, over the whole population and with the
globals in scope, and must collapse to one logical value. It is checked *after*
each pass, so the block always runs at least once. `max` is required.

Use it for a phase that has to finish before the next one starts: an epidemic
that burns out before anyone reconsiders vaccinating (51), a round of proposals
that continues until nobody is rejected (55). A block wrapped in `abm_repeat()`
and run for a single tick is also how a whole model stops early at its absorbing
state.

## 3. `abm_run()`: the run

`abm_run(model, go, ticks, params, reps, measures, checks, until, seed, record, cores)`
returns two tibbles. `$agents` is one long tibble of `tick`, `.id`, `.group` and
then the agent columns; `$model` is one row per tick with every global and
measure. The final network and relations are read with `abm_edges()` and
`abm_relations()`. Tick 0 is the state `abm_setup()` produced, so the globals on
that row are the values it declared, with any `params` already written in.

`record` says how much of that to keep: `"all"` (the default), a whole number for
every *n*th tick plus the two ends, `"final"` for the last tick only, or
`"globals"` for none of the populations. Globals are recorded every tick
whatever it says. A fixed population can ignore this. A growing one can't,
because recording every agent of every tick is what makes such a run die of
memory rather than merely take a while.

`abm_setup(seed =)` fixes *who the agents are*. `abm_run(seed =)` fixes *what
happens to them*. A model with randomly drawn starting columns needs both.

`params` and `reps` make one call several runs. `params` is a named list
overriding the model's globals — an entry holding more than one value is swept,
several entries give every combination, and a global that is itself a vector is
held fixed by wrapping it in a `list()`. `reps` repeats each combination. The
results stack into one result with `.run`, `.rep` and a column per parameter in
front; a single run has neither column. One seed
covers the whole experiment, a seed per run being derived from it.

Every run of a sweep or of `reps` builds its world again from what
`abm_setup()` was given, with that run's parameters already in the globals. To
sweep `n`, `abm_network(degree =)` or a lattice's `dims`, make it a global and
name it in the `abm_setup()` call. With `abm_setup(seed =)` every run starts
from the same population, apart from what the parameters change; without it each
run draws its own.

`measures` is a named list of one-sided formulas, each evaluated over the whole
population once per tick the way an `abm_global()` right-hand side is, and read
back as a column of `$model`. The difference from a global is what the model can
see: a global is state, readable by every rule; a measure is an observation,
written to the log and invisible to every step. `measures` with
`record = "globals"` is how a sweep returns numbers instead of populations.

`checks` is the same shape as `measures`, but each formula must return a single
`TRUE`. It is evaluated at tick 0 and after every tick, and the first `FALSE`
or `NA` stops the run with an error of class `tidyABM_check_failed` that names
the check and the tick (and, in a sweep, the run, its parameters and its seed).
The tolerance goes in the formula, `~abs(bL - bDEP - bNW) < 1e-9 * max(1, bL)`,
because what counts as zero depends on the ledger. A check is recorded nowhere
and no step can read it, so a checked run returns what the unchecked one does.
It fails hard rather than logging, because an identity that has stopped holding
makes every later tick of that run wrong. See *Stock-flow consistency* below.

**Package-managed columns** are dot-prefixed: `.id`, `.group`, `.role`,
`.partner`, `.group_id`, `.tick`, `.cost`, `.dist`, `.cell`, `.x`, `.y` (plus
read-only `cell_<col>` on mobile agents). Everything else is yours.

**Steps are ordinary objects.** Plain step lists passed into `abm_go()`,
`abm_repeat()`, or scoped `abm_match()` are spliced automatically (no
`do.call(abm_go, steps)` needed), and `rlang::new_formula()` builds a rule whose
target is computed. `abm_run(..., until = ~expr)` stops a run early once a
population/global condition holds, and `abm_setup(globals = list(g = ~expr))`
evaluates tick-0 formula globals directly on setup.

## Stock-flow consistency

A stock-flow consistent model is one where every flow leaves one ledger and
arrives in another, so the balance sheets add up at every tick. The grammar has
no SFC object and needs none. It needs flows written so they cannot disagree,
and `abm_run(checks =)` to stop the run when they do anyway.

**One flow, one column.** Compute the amount once, as a column, and let both
sides read it:

```r
abm_match(pair = "one_of", eligible = .group == "hh", among = .group == "firm"),
abm_rules(spend ~ if_else(is.na(.partner), 0, sf * dep), .scope = "population"),
abm_tell(sales ~ spend, to = .partner, .resolve = "sum"),
abm_rules(dep ~ dep - spend, .scope = "population")
```

Written as `sales ~ sf * dep` on one side and `dep ~ (1 - sf) * dep` on the
other, the two halves of the transaction are two formulas that happen to agree,
and an edit to one is a leak. Written as above there is one number. The flow
columns are also the transaction-flow matrix: they are in the tidy output, one
per flow, by agent and tick.

**Flow columns are per period.** A rule after a match reaches only the matched
agents, and an unmatched one keeps what the column held (*What a match gives a
rule*, above). For a stock that is right. For a flow it means last tick's
payment is still sitting in the column, and the next rule that reads it counts
it twice. Set every flow with `.scope = "population"`, zero where nothing
happened, as `spend` is set above.

**Where a bank lives.** One bank is a set of globals: its balance sheet is a few
numbers, updated by `abm_global()` from sums over the agents. Several banks are
agents, a group of their own. A stock between two particular agents, a loan
from *this* bank to *that* firm, is a relation (*State that belongs to a pair*).
Measures and checks see the population and the globals, not relations, so sum a
relation into agent columns with `abm_neighbours(within = .R)` before a check
reads it.

**Entry and exit carry balance sheets.** `abm_birth(when =)` clones the parent,
every column, so a newborn firm starts with a copy of its parent's cash and
loans. Money has been created unless `cost =` splits it, `cost = cash ~ cash / 2`
leaving half with each (with `times` above one every newborn gets that value
too, so divide by the number of pieces). `abm_birth(n =)` copies a randomly
chosen agent, so its stocks belong in `inherit =`, usually as zeros.
`abm_death()` removes the agent and with it whatever it held, along with its
relation rows on either side. Move a dying agent's stocks somewhere with
explicit flows first, a write-off to the bank's equity or a transfer to an
heir, and kill it after.

**A check is only as strong as its ledgers.** `bL == sum(loan)` next to
`bDEP == sum(cash) + sum(dep)` and `bNW == bL - bDEP` is true by construction:
every side is derived from the others, and the check passes whatever the model
does. At least one side of an identity has to be accumulated independently,
from the flows, the way `bNW ~ bNW + sum(intpaid) - ln - div` is. Then
`bL == bDEP + bNW` says something. The same holds per agent: a firm's net worth
accumulated from its sales, wages and interest, checked against `cash - loan`.

**Matrices are a reshape, not a feature.** Name measures `<sector>_<instrument>`,
`hh_dep`, `firm_cash`, `firm_loan`, `bank_loan`, and the balance-sheet matrix
is `tidyr::pivot_longer(r$model, -tick, names_sep = "_", names_to =
c("sector", "instrument"))` with a pivot back out. The transaction-flow matrix
is the same reshape over the flow columns.

**Simultaneity.** Step order is the causal order: a flow computed in step 3
reads the stocks as steps 1 and 2 left them. That is the period structure of
the model, written down. Where the paper solves a block simultaneously, a price
that clears a market the households then spend in, `abm_repeat(until =, max =)`
iterates the block to a fixed point inside the tick.
