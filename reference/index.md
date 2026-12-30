# Package index

## The three parts

Every model is these three functions, written as three statements: the
world, the tick, the run.

- [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  : Set up a model
- [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  : Declare what happens each tick
- [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  : Run a model

## Declaring the world

The specifications you hand to
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md).

- [`abm_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_agents.md)
  : Declare a group of agents
- [`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md)
  : Declare a spatial geometry for a model
- [`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)
  : Declare a persistent network between agents
- [`abm_grid()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_grid.md)
  : A grid of patches, as a single declaration

## Steps: interaction and matching

Who interacts with whom this tick. Runs first, because the steps below
read the pairing it leaves standing.

- [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  : Match agents into pairs or groups

## Steps: updating agents

All five write a value somewhere; the only difference is which row is
written. Ordered by reach: the agent itself, the agent itself in a given
order, its neighbourhood, one other agent, the whole population.

- [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
  : Update agent columns
- [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md)
  : Update agent columns one agent at a time
- [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md)
  : Summarise each agent's neighbourhood
- [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md)
  : Write a value into another agent's row
- [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
  : Update a shared, population-level value

## Steps: movement

Where an agent is. Spatial geometry lives in
[`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md)
(discrete grids or continuous boxes), and
[`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
updates `.cell` or `.x` / `.y`.

- [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md)
  : Move agents across a lattice or a space
- [`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
  : Draw the state of a lattice
- [`abm_view_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_view_lattice.md)
  : Play a recorded lattice run back in the browser

## Steps: network topology

Changing what is connected to what. With `via =`, the same two steps add
and remove pairs of a relation.

- [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)
  : Add edges between matched agents
- [`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md)
  : Remove edges between matched agents

## Steps: edge data

Attaching a value to edges that already exist, without touching the
topology.

- [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md)
  : Attach a value to every edge, visible from both ends

## Relations

State that belongs to a pair of agents. A relation is a directed, valued
table of pairs, several per model, declared alongside the network; a
rule reads and writes the pair’s values under a match, and
[`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md)
updates them all at once.

- [`abm_relation()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relation.md)
  : Declare a relation between agents
- [`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md)
  : Update every pair of a relation
- [`abm_relations()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relations.md)
  : Read a run's relations back

## Steps: demographics

The only steps that change the size of the population.

- [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md)
  : Add agents
- [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  : Remove agents

## Steps: control flow

Replaying a block of the steps above within a single tick.

- [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md)
  : Repeat a block of steps until a condition holds

## Scenarios

Changing globals partway through a run, for `abm_run(scenarios =)`.

- [`abm_shock()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_shock.md)
  : Change globals from one tick to another

## Working with results

- [`plot(`*`<abm_result>`*`)`](https://rayhanalirachman.github.io/tidyABM/reference/plot.abm_result.md)
  : Plot what a run recorded, tick by tick
- [`abm_edges()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_edges.md)
  : The network at the end of a run
- [`abm_relations()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relations.md)
  : Read a run's relations back
- [`n_agents()`](https://rayhanalirachman.github.io/tidyABM/reference/n_agents.md)
  : Total number of agents in a model

## Describing a model

Writing the model up. A tidyABM model is data, so the mechanical half of
the ODD protocol can be read straight off it.

- [`abm_odd()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_odd.md)
  : Generate an ODD protocol skeleton
