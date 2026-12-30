# ABM model corpus: tidyABM

105 models implemented in tidyABM (108 runnable scripts across two halves),
each with the concept, a NetLogo-style sketch where one exists, the working
package code, the numbers the run produced, and a figure. Every model runs, and
every behavioural claim is pinned by a test in `tests/testthat/`.

Each model is written as the same three parts — `abm_setup()`, `abm_go()`,
`abm_run()` — kept as separate top-level statements:

```r
world  <- abm_setup(...)                                # 1. who is in the model
go     <- abm_go(...)                                   # 2. what happens each tick
result <- abm_run(world, go, ticks = ..., seed = ...)   # 3. run it
```

Start with [the grammar](grammar.md) or [best practices](../BEST_PRACTICES.md)
if you have not written a tidyABM model before. See also
[open items](open-items.md), [what each stress test changed](what-changed.md),
and [sources](sources.md).

## Two halves of the corpus

The corpus is divided by whether the model uses explicit spatial geometry
(`abm_space()`):

| Half | Directory | Models | What lives here |
| --- | --- | ---: | --- |
| **Non-spatial** | [`non-spatial/`](non-spatial/README.md) | 80 pages (83 scripts) | Well-mixed populations, networks (`abm_network()`), directed pairwise state (`abm_relation()`), markets, games, epidemics, cultural & evolutionary dynamics |
| **Spatial** | [`spatial/`](spatial/README.md) | 25 pages (25 scripts) | 1-D and 2-D discrete grids (`abm_space(type = "grid")`), 1-D/2-D continuous spaces (`abm_space(type = "continuous")`), cellular automata, patch-only lattices, and mobile agents on patches (`abm_move()`, `cell_<col>`, `abm_tell(to = .cell)`) |

## The rule for a model

A model is its own functions plus `abm_setup()`, `abm_go()` and `abm_run()`.
Nothing else is defined before the first `abm_run()`: constants go in
`globals =`, `n =` and `dims =` take a literal or a global / wrapper argument,
and anything computed is a function. Tables and figures after the run are
ordinary R. `tests/testthat/test-corpus.R` enforces this on every script and
page in both halves.

---

## Spatial models (25)

Full notes, tiers (L0–L2+), and interactive HTML viewers are in
[`spatial/README.md`](spatial/README.md).

| # | model | tier |
|---|---|---|
| 1 | [Conway's Game of Life](spatial/sp-01-life.md) | L0 |
| 2 | [Elementary 1-D CA (rule 90)](spatial/sp-02-ca1d.md) | L0 + L1 |
| 3 | [Forest Fire](spatial/sp-03-fire.md) | L0 |
| 4 | [Schelling, with geography](spatial/sp-04-schelling.md) | L0 |
| 5 | [Wolf–Sheep–Grass](spatial/sp-05-wolf-sheep.md) | L2 |
| 6 | [Ants (pheromone foraging)](spatial/sp-06-ants.md) | L2 |
| 8 | [Sugarscape](spatial/sp-08-sugarscape.md) | L2+ |
| 9 | [Langton's Ant](spatial/sp-09-langton.md) | L2+ |
| 10 | [Ising (checkerboard)](spatial/sp-10-ising.md) | L0 |
| 11 | [Daisyworld](spatial/sp-11-daisyworld.md) | L0 |
| 13 | [Rebellion](spatial/sp-13-rebellion.md) | L2+ |
| 14 | [Vicsek Flocking (Vicsek et al. 1995)](spatial/sp-14-vicsek-flocking.md) | L2+ (continuous) |
| 15 | [Nagel–Schreckenberg Traffic (Nagel & Schreckenberg 1992)](spatial/sp-15-nagel-schreckenberg-traffic.md) | L2+ (continuous) |
| 16 | [Rock–Paper–Scissors Lattice (Kerr et al. 2002; Reichenbach et al. 2007)](spatial/sp-16-rock-paper-scissors-lattice.md) | L0 |
| 17 | [Boids Flocking (Reynolds 1987)](spatial/sp-17-boids.md) | L2+ (continuous) |
| 18 | [Social Force Pedestrians (Helbing & Molnár 1995)](spatial/sp-18-helbing-pedestrians.md) | L2+ (continuous) |
| 19 | [Gray–Scott Reaction–Diffusion (Gray & Scott 1984; Pearson 1993)](spatial/sp-19-gray-scott.md) | L0 |
| 20 | [Bak–Tang–Wiesenfeld Sandpile (Bak, Tang & Wiesenfeld 1987)](spatial/sp-20-sandpile.md) | L0 |
| 21 | [Diffusion-Limited Aggregation (Witten & Sander 1981)](spatial/sp-21-dla.md) | L2 |
| 22 | [Spatial Prisoner's Dilemma (Nowak & May 1992)](spatial/sp-22-spatial-pd.md) | L0 |
| 23 | [Spatial SIR Epidemic (Grassberger 1983; Rhodes & Anderson 1996)](spatial/sp-23-sir-spatial.md) | L0 |
| 24 | [2-D Voter Model Coarsening (Clifford & Sudbury 1973; Holley & Liggett 1975)](spatial/sp-24-voter-lattice.md) | L0 |
| 25 | [Slime Mold Aggregation (Resnick 1994; Wilensky 1997)](spatial/sp-25-slime-mold.md) | L2 |
| 26 | [Lévy Flight Foraging (Viswanathan et al. 1999)](spatial/sp-26-levy-foraging.md) | L2+ (continuous) |
| 27 | [Bilinguals and Language Competition: the AB Model (Castelló, Eguíluz & San Miguel 2006)](spatial/sp-27-bilingual-ab.md) | L0 |

---

## Non-spatial models (80)

Full design history and notes are in [`non-spatial/README.md`](non-spatial/README.md).
Models 1–13 are the founding set (12 and its correction 16 are custom drafts in
`dev/wip/`), 14–15 are corrected versions of 2 and 4, and 17–56 are four rounds
of stress testing.

### Part 1: the founding thirteen

| # | model |
|---|---|
| 1 | [Simple Economy (Wilensky & Rand, ch. 2)](non-spatial/ns-01-simple-economy.md) |
| 2 | [El Farol, short form (Arthur 1994)](non-spatial/ns-02-el-farol-short.md) |
| 3 | [PD Basic, a well-mixed prisoner's dilemma with imitation](non-spatial/ns-03-pd-basic-well-mixed-prisoner-s-dilemma-with-imitation.md) |
| 4 | [Ethnocentrism, short form](non-spatial/ns-04-ethnocentrism-short.md) |
| 5 | [Rumour Mill](non-spatial/ns-05-rumour-mill.md) |
| 6 | [Party, segregation without geography](non-spatial/ns-06-party-segregation-without-geography.md) |
| 7 | [Market, bilateral bargaining](non-spatial/ns-07-market-supply-and-demand.md) |
| 8 | [Voter Model on a network](non-spatial/ns-08-voter-model-on-a-network.md) |
| 9 | [Public Goods Game](non-spatial/ns-09-public-goods-game.md) |
| 10 | [Iterated Prisoner's Dilemma with fixed partners](non-spatial/ns-10-iterated-prisoner-s-dilemma-with-fixed-partners.md) |
| 11 | [Preferential Attachment (Wilensky & Rand, ch. 5)](non-spatial/ns-11-preferential-attachment.md) |
| 13 | [Bank Reserves (Wilensky, NetLogo Social Science)](non-spatial/ns-13-bank-reserves.md) |

### Part 2: two of those, corrected

| # | model |
|---|---|
| 14 | [El Farol with inductive agents (Arthur 1994)](non-spatial/ns-14-el-farol-with-inductive-agents.md) |
| 15 | [Ethnocentrism, Hammond & Axelrod (2006)](non-spatial/ns-15-ethnocentrism-hammond-axelrod.md) |

### Part 3: the first stress test

| # | model |
|---|---|
| 17 | [Giant Component (NetLogo Networks)](non-spatial/ns-17-giant-component.md) |
| 18 | [Small Worlds (Watts & Strogatz; NetLogo Networks)](non-spatial/ns-18-small-worlds.md) |
| 19 | [Fireflies (Buck 1988; NetLogo Biology)](non-spatial/ns-19-fireflies.md) |
| 20 | [SIR on a network with recovery timers](non-spatial/ns-20-sir-on-a-network-with-recovery-timers.md) |
| 21 | [Genetic Drift / Wright–Fisher (NetLogo GenDrift P Global)](non-spatial/ns-21-genetic-drift-wright-fisher.md) |
| 22 | [Hawks and Doves (Maynard Smith & Price 1973)](non-spatial/ns-22-hawks-and-doves.md) |
| 23 | [Divide the Cake (Skyrms / Harms; NetLogo)](non-spatial/ns-23-divide-the-cake.md) |
| 24 | [Sex Ratio Equilibrium (Fisher; NetLogo Biology)](non-spatial/ns-24-sex-ratio-equilibrium.md) |
| 25 | [Axelrod's cultural dissemination (Axelrod 1997)](non-spatial/ns-25-axelrod-s-cultural-dissemination.md) |
| 26 | [PD N-Person Iterated (NetLogo Social Science)](non-spatial/ns-26-pd-n-person-iterated.md) |

### Part 4: the second stress test

| # | model |
|---|---|
| 27 | [Threshold model of collective behaviour (Granovetter 1978)](non-spatial/ns-27-threshold-model-of-collective-behaviour.md) |
| 28 | [Bounded confidence, pairwise (Deffuant, Neau, Amblard & Weisbuch 2000)](non-spatial/ns-28-bounded-confidence-pairwise.md) |
| 29 | [Bounded confidence, all-neighbour (Hegselmann & Krause 2002)](non-spatial/ns-29-bounded-confidence-all-neighbour.md) |
| 30 | [Norms and metanorms (Axelrod 1986)](non-spatial/ns-30-norms-and-metanorms.md) |
| 31 | [Simple Birth Rates (Wilensky 1997, NetLogo Biology)](non-spatial/ns-31-simple-birth-rates.md) |
| 32 | [Team Assembly (Guimerà, Uzzi, Spiro & Amaral 2005; NetLogo Networks)](non-spatial/ns-32-team-assembly.md) |
| 33 | [Language Change (Troutman & Wilensky 2007, NetLogo Social Science)](non-spatial/ns-33-language-change.md) |
| 34 | [epiDEM Basic (Yang & Wilensky 2011, NetLogo)](non-spatial/ns-34-epidem-basic.md) |
| 35 | [Simple Genetic Algorithm (Wilensky 1998, NetLogo Computer Science)](non-spatial/ns-35-simple-genetic-algorithm.md) |
| 36 | [Information cascade (Bikhchandani, Hirshleifer & Welch 1992)](non-spatial/ns-36-information-cascade.md) |

### Part 5: the third stress test

| # | model |
|---|---|
| 37 | [Virus on a Network (Stonedahl & Wilensky 2008, NetLogo Networks)](non-spatial/ns-37-virus-on-a-network.md) |
| 38 | [Global cascades on random networks (Watts 2002)](non-spatial/ns-38-global-cascades-on-random-networks.md) |
| 39 | [Sznajd model (Sznajd-Weron & Sznajd 2000)](non-spatial/ns-39-sznajd-model.md) |
| 40 | [Naming Game (Baronchelli et al. 2006)](non-spatial/ns-40-naming-game.md) |
| 41 | [Minority Game (Challet & Zhang 1997)](non-spatial/ns-41-minority-game.md) |
| 42 | [Kirman's ants (Kirman 1993)](non-spatial/ns-42-kirmans-ants.md) |
| 43 | [Zero-intelligence traders in a double auction (Gode & Sunder 1993)](non-spatial/ns-43-zero-intelligence-traders.md) |
| 44 | [Fairness versus reason in the ultimatum game (Nowak, Page & Sigmund 2000)](non-spatial/ns-44-ultimatum-game.md) |
| 45 | [Hotelling's Law (Hotelling 1929; NetLogo Social Science)](non-spatial/ns-45-hotellings-law.md) |
| 46 | [The Beer Distribution Game (Sterman 1989)](non-spatial/ns-46-beer-distribution-game.md) |

### Part 6: the fourth stress test

| # | model |
|---|---|
| 47 | [Response thresholds and the division of labour (Bonabeau, Theraulaz & Deneubourg 1996)](non-spatial/ns-47-response-thresholds-and-division-of-labour.md) |
| 48 | [A garbage can model of organizational choice (Cohen, March & Olsen 1972)](non-spatial/ns-48-garbage-can-model.md) |
| 49 | [The emergence of firms (Axtell 1999)](non-spatial/ns-49-emergence-of-firms.md) |
| 50 | [Adaptation on a rugged landscape (Kauffman 1993; Levinthal 1997)](non-spatial/ns-50-rugged-landscapes.md) |
| 51 | [Imitation dynamics of vaccination (Fu, Rosenbloom, Wang & Nowak 2011)](non-spatial/ns-51-vaccination-imitation.md) |
| 52 | [Bank runs and the sequential service constraint (Diamond & Dybvig 1983)](non-spatial/ns-52-bank-runs.md) |
| 53 | [Random copying and the neutral model (Bentley, Hahn & Shennan 2004)](non-spatial/ns-53-neutral-model.md) |
| 54 | [Indirect reciprocity by image scoring (Nowak & Sigmund 1998)](non-spatial/ns-54-image-scoring.md) |
| 55 | [Deferred acceptance (Gale & Shapley 1962)](non-spatial/ns-55-deferred-acceptance.md) |
| 56 | [Predator and prey without space (Lotka 1925; Volterra 1926)](non-spatial/ns-56-predator-prey.md) |

### Part 7: classic additions

| # | model |
|---|---|
| 57 | [Bass Diffusion (Bass 1969)](non-spatial/ns-57-bass-diffusion.md) |
| 58 | [Pólya Urn & Increasing Returns (Pólya 1930; Arthur 1989)](non-spatial/ns-58-polya-urn.md) |
| 59 | [Kuramoto Coupled Oscillators (Kuramoto 1975; Strogatz 2000)](non-spatial/ns-59-kuramoto.md) |
| 60 | [Moran Evolutionary Process (Moran 1958; Nowak 2006)](non-spatial/ns-60-moran-process.md) |
| 61 | [Altruistic Punishment in Public Goods (Fehr & Gächter 2002)](non-spatial/ns-61-altruistic-punishment.md) |
| 62 | [Lux–Marchesi Financial Market (Lux & Marchesi 1999)](non-spatial/ns-62-lux-marchesi.md) |
| 63 | [Scale-Free Epidemic Threshold (Pastor-Satorras & Vespignani 2001)](non-spatial/ns-63-epidemic-scale-free.md) |
| 64 | [Coevolutionary Voter Model (Holme & Newman 2006)](non-spatial/ns-64-coevolutionary-voter.md) |
| 65 | [Bush–Mosteller Learning in PD (Macy & Flache 2002)](non-spatial/ns-65-reinforcement-pd.md) |
| 66 | [Yard-Sale Wealth Condensation (Chakraborti 2002; Boghosian 2014)](non-spatial/ns-66-yard-sale.md) |
| 67 | [Galam Majority Rule (Galam 2002)](non-spatial/ns-67-galam-majority.md) |
| 68 | [Maslov Limit Order Book (Maslov 2000)](non-spatial/ns-68-limit-order-book.md) |

### Part 8: established models, five at a time

Planned in [the roadmap](../dev/model-roadmap.md), added in batches.

| # | model |
|---|---|
| 69 | [DeGroot Learning (DeGroot 1974)](non-spatial/ns-69-degroot.md) |
| 70 | [Friedkin–Johnsen Influence with Stubbornness (Friedkin & Johnsen 1990)](non-spatial/ns-70-friedkin-johnsen.md) |
| 71 | [Relative Agreement and Extremism (Deffuant, Amblard, Weisbuch & Faure 2002)](non-spatial/ns-71-relative-agreement.md) |
| 72 | [Nonlinear q-Voter Model (Castellano, Muñoz & Pastor-Satorras 2009)](non-spatial/ns-72-q-voter.md) |
| 73 | [Voter Model with Zealots (Mobilia, Petersen & Redner 2007)](non-spatial/ns-73-zealots.md) |
| 74 | [CODA: Continuous Opinions, Discrete Actions (Martins 2008)](non-spatial/ns-74-coda.md) |
| 75 | [Assimilation and Contrast (Jager & Amblard 2005)](non-spatial/ns-75-assimilation-contrast.md) |
| 76 | [Three-State Constrained Voter (Vazquez, Krapivsky & Redner 2003)](non-spatial/ns-76-constrained-voter.md) |
| 77 | [Language Death (Abrams & Strogatz 2003)](non-spatial/ns-77-language-death.md) |
| 78 | [Complex Contagion (Centola & Macy 2007)](non-spatial/ns-78-complex-contagion.md) |
| 79 | [Talk of the Network: Word of Mouth (Goldenberg, Libai & Muller 2001)](non-spatial/ns-79-word-of-mouth.md) |
| 80 | [Influence Maximisation (Kempe, Kleinberg & Tardos 2003)](non-spatial/ns-80-influence-maximisation.md) |
| 81 | [Majority Rule in Groups of Three (Krapivsky & Redner 2003)](non-spatial/ns-81-majority-rule.md) |
| 82 | [The Communication Structure of Epistemic Communities (Zollman 2007)](non-spatial/ns-82-epistemic-networks.md) |

---

## Reproducing the numbers

Every table and figure comes from its script under
[`non-spatial/scripts/`](non-spatial/scripts/README.md) or
[`spatial/scripts/`](spatial/scripts/README.md):

```bash
Rscript models/non-spatial/scripts/ns-43-zero-intelligence-traders.R
Rscript models/spatial/scripts/sp-01-life.R
```

The `testthat` suite runs the same behavioural checks at reduced scale so tests
stay quick.
