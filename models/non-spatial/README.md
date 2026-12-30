# The non-spatial corpus: 54 models

Fifty-four models implemented in tidyABM, one file each, with the concept, a
NetLogo-style sketch of the original where one exists, the working package code,
the numbers the run produced and a figure of the result. This is one half of
[the corpus](../README.md); the other is the eleven lattice models in
[`../spatial/`](../spatial/README.md). Every model here runs. Every one with a
behavioural claim is pinned by a test in `../../tests/testthat/`.

Each is written as the same three parts, `abm_setup()` then `abm_go()` then
`abm_run()`, kept as three separate statements, so the code on a page shows the
whole model rather than a fragment:

```r
world  <- abm_setup(...)                                # 1. who is in the model
go     <- abm_go(...)                                   # 2. what happens each tick
result <- abm_run(world, go, ticks = ..., seed = ...)   # 3. run it
```

Start with [the grammar](../grammar.md) if you have not written a tidyABM model
before. [Open items](../open-items.md) is the list of things the grammar still
cannot say, and is the most useful page in here if you are extending the
package rather than using it. [What each stress test changed](../what-changed.md)
is the history of how the grammar got its current shape, and
[sources](../sources.md) is every citation in one table.

## How this is organised

Models 1–13 are the set the grammar was designed against. 14–16 are corrected
versions of three of those, whose short form runs but does not reproduce the
result the model is known for. 17–26, 27–36, 37–46 and 47–56 are four rounds of
stress testing, each chosen to ask for something the previous rounds did not.

The stress tests are what the package is made of. Of the forty models in
Parts 3 to 6, eighteen needed a change to the grammar, and every feature in
tidyABM that is not in the founding thirteen exists because one of them asked
for it.

Part 7 adds no models. Each round left entries behind on
[open items](../open-items.md), shapes a model had asked for that were too small to
stop a stress test over, and by the end of Part 6 there were nine. That
round was spent closing seven of them instead of collecting more models, so
five of the pages here now show different code for the same result: 29 uses
`abm_neighbours(within =)`, 30 uses `abm_draw()`, 47 uses `abm_global(.by =)`,
52 runs forty-four times faster without being touched, and 56 uses
`abm_run(record =)`. [What each stress test changed](../what-changed.md) says what
that exercise showed that a stress test cannot.

The corrections themselves were then read back the same way, which is where 14
and 15 got the code they show now. El Farol turned out to need nothing at all,
only the list column two later models had already found, and ethnocentrism
turned out to have been running on a network that its own births and deaths had
eroded to a mean degree of 0.97, which `abm_birth(links =)` fixes.

### Part 1: the founding thirteen

The set the grammar was designed against.

| # | model |
|---|---|
| 1 | [Simple Economy (Wilensky & Rand, ch. 2)](ns-01-simple-economy.md) |
| 2 | [El Farol, short form (Arthur 1994)](ns-02-el-farol-short.md) |
| 3 | [PD Basic, a well-mixed prisoner's dilemma with imitation](ns-03-pd-basic-well-mixed-prisoner-s-dilemma-with-imitation.md) |
| 4 | [Ethnocentrism, short form](ns-04-ethnocentrism-short.md) |
| 5 | [Rumour Mill](ns-05-rumour-mill.md) |
| 6 | [Party, segregation without geography](ns-06-party-segregation-without-geography.md) |
| 7 | [Market, bilateral bargaining](ns-07-market-supply-and-demand.md) |
| 8 | [Voter Model on a network](ns-08-voter-model-on-a-network.md) |
| 9 | [Public Goods Game](ns-09-public-goods-game.md) |
| 10 | [Iterated Prisoner's Dilemma with fixed partners](ns-10-iterated-prisoner-s-dilemma-with-fixed-partners.md) |
| 11 | [Preferential Attachment (Wilensky & Rand, ch. 5)](ns-11-preferential-attachment.md) |
| 12 | [Random Consumption Zakah, short form (custom), draft](../../dev/wip/12-random-consumption-zakah-short.md) |
| 13 | [Bank Reserves (Wilensky, NetLogo Social Science)](ns-13-bank-reserves.md) |

### Part 2: three of those, corrected

Models 2, 4 and 12 run correctly and do not show the behaviour they are known for. In each case the description left out the mechanism that produces the result. Full workings in `vignette("corrections")`.

| # | model |
|---|---|
| 14 | [El Farol with inductive agents (Arthur 1994)](ns-14-el-farol-with-inductive-agents.md) |
| 15 | [Ethnocentrism, Hammond & Axelrod (2006)](ns-15-ethnocentrism-hammond-axelrod.md) |
| 16 | [Zakah with a risk process, draft](../../dev/wip/16-zakah-with-a-risk-process.md) |

### Part 3: the first stress test

Chosen so that each one asks something of the grammar the earlier models did not. Five needed a package addition, five did not. These produced `abm_link()` / `abm_unlink()` / `abm_neighbours()`, the `one_of` pairing mode, `.scope = "population"` and `abm_birth(inherit =)`.

| # | model |
|---|---|
| 17 | [Giant Component (NetLogo Networks)](ns-17-giant-component.md) |
| 18 | [Small Worlds (Watts & Strogatz; NetLogo Networks)](ns-18-small-worlds.md) |
| 19 | [Fireflies (Buck 1988; NetLogo Biology)](ns-19-fireflies.md) |
| 20 | [SIR on a network with recovery timers](ns-20-sir-on-a-network-with-recovery-timers.md) |
| 21 | [Genetic Drift / Wright–Fisher (NetLogo GenDrift P Global)](ns-21-genetic-drift-wright-fisher.md) |
| 22 | [Hawks and Doves (Maynard Smith & Price 1973)](ns-22-hawks-and-doves.md) |
| 23 | [Divide the Cake (Skyrms / Harms; NetLogo)](ns-23-divide-the-cake.md) |
| 24 | [Sex Ratio Equilibrium (Fisher; NetLogo Biology)](ns-24-sex-ratio-equilibrium.md) |
| 25 | [Axelrod's cultural dissemination (Axelrod 1997)](ns-25-axelrod-s-cultural-dissemination.md) |
| 26 | [PD N-Person Iterated (NetLogo Social Science)](ns-26-pd-n-person-iterated.md) |

### Part 4: the second stress test

Chosen the same way. Three needed a package addition, seven did not. These produced `own_<col>` inside `abm_neighbours()`, `abm_network(type = "complete")` and clique linking. Two of them are among the sharpest quantitative checks in the corpus.

| # | model |
|---|---|
| 27 | [Threshold model of collective behaviour (Granovetter 1978)](ns-27-threshold-model-of-collective-behaviour.md) |
| 28 | [Bounded confidence, pairwise (Deffuant, Neau, Amblard & Weisbuch 2000)](ns-28-bounded-confidence-pairwise.md) |
| 29 | [Bounded confidence, all-neighbour (Hegselmann & Krause 2002)](ns-29-bounded-confidence-all-neighbour.md) |
| 30 | [Norms and metanorms (Axelrod 1986)](ns-30-norms-and-metanorms.md) |
| 31 | [Simple Birth Rates (Wilensky 1997, NetLogo Biology)](ns-31-simple-birth-rates.md) |
| 32 | [Team Assembly (Guimerà, Uzzi, Spiro & Amaral 2005; NetLogo Networks)](ns-32-team-assembly.md) |
| 33 | [Language Change (Troutman & Wilensky 2007, NetLogo Social Science)](ns-33-language-change.md) |
| 34 | [epiDEM Basic (Yang & Wilensky 2011, NetLogo)](ns-34-epidem-basic.md) |
| 35 | [Simple Genetic Algorithm (Wilensky 1998, NetLogo Computer Science)](ns-35-simple-genetic-algorithm.md) |
| 36 | [Information cascade (Bikhchandani, Hirshleifer & Welch 1992)](ns-36-information-cascade.md) |

### Part 5: the third stress test

Chosen against the *Open items* list rather than against the grammar: each one was picked because something on that list said it could not be written. Four needed a package addition, and two of the additions closed entries that had been open since Part 3. Two more entries came off the list without any code changing at all.

| # | model |
|---|---|
| 37 | [Virus on a Network (Stonedahl & Wilensky 2008, NetLogo Networks)](ns-37-virus-on-a-network.md) |
| 38 | [Global cascades on random networks (Watts 2002)](ns-38-global-cascades-on-random-networks.md) |
| 39 | [Sznajd model (Sznajd-Weron & Sznajd 2000)](ns-39-sznajd-model.md) |
| 40 | [Naming Game (Baronchelli et al. 2006)](ns-40-naming-game.md) |
| 41 | [Minority Game (Challet & Zhang 1997)](ns-41-minority-game.md) |
| 42 | [Kirman's ants (Kirman 1993)](ns-42-kirmans-ants.md) |
| 43 | [Zero-intelligence traders in a double auction (Gode & Sunder 1993)](ns-43-zero-intelligence-traders.md) |
| 44 | [Fairness versus reason in the ultimatum game (Nowak, Page & Sigmund 2000)](ns-44-ultimatum-game.md) |
| 45 | [Hotelling's Law (Hotelling 1929; NetLogo Social Science)](ns-45-hotellings-law.md) |
| 46 | [The Beer Distribution Game (Sterman 1989)](ns-46-beer-distribution-game.md) |

### Part 6: the fourth stress test

Chosen to leave the corpus's home ground. The first forty-six models are mostly
opinion dynamics, evolutionary games and network processes. These ten are
entomology, organization theory, industrial economics, organizational search,
behavioural epidemiology, banking, cultural evolution, the evolution of
cooperation, market design and ecology. Six needed a package addition, and two
of them found bugs rather than gaps.

| # | model |
|---|---|
| 47 | [Response thresholds and the division of labour (Bonabeau, Theraulaz & Deneubourg 1996)](ns-47-response-thresholds-and-division-of-labour.md) |
| 48 | [A garbage can model of organizational choice (Cohen, March & Olsen 1972)](ns-48-garbage-can-model.md) |
| 49 | [The emergence of firms (Axtell 1999)](ns-49-emergence-of-firms.md) |
| 50 | [Adaptation on a rugged landscape (Kauffman 1993; Levinthal 1997)](ns-50-rugged-landscapes.md) |
| 51 | [Imitation dynamics of vaccination (Fu, Rosenbloom, Wang & Nowak 2011)](ns-51-vaccination-imitation.md) |
| 52 | [Bank runs and the sequential service constraint (Diamond & Dybvig 1983)](ns-52-bank-runs.md) |
| 53 | [Random copying and the neutral model (Bentley, Hahn & Shennan 2004)](ns-53-neutral-model.md) |
| 54 | [Indirect reciprocity by image scoring (Nowak & Sigmund 1998)](ns-54-image-scoring.md) |
| 55 | [Deferred acceptance (Gale & Shapley 1962)](ns-55-deferred-acceptance.md) |
| 56 | [Predator and prey without space (Lotka 1925; Volterra 1926)](ns-56-predator-prey.md) |

### Part 7: classic additions

| # | model |
|---|---|
| 57 | [Bass Diffusion (Bass 1969)](ns-57-bass-diffusion.md) |
| 58 | [Pólya Urn & Increasing Returns (Pólya 1930; Arthur 1989)](ns-58-polya-urn.md) |
| 59 | [Kuramoto Coupled Oscillators (Kuramoto 1975; Strogatz 2000)](ns-59-kuramoto.md) |
| 60 | [Moran Evolutionary Process (Moran 1958; Nowak 2006)](ns-60-moran-process.md) |
| 61 | [Altruistic Punishment in Public Goods (Fehr & Gächter 2002)](ns-61-altruistic-punishment.md) |
| 62 | [Lux–Marchesi Financial Market (Lux & Marchesi 1999)](ns-62-lux-marchesi.md) |
| 63 | [Scale-Free Epidemic Threshold (Pastor-Satorras & Vespignani 2001)](ns-63-epidemic-scale-free.md) |
| 64 | [Coevolutionary Voter Model (Holme & Newman 2006)](ns-64-coevolutionary-voter.md) |
| 65 | [Bush–Mosteller Learning in PD (Macy & Flache 2002)](ns-65-reinforcement-pd.md) |
| 66 | [Yard-Sale Wealth Condensation (Chakraborti 2002; Boghosian 2014)](ns-66-yard-sale.md) |
| 67 | [Galam Majority Rule (Galam 2002)](ns-67-galam-majority.md) |
| 68 | [Maslov Limit Order Book (Maslov 2000)](ns-68-limit-order-book.md) |

### Part 8: established models, five at a time

Planned in [the roadmap](../../dev/model-roadmap.md), added in batches.

| # | model |
|---|---|
| 69 | [DeGroot Learning (DeGroot 1974)](ns-69-degroot.md) |
| 70 | [Friedkin–Johnsen Influence with Stubbornness (Friedkin & Johnsen 1990)](ns-70-friedkin-johnsen.md) |
| 71 | [Relative Agreement and Extremism (Deffuant, Amblard, Weisbuch & Faure 2002)](ns-71-relative-agreement.md) |
| 72 | [Nonlinear q-Voter Model (Castellano, Muñoz & Pastor-Satorras 2009)](ns-72-q-voter.md) |
| 73 | [Voter Model with Zealots (Mobilia, Petersen & Redner 2007)](ns-73-zealots.md) |
| 74 | [CODA: Continuous Opinions, Discrete Actions (Martins 2008)](ns-74-coda.md) |
| 75 | [Assimilation and Contrast (Jager & Amblard 2005)](ns-75-assimilation-contrast.md) |
| 76 | [Three-State Constrained Voter (Vazquez, Krapivsky & Redner 2003)](ns-76-constrained-voter.md) |
| 77 | [Language Death (Abrams & Strogatz 2003)](ns-77-language-death.md) |
| 78 | [Complex Contagion (Centola & Macy 2007)](ns-78-complex-contagion.md) |
| 79 | [Talk of the Network: Word of Mouth (Goldenberg, Libai & Muller 2001)](ns-79-word-of-mouth.md) |
| 80 | [Influence Maximisation (Kempe, Kleinberg & Tardos 2003)](ns-80-influence-maximisation.md) |
| 81 | [Majority Rule in Groups of Three (Krapivsky & Redner 2003)](ns-81-majority-rule.md) |
| 82 | [The Communication Structure of Epistemic Communities (Zollman 2007)](ns-82-epistemic-networks.md) |

## Reproducing the numbers

Every table in these files came from a script in
[`scripts/`](scripts/README.md), run at the size and seed the script names.
Each script also writes the figure its page embeds, into `figures/`. The
`testthat` cases run the same models at reduced scale so the suite stays quick.
The scripts are what reproduce the published tables.

```
Rscript models/non-spatial/scripts/ns-43-zero-intelligence-traders.R
```

The scripts need `tidyABM` and `ggplot2` installed.

Most of the scripts take a few minutes. The longest is about twenty. Sizes were
chosen so that each script finishes in one sitting, and where a run is too short
to settle, which happens once, with Kirman's ants, the file says so rather than
quoting a converged number it did not reach.
