# tidyABM: Agent-Based Modelling with Tidy Data and a Declarative Grammar

A declarative grammar for writing agent-based models (ABMs) in R. Models
are described as data rather than as loops, in three parts:
'abm_setup()' declares the agent population, an optional network and
shared globals; 'abm_go()' declares an ordered sequence of typed steps
(matching, rules, births, deaths and global updates) replayed once per
tick; and 'abm_run()' takes the two and returns the result. Agents are
stored as tibbles and rules are written as 'dplyr'-style formulas, so a
model reads as a specification and its output is tidy data ready for
analysis. The design follows the block structure of 'NetLogo' (setup /
go) while keeping the interface idiomatic to the tidyverse.

## Options

`options(tidyABM.engine = )` (`"auto"`, `"r"`, `"rust"`, `"both"`),
`tidyABM.rng` (`"fast"`, `"r"`), `tidyABM.threads` (threads for the Rust
loop; default the number of cores, at most 8) and `tidyABM.cores` (cores
for a sweep) are described in
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md).

## See also

Useful links:

- <https://rayhanalirachman.github.io/tidyABM/>

- <https://rayhanalirachman.r-universe.dev/tidyABM>

- <https://github.com/rayhanalirachman/tidyABM>

- Report bugs at <https://github.com/rayhanalirachman/tidyABM/issues>

## Author

**Maintainer**: Rayhan Ali Rachman <rayhanalirachman@gmail.com>

Authors:

- Rayhan Ali Rachman <rayhanalirachman@gmail.com>

Other contributors:

- The authors of the dependency Rust crates (see inst/AUTHORS file for
  details) \[contributor\]
