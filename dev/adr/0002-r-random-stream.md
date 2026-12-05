# 0002. Every draw comes from R's generator, through its public C API

Status: accepted; narrowed by [0006](0006-own-generator-in-the-run-loop.md) (inside the
run loop, by default, draws come from tidyABM's own generator). Recorded 2026-12-05 from `src/rng.rs`, `src/rapi.rs` and
`tidyabm-core/src/sample.rs`.

## Context

A model run with the Rust engine must leave `.Random.seed` exactly where the R engine
leaves it, for whatever `RNGkind()` the user set. R's sources are GPL, and the package
is MIT (D13), so R's generators and sampling code cannot be ported.

## Decision

* **R makes every draw.**
  * Every draw is made by R's own generator through its public C API: `unif_rand`,
    `norm_rand`, `exp_rand`, `R_unif_index`, and the Rmath variate functions.
  * So the stream is R's by construction. Rust only decides how many draws to make and
    what to do with them.
* **Sampling algorithms are written from the documentation.**
  * The algorithms in `tidyabm-core/src/sample.rs` (index draws, partial Fisher-Yates,
    the hash variant above `n > 1e7`, Walker's alias method, descending-sort scans) are
    textbook ones.
  * They are pinned down by differential tests against `sample.int()`
    (`tests/testthat/test-rust-rng.R`).
  * The `RDraws` trait keeps them testable without R.
* **Main thread only.**
  * R's RNG is touched only on the R main thread, between `GetRNGstate()` and
    `PutRNGstate()`.
  * `with_rng` is the only way to get an `RRng`. The token is neither `Send` nor
    `Sync`, so it cannot reach a worker thread.
* **`PutRNGstate()` runs on every exit path:** a normal return, a returned error and a
  panic (re-raised afterwards). `.Random.seed` always holds the state after the draws
  actually made, and the R code that runs next continues the same stream.
* **Calls that may raise an R condition** run under `rapi::protect`: `GetRNGstate()`,
  `PutRNGstate()`, the Rmath variate functions, and `R_pow()`, which warns for huge
  exponents. `unif_rand` and `R_unif_index` raise nothing under the verified
  `RNGkind()`s (no user-supplied generator), so they are called directly.
* **Validate before drawing.** Argument checks run before the generator is loaded, so an
  error never consumes draws.
* **Grouped draws are laid out group-major.**
  * Under a standing match, a rule evaluated per `.group_id` group takes its `runif()`
    draws group by group.
  * The whole-vector fast path (`RxProgram::compute_one_taped`) draws them in the same
    order, group-major and site-minor, before evaluating.
  * `runif_sites_of` is exhaustive on purpose: a new `Node` must be decided there.

## Consequences

R's generator dominates the profile of draw-heavy models (Wealth, Deffuant, the SIR
match step), and that cost cannot be optimised away under D13.
