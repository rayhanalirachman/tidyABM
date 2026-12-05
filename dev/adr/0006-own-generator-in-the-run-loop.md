# 0006. The run loop draws from tidyABM's own generator by default

Status: accepted, 2026-12-05. Narrows [0002](0002-r-random-stream.md): R's generator
remains the source of every draw outside the run loop, and inside it under
`tidyABM.rng = "r"`.

## Context

* After wave 4, R's generator was the largest single cost in draw-heavy models: about
  25 ms of Wealth-large's 50 ms. That is more than Agents.jl's whole run (7 ms).
  * `R_unif_index()` builds each index from 16-bit pieces of `unif_rand()`, with
    rejection.
  * Each native step that draws also loads and saves `.Random.seed`.
* D13 forbids copying R's code, not using another generator.
* Matching R's stream draw for draw is a testing aid. A stochastic model needs
  reproducibility (the same seed, the same run) and correct distributions, not R's
  particular sequence. The owner decided on 2026-12-05 to give up exact identity with
  the R engine by default.

## Decision

* **Two modes.** `options(tidyABM.rng = "fast")` is the default; `"r"` keeps R's
  generator. The R side passes the mode to `RunLoop::run` as the sixth element of
  `has`.
* **The generator.** `tidyabm-core/src/xoshiro.rs` implements xoshiro256++, written
  from Blackman and Vigna's paper.
  * Uniforms are in the open interval (0, 1).
  * Indices use Lemire's unbiased multiply-shift with rejection.
  * Normals use Marsaglia's polar method.
* **Seeding.**
  * At the start of each run, `FastScope::begin` takes four uniforms from R's
    stream and expands them with SplitMix64.
  * So `set.seed()` and `abm_run(seed =)` still reproduce a run, and each replicate
    or sweep run (which re-seeds R) gets its own stream.
  * Dropping the scope ends the mode.
* **What draws from it.** `RRng` holds the generator while a `FastScope` is active.
  * From it: `unif`, `norm`, `exp`, index draws, and `Rf_runif`/`Rf_rnorm`/
    `Rf_rlnorm`/`Rf_rexp` with their parameters.
  * Every other Rmath variate (`rbinom`, `rpois`, `rgamma`, `rbeta`, `rgeom`) loads
    R's state on first use and draws from R. The two streams interleave
    deterministically.
* **Unaffected.** Steps the loop hands to R, the "r" engine and the "both" engine use
  R's generator.

## Consequences

* Draw-heavy models run about twice as fast: Wealth-large 50 to 27 ms, Deffuant 39
  to 17 ms, SIR 83 to 49 ms, WolfSheep 63 to 42 ms.
* Under the default, `"auto"`/`"rust"` results differ from the `"r"` engine's for any
  model that draws natively. The engines vignette says so.
* The differential suite keeps checking the engine's logic under `"r"` (the test
  helper sets it). The fast generator has its own tests:
  * unit tests in `xoshiro.rs` (range, uniformity, normal moments, determinism);
  * `test-rust-rng.R` (reproducibility, distributions, interleaving with R's stream).
* Tests that pin one seed's exact outcome fail under `TIDYABM_RNG=fast` by design.
  Over 12 seeds, the sex-ratio model's final share averaged 0.484 under both
  generators.

Bulk draws (64 or more of `Unif`, `runif`, `Index`) and large shuffles come from four
independent xoshiro256++ lanes seeded from the main generator, and the coin flips of
role assignment from the bits of its words. The stream differs from the single-lane one
but is fixed for a seed; the unit tests in `xoshiro.rs` and the fast-mode tests in
`test-rust-rng.R` cover it.
