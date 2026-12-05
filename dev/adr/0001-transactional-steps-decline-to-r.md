# 0001. Native steps are transactional and decline to R

Status: accepted. Recorded 2026-12-05 from `src/runloop/mod.rs`, `src/expr.rs` and
`tidyabm-core/src/expr.rs`.

## Context

The Rust engine must give the same state and the same `.Random.seed` as the R engine,
bit for bit (`TIDYABM_ENGINE=both` checks it). Some cases are impossible or not worth
reproducing in Rust: where R warns or errors, or where R's bits cannot be matched
exactly. Examples are an integer overflow, `log()` of a negative number, a NaN reaching
`pmin()`, a non-ASCII string comparison, or a size rule dplyr rejects.

## Decision

* **The evaluator never guesses.** In every such case it returns `Decline` (the R entry
  point `RxProgram$eval()` returns `NULL`). The whole step then runs on the R path, from
  the state and random stream it started from, so the user sees R's own condition.
* **Native steps are transactional.**
  * Everything is evaluated first, and committed only if nothing declined. A declined
    step leaves the state as it was.
  * The loop saves `.Random.seed` (`RunLoop::save_seed`, the object itself, not a copy)
    before any native attempt that may draw. The R side restores it before replaying.
  * A decline after draws is therefore final for that attempt, never a partial result.
* **The run loop.**
  * `RunLoop` owns the run's `state`, the R engine's own state list, for the whole run.
  * A native step reads the state's column vectors in place.
  * Every other step, and every run of consecutive such steps, is one call back into R
    (`seg`). That call runs the R engine's `run_step()` on the same state object, with
    zero copy.
  * The tick book-keeping (`tick`) is an R callback, unless it can be done natively.
* **Plans are compiled once per schema.**
  * A native step is compiled by an R callback (`prep`) for the state's schema, and kept
    until the schema changes.
  * A step that declines `DECLINES_BEFORE_SKIP` times in a row is left to R until the
    schema changes, because each attempt costs its input checks for nothing.
* **R errors raised inside a callback** unwind through `R_UnwindProtect` only (see
  [0005](0005-panics-and-r-conditions.md)).

## Consequences

* Coverage grows one shape at a time. A shape the engine does not handle costs a
  decline, not a wrong answer. `rs_rx_reason()` and the run loop's `stats()` say which
  steps decline.
* Any code that commits before every evaluation has succeeded breaks parity. The
  `// commit` markers in the step kernels show where evaluation ends.
