# 0004. The column store keeps R mirrors, copies in lazily, pools strings

Status: accepted. Recorded 2026-12-05 from `src/store.rs` and
`tidyabm-core/src/store.rs`.

## Context

* The store holds a run's agent groups (a named list of tibbles) as typed Rust columns.
  It records snapshots and stacks them into `abm_run()`'s result.
* Every crossing between R and Rust costs time:
  * savvy's per-element `set_elt` costs about 220 ns a string.
  * Copying in, with the attribute check, cost about 9 µs per changed column at
    n = 441, more than most steps' own work.

## Decision

* **Bit formats.**
  * Doubles, integers and logicals are copied bit for bit, NA payloads included.
  * A character column becomes codes into a pool of R's own `CHARSXP`s, one code per
    `CHARSXP`, so equal codes are R-identical strings. Exporting it allocates no string
    and gives back the very `CHARSXP`s R had.
* **Attributes.** A typed column with attributes (factor, Date, names) keeps them on a
  zero-length donor vector, and gets them back with `SHALLOW_DUPLICATE_ATTRIB()`.
* **Opaque columns.** Anything else (list columns, complex, raw) is an opaque, preserved
  R object. `tidyabm-core` never holds an R object: R-specific values are the bridge's
  handle type `H`.
* **Mirrors.**
  * A column, a group and the list of groups may keep an R object that holds exactly
    their Rust values.
  * While Rust has not changed them, `export()` returns that object (no copy), and
    `load()` recognises it by address and copies nothing.
  * The write API (`AgentStore::set_col`) drops the column's, the group's and the
    list's mirrors in one place, so `export()` never hands R a stale object.
  * Snapshots keep no mirrors.
* **Lazy copy-in (the "rust" engine, `use_mirror = TRUE`).**
  * A typed column R hands over is kept as the R vector, which is its own mirror.
  * Its values are copied into Rust only when a snapshot that may reach the result is
    taken (`AgentStore::materialise`).
* **The "both" engine (`use_mirror = FALSE`).** Every column is copied in at once, and
  every value R reads back was converted from Rust, so the differential harness keeps
  checking the conversions.
* **Lifetime and safety.** Every R object the store holds is kept alive through savvy's
  preserved list (`Kept`). Every R call that may allocate or raise runs inside
  `rapi::protect`, on the main thread only.

## Consequences

* The "rust" and "both" engines exercise different store paths on purpose. A bug in the
  conversions shows up only under "both".
* The stacking (`assemble`) handles only typed columns without attributes and one type
  per name. Anything else returns `None`, and R stacks the snapshots itself.
