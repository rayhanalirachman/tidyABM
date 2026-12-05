# 0003. The run loop writes in place only to vectors no R code can see

Status: accepted. Recorded 2026-12-05 from `src/runloop/mod.rs`. The in-place machinery
dates from wave 2; the block-marker and character-column rules are from wave 4.

## Context

* R has value semantics. Modifying an R vector that some R variable can still see
  changes that variable behind the user's back.
* Allocating a fresh column for every rule write, every tick, makes the R garbage
  collector a large share of the run time. It was 13% of WolfSheep-large before wave 4.

## Decision

* **The private set.**
  * The loop keeps a thread-local set of vectors that only it holds, `PRIVATE_SEXPS`.
    These are the current state list, the groups list, the group frames, and the bare
    atomic columns and tick scalars it allocated during `RunLoop::run`.
  * Only members are written in place: `with_elt`, `set_tick`, `can_write_in_place`,
    `write_col_in_place`, `commit_group_col`.
  * Everything else is committed into a fresh vector or a shallow copy of its container.
* **The set is cleared before any R code can run:** `put`, `call_r`, `eval_r`,
  `materialize_match`, `log_groups`.
* **Block markers.**
  * `abm_repeat()` and nested-step block markers run no R code, so they keep the set.
  * The block-begin stash of the standing match is the one alias a marker creates. That
    match and its columns leave the set (`private_remove_tree`).
* **Character columns.**
  * They are written with `SET_STRING_ELT`, which keeps R's write barrier, and only
    where the `CHARSXP` changes.
  * The values are `CHARSXP`s already kept alive by their source vectors or the compiled
    program, and `SET_STRING_ELT` does not allocate.
* **Hashing.** The set uses a one-multiply pointer hash (`PtrHasher`). It is queried on
  every column write and list update, and SipHash's DoS resistance buys nothing for
  addresses.

## Consequences

* Any new path from the loop into R must clear the set first. Forgetting to do so lets R
  code see a vector change under it.
* `register_group_frame` must be called for every frame a kernel builds. Otherwise that
  frame's writes allocate again (correct, only slower).
* The gctorture test (`TIDYABM_GCTORTURE=run`, test-rust-loop.R) stresses this path.
