# Issues from the Rust comment audit (2026-12-05): drafts, not filed

Items 1 and 2 come from "excuse" comments: they explained away a hack or a gap, so the
comment was deleted and the fix is filed here instead. Items 3 and 4 are not excuses.
They are debt found while reading every comment.

---

## 1. Remove the unused `rng` argument of `RunLoop$new()`

* **Where:**
  * `RunLoop::new` (`src/rust/src/runloop/mod.rs`) takes `rng: Sexp` and drops it with
    `let _ = rng;`.
  * `R/run-loop.R:215` still passes it.
* **Why:** the loop has saved `.Random.seed` itself (`RunLoop::save_seed`) since the R
  callback was retired. The argument now only exists so the call site does not change.
  The comment that justified it was deleted in the audit.
* **Fix:**
  * Drop the parameter in Rust.
  * Drop the argument and the `rng <- function() NULL` stub (`R/run-loop.R:204`).
  * Run `savvy-cli update .`.
* **Done when:** the full suite passes under `TIDYABM_ENGINE=both`.

## 2. Test `sample_int()` without replacement at `size > n / 2` for a large `n`

* **Where:** `tidyabm-core/src/sample.rs`, the test `large_n_redraws_duplicates_over_the_whole_range`.
* **Why:** the selection path is chosen whenever `size > n / 2`, even for `n > 1e7`. No
  test covers it at a large `n`, because the Rust unit test would allocate `n` values.
  The comment that recorded the gap was deleted in the audit.
* **Fix:** add a differential test in `tests/testthat/test-rust-rng.R` against
  `sample.int(n, size)`, with `n` just above `1e7` and `size = n / 2 + 1`. The test
  should be skipped on CRAN, because of memory.
* **Done when:** the test passes and `.Random.seed` matches R's after the call.

## 3. Replace integer kind and mode codes with enums

* **Where:** the step plans in `src/rust/src/runloop/mod.rs` and the code that reads
  them:
  * `kinds` (1 to 19)
  * `MovePlan.mode` (0 to 6)
  * `MatchPlan.pair` (1 to 5)
  * the `abm_tell()` `.resolve` code (0 to 8)
  * the `fns` / `fused_ops` / `vkind` / `part` codes
  * `Node::RDist`'s kind
  * `Host::math2()`'s kind
* **Why:** each code's meaning lives only in a doc comment on the field. Kernels in other
  files compare raw numbers, for example `mt.pair == 4`, `pair != 5`,
  `mv.mode == 5 || mv.mode == 6` and `f < 5`. A renumbering on the R side
  (`rl_prep()`) would compile and silently change behaviour.
* **Fix:**
  * Decode each code once in `parse_plan` into a Rust enum, and decline on an unknown
    value.
  * Match on the enum in the kernels.
  * The field comments then become the variant names.
* **Done when:** no kernel compares a plan code with an integer literal, and the oracle
  is unchanged (291 IDENTICAL).

## 4. Rename `eval_fr8`

* **Where:** `tidyabm-core/src/expr.rs`, `fn eval_fr8`.
* **Why:** the name refers to a feature-request number in a plan outside the repository.
  The audit removed those references from the comments, but the identifier still
  carries one.
* **Fix:** rename it after what it holds, for example `eval_rare` (the `If`, `Draw1`,
  `Cast` and `Abs` nodes kept out of `eval()`'s frame).
