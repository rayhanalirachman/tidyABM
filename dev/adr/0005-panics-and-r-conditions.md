# 0005. Panics and R conditions never cross the FFI boundary

Status: accepted. Recorded 2026-12-05 from `src/lib.rs`, `src/rapi.rs` and
`tidyabm-core/src/lib.rs`.

## Context

* A Rust panic unwinding into R's C frames is undefined behaviour.
* An R error or warning (under `options(warn = 2)` or an exiting
  `tryCatch(warning = )`) longjmps. If that longjmp skips Rust frames, their destructors
  never run.
* savvy's own panic hook prints through R's console API from whichever thread
  panicked. A worker thread must never call R.

## Decision

* **Every entry point runs its body under `run()`** (`tidyabm_core::guard`).
  * While the body runs, the process-wide panic hook is a silent one. The panic
    message travels in the payload and becomes an error whose message starts with
    `PANIC_PREFIX`. The R side raises it as `tidyABM_rust_panic`.
  * A worker's panic comes back through `JoinHandle::join()` and is re-raised on the
    calling thread with `resume_unwind`.
  * The previous hook is restored before returning. The hook is global state, so
    `guard` is called only from the R main thread.
* **Typed errors** carry `ERROR_PREFIX` and are raised in R as `tidyABM_rust_error`.
  Rust never formats user-facing messages.
* **R calls that may raise.** Every R API call that may raise an R condition runs inside
  `rapi::protect` (`R_UnwindProtect`, through `src/unwind.c`). The condition comes back
  as `savvy::Error::Aborted`, and R re-raises it once the entry point has dropped
  everything it kept.
  * The closure passed to `protect` runs inside a C callback, so it must not panic. A
    panic there aborts the process.
  * Being `Copy`, the closure captures only plain data (numbers, raw pointers).

## Consequences

* Every new `extern "C"` call that can raise must go through `protect`. The `// SAFETY:`
  comment required on each `unsafe` block (CONTRIBUTING-rust.md) states this per call.
* Tests for the worker-thread panic path use `on_worker` (`rs_test_panic`).
