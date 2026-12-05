# Architecture decision records: Rust engine

Decisions that shape the Rust engine (`src/rust/`) and that no single line of code shows.
They were recorded on 2026-12-05 from the module comments they replace; the code now
points here instead of restating them.

| ADR | Decision |
|---|---|
| [0001](0001-transactional-steps-decline-to-r.md) | Native steps are transactional and decline to R |
| [0002](0002-r-random-stream.md) | Every draw comes from R's generator, through its public C API |
| [0003](0003-in-place-writes-to-private-vectors.md) | The run loop writes in place only to vectors no R code can see |
| [0004](0004-column-store-mirrors.md) | The column store keeps R mirrors, copies in lazily, pools strings |
| [0005](0005-panics-and-r-conditions.md) | Panics and R conditions never cross the FFI boundary |
| [0006](0006-own-generator-in-the-run-loop.md) | The run loop draws from tidyABM's own generator by default (narrows 0002) |

Recorded elsewhere, not repeated here: no code from R's sources and the public R API
only (decision D13), and the platform math library for the elementary functions
(`Node::Libm`). Both are in
[`../CONTRIBUTING-rust.md`](../CONTRIBUTING-rust.md).

Comments that explain one line's R semantics (why a case declines, which of two NaNs
R keeps, an R expression the code mirrors) stay next to that line.
