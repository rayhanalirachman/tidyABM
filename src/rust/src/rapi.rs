//! Hand-written declarations of the C functions the bridge calls: R's public API
//! (decision D13, dev/CONTRIBUTING-rust.md) and tidyABM's own long-double helper
//! `src/reduce.c`.
//!
//! Every R function here uses R's global state, so it may only be called on the R main
//! thread. Those that can raise an R condition (`GetRNGstate()` on a broken
//! `.Random.seed`, `R_pow()` for huge exponents, anything that allocates) are called
//! only inside [`protect`] (dev/adr/0005).

use savvy::ffi::SEXP;
use std::os::raw::c_int;

extern "C" {
    pub static R_NilValue: SEXP;

    // R_ext/Random.h
    pub fn GetRNGstate();
    pub fn PutRNGstate();
    pub fn unif_rand() -> f64;
    pub fn norm_rand() -> f64;
    pub fn exp_rand() -> f64;
    pub fn R_unif_index(dn: f64) -> f64;

    // Rmath.h (the header maps rnorm to Rf_rnorm etc.; these are the exported names)
    pub fn Rf_runif(a: f64, b: f64) -> f64;
    pub fn Rf_rnorm(mu: f64, sigma: f64) -> f64;
    pub fn Rf_rlnorm(meanlog: f64, sdlog: f64) -> f64;
    pub fn Rf_rexp(scale: f64) -> f64;
    // Rmath's distribution functions (pnorm, qnorm, plogis)
    pub fn Rf_pnorm5(x: f64, mu: f64, sigma: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qnorm5(p: f64, mu: f64, sigma: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_plogis(x: f64, location: f64, scale: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_rpois(mu: f64) -> f64;
    pub fn Rf_rbinom(size: f64, prob: f64) -> f64;
    pub fn Rf_rbeta(a: f64, b: f64) -> f64;
    pub fn Rf_rgamma(shape: f64, scale: f64) -> f64;
    pub fn Rf_rgeom(p: f64) -> f64;
    pub fn R_pow(x: f64, y: f64) -> f64;
    // distribution and special functions (Rmath)
    pub fn Rf_dnorm4(x: f64, mu: f64, sigma: f64, log_p: c_int) -> f64;
    pub fn Rf_dlogis(x: f64, location: f64, scale: f64, log_p: c_int) -> f64;
    pub fn Rf_dunif(x: f64, a: f64, b: f64, log_p: c_int) -> f64;
    pub fn Rf_punif(q: f64, a: f64, b: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qunif(p: f64, a: f64, b: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dexp(x: f64, scale: f64, log_p: c_int) -> f64;
    pub fn Rf_pexp(q: f64, scale: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qexp(p: f64, scale: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dbinom(x: f64, n: f64, p: f64, log_p: c_int) -> f64;
    pub fn Rf_pbinom(q: f64, n: f64, p: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qbinom(p: f64, n: f64, prob: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dpois(x: f64, lambda: f64, log_p: c_int) -> f64;
    pub fn Rf_ppois(q: f64, lambda: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qpois(p: f64, lambda: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dgeom(x: f64, prob: f64, log_p: c_int) -> f64;
    pub fn Rf_pgeom(q: f64, prob: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qgeom(p: f64, prob: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dlnorm(x: f64, meanlog: f64, sdlog: f64, log_p: c_int) -> f64;
    pub fn Rf_plnorm(q: f64, meanlog: f64, sdlog: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qlnorm(p: f64, meanlog: f64, sdlog: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dbeta(x: f64, a: f64, b: f64, log_p: c_int) -> f64;
    pub fn Rf_pbeta(q: f64, a: f64, b: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_dgamma(x: f64, shape: f64, scale: f64, log_p: c_int) -> f64;
    pub fn Rf_pgamma(q: f64, shape: f64, scale: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qgamma(p: f64, shape: f64, scale: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_qlogis(p: f64, location: f64, scale: f64, lower: c_int, log_p: c_int) -> f64;
    pub fn Rf_beta(a: f64, b: f64) -> f64;
    pub fn Rf_lbeta(a: f64, b: f64) -> f64;
    pub fn Rf_choose(n: f64, k: f64) -> f64;
    pub fn Rf_lchoose(n: f64, k: f64) -> f64;
    pub fn Rf_gammafn(x: f64) -> f64;
    pub fn Rf_lgammafn(x: f64) -> f64;
    pub fn Rf_digamma(x: f64) -> f64;
    pub fn Rf_fround(x: f64, digits: f64) -> f64;
    pub fn Rf_fprec(x: f64, digits: f64) -> f64;

    // R_ext/Utils.h ("Writing R Extensions", 6.7.2): in-place descending sort with index
    pub fn Rf_revsort(a: *mut f64, ib: *mut c_int, n: c_int);
}

extern "C" {
    // src/unwind.c: savvy's `unwind_protect` without saving the signal mask
    fn tidyabm_unwind_protect(
        fun: unsafe extern "C" fn(*mut std::os::raw::c_void) -> SEXP,
        data: *mut std::os::raw::c_void,
    ) -> SEXP;
    // src/unwind.c: no attributes (1), some (0), unknown (-1, R before 4.5)
    pub fn tidyabm_bare(x: SEXP) -> c_int;
    // src/unwind.c: how many attributes (never allocates or raises)
    pub fn tidyabm_attr_count(x: SEXP) -> c_int;
    // src/unwind.c: vectors whose length can change in place (R 4.6; a fixed length and a
    // room of 0 before); the first and the last allocate or raise, `room` neither
    pub fn tidyabm_alloc_room(t: SexpType, n: isize, cap: isize) -> SEXP;
    pub fn tidyabm_room(x: SEXP) -> isize;
    pub fn tidyabm_set_length(x: SEXP, n: isize);
    // src/chr.c: a character vector as places in its distinct strings
    pub fn tidyabm_chr_init(dll: *mut savvy::ffi::DllInfo);
    pub fn tidyabm_chr_new(at: SEXP, s: SEXP) -> SEXP;
    pub fn tidyabm_chr_parts(x: SEXP) -> SEXP;
    pub fn R_PreserveObject(x: SEXP);
    pub fn R_ReleaseObject(x: SEXP);
}

/// Run `f` inside `R_UnwindProtect` (src/unwind.c): an R error or a warning turned
/// into one does not unwind through Rust frames but comes back as
/// `savvy::Error::Aborted`, which R re-raises once the entry point returns.
///
/// `f` runs inside a C callback, so it must not panic (a panic there aborts the
/// process); being `Copy`, it can capture only plain data such as numbers and raw
/// pointers.
///
/// # Safety
///
/// Call it on the R main thread only (it enters R).
pub unsafe fn protect<F: FnOnce() + Copy>(f: F) -> savvy::Result<()> {
    unsafe extern "C" fn call<F: FnOnce() + Copy>(data: *mut std::os::raw::c_void) -> SEXP {
        // SAFETY: `data` points at the caller's `F`, alive for the whole call.
        let f = unsafe { *(data as *const F) };
        f();
        // SAFETY: reading a static of R's.
        unsafe { R_NilValue }
    }
    let mut g = f;
    // SAFETY: main thread (caller's contract); the C side catches R's longjmp and
    // returns the unwind token tagged in its low bit.
    let res = unsafe { tidyabm_unwind_protect(call::<F>, (&mut g as *mut F).cast()) };
    if res as usize & 1 == 1 {
        return Err(savvy::Error::Aborted(res));
    }
    Ok(())
}

/// [`protect`] for a closure that returns a plain value (a number, a raw pointer, a
/// `SEXP`); `init` is returned only if R raised, and is then discarded.
///
/// # Safety
///
/// As [`protect`].
pub unsafe fn protect_value<T: Copy, F: FnOnce() -> T + Copy>(init: T, f: F) -> savvy::Result<T> {
    let mut out = init;
    let p: *mut T = &mut out;
    // SAFETY: caller's contract; `p` points at `out`, alive for the whole call.
    unsafe { protect(move || *p = f()) }?;
    Ok(out)
}

// The column store (`store.rs`): R's public API for vectors,
// attributes and identity ("Writing R Extensions", 5.9 and 6.21). Main thread only.
// `TYPEOF`, `Rf_xlength`, `SET_STRING_ELT` and `VECTOR_ELT` neither allocate nor
// raise; the rest may
// allocate (ALTREP data pointers materialise, attribute copies allocate) and so may
// raise an R error, and are called only inside `protect`.
pub type SexpType = std::os::raw::c_uint;
pub const CLOSXP: SexpType = 3;
pub const SPECIALSXP: SexpType = 7;
pub const BUILTINSXP: SexpType = 8;
pub const LGLSXP: SexpType = 10;
pub const INTSXP: SexpType = 13;
pub const REALSXP: SexpType = 14;
pub const STRSXP: SexpType = 16;
pub const VECSXP: SexpType = 19;

extern "C" {
    pub static R_NaString: SEXP;
    pub static R_NaReal: f64;
    pub static R_NaN: f64;
    pub static R_NamesSymbol: SEXP;

    pub fn TYPEOF(x: SEXP) -> SexpType;
    pub fn Rf_xlength(x: SEXP) -> isize;
    pub fn Rf_allocVector(t: SexpType, n: isize) -> SEXP;
    pub fn Rf_protect(x: SEXP) -> SEXP;
    pub fn Rf_unprotect(n: c_int);
    pub fn REAL_RO(x: SEXP) -> *const f64;
    pub fn INTEGER_RO(x: SEXP) -> *const c_int;
    // never allocate or raise: NULL for an ALTREP vector without data in memory
    pub fn REAL_OR_NULL(x: SEXP) -> *const f64;
    pub fn INTEGER_OR_NULL(x: SEXP) -> *const c_int;
    pub fn DATAPTR_OR_NULL(x: SEXP) -> *const std::ffi::c_void;
    pub fn LOGICAL(x: SEXP) -> *mut c_int;
    pub fn STRING_PTR_RO(x: SEXP) -> *const SEXP;
    pub fn SET_STRING_ELT(x: SEXP, i: isize, v: SEXP);
    pub fn VECTOR_ELT(x: SEXP, i: isize) -> SEXP;
    pub fn Rf_getAttrib(x: SEXP, name: SEXP) -> SEXP;
    pub fn Rf_setAttrib(x: SEXP, name: SEXP, value: SEXP) -> SEXP;
    pub fn SHALLOW_DUPLICATE_ATTRIB(to: SEXP, from: SEXP);
    pub fn R_compute_identical(x: SEXP, y: SEXP, flags: c_int) -> c_int;

    // the expression evaluator
    pub fn Rf_install(name: *const std::os::raw::c_char) -> SEXP;
    pub fn Rf_GetOption1(tag: SEXP) -> SEXP;
    pub fn Rf_eval(e: SEXP, env: SEXP) -> SEXP;
    pub fn R_CHAR(x: SEXP) -> *const std::os::raw::c_char;
    pub fn LOGICAL_RO(x: SEXP) -> *const c_int;

    // the Rust tick loop (full-Rust stage 1): R callbacks and state lists
    pub static R_GlobalEnv: SEXP;
    pub static R_BlankString: SEXP;
    pub fn Rf_cons(car: SEXP, cdr: SEXP) -> SEXP;
    pub fn R_NewEnv(enclos: SEXP, hash: c_int, size: c_int) -> SEXP;
    pub fn Rf_defineVar(sym: SEXP, value: SEXP, env: SEXP);
    pub fn Rf_lcons(car: SEXP, cdr: SEXP) -> SEXP;
    pub fn Rf_ScalarInteger(x: c_int) -> SEXP;
    pub fn SET_VECTOR_ELT(x: SEXP, i: isize, v: SEXP) -> SEXP;
    pub fn STRING_ELT(x: SEXP, i: isize) -> SEXP;
    // native tick book-keeping
    pub fn Rf_mkChar(s: *const std::os::raw::c_char) -> SEXP;
    // R_ext/Utils.h: honour Ctrl-C in long native runs
    pub fn R_CheckUserInterrupt();
    // saving `.Random.seed` before a native attempt that draws (R >= 4.2)
    pub fn R_existsVarInFrame(rho: SEXP, sym: SEXP) -> c_int;
}

// src/reduce.c (tidyABM's own C; pure computation, safe on any thread)
extern "C" {
    pub fn tidyabm_ld_bytes() -> c_int;
    #[cfg(not(any(target_arch = "aarch64", target_os = "windows")))]
    pub fn tidyabm_ld_sum(x: *const f64, n: isize, narm: c_int) -> f64;
    #[cfg(not(any(target_arch = "aarch64", target_os = "windows")))]
    pub fn tidyabm_ld_prod(x: *const f64, n: isize, narm: c_int) -> f64;
    pub fn tidyabm_ld_mean(x: *const f64, n: isize) -> f64;
    pub fn tidyabm_ld_mean_int(x: *const i32, n: isize) -> f64;
    pub fn tidyabm_ld_cumsum(x: *const f64, out: *mut f64, n: isize);
    pub fn tidyabm_ld_cumprod(x: *const f64, out: *mut f64, n: isize);
    pub fn tidyabm_ld_cov(x: *const f64, y: *const f64, n: isize) -> f64;
    pub fn tidyabm_ld_cov_narm(x: *const f64, n: isize) -> f64;
    pub fn tidyabm_ld_cor(x: *const f64, y: *const f64, n: isize, out: *mut f64);
    pub fn tidyabm_mod(
        x: *const f64,
        nx: isize,
        y: *const f64,
        ny: isize,
        out: *mut f64,
        n: isize,
        div: c_int,
    ) -> c_int;
    pub fn tidyabm_ld_group_sum(
        x: *const f64,
        g: *const i32,
        n: isize,
        out: *mut f64,
        ngroups: c_int,
        narm: c_int,
    ) -> c_int;
}
