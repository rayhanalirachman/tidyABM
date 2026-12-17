//! The Rust-driven run: `RunLoop` owns the run's `state` (the R engine's own state
//! list) and drives the tick loop, running native steps here and every other step
//! through one R callback. Steps are transactional and decline to R (dev/adr/0001);
//! writes go in place only to vectors no R code can see (dev/adr/0003).

use crate::expr::{self, RxProgram};
use crate::rapi::{self, INTSXP, STRSXP, VECSXP};
use crate::store::{self, build, keep, List, H};
use crate::{reduce, run, typed_error};
use savvy::ffi::SEXP;
use savvy::{savvy, IntegerSexp, LogicalSexp, NullSexp, OwnedListSexp, Sexp};
use tidyabm_core::expr::{Decline, Vals};

mod match_step;
mod move_step;
mod neighbours;
mod population;
mod rules;
mod seq;
mod tell_link;

use match_step::exec_match;
use move_step::exec_move;
use neighbours::{exec_cross, exec_nb, exec_nb1, exec_nb_view, exec_nbw};
use population::{exec_birth, exec_death};
use rules::{exec_by, exec_global, exec_global_bool, exec_global_by, exec_rules};
use seq::exec_seq;
use tell_link::{exec_draw, exec_link, exec_pairs, exec_tell};

/// `f(ints...)` evaluated in R.
///
/// # Safety
///
/// Main thread; `fun` is kept by the caller. The value is returned unprotected:
/// the caller keeps it at once, or it is already bound in the loop's context
/// environment (the state callbacks bind what they return).
unsafe fn eval_r(fun: SEXP, ints: &[i32]) -> savvy::Result<SEXP> {
    private_clear();
    let (p, n) = (ints.as_ptr(), ints.len());
    // SAFETY: caller's contract; every object allocated here is protected until
    // the call has been evaluated; `p` points at `n` ints alive for this call. An
    // R error in the callback longjmps to `protect` and comes back as `Err`.
    unsafe {
        rapi::protect_value(rapi::R_NilValue, move || {
            let mut args = rapi::R_NilValue;
            for k in (0..n).rev() {
                let v = rapi::Rf_protect(rapi::Rf_ScalarInteger(*p.add(k)));
                args = rapi::Rf_protect(rapi::Rf_cons(v, args));
            }
            let call = rapi::Rf_protect(rapi::Rf_lcons(fun, args));
            let res = rapi::Rf_eval(call, rapi::R_GlobalEnv);
            rapi::Rf_unprotect(2 * n as i32 + 1);
            res
        })
    }
}

/// `f(ints...)` evaluated in R, its value kept.
fn call_r(f: &H, ints: &[i32]) -> savvy::Result<H> {
    private_clear();
    let fun = f.get();
    let ints = ints.to_vec();
    let p = ints.as_ptr();
    let n = ints.len();
    // SAFETY: main thread; `fun` kept; the value is kept inside the same protected
    // call (`build`), before anything else allocates.
    unsafe {
        build(move || {
            let mut args = rapi::R_NilValue;
            for k in (0..n).rev() {
                let v = rapi::Rf_protect(rapi::Rf_ScalarInteger(*p.add(k)));
                args = rapi::Rf_protect(rapi::Rf_cons(v, args));
            }
            let call = rapi::Rf_protect(rapi::Rf_lcons(fun, args));
            let res = rapi::Rf_eval(call, rapi::R_GlobalEnv);
            rapi::Rf_unprotect(2 * n as i32 + 1);
            res
        })
    }
}

fn rapi_nil() -> SEXP {
    // SAFETY: reading a static of R's.
    unsafe { rapi::R_NilValue }
}

/// The length of an R vector (0 for `NULL`).
fn len(x: SEXP) -> usize {
    // SAFETY: main thread; `x` protected by the caller; neither allocates.
    unsafe { rapi::Rf_xlength(x) as usize }
}

fn elt(x: SEXP, i: usize) -> SEXP {
    // SAFETY: main thread; `x` is a protected list with more than `i` elements.
    unsafe { rapi::VECTOR_ELT(x, i as isize) }
}

/// The names of list `x` as `CHARSXP`s (empty when it has none).
fn names_of<'a>(x: SEXP) -> savvy::Result<&'a [SEXP]> {
    // SAFETY: main thread; `x` protected by the caller. On a list (`VECSXP`)
    // getAttrib of `names` returns the attribute itself, kept alive by `x`,
    // without allocating or raising (only pairlists and language objects build
    // their names), so it needs no `protect`; anything else goes through it.
    let nm = unsafe {
        if rapi::TYPEOF(x) == VECSXP {
            rapi::Rf_getAttrib(x, rapi::R_NamesSymbol)
        } else {
            rapi::protect_value(rapi::R_NilValue, move || {
                rapi::Rf_getAttrib(x, rapi::R_NamesSymbol)
            })?
        }
    };
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(nm) } != STRSXP {
        return Ok(&[]);
    }
    store::chars_of(nm)
}

fn bytes<'a>(c: SEXP) -> &'a [u8] {
    // SAFETY: `c` is a live CHARSXP; R_CHAR gives its NUL-terminated bytes.
    unsafe { std::ffi::CStr::from_ptr(rapi::R_CHAR(c)) }.to_bytes()
}

/// Where name `want` is among `names`: the same `CHARSXP`, or the same bytes when
/// both are ASCII (other encodings: not found, and the step goes to R).
fn find(names: &[SEXP], want: SEXP) -> Option<usize> {
    if let Some(i) = names.iter().position(|&c| c == want) {
        return Some(i);
    }
    let w = bytes(want);
    if !w.is_ascii() {
        return None;
    }
    names.iter().position(|&c| same_bytes(c, w))
}

/// Where the element named `want` (ASCII) is in list `x`.
fn find_str(x: SEXP, want: &[u8]) -> savvy::Result<Option<usize>> {
    Ok(names_of(x)?.iter().position(|&c| same_bytes(c, want)))
}

/// Does `CHARSXP` `c` hold exactly `want`? Byte by byte against R's buffer, no
/// `strlen()` first: most names differ in their first byte (this runs for
/// every state lookup of every step).
fn same_bytes(c: SEXP, want: &[u8]) -> bool {
    // SAFETY: `c` is a live CHARSXP; R_CHAR gives its NUL-terminated bytes,
    // read only up to the first difference or `want.len()` (a NUL in R's
    // buffer stops the comparison before reading past it).
    unsafe {
        let p = rapi::R_CHAR(c) as *const u8;
        for (k, &w) in want.iter().enumerate() {
            if *p.add(k) != w {
                return false;
            }
        }
        *p.add(want.len()) == 0
    }
}

use std::cell::{Cell, RefCell};
use std::collections::HashSet;

/// Hashes an address with one multiply (the private set is asked on every column
/// write and list update; SipHash's DoS resistance buys nothing for pointers).
#[derive(Default)]
struct PtrHasher(u64);
impl std::hash::Hasher for PtrHasher {
    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.0 = (self.0.rotate_left(8) ^ u64::from(b)).wrapping_mul(0x9E37_79B9_7F4A_7C15);
        }
    }
    fn write_usize(&mut self, x: usize) {
        self.0 = (x as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15);
    }
    fn finish(&self) -> u64 {
        // the high bits are the well mixed ones; hashbrown reads both ends
        self.0.rotate_left(26)
    }
}
type PtrSet = HashSet<usize, std::hash::BuildHasherDefault<PtrHasher>>;

struct PrivateTable {
    active: bool,
    set: PtrSet,
}

thread_local! {
    /// True during `RunLoop::run` while every vector in `state` (`groups`,
    /// `globals`, `edges`, `space_edges`, `relations`) has been verified bare.
    static KNOWN_BARE: Cell<bool> = const { Cell::new(false) };
    /// Pointer to the active `RunLoop`'s pre-interned `CHARSXP`/`SYMSXP` table
    /// during `RunLoop::run` (guarded by `SymGuard` for re-entrancy & unwind safety).
    static ACTIVE_SYMS: Cell<*const PreInterned> = const { Cell::new(std::ptr::null()) };
    /// Addresses of unexposed `cur_st` / `groups` / group frame `VECSXP`s and bare
    /// atomic group column / tick `SEXP`s allocated during the active `RunLoop::run`.
    static PRIVATE_SEXPS: RefCell<PrivateTable> = RefCell::new(PrivateTable {
        active: false,
        set: PtrSet::default(),
    });
}

struct PrivateGuard(bool, PtrSet);
impl PrivateGuard {
    fn enter() -> Self {
        PRIVATE_SEXPS.with(|cell| {
            let mut t = cell.borrow_mut();
            let prev_active = t.active;
            let prev_set = std::mem::replace(
                &mut t.set,
                PtrSet::with_capacity_and_hasher(64, Default::default()),
            );
            t.active = true;
            Self(prev_active, prev_set)
        })
    }
}
impl Drop for PrivateGuard {
    fn drop(&mut self) {
        PRIVATE_SEXPS.with(|cell| {
            let mut t = cell.borrow_mut();
            t.active = self.0;
            t.set = std::mem::take(&mut self.1);
        });
    }
}

#[inline]
pub(super) fn private_is_active() -> bool {
    PRIVATE_SEXPS.with(|cell| cell.borrow().active)
}

#[inline]
pub(super) fn private_clear() {
    PRIVATE_SEXPS.with(|cell| cell.borrow_mut().set.clear());
}

#[inline]
pub(super) fn private_contains(s: SEXP) -> bool {
    PRIVATE_SEXPS.with(|cell| {
        let t = cell.borrow();
        t.active && t.set.contains(&(s as usize))
    })
}

#[inline]
pub(super) fn private_insert_list(s: SEXP) {
    // SAFETY: reading type tag of protected SEXP.
    if unsafe { rapi::TYPEOF(s) } != VECSXP {
        return;
    }
    PRIVATE_SEXPS.with(|cell| {
        let mut t = cell.borrow_mut();
        if t.active {
            t.set.insert(s as usize);
        }
    });
}

#[inline]
pub(super) fn private_insert_atomic(s: SEXP) {
    // SAFETY: reading type tag of protected SEXP.
    if !matches!(
        unsafe { rapi::TYPEOF(s) },
        rapi::REALSXP | INTSXP | rapi::LGLSXP | STRSXP
    ) {
        return;
    }
    PRIVATE_SEXPS.with(|cell| {
        let mut t = cell.borrow_mut();
        if t.active {
            t.set.insert(s as usize);
        }
    });
}

#[inline]
pub(super) fn private_remove(s: SEXP) {
    PRIVATE_SEXPS.with(|cell| {
        cell.borrow_mut().set.remove(&(s as usize));
    });
}

/// `s` and, for a list, its elements leave the private set (they are about to be
/// held somewhere besides the state).
fn private_remove_tree(s: SEXP) {
    private_remove(s);
    // SAFETY: reading the type tag of a protected SEXP.
    if unsafe { rapi::TYPEOF(s) } == VECSXP {
        for k in 0..len(s) {
            private_remove(elt(s, k));
        }
    }
}

fn private_remove_replaced(old: SEXP, new_v: SEXP) {
    if old == new_v {
        return;
    }
    private_remove(old);
    // SAFETY: reading type tags and elements of protected VECSXP containers.
    if unsafe { rapi::TYPEOF(old) == VECSXP && rapi::TYPEOF(new_v) == VECSXP } {
        let on = len(old);
        let nn = len(new_v);
        for k in 0..on {
            let child = elt(old, k);
            let still_present = (0..nn).any(|q| elt(new_v, q) == child);
            if !still_present {
                private_remove(child);
            }
        }
    }
}

/// Register a newly allocated group frame and its bare numeric/logical columns
/// into `PrivateSexps` at commit time.
pub(super) fn register_group_frame(frame: SEXP) {
    if !private_is_active() {
        return;
    }
    private_insert_list(frame);
    for j in 0..len(frame) {
        private_insert_atomic(elt(frame, j));
    }
}

/// Check whether `c` is a private bare atomic column that can be overwritten
/// in-place by `val` over `active_rows` / `mask` / `0..n` without changing R type.
pub(super) fn can_write_in_place(
    c: SEXP,
    val: &Vals<'_>,
    active_rows: Option<&[usize]>,
    mask: Option<&[bool]>,
    n: usize,
) -> savvy::Result<bool> {
    if !private_contains(c) || len(c) != n || !st_all_bare(&[c])? {
        return Ok(false);
    }
    // SAFETY: reading type tag of protected SEXP `c`.
    let tp = unsafe { rapi::TYPEOF(c) };
    let partial = active_rows.is_some() || mask.is_some();
    let compat = if partial {
        match tp {
            rapi::REALSXP => matches!(val, Vals::Dbl(_) | Vals::Int(_) | Vals::Lgl(_)),
            INTSXP => matches!(val, Vals::Int(_) | Vals::Lgl(_)),
            rapi::LGLSXP => matches!(val, Vals::Lgl(_)),
            STRSXP => matches!(val, Vals::Str(_)),
            _ => false,
        }
    } else {
        match tp {
            rapi::REALSXP => matches!(val, Vals::Dbl(_)),
            INTSXP => matches!(val, Vals::Int(_)),
            rapi::LGLSXP => matches!(val, Vals::Lgl(_)),
            STRSXP => matches!(val, Vals::Str(_)),
            _ => false,
        }
    };
    if !compat {
        return Ok(false);
    }
    let vlen = val.len();
    Ok(if let Some(rows) = active_rows {
        vlen == 1 || vlen == rows.len()
    } else if let Some(m) = mask {
        m.len() == n && (vlen == 1 || vlen == n)
    } else {
        vlen == 1 || vlen == n
    })
}

/// Overwrite an existing private bare atomic column `c` in-place when its type
/// matches `val` (or widens `Int`/`Lgl` -> `REALSXP` without changing rank),
/// writing only `active_rows` or `mask` rows when given, or all `0..n` (a row out of
/// `mask` is written with its own value, which saves a branch per row).
pub(super) fn write_col_in_place(
    c: SEXP,
    val: &Vals<'_>,
    active_rows: Option<&[usize]>,
    mask: Option<&[bool]>,
    n: usize,
) -> savvy::Result<bool> {
    use tidyabm_core::sample::NA_INT;
    if !can_write_in_place(c, val, active_rows, mask, n)? {
        return Ok(false);
    }
    // SAFETY: reading type tag of protected SEXP `c`.
    let tp = unsafe { rapi::TYPEOF(c) };

    match (tp, val) {
        (rapi::REALSXP, Vals::Dbl(src)) => {
            // SAFETY: `c` is private (unshared in `cur_st`), `REALSXP` of length `n`,
            // main thread; `rows` / `mask` indices are verified `< n`.
            unsafe {
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut f64;
                if let Some(rows) = active_rows {
                    if src.len() == 1 {
                        let s0 = src[0];
                        for &r in rows {
                            *dst.add(r) = s0;
                        }
                    } else {
                        for (q, &r) in rows.iter().enumerate() {
                            *dst.add(r) = src[q];
                        }
                    }
                } else if let Some(m) = mask {
                    if src.len() == 1 {
                        let s0 = src[0];
                        for (i, &b) in m.iter().enumerate() {
                            *dst.add(i) = if b { s0 } else { *dst.add(i) };
                        }
                    } else {
                        for (i, &b) in m.iter().enumerate() {
                            *dst.add(i) = if b { src[i] } else { *dst.add(i) };
                        }
                    }
                } else if src.len() == 1 {
                    std::slice::from_raw_parts_mut(dst, n).fill(src[0]);
                } else if src.as_ptr() != dst {
                    std::ptr::copy_nonoverlapping(src.as_ptr(), dst, n);
                }
            }
        }
        (rapi::REALSXP, Vals::Int(src) | Vals::Lgl(src)) => {
            // SAFETY: reading static `R_NaReal`; `c` is private `REALSXP` of len `n`.
            unsafe {
                let na_real = rapi::R_NaReal;
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut f64;
                let cvt = |x: i32| if x == NA_INT { na_real } else { f64::from(x) };
                if let Some(rows) = active_rows {
                    if src.len() == 1 {
                        let s0 = cvt(src[0]);
                        for &r in rows {
                            *dst.add(r) = s0;
                        }
                    } else {
                        for (q, &r) in rows.iter().enumerate() {
                            *dst.add(r) = cvt(src[q]);
                        }
                    }
                } else if let Some(m) = mask {
                    if src.len() == 1 {
                        let s0 = cvt(src[0]);
                        for (i, &b) in m.iter().enumerate() {
                            *dst.add(i) = if b { s0 } else { *dst.add(i) };
                        }
                    } else {
                        for (i, &b) in m.iter().enumerate() {
                            *dst.add(i) = if b { cvt(src[i]) } else { *dst.add(i) };
                        }
                    }
                } else if src.len() == 1 {
                    std::slice::from_raw_parts_mut(dst, n).fill(cvt(src[0]));
                } else {
                    for (i, &x) in src.iter().enumerate() {
                        *dst.add(i) = cvt(x);
                    }
                }
            }
        }
        (INTSXP | rapi::LGLSXP, Vals::Int(src) | Vals::Lgl(src)) => {
            // SAFETY: `c` is private `INTSXP`/`LGLSXP` of len `n`, main thread.
            unsafe {
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut i32;
                if let Some(rows) = active_rows {
                    if src.len() == 1 {
                        let s0 = src[0];
                        for &r in rows {
                            *dst.add(r) = s0;
                        }
                    } else {
                        for (q, &r) in rows.iter().enumerate() {
                            *dst.add(r) = src[q];
                        }
                    }
                } else if let Some(m) = mask {
                    if src.len() == 1 {
                        let s0 = src[0];
                        for (i, &b) in m.iter().enumerate() {
                            *dst.add(i) = if b { s0 } else { *dst.add(i) };
                        }
                    } else {
                        for (i, &b) in m.iter().enumerate() {
                            *dst.add(i) = if b { src[i] } else { *dst.add(i) };
                        }
                    }
                } else if src.len() == 1 {
                    std::slice::from_raw_parts_mut(dst, n).fill(src[0]);
                } else if src.as_ptr() != dst {
                    std::ptr::copy_nonoverlapping(src.as_ptr(), dst, n);
                }
            }
        }
        (STRSXP, Vals::Str(src)) => {
            // `SET_STRING_ELT` (R's write barrier) only where the string changes
            let cur = store::chars_of(c)?.as_ptr();
            let put = |i: usize, v: usize| {
                // SAFETY: `c` is a private `STRSXP` of length `n` and `i < n` (rows /
                // mask indices are verified), so `cur.add(i)` is inside its data, which
                // does not move; `v` is the address of a `CHARSXP` kept alive by the
                // vector or program it was read from; neither call allocates, so
                // nothing is collected between the read and the write.
                unsafe {
                    if *cur.add(i) as usize != v {
                        rapi::SET_STRING_ELT(c, i as isize, v as SEXP);
                    }
                }
            };
            let at = |q: usize| if src.len() == 1 { src[0] } else { src[q] };
            if let Some(rows) = active_rows {
                for (q, &r) in rows.iter().enumerate() {
                    put(r, at(q));
                }
            } else if let Some(m) = mask {
                for (i, &b) in m.iter().enumerate() {
                    if b {
                        put(i, at(i));
                    }
                }
            } else {
                for i in 0..n {
                    put(i, at(i));
                }
            }
        }
        _ => return Ok(false),
    }
    Ok(true)
}

/// Can the private bare atomic column `c` of `n` rows take sparse writes
/// ([`write_rows_in_place`]) of values of its own type?
pub(super) fn can_write_sparse(c: SEXP, n: usize) -> savvy::Result<bool> {
    Ok(private_contains(c) && len(c) == n && st_all_bare(&[c])?)
}

/// Set the rows `rows` of the private column `c` (already checked by
/// [`can_write_sparse`], of the type of `vals`) to `vals`; with `active` the rows are
/// positions in it, with `mask` the rows it excludes are skipped.
pub(super) fn write_rows_in_place(
    c: SEXP,
    rows: &[u32],
    vals: &Vals<'_>,
    active: Option<&[usize]>,
    mask: Option<&[bool]>,
) -> savvy::Result<bool> {
    // SAFETY: reading type tag of protected SEXP `c`.
    let tp = unsafe { rapi::TYPEOF(c) };
    let n = len(c);
    let row_of = |q: u32| -> Option<usize> {
        let q = q as usize;
        let r = match active {
            Some(a) => *a.get(q)?,
            None => q,
        };
        if r >= n || mask.is_some_and(|m| !m[r]) {
            return None;
        }
        Some(r)
    };
    match (tp, vals) {
        (rapi::REALSXP, Vals::Dbl(v)) if v.len() == rows.len() => {
            // SAFETY: `c` is a private REALSXP of `n` rows, main thread; `row_of`
            // gives rows below `n`.
            unsafe {
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut f64;
                for (&q, &x) in rows.iter().zip(v.iter()) {
                    if let Some(r) = row_of(q) {
                        *dst.add(r) = x;
                    }
                }
            }
        }
        (INTSXP | rapi::LGLSXP, Vals::Int(v) | Vals::Lgl(v)) if v.len() == rows.len() => {
            // SAFETY: as above for an INTSXP/LGLSXP.
            unsafe {
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut i32;
                for (&q, &x) in rows.iter().zip(v.iter()) {
                    if let Some(r) = row_of(q) {
                        *dst.add(r) = x;
                    }
                }
            }
        }
        (STRSXP, Vals::Str(v)) if v.len() == rows.len() => {
            for (&q, &x) in rows.iter().zip(v.iter()) {
                if let Some(r) = row_of(q) {
                    // SAFETY: `c` is a private STRSXP of `n` rows and `r < n`; `x` is
                    // the address of a CHARSXP kept alive by the vector or program it
                    // was read from; the call is the write barrier for the store.
                    unsafe { rapi::SET_STRING_ELT(c, r as isize, x as SEXP) };
                }
            }
        }
        _ => return Ok(false),
    }
    Ok(true)
}

/// Commit a full-length column `val` under name `target` into group `g`,
/// mutating an existing private column in-place when possible or allocating a
/// fresh vector and registering it + the updated group frame in `PrivateSexps`.
/// Returns `Ok(None)` when `g` did not change (`c` was updated in-place).
pub(super) fn commit_group_col(
    g: SEXP,
    target: SEXP,
    val: &Vals<'_>,
    n: usize,
) -> savvy::Result<Option<H>> {
    let gn = names_of(g)?;
    if let Some(j) = find(gn, target) {
        if write_col_in_place(elt(g, j), val, None, None, n)? {
            return Ok(None);
        }
    }
    let mut hold = List::new(1)?;
    hold.set_value(0, expr::to_r(val, n)?)?;
    let col_sexp = elt(hold.inner(), 0);
    let g2 = set_named(g, target, col_sexp)?;
    private_insert_atomic(col_sexp);
    private_insert_list(g2.get());
    Ok(Some(g2))
}

struct PreInterned {
    tick_ch: H,
    match_ch: H,
    x_ch: H,
    y_ch: H,
    id_ch: H,
    partner_ch: H,
    role_ch: H,
    gid_ch: H,
    cost_ch: H,
    row_names_sym: H,
    class_sym: H,
    tbl_class: H,
    seed_sym: H,
    saved_sym: H,
}

impl PreInterned {
    fn new() -> savvy::Result<Self> {
        let mk_ch = |s: &std::ffi::CStr| -> savvy::Result<H> {
            // SAFETY: main thread; `s` is NUL-terminated; kept immediately.
            unsafe { build(move || rapi::Rf_mkChar(s.as_ptr())) }
        };
        let mk_sym = |s: &std::ffi::CStr| -> savvy::Result<H> {
            // SAFETY: main thread; installing a symbol may allocate; kept immediately.
            unsafe { build(move || rapi::Rf_install(s.as_ptr())) }
        };
        // SAFETY: main thread; `cl` protected while filled and kept immediately.
        let tbl_class = unsafe {
            build(|| {
                let cl = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 3));
                for (q, s) in [c"tbl_df", c"tbl", c"data.frame"].iter().enumerate() {
                    rapi::SET_STRING_ELT(cl, q as isize, rapi::Rf_mkChar(s.as_ptr()));
                }
                rapi::Rf_unprotect(1);
                cl
            })
        }?;
        Ok(Self {
            tick_ch: mk_ch(c"tick")?,
            match_ch: mk_ch(c"match")?,
            x_ch: mk_ch(c".x")?,
            y_ch: mk_ch(c".y")?,
            id_ch: mk_ch(c".id")?,
            partner_ch: mk_ch(c".partner")?,
            role_ch: mk_ch(c".role")?,
            gid_ch: mk_ch(c".group_id")?,
            cost_ch: mk_ch(c".cost")?,
            row_names_sym: mk_sym(c"row.names")?,
            class_sym: mk_sym(c"class")?,
            tbl_class,
            seed_sym: mk_sym(c".Random.seed")?,
            saved_sym: mk_sym(c"saved")?,
        })
    }
}

struct BareGuard(bool);
impl BareGuard {
    fn enter() -> Self {
        Self(KNOWN_BARE.replace(false))
    }
}
impl Drop for BareGuard {
    fn drop(&mut self) {
        KNOWN_BARE.set(self.0);
    }
}

struct SymGuard(*const PreInterned);
impl SymGuard {
    fn enter(syms: &PreInterned) -> Self {
        Self(ACTIVE_SYMS.replace(syms as *const PreInterned))
    }
}
impl Drop for SymGuard {
    fn drop(&mut self) {
        ACTIVE_SYMS.set(self.0);
        if self.0.is_null() {
            match_step::clear_net_csr_cache();
        }
    }
}

enum Sexps {
    Borrowed(SEXP),
    Owned(H),
}
impl Sexps {
    #[inline]
    fn get(&self) -> SEXP {
        match self {
            Sexps::Borrowed(s) => *s,
            Sexps::Owned(h) => h.get(),
        }
    }
}

#[inline]
fn active_sym(f: impl FnOnce(&PreInterned) -> SEXP) -> Option<SEXP> {
    ACTIVE_SYMS.with(|c| {
        let p = c.get();
        if p.is_null() {
            None
        } else {
            // SAFETY: `p` is set by `SymGuard` for the lifetime of `RunLoop.syms` on the main thread.
            Some(f(unsafe { &*p }))
        }
    })
}

fn cached_char(pick: fn(&PreInterned) -> SEXP, fallback: &std::ffi::CStr) -> savvy::Result<Sexps> {
    if let Some(s) = active_sym(pick) {
        return Ok(Sexps::Borrowed(s));
    }
    // SAFETY: main thread; `fallback` is NUL-terminated.
    Ok(Sexps::Owned(unsafe {
        build(move || rapi::Rf_mkChar(fallback.as_ptr()))
    }?))
}

fn cached_sym(pick: fn(&PreInterned) -> SEXP, fallback: &std::ffi::CStr) -> savvy::Result<Sexps> {
    if let Some(s) = active_sym(pick) {
        return Ok(Sexps::Borrowed(s));
    }
    // SAFETY: main thread; `fallback` is NUL-terminated.
    Ok(Sexps::Owned(unsafe {
        build(move || rapi::Rf_install(fallback.as_ptr()))
    }?))
}

/// Is every one of `xs` free of attributes? (`ATTRIB()` is not API: each one's
/// attributes are copied onto a new empty vector, which is compared with a bare
/// one; all in one protected call.)
pub(crate) fn all_bare(xs: &[SEXP]) -> savvy::Result<bool> {
    // SAFETY: main thread; the `xs` are protected; reads one flag each.
    match xs.iter().map(|&x| unsafe { rapi::tidyabm_bare(x) }).min() {
        None | Some(1) => return Ok(true),
        Some(0) => return Ok(false),
        _ => {}
    }
    let (p, n) = (xs.as_ptr(), xs.len());
    // SAFETY: main thread; the `xs` are protected by the caller; the two new vectors
    // are protected while compared; `p` points at `n` SEXPs.
    let bare = unsafe {
        rapi::protect_value(0, move || {
            let a = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 0));
            let b = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 0));
            let mut same = 1;
            for k in 0..n {
                // a value unchanged from one tick to the next is one object
                if k > 0 && *p.add(k) == *p.add(k - 1) {
                    continue;
                }
                rapi::SHALLOW_DUPLICATE_ATTRIB(a, *p.add(k));
                // flags 16: identical()'s defaults
                same = rapi::R_compute_identical(a, b, 16);
                if same == 0 {
                    break;
                }
            }
            rapi::Rf_unprotect(2);
            same
        })
    }?;
    Ok(bare != 0)
}

/// [`all_bare`] for objects known to come from `state` (`groups`, `globals`,
/// `edges`, `space_edges`, `relations`): skipped during `RunLoop::run` once
/// [`state_is_all_bare`] has verified the whole state has no attributed vectors.
#[inline]
pub(crate) fn st_all_bare(xs: &[SEXP]) -> savvy::Result<bool> {
    if KNOWN_BARE.get() {
        return Ok(true);
    }
    all_bare(xs)
}

fn is_atomic_sexp(t: rapi::SexpType) -> bool {
    matches!(t, rapi::LGLSXP | INTSXP | rapi::REALSXP | STRSXP)
}

/// Check that every vector in `st` (`groups` columns, atomic `globals`, `edges`,
/// `space_edges`, and `relations` edge columns) is bare so native steps can skip
/// repeated `all_bare()` checks until an R callback runs.
fn state_is_all_bare(st: SEXP) -> savvy::Result<bool> {
    // SAFETY: reading type tag of protected state.
    if unsafe { rapi::TYPEOF(st) } != VECSXP {
        return Ok(false);
    }
    let mut check: Vec<SEXP> = Vec::with_capacity(64);
    if let Some(gi) = find_str(st, b"groups")? {
        let gs = elt(st, gi);
        if unsafe { rapi::TYPEOF(gs) } != VECSXP {
            return Ok(false);
        }
        for k in 0..len(gs) {
            let g = elt(gs, k);
            if unsafe { rapi::TYPEOF(g) } != VECSXP {
                return Ok(false);
            }
            for j in 0..len(g) {
                let col = elt(g, j);
                // SAFETY: reading type tag of protected group column.
                if !is_atomic_sexp(unsafe { rapi::TYPEOF(col) }) {
                    return Ok(false);
                }
                check.push(col);
            }
        }
    }
    if let Some(li) = find_str(st, b"globals")? {
        let gl = elt(st, li);
        if gl != rapi_nil() {
            // SAFETY: reading type tag of protected globals list.
            if unsafe { rapi::TYPEOF(gl) } != VECSXP {
                return Ok(false);
            }
            for k in 0..len(gl) {
                let v = elt(gl, k);
                // SAFETY: reading type tag.
                if is_atomic_sexp(unsafe { rapi::TYPEOF(v) }) {
                    check.push(v);
                }
            }
        }
    }
    for fname in [b"edges".as_slice(), b"space_edges".as_slice()] {
        if let Some(ei) = find_str(st, fname)? {
            let e = elt(st, ei);
            if e != rapi_nil() {
                // SAFETY: reading type tag.
                if unsafe { rapi::TYPEOF(e) } != VECSXP {
                    return Ok(false);
                }
                for j in 0..len(e) {
                    let col = elt(e, j);
                    // SAFETY: reading type tag.
                    if is_atomic_sexp(unsafe { rapi::TYPEOF(col) }) {
                        check.push(col);
                    }
                }
            }
        }
    }
    if let Some(ri) = find_str(st, b"relations")? {
        let rels = elt(st, ri);
        if rels != rapi_nil() {
            // SAFETY: reading type tag.
            if unsafe { rapi::TYPEOF(rels) } != VECSXP {
                return Ok(false);
            }
            for k in 0..len(rels) {
                let r = elt(rels, k);
                if let Some(ei) = find_str(r, b"edges")? {
                    let e = elt(r, ei);
                    // SAFETY: reading type tag.
                    if unsafe { rapi::TYPEOF(e) } != VECSXP {
                        return Ok(false);
                    }
                    for j in 0..len(e) {
                        let col = elt(e, j);
                        // SAFETY: reading type tag.
                        if is_atomic_sexp(unsafe { rapi::TYPEOF(col) }) {
                            check.push(col);
                        }
                    }
                }
            }
        }
    }
    all_bare(&check)
}

/// A shallow copy of list `x` with element `i` set to `v` (or in-place
/// `SET_VECTOR_ELT` when `x` is private and `i < length(x)`); `i == length(x)`
/// appends `v` named `nm` (a `CHARSXP`), as `x[[nm]] <- v` does.
fn with_elt(x: SEXP, i: usize, v: SEXP, nm: SEXP) -> savvy::Result<H> {
    let n = len(x);
    if i < n && private_contains(x) {
        let old = elt(x, i);
        if old != v {
            private_remove_replaced(old, v);
            // SAFETY: main thread; `x` is private (unshared in `cur_st`), `i < n`,
            // `v` is protected by the caller.
            unsafe { rapi::SET_VECTOR_ELT(x, i as isize, v) };
        }
        return keep(x);
    }
    let was_priv = private_contains(x);
    // SAFETY: main thread; `x`, `v`, `nm` protected by the caller; the new list
    // and names are protected while filled; indices stay within the lengths.
    let y = unsafe {
        build(move || {
            let m = if i == n { n + 1 } else { n };
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, m as isize));
            for k in 0..n {
                rapi::SET_VECTOR_ELT(y, k as isize, rapi::VECTOR_ELT(x, k as isize));
            }
            rapi::SET_VECTOR_ELT(y, i as isize, v);
            rapi::SHALLOW_DUPLICATE_ATTRIB(y, x);
            if i == n {
                let old = rapi::Rf_getAttrib(x, rapi::R_NamesSymbol);
                let nn = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, m as isize));
                let named = rapi::TYPEOF(old) == STRSXP;
                for k in 0..n {
                    let s = if named {
                        rapi::STRING_ELT(old, k as isize)
                    } else {
                        rapi::R_BlankString
                    };
                    rapi::SET_STRING_ELT(nn, k as isize, s);
                }
                rapi::SET_STRING_ELT(nn, n as isize, nm);
                rapi::Rf_setAttrib(y, rapi::R_NamesSymbol, nn);
                rapi::Rf_unprotect(1);
            }
            rapi::Rf_unprotect(1);
            y
        })
    }?;
    if was_priv {
        private_remove(x);
        private_insert_list(y.get());
    }
    Ok(y)
}

/// `x[[nm]] <- v` on a shallow copy: replaced when the name is there, else
/// appended.
fn set_named(x: SEXP, nm: SEXP, v: SEXP) -> savvy::Result<H> {
    let i = find(names_of(x)?, nm).unwrap_or(len(x));
    with_elt(x, i, v, nm)
}

/// `x[[name]] <- NULL` on a shallow copy (the element dropped when present).
fn without(x: SEXP, name: &[u8]) -> savvy::Result<H> {
    let Some(i) = find_str(x, name)? else {
        return keep(x);
    };
    let was_priv = private_contains(x);
    // SAFETY: main thread; `x` protected by the caller; the new list and names
    // are protected while filled; indices stay within the lengths.
    let y = unsafe {
        build(move || {
            let n = rapi::Rf_xlength(x) as usize;
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, n as isize - 1));
            let old = rapi::Rf_getAttrib(x, rapi::R_NamesSymbol);
            let nn = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, n as isize - 1));
            let mut j = 0;
            for k in 0..n {
                if k == i {
                    continue;
                }
                rapi::SET_VECTOR_ELT(y, j, rapi::VECTOR_ELT(x, k as isize));
                rapi::SET_STRING_ELT(nn, j, rapi::STRING_ELT(old, k as isize));
                j += 1;
            }
            rapi::SHALLOW_DUPLICATE_ATTRIB(y, x);
            rapi::Rf_setAttrib(y, rapi::R_NamesSymbol, nn);
            rapi::Rf_unprotect(2);
            y
        })
    }?;
    if was_priv {
        private_remove(elt(x, i));
        private_remove(x);
        private_insert_list(y.get());
    }
    Ok(y)
}

/// `x$tick <- t` on a shallow copy, or in-place when `x` (and its scalar tick)
/// are private in `RunLoop`.
fn set_tick(x: SEXP, tick_idx: Option<usize>, t: i32) -> savvy::Result<H> {
    if let Some(ti) = tick_idx {
        if private_contains(x) {
            let ts = elt(x, ti);
            // SAFETY: reading type tag of protected element `ts`.
            if private_contains(ts) && unsafe { rapi::TYPEOF(ts) } == INTSXP && len(ts) == 1 {
                // SAFETY: `ts` is private (unshared in `cur_st`), `INTSXP` len 1, main thread.
                unsafe { *(rapi::DATAPTR_OR_NULL(ts) as *mut i32) = t };
                return keep(x);
            }
            // SAFETY: main thread; scalar tick is kept before writing into `x`.
            let ts_new = unsafe { build(move || rapi::Rf_ScalarInteger(t)) }?;
            private_remove(ts);
            private_insert_atomic(ts_new.get());
            // SAFETY: `x` is private, `ti < len(x)`, `ts_new` kept.
            unsafe { rapi::SET_VECTOR_ELT(x, ti as isize, ts_new.get()) };
            return keep(x);
        }
        // SAFETY: main thread; `x` is protected by caller, `ti < len(x)`, new list
        // `y` is protected while its scalar tick element is allocated and stored.
        let y = unsafe {
            build(move || {
                let n = rapi::Rf_xlength(x) as usize;
                let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, n as isize));
                for k in 0..n {
                    rapi::SET_VECTOR_ELT(y, k as isize, rapi::VECTOR_ELT(x, k as isize));
                }
                rapi::SET_VECTOR_ELT(y, ti as isize, rapi::Rf_ScalarInteger(t));
                rapi::SHALLOW_DUPLICATE_ATTRIB(y, x);
                rapi::Rf_unprotect(1);
                y
            })
        }?;
        private_insert_list(y.get());
        private_insert_atomic(elt(y.get(), ti));
        return Ok(y);
    }
    // SAFETY: main thread; the scalar is kept before anything else allocates.
    let v = unsafe { build(move || rapi::Rf_ScalarInteger(t)) }?;
    let nm = cached_char(|s| s.tick_ch.get(), c"tick")?;
    let y = set_named(x, nm.get(), v.get())?;
    private_insert_list(y.get());
    private_insert_atomic(v.get());
    Ok(y)
}

/// Replace `miss` entries of `val` with `def` (casting to vctrs common type),
/// matching `run_neighbours()`'s `.default =`.
fn apply_nb_default(
    val: Vals<'static>,
    miss: &[bool],
    def: Option<SEXP>,
) -> savvy::Result<Option<Vals<'static>>> {
    let Some(d) = def else {
        return Ok(Some(val));
    };
    if !miss.iter().any(|&b| b) {
        return Ok(Some(val));
    }
    if !all_bare(&[d])? {
        return Ok(None);
    }
    let Some(dv) = expr::vals_of(d, false)? else {
        return Ok(None);
    };
    if dv.len() != 1 {
        return Ok(None);
    }
    match expr::assign_rows(Some(val), &dv, miss)? {
        Ok(out) => Ok(Some(out)),
        Err(dec) => {
            expr::note_decline(&dec);
            Ok(None)
        }
    }
}

/// The rows of an agent group (a data frame whose first column is `.id`).
fn rows(g: SEXP) -> Option<usize> {
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(g) } != VECSXP || len(g) == 0 {
        return None;
    }
    Some(len(elt(g, 0)))
}

/// Fill `out` with the full structural schema key for `st`: globals (names +
/// function pointers), groups (names, column names & types), lattice pointer,
/// space value (`type`, `dims`, `torus`, `on`), edges/space_edges names +
/// `stale_draws`, and relations (names + edge column names).
fn fill_schema_key(st: SEXP, out: &mut Vec<usize>) -> savvy::Result<bool> {
    out.clear();
    let (Some(gi), Some(li)) = (find_str(st, b"groups")?, find_str(st, b"globals")?) else {
        return Ok(false);
    };
    let globals = elt(st, li);
    let ng = len(globals);
    out.push(ng);
    let gnames = names_of(globals)?;
    out.push(gnames.len());
    for &c in gnames {
        out.push(c as usize);
    }
    for k in 0..ng {
        let v = elt(globals, k);
        // SAFETY: reading a type tag of a protected global element.
        let t = unsafe { rapi::TYPEOF(v) };
        if t == rapi::CLOSXP || t == rapi::BUILTINSXP || t == rapi::SPECIALSXP {
            out.push(v as usize);
        } else {
            out.push(0);
        }
    }

    let groups = elt(st, gi);
    let ngrp = len(groups);
    out.push(ngrp);
    let grp_names = names_of(groups)?;
    out.push(grp_names.len());
    for &c in grp_names {
        out.push(c as usize);
    }
    for k in 0..ngrp {
        let g = elt(groups, k);
        let nc = len(g);
        out.push(nc);
        let cnames = names_of(g)?;
        out.push(cnames.len());
        for &c in cnames {
            out.push(c as usize);
        }
        for j in 0..nc {
            let col = elt(g, j);
            // SAFETY: reading a type tag of a protected column vector.
            out.push(unsafe { rapi::TYPEOF(col) } as usize);
        }
    }

    let lat = find_str(st, b"lattice")?.map_or_else(rapi_nil, |i| elt(st, i));
    out.push(if lat == rapi_nil() { 0 } else { lat as usize });

    let sp = find_str(st, b"space")?.map_or_else(rapi_nil, |i| elt(st, i));
    if sp == rapi_nil() {
        out.push(0);
    } else {
        out.push(1);
        if let Some(ti) = find_str(sp, b"type")? {
            let tv = elt(sp, ti);
            // SAFETY: reading a type tag.
            if unsafe { rapi::TYPEOF(tv) } == STRSXP && len(tv) == 1 {
                out.push(store::chars_of(tv)?[0] as usize);
            } else {
                out.push(0);
            }
        } else {
            out.push(0);
        }
        if let Some(di) = find_str(sp, b"dims")? {
            let dv = elt(sp, di);
            // SAFETY: reading a type tag.
            let dt = unsafe { rapi::TYPEOF(dv) };
            out.push(dt as usize);
            if dt == rapi::REALSXP {
                if let Some(sl) = store::numbers_of::<f64>(dv, rapi::REALSXP)? {
                    out.push(sl.len());
                    for &x in sl {
                        out.push(x.to_bits() as usize);
                    }
                }
            } else if dt == INTSXP {
                if let Some(sl) = store::numbers_of::<i32>(dv, INTSXP)? {
                    out.push(sl.len());
                    for &x in sl {
                        out.push(x as isize as usize);
                    }
                }
            }
        } else {
            out.push(0);
        }
        if let Some(tri) = find_str(sp, b"torus")? {
            let tv = elt(sp, tri);
            // SAFETY: reading a type tag.
            if unsafe { rapi::TYPEOF(tv) } == rapi::LGLSXP {
                let n = len(tv);
                out.push(n);
                for j in 0..n {
                    // SAFETY: protected LGLSXP of length `n`.
                    out.push(unsafe { *rapi::LOGICAL_RO(tv).add(j) } as isize as usize);
                }
            } else {
                out.push(0);
            }
        } else {
            out.push(0);
        }
        if let Some(oi) = find_str(sp, b"on")? {
            let ov = elt(sp, oi);
            // SAFETY: reading a type tag.
            if unsafe { rapi::TYPEOF(ov) } == STRSXP && len(ov) == 1 {
                out.push(store::chars_of(ov)?[0] as usize);
            } else {
                out.push(0);
            }
        } else {
            out.push(0);
        }
    }

    for field_name in [b"edges".as_slice(), b"space_edges".as_slice()] {
        let ev = find_str(st, field_name)?.map_or_else(rapi_nil, |i| elt(st, i));
        if ev == rapi_nil() {
            out.push(0);
        } else {
            out.push(1);
            let enms = names_of(ev)?;
            out.push(enms.len());
            for &c in enms {
                out.push(c as usize);
            }
        }
    }
    let stale = find_str(st, b"stale_draws")?.is_some_and(|i| elt(st, i) != rapi_nil());
    out.push(usize::from(stale));

    if let Some(ri) = find_str(st, b"relations")? {
        let rels = elt(st, ri);
        if rels != rapi_nil() {
            let nr = len(rels);
            out.push(nr);
            let rnames = names_of(rels)?;
            out.push(rnames.len());
            for &c in rnames {
                out.push(c as usize);
            }
            for k in 0..nr {
                let r = elt(rels, k);
                if let Some(ei) = find_str(r, b"edges")? {
                    let e = elt(r, ei);
                    let enms = names_of(e)?;
                    out.push(enms.len());
                    for &c in enms {
                        out.push(c as usize);
                    }
                } else {
                    out.push(0);
                }
            }
        } else {
            out.push(0);
        }
    } else {
        out.push(0);
    }
    Ok(true)
}

// ---- native steps ------------------------------------------------------------

/// One group's compiled rules (or, for a global step, the one program over all
/// groups): the program and the `CHARSXP`s of the names it reads and writes.
struct GroupPlan {
    name: SEXP,
    prog: *const RxProgram,
    cols: Vec<SEXP>,
    globs: Vec<SEXP>,
    targets: Vec<SEXP>,
    /// the formula-environment values it reads: positions in `scope_fn()`'s list
    scope: Vec<usize>,
    /// every rule elementwise (may run under a standing match)
    ew: bool,
    /// each rule in order: its place in `prog`, or -1 for a rule R evaluates
    /// (empty: every rule is in `prog`); `ridx` its index in `step$rules`
    order: Vec<i32>,
    ridx: Vec<i32>,
    /// a global step: 1 for each target written as `list(value)` (empty: none)
    boxed: Vec<i32>,
    /// the targets of every rule in `order`
    all_targets: Vec<SEXP>,
    /// the standing match's columns the program reads (after the scope values)
    mcols: Vec<SEXP>,
    /// per rule in `order`: elementwise (else, under a standing match of a
    /// match-scope step, evaluated once per pair or group, `.group_id`)
    rew: Vec<bool>,
    /// a birth step's program: 0 `when`, 1 `times`, 2 `cost`, 3 `inherit`; 4 a
    /// sequential step's `.order`
    part: u8,
    /// a sequential step: per rule, the input its value replaces for the
    /// rules after it (-1 none)
    wslot: Vec<i32>,
    /// `when` condition simplified to `!is.na(.partner)`
    when_partner: bool,
}

/// The R closures of a step whose rules R and Rust share (`rl_rule_fns()`).
struct Mixed {
    rule_fn: SEXP,
    rng_save: SEXP,
    rng_restore: SEXP,
}

/// A native step compiled by `prep` (`R/run-loop.R`, `rl_prep()`).
struct Plan {
    global: bool,
    /// `within` neighbourhoods of one candidate each (kind 5)
    nb1: Option<Nb1Plan>,
    /// `.where` lattice neighbourhoods (kind 6)
    nbw: Option<NbwPlan>,
    /// `abm_match()` (kind 7)
    mt: Option<MatchPlan>,
    /// `abm_death()` (kind 8): `(prune_edges, wired_on)`
    death: Option<(bool, Option<SEXP>)>,
    /// `abm_birth()` (kind 9): the `as.integer(round(.t))` program
    birth: Option<*const RxProgram>,
    /// `abm_birth(n =)` target group name (`None`: first group)
    birth_group: Option<SEXP>,
    /// `abm_birth(when =)` wired patch group name (decline only if it has parents)
    birth_wired: Option<SEXP>,
    /// `abm_birth(n =)`: the count (`None`: `when =`)
    count: Option<usize>,
    /// `abm_birth(attach_via =)`: 1 `from = "parent"`, 2 a random agent, 3 `from = "random_edge"`; `links`
    attach: Option<(u8, usize)>,
    /// `abm_move()` (kind 10)
    mv: Option<MovePlan>,
    /// `abm_tell()` (kind 11)
    tell: Option<TellPlan>,
    /// `abm_sequential()` (kind 12): `.order` given, plus any relation reads/writes
    seq: Option<SeqPlan>,
    /// the cross-product `within` (kind 14)
    cross: Option<CrossPlan>,
    /// `abm_global(.by = <name>)` (kind 13): the keys' name, from a global (2)
    /// or the formula's environment (3)
    gby: Option<(SEXP, i32)>,
    /// `abm_draw()` (kind 16): `(.each == "endpoint", edge field name)`
    draw: Option<(bool, SEXP)>,
    /// network `abm_neighbours()` over the pair view (kind 17: `own_`, edge draws, `na.rm`, mixes)
    nbv: Option<NbvPlan>,
    /// network or relation `abm_link()` / `abm_unlink()` (kind 18)
    link: Option<LinkPlan>,
    /// `abm_rules()` relation reads and writes (kind 1)
    rules_rels: Vec<SeqRel>,
    /// `abm_pairs()` (kind 19): `(via, has_when)`
    pairs: Option<(SEXP, bool)>,
    /// `.by` rules: the key column's name
    by: Option<SEXP>,
    nb: Option<NbPlan>,
    /// optional `.default` scalar for `abm_neighbours()` (kept by `_desc`)
    nb_default: Option<SEXP>,
    scope_match: bool,
    has_when: bool,
    draws: bool,
    groups: Vec<GroupPlan>,
    /// R closure returning the formula-environment values (kept by `_desc`)
    scope_fn: Option<SEXP>,
    mixed: Option<Mixed>,
    // the descriptor: keeps the names' CHARSXPs and the programs alive
    _desc: H,
}

/// A relation read or write referenced by an `abm_sequential()` step.
struct SeqRel {
    name: SEXP,
    rel: SEXP,
    /// column name on `rel$edges` (`""` for existence `.R` / `.R_back`)
    col: SEXP,
    back: bool,
}

/// An `abm_sequential()` step: `.order` given, `.scope = "population"`,
/// `when =` given, plus resolved relation names.
struct SeqPlan {
    order: bool,
    scope_pop: bool,
    has_when: bool,
    rels: Vec<SeqRel>,
}

/// A `within = <col> == own_<col> [& rest]` step whose candidates are distinct
/// ([nb_one()]): the program evaluates the rest (if any) then each rule's argument.
struct Nb1Plan {
    focal: SEXP,
    cand: SEXP,
    cand_is_id: bool,
    rest: bool,
    /// per rule: 0 `any`, 1 `all`, 2 `sum`, 3 `n`
    fns: Vec<u8>,
    /// per rule: a bare `n()` (an agent without a candidate counts 0)
    counts: Vec<bool>,
}

/// A `.where = <direction>` step: the lattice's wired group, its neighbour
/// table for the direction (cell id -> cell id, `NA` at an edge), the lattice
/// it came from, and per rule 0 `any`, 1 `all`, 2 `sum`, 3 `n`, 4 `mean`.
struct NbwPlan {
    on: SEXP,
    dir: SEXP,
    lattice: SEXP,
    fns: Vec<u8>,
}

/// An `abm_match()` step: 1 random, 2 one_of, 3 opposite_group; the step's
struct TwoGroupSide {
    group: SEXP,
    /// 0 always-false, 1 always-true, 2 bare logical column, 3 per-group RxProgram
    kind: u8,
    col: Option<SEXP>,
    pslot: usize,
}

struct TwoGroupMatch {
    sides: [TwoGroupSide; 2],
}

/// `size` (as R holds it, for `state$match`), `by` and `.by` columns (names or
/// none), and whether the program evaluates `eligible` and then `among`.
struct MatchPlan {
    pair: i32,
    size_n: usize,
    by: Vec<SEXP>,
    dot_by: Option<SEXP>,
    eligible: bool,
    among: bool,
    /// the two role names (`role = list(a = <cond>, b = <cond>)`), or none
    roles: Vec<SEXP>,
    /// `pair = "one_of"` with spatial `.dist <= r` / `.dist < r` bucket bound
    among_dist: bool,
    among_dist_strict: bool,
    among_dist_only: bool,
    /// `pair = "one_of"` with bare `among = .R` / `.R_back`: `(rel_name, back)`
    among_rel: Option<(SEXP, bool)>,
    /// `pair = "nearest"` with `cost =` reading relation columns
    cost_rels: Vec<SeqRel>,
    /// an elementwise `cost =`: the same pair by pair as over all pairs at once
    cost_ew: bool,
    /// `pair = "one_of"` with candidate-only `weight =`
    has_weight: bool,
    /// `pair = "nearest"` with continuous-space torus distance
    use_torus: bool,
    /// spatial dims / torus (for `.dist` in `cost =` and torus `nearest`)
    dims: Vec<f64>,
    torus: Vec<bool>,
    /// optional group subset from static `.group` filter in `eligible`/`among`
    active_groups: Option<Vec<SEXP>>,
    /// optional fast-path metadata for 2-group `opposite_group` by `.group` + integer `.by`
    two_group: Option<TwoGroupMatch>,
}

/// An `abm_tell()` step (kind 11).
pub(super) struct TellPlan {
    pub when: bool,
    pub resolve: u8,
    pub to_nb: bool,
    pub has_order: bool,
    pub efield: SEXP,
    /// Optional list-column name (`CHARSXP`) for list-valued `to =`
    pub to_list_col: Option<SEXP>,
    /// Whether `to = lapply(<col>, unlist)` flattens nested lists
    pub to_unlist: bool,
}

/// An `abm_link()` / `abm_unlink()` step on the network or a relation (kind 18).
struct LinkPlan {
    drop: bool,
    has_when: bool,
    via: Option<SEXP>,
    has_to: bool,
    rels: Vec<SeqRel>,
}

/// A cross-product `abm_neighbours(within = ...)` step (kind 14), optionally
/// with `.dist` and torus-aware spatial cell bucketing.
struct CrossPlan {
    /// per rule: 0 `n()`, 1 `sum`, 2 `mean`, 3 `any`, 4 `all`, 5 other formula
    fns: Vec<u8>,
    narm: Vec<bool>,
    /// per rule: optional finite double constant added to the aggregate output
    post_add: Vec<Option<f64>>,
    /// per rule: candidate-only aggregate (`n()`, or no `own_`/`.dist`/`n()`)
    cand_only: Vec<bool>,
    /// whether any rule expression reads `.dist`
    rules_need_dist: bool,
    /// per rule: 0 `n()`, 1 single column, 2 `col == own_col`, 3 `col != own_col`, -1 other
    fused_ops: Vec<i8>,
    /// per rule: column name (`CHARSXP`) for `fused_ops` in `1..=3`
    fused_cols: Vec<SEXP>,
    has_dist: bool,
    dims: Vec<f64>,
    torus: Vec<bool>,
    shift: f64,
    dist_bucket: bool,
    band_col: Option<SEXP>,
    dist_strict: bool,
    dist_excl_self: bool,
    dist_cand_rest: bool,
    dist_has_rest: bool,
}

/// An `abm_move()` step on a lattice or continuous space:
/// `mode`: 0 random_neighbour, 1 stay, 2 random_empty/random_cell, 3 direction,
/// 4 uphill/downhill, 5 offset, 6 forward.
struct MovePlan {
    mode: u8,
    who: Vec<SEXP>,
    avoid: bool,
    lattice: SEXP,
    nb: SEXP,
    nb_csr: Option<(Vec<u32>, Vec<i32>)>,
    x: SEXP,
    y: SEXP,
    ncell: i32,
    /// `direction =` or `axes_only`: the lattice's `dir_nb` (or `NULL`)
    dir: SEXP,
    /// `range` (>= 1) and `axes_only`
    range: usize,
    axes: bool,
    /// `uphill` (1), `downhill` (-1), or none (0)
    grad: i32,
    /// the lattice's wired group name (for gradient moves)
    on: Option<SEXP>,
    has_when: bool,
    has_range: bool,
    /// continuous space (`offset()` / `forward()`)
    space: SEXP,
    dims: Vec<f64>,
    torus: Vec<bool>,
}

/// A network `abm_neighbours()` step evaluated over the `(focal, neighbour)`
/// view (`own_<col>`, edge-draw columns, `na.rm`, mixed aggregates).
struct NbvPlan {
    /// per rule: 0 `n()`, 1 `sum`, 2 `mean`, 3 `any`, 4 `all`
    fns: Vec<u8>,
    narm: Vec<bool>,
    /// per view input (`gp.cols`): 0 cand, 1 focal, 2 draw fwd, 3 draw back,
    /// 4 `.of`, 5 relation col, 6 relation existence (`.R`/`.R_back`)
    vkind: Vec<i32>,
    /// `.back_<name>` CHARSXP for draw inputs
    vback: Vec<SEXP>,
    efield: SEXP,
    cache_name: SEXP,
    /// `within = .R` / `.R_back`: relation name and direction
    rel_name: Option<SEXP>,
    rel_back: bool,
}

/// A network `abm_neighbours()` step whose rules are `sum()`/`mean()` of bare
/// double columns, with the
/// neighbour index and `state$nb_cache` that R builds for these edges and this
/// many agents.
struct NbPlan {
    mean: Vec<bool>,
    /// per rule 0 `sum`/`mean`, 1 `any`, 2 `all`, and `na.rm`
    anyall: Vec<i32>,
    narm: Vec<bool>,
    targets: Vec<SEXP>,
    cols: Vec<SEXP>,
    cnt: SEXP,
    cache: SEXP,
    cache_name: SEXP,
    efield: SEXP,
    edges: SEXP,
    n: usize,
}

fn bad(what: &str) -> savvy::Error {
    typed_error(format!("malformed native step: {what}"))
}

fn parse_nb(nb: SEXP) -> savvy::Result<NbPlan> {
    let mean = field(nb, b"mean")?;
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(mean) } != rapi::LGLSXP {
        return Err(bad("nb mean"));
    }
    let k = len(mean);
    // SAFETY: a protected logical vector of length `k`.
    let mean: Vec<bool> = (0..k)
        .map(|i| unsafe { *rapi::LOGICAL_RO(mean).add(i) } == 1)
        .collect();
    let cl = field(nb, b"cols")?;
    let cols = (0..len(cl)).map(|j| elt(cl, j)).collect();
    let n = store::numbers_of::<i32>(field(nb, b"n")?, INTSXP)?
        .and_then(|v| v.first().copied())
        .ok_or_else(|| bad("nb n"))?;
    let anyall = match find_str(nb, b"anyall")? {
        Some(i) => store::numbers_of::<i32>(elt(nb, i), INTSXP)?
            .unwrap_or(&[])
            .to_vec(),
        None => vec![0; k],
    };
    let narm = match find_str(nb, b"narm")? {
        Some(i) => {
            let v = elt(nb, i);
            // SAFETY: reading a type tag, then a logical vector of its length.
            if unsafe { rapi::TYPEOF(v) } != rapi::LGLSXP {
                return Err(bad("nb narm"));
            }
            // SAFETY: as above.
            (0..len(v))
                .map(|j| unsafe { *rapi::LOGICAL_RO(v).add(j) } == 1)
                .collect()
        }
        None => vec![false; k],
    };
    if anyall.len() != k || narm.len() != k {
        return Err(bad("nb any/all"));
    }
    let efield = match find_str(nb, b"efield")? {
        Some(i) => chars(elt(nb, i))?
            .first()
            .copied()
            .ok_or_else(|| bad("nb efield"))?,
        // SAFETY: reading a static of R's (sentinel meaning `"edges"`).
        None => rapi_nil(),
    };
    let plan = NbPlan {
        anyall,
        narm,
        mean,
        targets: chars(field(nb, b"targets")?)?,
        cols,
        cnt: field(nb, b"cnt")?,
        cache: field(nb, b"cache")?,
        cache_name: chars(field(nb, b"cache_name")?)?
            .first()
            .copied()
            .ok_or_else(|| bad("nb cache name"))?,
        efield,
        edges: field(nb, b"edges")?,
        n: usize::try_from(n).map_err(|_| bad("nb n"))?,
    };
    if plan.targets.len() != k {
        return Err(bad("nb rules"));
    }
    Ok(plan)
}

fn field(x: SEXP, name: &[u8]) -> savvy::Result<SEXP> {
    let i = find_str(x, name)?.ok_or_else(|| bad("missing field"))?;
    Ok(elt(x, i))
}

fn chars(x: SEXP) -> savvy::Result<Vec<SEXP>> {
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(x) } != STRSXP {
        return Err(bad("names that are not a character vector"));
    }
    Ok(store::chars_of(x)?.to_vec())
}

fn parse_rels(r: SEXP) -> savvy::Result<Vec<SeqRel>> {
    let mut rels = Vec::new();
    if r == rapi_nil() {
        return Ok(rels);
    }
    let rnames = chars(field(r, b"names")?)?;
    let rrel = chars(field(r, b"rel")?)?;
    let rcol = chars(field(r, b"col")?)?;
    let rback_v = field(r, b"back")?;
    // SAFETY: reading a type tag, then a logical vector of its length.
    if unsafe { rapi::TYPEOF(rback_v) } != rapi::LGLSXP
        || len(rback_v) != rnames.len()
        || rrel.len() != rnames.len()
        || rcol.len() != rnames.len()
    {
        return Err(bad("rel spec"));
    }
    for j in 0..rnames.len() {
        // SAFETY: as above.
        let back = unsafe { *rapi::LOGICAL_RO(rback_v).add(j) } == 1;
        rels.push(SeqRel {
            name: rnames[j],
            rel: rrel[j],
            col: rcol[j],
            back,
        });
    }
    Ok(rels)
}

/// Decode `prep`'s descriptor: `list(kind, scope_match, groups = list(list(name,
/// prog, cols, globs, targets), ...))`, `prog` an `RxProgram`'s external pointer.
fn parse_plan(desc: H) -> savvy::Result<Plan> {
    let d = desc.get();
    let kind = store::numbers_of::<i32>(field(d, b"kind")?, INTSXP)?
        .and_then(|k| k.first().copied())
        .ok_or_else(|| bad("kind"))?;
    let sm = field(d, b"scope_match")?;
    // SAFETY: reading a type tag.
    let scope_match = unsafe { rapi::TYPEOF(sm) } == rapi::LGLSXP
        && len(sm) == 1
        // SAFETY: a logical vector of length 1.
        && unsafe { *rapi::LOGICAL_RO(sm) } == 1;
    let has_when = match find_str(d, b"has_when")? {
        Some(i) => {
            let v = elt(d, i);
            // SAFETY: reading a type tag, then a logical of length 1.
            let ok = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
            // SAFETY: as above.
            ok && unsafe { *rapi::LOGICAL_RO(v) } == 1
        }
        None => false,
    };
    let gs = field(d, b"groups")?;
    let mut groups = Vec::with_capacity(len(gs));
    let mut draws = false;
    for k in 0..len(gs) {
        let g = elt(gs, k);
        let ptr = field(g, b"prog")?;
        // SAFETY: an external pointer made by savvy for an `RxProgram`, kept alive
        // by the descriptor (and `R/rust-expr.R`'s memo); savvy's own wrappers
        // read it the same way.
        // (`NULL`: a step that compiles nothing, e.g. a match without conditions)
        let prog = if ptr == rapi_nil() {
            std::ptr::null()
        } else {
            // SAFETY: as just above.
            unsafe { savvy::get_external_pointer_addr(ptr) }? as *const RxProgram
        };
        if !prog.is_null() {
            // SAFETY: as just above; the program is not mutated while borrowed.
            draws |= unsafe { &*prog }.draws_any();
        }
        let name = field(g, b"name")?;
        let scope = store::numbers_of::<i32>(field(g, b"scope")?, INTSXP)?
            .unwrap_or(&[])
            .iter()
            .map(|&k| usize::try_from(k).map_err(|_| bad("scope index")))
            .collect::<savvy::Result<Vec<_>>>()?;
        let ew = field(g, b"ew")?;
        let ints = |nm: &[u8]| -> savvy::Result<Vec<i32>> {
            Ok(match find_str(g, nm)? {
                Some(i) => store::numbers_of::<i32>(elt(g, i), INTSXP)?
                    .unwrap_or(&[])
                    .to_vec(),
                None => Vec::new(),
            })
        };
        let all_targets = match find_str(g, b"all_targets")? {
            Some(i) => chars(elt(g, i))?,
            None => Vec::new(),
        };
        let mcols = match find_str(g, b"mcols")? {
            Some(i) => chars(elt(g, i))?,
            None => Vec::new(),
        };
        let rew = match find_str(g, b"rew")? {
            Some(i) => {
                let v = elt(g, i);
                // SAFETY: reading a type tag, then a logical vector of its length.
                if unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP {
                    (0..len(v))
                        .map(|k| unsafe { *rapi::LOGICAL_RO(v).add(k) } == 1)
                        .collect()
                } else {
                    Vec::new()
                }
            }
            None => Vec::new(),
        };
        let part = match find_str(g, b"part")? {
            Some(i) => match chars(elt(g, i))?.first().map(|&c| bytes(c)) {
                Some(b"times") => 1,
                Some(b"cost") => 2,
                Some(b"inherit") => 3,
                Some(b"order") => 4,
                Some(b"when") if kind != 9 => 5,
                Some(b"range") | Some(b"rng_unif") => 6,
                _ => 0,
            },
            None => 0,
        };
        let when_partner = match find_str(g, b"when_partner")? {
            Some(i) => {
                let v = elt(g, i);
                // SAFETY: reading a type tag, then a logical of length 1.
                let ok = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                // SAFETY: as above.
                ok && unsafe { *rapi::LOGICAL_RO(v) } == 1
            }
            None => false,
        };
        groups.push(GroupPlan {
            wslot: ints(b"wslot")?,
            when_partner,
            part,
            rew,
            mcols,
            order: ints(b"order")?,
            ridx: ints(b"ridx")?,
            boxed: ints(b"boxed")?,
            all_targets,
            name: chars(name)?.first().copied().ok_or_else(|| bad("name"))?,
            prog,
            cols: chars(field(g, b"cols")?)?,
            globs: chars(field(g, b"globs")?)?,
            targets: chars(field(g, b"targets")?)?,
            scope,
            // SAFETY: reading a type tag, then a logical of length 1.
            ew: unsafe { rapi::TYPEOF(ew) } == rapi::LGLSXP
                && len(ew) == 1
                && unsafe { *rapi::LOGICAL_RO(ew) } == 1,
        });
    }
    let nb = if kind == 3 {
        Some(parse_nb(field(d, b"nb")?)?)
    } else {
        None
    };
    let scope_fn = find_str(d, b"scope_fn")?.map(|i| elt(d, i));
    let mixed = match find_str(d, b"rule_fn")? {
        Some(i) => Some(Mixed {
            rule_fn: elt(d, i),
            rng_save: field(d, b"rng_save")?,
            rng_restore: field(d, b"rng_restore")?,
        }),
        None => None,
    };
    // an R-evaluated rule may draw
    let draws = draws || mixed.is_some();
    let nb1 = if kind == 5 {
        let x = field(d, b"nb1")?;
        let one = |nm: &[u8]| -> savvy::Result<SEXP> {
            chars(field(x, nm)?)?
                .first()
                .copied()
                .ok_or_else(|| bad("nb1"))
        };
        let lgl = |nm: &[u8]| -> savvy::Result<Vec<bool>> {
            let v = field(x, nm)?;
            // SAFETY: reading a type tag.
            if unsafe { rapi::TYPEOF(v) } != rapi::LGLSXP {
                return Err(bad("nb1 logical"));
            }
            // SAFETY: a protected logical vector of `len(v)` elements.
            Ok((0..len(v))
                .map(|i| unsafe { *rapi::LOGICAL_RO(v).add(i) } == 1)
                .collect())
        };
        let cand = one(b"cand")?;
        let fns = chars(field(x, b"fns")?)?
            .iter()
            .map(|&c| match bytes(c) {
                b"any" => Ok(0),
                b"all" => Ok(1),
                b"sum" => Ok(2),
                b"n" => Ok(3),
                _ => Err(bad("nb1 fn")),
            })
            .collect::<savvy::Result<Vec<u8>>>()?;
        let counts = lgl(b"counts")?;
        if counts.len() != fns.len() {
            return Err(bad("nb1 rules"));
        }
        Some(Nb1Plan {
            focal: one(b"focal")?,
            cand,
            cand_is_id: bytes(cand) == b".id",
            rest: lgl(b"rest")?.first().copied().unwrap_or(false),
            fns,
            counts,
        })
    } else {
        None
    };
    let nbw = if kind == 6 {
        let x = field(d, b"nbw")?;
        let fns = chars(field(x, b"fns")?)?
            .iter()
            .map(|&c| match bytes(c) {
                b"any" => Ok(0),
                b"all" => Ok(1),
                b"sum" => Ok(2),
                b"n" => Ok(3),
                b"mean" => Ok(4),
                _ => Err(bad("nbw fn")),
            })
            .collect::<savvy::Result<Vec<u8>>>()?;
        Some(NbwPlan {
            on: chars(field(x, b"on")?)?
                .first()
                .copied()
                .ok_or_else(|| bad("nbw on"))?,
            dir: field(x, b"dir")?,
            lattice: field(x, b"lattice")?,
            fns,
        })
    } else {
        None
    };
    let mt = if kind == 7 {
        let x = field(d, b"mt")?;
        let int1 = |nm: &[u8]| -> savvy::Result<i32> {
            store::numbers_of::<i32>(field(x, nm)?, INTSXP)?
                .and_then(|v| v.first().copied())
                .ok_or_else(|| bad("match int"))
        };
        let lgl1 = |nm: &[u8]| -> savvy::Result<bool> {
            let v = field(x, nm)?;
            // SAFETY: reading a type tag, then a logical of length 1.
            let ok = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
            // SAFETY: as above.
            Ok(ok && unsafe { *rapi::LOGICAL_RO(v) } == 1)
        };
        let name = |nm: &[u8]| -> savvy::Result<Option<SEXP>> {
            Ok(chars(field(x, nm)?)?.first().copied())
        };
        let size_n = int1(b"size")?;
        let dims = match find_str(x, b"dims")? {
            Some(i) => store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)?
                .unwrap_or(&[])
                .to_vec(),
            None => Vec::new(),
        };
        let torus = match find_str(x, b"torus")? {
            Some(i) => {
                let v = elt(x, i);
                // SAFETY: reading a type tag, then a logical vector of its length.
                if unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP {
                    (0..len(v))
                        .map(|j| unsafe { *rapi::LOGICAL_RO(v).add(j) } == 1)
                        .collect()
                } else {
                    Vec::new()
                }
            }
            None => Vec::new(),
        };
        let among_rel = match find_str(x, b"among_rel")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty())
                .map(|rn| {
                    let back = find_str(x, b"among_back").ok().flatten().is_some_and(|bi| {
                        let bv = elt(x, bi);
                        // SAFETY: reading a type tag, then a logical of length 1.
                        unsafe {
                            rapi::TYPEOF(bv) == rapi::LGLSXP
                                && len(bv) == 1
                                && *rapi::LOGICAL_RO(bv) == 1
                        }
                    });
                    (rn, back)
                }),
            None => None,
        };
        let flag_opt = |nm: &[u8]| -> savvy::Result<bool> {
            Ok(match find_str(x, nm)? {
                Some(i) => {
                    let v = elt(x, i);
                    // SAFETY: reading a type tag, then a logical of length 1.
                    let ok = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                    // SAFETY: as above.
                    ok && unsafe { *rapi::LOGICAL_RO(v) } == 1
                }
                None => false,
            })
        };
        let active_groups = if flag_opt(b"prune_groups")? {
            Some(chars(field(x, b"active_groups")?)?)
        } else {
            None
        };
        let two_group = match find_str(x, b"two_group")? {
            Some(tgi) if elt(x, tgi) != rapi_nil() => {
                let tg = elt(x, tgi);
                let gnames = chars(field(tg, b"gnames")?)?;
                let kinds = store::numbers_of::<i32>(field(tg, b"kind")?, INTSXP)?;
                let cols = chars(field(tg, b"col")?)?;
                let pslots = store::numbers_of::<i32>(field(tg, b"pslot")?, INTSXP)?;
                match (kinds, pslots) {
                    (Some(ks), Some(ps))
                        if gnames.len() == 2
                            && ks.len() == 2
                            && cols.len() == 2
                            && ps.len() == 2
                            && bytes(gnames[0]) != bytes(gnames[1])
                            && gnames.iter().all(|&g| {
                                let b = bytes(g);
                                !b.is_empty() && b.iter().all(|c| c.is_ascii_lowercase())
                            }) =>
                    {
                        let mk_side = |idx: usize| -> savvy::Result<TwoGroupSide> {
                            let kind = u8::try_from(ks[idx]).map_err(|_| bad("two_group kind"))?;
                            let col = (!bytes(cols[idx]).is_empty()).then_some(cols[idx]);
                            let pslot = if kind == 3 {
                                usize::try_from(ps[idx]).map_err(|_| bad("two_group pslot"))?
                            } else {
                                0
                            };
                            Ok(TwoGroupSide {
                                group: gnames[idx],
                                kind,
                                col,
                                pslot,
                            })
                        };
                        Some(TwoGroupMatch {
                            sides: [mk_side(0)?, mk_side(1)?],
                        })
                    }
                    _ => None,
                }
            }
            _ => None,
        };
        let cost_rels = match find_str(x, b"cost_rel")? {
            Some(ri) => parse_rels(elt(x, ri))?,
            None => Vec::new(),
        };
        Some(MatchPlan {
            pair: int1(b"pair")?,
            size_n: usize::try_from(size_n).map_err(|_| bad("match size"))?,
            by: chars(field(x, b"by")?)?,
            dot_by: name(b"dot_by")?,
            eligible: lgl1(b"eligible")?,
            among: lgl1(b"among")?,
            among_dist: flag_opt(b"among_dist")?,
            among_dist_strict: flag_opt(b"among_dist_strict")?,
            among_dist_only: flag_opt(b"among_dist_only")?,
            roles: chars(field(x, b"roles")?)?,
            among_rel,
            cost_rels,
            cost_ew: flag_opt(b"cost_ew")?,
            has_weight: flag_opt(b"has_weight")?,
            use_torus: flag_opt(b"use_torus")?,
            dims,
            torus,
            active_groups,
            two_group,
        })
    } else {
        None
    };
    // a drawing match (non-nearest, or nearest with drawing cost) needs RNG save
    let draws = draws || mt.as_ref().is_some_and(|m| m.pair != 5);
    let mv = if kind == 10 {
        let x = field(d, b"mv")?;
        let flag = |nm: &[u8]| -> savvy::Result<bool> {
            Ok(match find_str(x, nm)? {
                Some(i) => {
                    let v = elt(x, i);
                    // SAFETY: reading a type tag, then a logical of length 1.
                    let lg = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                    // SAFETY: as above.
                    lg && unsafe { *rapi::LOGICAL_RO(v) } == 1
                }
                None => false,
            })
        };
        let mode = match find_str(x, b"mode")? {
            Some(i) => store::numbers_of::<i32>(elt(x, i), INTSXP)?
                .and_then(|v| v.first().copied())
                .and_then(|m| u8::try_from(m).ok())
                .ok_or_else(|| bad("move mode"))?,
            None => 0,
        };
        let avoid = flag(b"avoid")?;
        let ncell = store::numbers_of::<i32>(field(x, b"ncell")?, INTSXP)?
            .and_then(|v| v.first().copied())
            .ok_or_else(|| bad("move ncell"))?;
        let y = find_str(x, b"y")?.map_or_else(rapi_nil, |i| elt(x, i));
        let range = match find_str(x, b"range")? {
            Some(i) => store::numbers_of::<i32>(elt(x, i), INTSXP)?
                .and_then(|v| v.first().copied())
                .and_then(|r| usize::try_from(r).ok())
                .filter(|&r| r >= 1)
                .ok_or_else(|| bad("move range"))?,
            None => 1,
        };
        let axes = flag(b"axes")?;
        let grad = match find_str(x, b"grad")? {
            Some(i) => store::numbers_of::<i32>(elt(x, i), INTSXP)?
                .and_then(|v| v.first().copied())
                .ok_or_else(|| bad("move grad"))?,
            None => 0,
        };
        let on = match find_str(x, b"on")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        };
        let has_when = flag(b"has_when")?;
        let has_range = flag(b"has_range")?;
        let space = find_str(x, b"space")?.map_or_else(rapi_nil, |i| elt(x, i));
        let dims = match find_str(x, b"dims")? {
            Some(i) => store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)?
                .unwrap_or(&[])
                .to_vec(),
            None => Vec::new(),
        };
        let torus = match find_str(x, b"torus")? {
            Some(i) => {
                let v = elt(x, i);
                // SAFETY: reading a type tag, then a logical vector of its length.
                if unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP {
                    (0..len(v))
                        .map(|j| unsafe { *rapi::LOGICAL_RO(v).add(j) } == 1)
                        .collect()
                } else {
                    Vec::new()
                }
            }
            None => Vec::new(),
        };
        let nb = field(x, b"nb")?;
        // SAFETY: reading a type tag of a protected R object.
        let nb_csr = if nb != rapi_nil() && unsafe { rapi::TYPEOF(nb) } == VECSXP {
            let n_nb = len(nb);
            let mut off = Vec::with_capacity(n_nb + 1);
            off.push(0u32);
            let mut idx = Vec::new();
            let mut ok = true;
            for q in 0..n_nb {
                let v = elt(nb, q);
                if v == rapi_nil() {
                    off.push(idx.len() as u32);
                    continue;
                }
                if let Some(s) = store::numbers_of::<i32>(v, INTSXP)? {
                    if s.contains(&tidyabm_core::sample::NA_INT) {
                        ok = false;
                        break;
                    }
                    let next_len = idx.len() + s.len();
                    if u32::try_from(next_len).is_err() {
                        ok = false;
                        break;
                    }
                    idx.extend_from_slice(s);
                    off.push(next_len as u32);
                } else {
                    ok = false;
                    break;
                }
            }
            ok.then_some((off, idx))
        } else {
            None
        };
        Some(MovePlan {
            mode,
            who: chars(field(x, b"who")?)?,
            avoid,
            lattice: field(x, b"lattice")?,
            nb,
            nb_csr,
            x: field(x, b"x")?,
            y,
            ncell,
            dir: find_str(x, b"dir")?.map_or_else(rapi_nil, |i| elt(x, i)),
            range,
            axes,
            grad,
            on,
            has_when,
            has_range,
            space,
            dims,
            torus,
        })
    } else {
        None
    };
    let draws = draws || mv.as_ref().is_some_and(|m| !matches!(m.mode, 1 | 5 | 6));
    let tell = if kind == 11 {
        let x = field(d, b"tell")?;
        let flag = |nm: &[u8]| -> savvy::Result<bool> {
            Ok(match find_str(x, nm)? {
                Some(i) => {
                    let v = elt(x, i);
                    // SAFETY: reading a type tag, then a logical of length 1.
                    let lg = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                    // SAFETY: as above.
                    lg && unsafe { *rapi::LOGICAL_RO(v) } == 1
                }
                None => false,
            })
        };
        let when = flag(b"when")?;
        let res = match chars(field(x, b"resolve")?)?.first().map(|&c| bytes(c)) {
            Some(b"last") => 0,
            Some(b"first") => 1,
            Some(b"sum") => 2,
            Some(b"mean") => 3,
            Some(b"error") => 4,
            Some(b"collect") => 5,
            Some(b"min") => 6,
            Some(b"max") => 7,
            Some(b"add") => 8,
            _ => return Err(bad("tell resolve")),
        };
        let to_nb = flag(b"nb")?;
        let has_order = flag(b"order")?;
        let efield = match find_str(x, b"efield")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .ok_or_else(|| bad("tell efield"))?,
            None => rapi_nil(),
        };
        let to_list_col = match find_str(x, b"to_list_col")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        };
        let to_unlist = flag(b"to_unlist")?;
        Some(TellPlan {
            when,
            resolve: res,
            to_nb,
            has_order,
            efield,
            to_list_col,
            to_unlist,
        })
    } else {
        None
    };
    let seq = if kind == 12 {
        let x = field(d, b"seq")?;
        let flag = |nm: &[u8]| -> savvy::Result<bool> {
            Ok(match find_str(x, nm)? {
                Some(i) => {
                    let v = elt(x, i);
                    // SAFETY: reading a type tag, then a logical of length 1.
                    let lg = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                    // SAFETY: as above.
                    lg && unsafe { *rapi::LOGICAL_RO(v) } == 1
                }
                None => false,
            })
        };
        let order = flag(b"order")?;
        let scope_pop = flag(b"scope_pop")?;
        let seq_when = flag(b"when")?;
        let rels = match find_str(x, b"rel")? {
            Some(ri) => parse_rels(elt(x, ri))?,
            None => Vec::new(),
        };
        Some(SeqPlan {
            order,
            scope_pop,
            has_when: seq_when,
            rels,
        })
    } else {
        None
    };
    let cross = if kind == 14 {
        let x = field(d, b"cross")?;
        let flag = |nm: &[u8]| -> savvy::Result<bool> {
            Ok(match find_str(x, nm)? {
                Some(i) => {
                    let v = elt(x, i);
                    // SAFETY: reading a type tag, then a logical of length 1.
                    let lg = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                    // SAFETY: as above.
                    lg && unsafe { *rapi::LOGICAL_RO(v) } == 1
                }
                None => false,
            })
        };
        let fns = chars(field(x, b"fns")?)?
            .iter()
            .map(|&c| match bytes(c) {
                b"n" => Ok(0),
                b"sum" => Ok(1),
                b"mean" => Ok(2),
                b"any" => Ok(3),
                b"all" => Ok(4),
                b"expr" => Ok(5),
                _ => Err(bad("cross fn")),
            })
            .collect::<savvy::Result<Vec<u8>>>()?;
        let v = field(x, b"narm")?;
        // SAFETY: reading a type tag, then a logical vector of its length.
        if unsafe { rapi::TYPEOF(v) } != rapi::LGLSXP || len(v) != fns.len() {
            return Err(bad("cross narm"));
        }
        // SAFETY: as above.
        let narm = (0..len(v))
            .map(|i| unsafe { *rapi::LOGICAL_RO(v).add(i) } == 1)
            .collect();
        let post_add = match find_str(x, b"post_add")? {
            Some(i) => match store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)? {
                Some(v) if v.len() == fns.len() => v
                    .iter()
                    .map(|&d| if d.is_finite() { Some(d) } else { None })
                    .collect(),
                _ => vec![None; fns.len()],
            },
            None => vec![None; fns.len()],
        };
        let dims = match find_str(x, b"dims")? {
            Some(i) => store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)?
                .unwrap_or(&[])
                .to_vec(),
            None => Vec::new(),
        };
        let torus = match find_str(x, b"torus")? {
            Some(i) => {
                let tv = elt(x, i);
                // SAFETY: reading a type tag, then a logical vector of its length.
                if unsafe { rapi::TYPEOF(tv) } == rapi::LGLSXP {
                    (0..len(tv))
                        .map(|j| unsafe { *rapi::LOGICAL_RO(tv).add(j) } == 1)
                        .collect()
                } else {
                    Vec::new()
                }
            }
            None => Vec::new(),
        };
        let shift = match find_str(x, b"shift")? {
            Some(i) => store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)?
                .and_then(|s| s.first().copied())
                .unwrap_or(0.0),
            None => 0.0,
        };
        let cand_only = match find_str(x, b"cand_only")? {
            Some(i) => {
                let cv = elt(x, i);
                // SAFETY: reading a type tag, then a logical vector of its length.
                if unsafe { rapi::TYPEOF(cv) } == rapi::LGLSXP && len(cv) == fns.len() {
                    (0..len(cv))
                        .map(|j| unsafe { *rapi::LOGICAL_RO(cv).add(j) } == 1)
                        .collect()
                } else {
                    vec![false; fns.len()]
                }
            }
            None => vec![false; fns.len()],
        };
        let fused_ops = match find_str(x, b"fused_ops")? {
            Some(i) => match store::numbers_of::<i32>(elt(x, i), INTSXP)? {
                Some(v) if v.len() == fns.len() => v.iter().map(|&k| k as i8).collect(),
                _ => vec![-1i8; fns.len()],
            },
            None => vec![-1i8; fns.len()],
        };
        let fused_cols = match find_str(x, b"fused_cols")? {
            Some(i) => chars(elt(x, i))?.to_vec(),
            None => Vec::new(),
        };
        let band_col = match find_str(x, b"band_col")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        };
        Some(CrossPlan {
            fns,
            narm,
            post_add,
            cand_only,
            rules_need_dist: flag(b"rules_need_dist")?,
            fused_ops,
            fused_cols,
            has_dist: flag(b"has_dist")?,
            dims,
            torus,
            shift,
            dist_bucket: flag(b"dist_bucket")?,
            band_col,
            dist_strict: flag(b"dist_strict")?,
            dist_excl_self: flag(b"dist_excl_self")?,
            dist_cand_rest: flag(b"dist_cand_rest")?,
            dist_has_rest: flag(b"dist_has_rest")?,
        })
    } else {
        None
    };
    let gby = if kind == 13 {
        let x = field(d, b"gby")?;
        let by = chars(field(x, b"by")?)?
            .first()
            .copied()
            .ok_or_else(|| bad("gby by"))?;
        let src = store::numbers_of::<i32>(field(x, b"src")?, INTSXP)?
            .and_then(|v| v.first().copied())
            .ok_or_else(|| bad("gby src"))?;
        Some((by, src))
    } else {
        None
    };
    // a sequential step without `.order` shuffles its agents
    let draws = draws || seq.as_ref().is_some_and(|s| !s.order);
    let birth = if kind == 9 {
        let x = field(d, b"birth")?;
        let ptr = field(x, b"round")?;
        // SAFETY: an external pointer made by savvy for an `RxProgram`, kept
        // alive by the descriptor.
        Some(unsafe { savvy::get_external_pointer_addr(ptr) }? as *const RxProgram)
    } else {
        None
    };
    let attach = if kind == 9 {
        let x = field(d, b"birth")?;
        let int1 = |nm: &[u8]| -> savvy::Result<i32> {
            store::numbers_of::<i32>(field(x, nm)?, INTSXP)?
                .and_then(|v| v.first().copied())
                .ok_or_else(|| bad("birth attach"))
        };
        match int1(b"attach")? {
            0 => None,
            m => Some((
                m as u8,
                usize::try_from(int1(b"links")?).map_err(|_| bad("links"))?,
            )),
        }
    } else {
        None
    };
    let count = if kind == 9 {
        let x = field(d, b"birth")?;
        store::numbers_of::<i32>(field(x, b"count")?, INTSXP)?
            .and_then(|v| v.first().copied())
            .and_then(|c| usize::try_from(c).ok())
    } else {
        None
    };
    let birth_group = if kind == 9 {
        let x = field(d, b"birth")?;
        match find_str(x, b"group")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        }
    } else {
        None
    };
    let birth_wired = if kind == 9 {
        let x = field(d, b"birth")?;
        match find_str(x, b"wired")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        }
    } else {
        None
    };
    // attaching newborns draws, and so does drawing templates or statically-false rng_unif burn
    let draws = draws
        || attach.is_some()
        || count.is_some()
        || (kind == 9 && groups.iter().any(|g| g.part == 6));
    let death = if kind == 8 {
        let x = field(d, b"death")?;
        let v = field(x, b"prune")?;
        // SAFETY: reading a type tag, then a logical of length 1.
        let ok = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
        let wired = match find_str(x, b"wired")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        };
        // SAFETY: as above.
        Some((ok && unsafe { *rapi::LOGICAL_RO(v) } == 1, wired))
    } else {
        None
    };
    let draw = if kind == 16 {
        let x = field(d, b"draw")?;
        let ep = field(x, b"endpoint")?;
        // SAFETY: reading a type tag, then a logical of length 1.
        let lg = unsafe { rapi::TYPEOF(ep) } == rapi::LGLSXP && len(ep) == 1;
        let efield = match find_str(x, b"efield")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .ok_or_else(|| bad("draw efield"))?,
            None => rapi_nil(),
        };
        // SAFETY: as above.
        Some((lg && unsafe { *rapi::LOGICAL_RO(ep) } == 1, efield))
    } else {
        None
    };
    let nbv = if kind == 17 {
        let x = field(d, b"nbv")?;
        let fns: Vec<u8> = store::numbers_of::<i32>(field(x, b"fns")?, INTSXP)?
            .ok_or_else(|| bad("nbv fns"))?
            .iter()
            .map(|&f| u8::try_from(f).map_err(|_| bad("nbv fn")))
            .collect::<savvy::Result<Vec<_>>>()?;
        let v = field(x, b"narm")?;
        // SAFETY: reading a type tag, then a logical vector of its length.
        if unsafe { rapi::TYPEOF(v) } != rapi::LGLSXP || len(v) != fns.len() {
            return Err(bad("nbv narm"));
        }
        // SAFETY: as above.
        let narm = (0..len(v))
            .map(|i| unsafe { *rapi::LOGICAL_RO(v).add(i) } == 1)
            .collect();
        let vkind = store::numbers_of::<i32>(field(x, b"vkind")?, INTSXP)?
            .unwrap_or(&[])
            .to_vec();
        let vback = chars(field(x, b"vback")?)?;
        if vkind.len() != vback.len() {
            return Err(bad("nbv inputs"));
        }
        let efield = match find_str(x, b"efield")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .ok_or_else(|| bad("nbv efield"))?,
            None => rapi_nil(),
        };
        let cache_name = match find_str(x, b"cache_name")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .ok_or_else(|| bad("nbv cache_name"))?,
            None => rapi_nil(),
        };
        let rel_name = match find_str(x, b"rel_name")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        };
        let rel_back = match find_str(x, b"rel_back")? {
            Some(i) => {
                let bv = elt(x, i);
                // SAFETY: reading a type tag, then a logical of length 1.
                unsafe {
                    rapi::TYPEOF(bv) == rapi::LGLSXP && len(bv) == 1 && *rapi::LOGICAL_RO(bv) == 1
                }
            }
            None => false,
        };
        Some(NbvPlan {
            fns,
            narm,
            vkind,
            vback,
            efield,
            cache_name,
            rel_name,
            rel_back,
        })
    } else {
        None
    };
    let link = if kind == 18 {
        let x = field(d, b"link")?;
        let flag = |nm: &[u8]| -> savvy::Result<bool> {
            Ok(match find_str(x, nm)? {
                Some(i) => {
                    let v = elt(x, i);
                    // SAFETY: reading a type tag, then a logical of length 1.
                    let lg = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP && len(v) == 1;
                    // SAFETY: as above.
                    lg && unsafe { *rapi::LOGICAL_RO(v) } == 1
                }
                None => false,
            })
        };
        let via = match find_str(x, b"via")? {
            Some(i) => chars(elt(x, i))?
                .first()
                .copied()
                .filter(|&c| !bytes(c).is_empty()),
            None => None,
        };
        let rels = match find_str(x, b"rel")? {
            Some(ri) => parse_rels(elt(x, ri))?,
            None => Vec::new(),
        };
        Some(LinkPlan {
            drop: flag(b"drop")?,
            has_when: flag(b"when")?,
            via,
            has_to: flag(b"has_to")?,
            rels,
        })
    } else {
        None
    };
    let rules_rels = if kind == 1 {
        match find_str(d, b"rel")? {
            Some(ri) => parse_rels(elt(d, ri))?,
            None => Vec::new(),
        }
    } else {
        Vec::new()
    };
    let pairs = if kind == 19 {
        let x = field(d, b"pairs")?;
        let via = chars(field(x, b"via")?)?
            .first()
            .copied()
            .ok_or_else(|| bad("pairs via"))?;
        let w = field(x, b"when")?;
        // SAFETY: reading a type tag, then a logical of length 1.
        let lg = unsafe { rapi::TYPEOF(w) } == rapi::LGLSXP && len(w) == 1;
        // SAFETY: as above.
        Some((via, lg && unsafe { *rapi::LOGICAL_RO(w) } == 1))
    } else {
        None
    };
    let by = if kind == 4 {
        Some(
            chars(field(d, b"by")?)?
                .first()
                .copied()
                .ok_or_else(|| bad("by"))?,
        )
    } else {
        None
    };
    let nb_default = find_str(d, b"nb_default")?
        .map(|i| elt(d, i))
        .filter(|&v| v != rapi_nil());
    Ok(Plan {
        pairs,
        link,
        rules_rels,
        nbv,
        draw,
        cross,
        count,
        attach,
        gby,
        seq,
        tell,
        mv,
        mixed,
        nb1,
        nbw,
        mt,
        death,
        birth,
        birth_group,
        birth_wired,
        by,
        global: kind == 2,
        nb,
        nb_default,
        scope_match,
        has_when,
        draws,
        groups,
        scope_fn,
        _desc: desc,
    })
}

/// Why the step declined (kept for `rs_rx_reason()`).
fn decline<T>(why: &'static str) -> savvy::Result<Option<T>> {
    expr::note_decline(&Decline(why));
    Ok(None)
}

/// Bare input vectors (checked together) as evaluator values, or `None`.
fn inputs<'a>(xs: &[SEXP]) -> savvy::Result<Option<Vec<Vals<'a>>>> {
    if !st_all_bare(xs)? {
        return Ok(None);
    }
    let mut out = Vec::with_capacity(xs.len());
    for &x in xs {
        match expr::vals_of(x, false)? {
            Some(v) => out.push(v),
            None => return Ok(None),
        }
    }
    Ok(Some(out))
}

/// [`inputs`], with `names` allowed: for a program whose value's names are
/// dropped (one element stored by `[[<-`); a string subscript declines anyway.
fn inputs_named<'a>(xs: &[SEXP]) -> savvy::Result<Option<Vec<Vals<'a>>>> {
    let mut out = Vec::with_capacity(xs.len());
    for &x in xs {
        // SAFETY: reading the type tag of a protected global or scope value.
        if !is_atomic_sexp(unsafe { rapi::TYPEOF(x) }) || !bare_except_names(x)? {
            return Ok(None);
        }
        match expr::vals_of(x, false)? {
            Some(v) => out.push(v),
            None => return Ok(None),
        }
    }
    Ok(Some(out))
}

/// Does `x` have no attributes other than optional `names`?
fn bare_except_names(x: SEXP) -> savvy::Result<bool> {
    // SAFETY: main thread; `x` is protected by the caller; reads one flag.
    if unsafe { rapi::tidyabm_bare(x) } == 1 {
        return Ok(true);
    }
    // SAFETY: reading type tag of protected SEXP `x`.
    let t = unsafe { rapi::TYPEOF(x) };
    // SAFETY: main thread; `x` is kept by the caller; the two new vectors are
    // protected while compared.
    let same = unsafe {
        rapi::protect_value(0, move || {
            let a = rapi::Rf_protect(rapi::Rf_allocVector(t, 0));
            rapi::SHALLOW_DUPLICATE_ATTRIB(a, x);
            rapi::Rf_setAttrib(a, rapi::R_NamesSymbol, rapi::R_NilValue);
            let b = rapi::Rf_protect(rapi::Rf_allocVector(t, 0));
            let same = rapi::R_compute_identical(a, b, 16);
            rapi::Rf_unprotect(2);
            same
        })
    }?;
    Ok(same != 0)
}

/// The bare atomic vector at `path` in the list `v`: `#k` the k-th element, else a
/// name, parts set apart by `\x1f` (`rx_list_globals()`).
fn list_elt(mut v: SEXP, path: &[u8]) -> savvy::Result<Option<SEXP>> {
    for part in path.split(|&c| c == 0x1f) {
        // SAFETY: reading the type tag of an element of a protected list.
        if unsafe { rapi::TYPEOF(v) } != VECSXP || !bare_except_names(v)? {
            return Ok(None);
        }
        let k = match part.strip_prefix(b"#") {
            Some(k) => std::str::from_utf8(k)
                .ok()
                .and_then(|k| k.parse().ok())
                .map(|k: usize| k - 1),
            None => names_of(v)?.iter().position(|&nm| bytes(nm) == part),
        };
        match k {
            Some(k) if k < len(v) => v = elt(v, k),
            _ => return Ok(None),
        }
    }
    // SAFETY: as above.
    let ok = is_atomic_sexp(unsafe { rapi::TYPEOF(v) }) && all_bare(&[v])?;
    Ok(ok.then_some(v))
}

/// Like [`read_globals`] + [`inputs`], plus resolves synthetic `<global>\x1f<key>`
/// entries (compiled from `g[["key"]]`) directly from named atomic globals without
/// allocating an R scalar. Returns `Ok(false)` when a global/key is missing or
/// unsupported.
fn read_globals_vals<'a>(st: SEXP, globs: &[SEXP], out: &mut Vec<Vals<'a>>) -> savvy::Result<bool> {
    if globs.is_empty() {
        return Ok(true);
    }
    let li = find_str(st, b"globals")?;
    let gl = li.map(|i| elt(st, i));
    let names = match gl {
        Some(g) => names_of(g)?,
        None => &[],
    };
    let mut tick_val: Option<SEXP> = None;
    for &g in globs {
        let b = bytes(g);
        if b == b".tick" {
            let tv = match tick_val {
                Some(v) => v,
                None => {
                    let Some(ti) = find_str(st, b"tick")? else {
                        return Ok(false);
                    };
                    let v = elt(st, ti);
                    tick_val = Some(v);
                    v
                }
            };
            if !st_all_bare(&[tv])? {
                return Ok(false);
            }
            let Some(v) = expr::vals_of(tv, false)? else {
                return Ok(false);
            };
            out.push(v);
            continue;
        }
        let Some(gl_s) = gl else {
            return Ok(false);
        };
        if let Some(sep) = b.iter().position(|&c| c == 0x1f) {
            let gname = &b[..sep];
            let key = &b[sep + 1..];
            let Some(j) = names.iter().position(|&nm| bytes(nm) == gname) else {
                return Ok(false);
            };
            let v = elt(gl_s, j);
            // SAFETY: reading type tag of protected global SEXP `v`.
            let t = unsafe { rapi::TYPEOF(v) };
            if t == VECSXP {
                let Some(v) = list_elt(v, key)? else {
                    return Ok(false);
                };
                let Some(vv) = expr::vals_of(v, false)? else {
                    return Ok(false);
                };
                out.push(vv);
                continue;
            }
            if !is_atomic_sexp(t) || !bare_except_names(v)? {
                return Ok(false);
            }
            let vnames = names_of(v)?;
            if vnames.len() != len(v) {
                return Ok(false);
            }
            // SAFETY: reading R_NaString static.
            let na_str = unsafe { rapi::R_NaString };
            let Some(idx) = vnames
                .iter()
                .position(|&nm| nm != na_str && bytes(nm) == key)
            else {
                return Ok(false);
            };
            let Some(vv) = expr::vals_of(v, false)? else {
                return Ok(false);
            };
            out.push(tidyabm_core::expr::take(&vv, &[idx]));
            continue;
        }
        let Some(j) = find(names, g) else {
            return Ok(false);
        };
        let v = elt(gl_s, j);
        // names allowed: what rules, globals and measures write is unnamed in
        // R too ([assign_rule()], [run_global()], [measure_row()]), and a
        // string subscript declines in the program
        // SAFETY: reading type tag of protected global SEXP `v`.
        if !is_atomic_sexp(unsafe { rapi::TYPEOF(v) }) || !bare_except_names(v)? {
            return Ok(false);
        }
        let Some(vv) = expr::vals_of(v, false)? else {
            return Ok(false);
        };
        out.push(vv);
    }
    Ok(true)
}

/// The globals a plan reads, appended to `ins`; `false` when one is missing.
/// `.tick` reads `state$tick`.
fn read_globals(st: SEXP, globs: &[SEXP], ins: &mut Vec<SEXP>) -> savvy::Result<bool> {
    if globs.is_empty() {
        return Ok(true);
    }
    let li = find_str(st, b"globals")?;
    let gl = li.map(|i| elt(st, i));
    let names = match gl {
        Some(g) => names_of(g)?,
        None => &[],
    };
    let mut tick_val: Option<SEXP> = None;
    for &g in globs {
        if bytes(g) == b".tick" {
            let tv = match tick_val {
                Some(v) => v,
                None => {
                    let Some(ti) = find_str(st, b"tick")? else {
                        return Ok(false);
                    };
                    let v = elt(st, ti);
                    tick_val = Some(v);
                    v
                }
            };
            ins.push(tv);
            continue;
        }
        let Some(gl_s) = gl else {
            return Ok(false);
        };
        let Some(j) = find(names, g) else {
            return Ok(false);
        };
        ins.push(elt(gl_s, j));
    }
    Ok(true)
}

/// The formula-environment values of `plan` (an R list kept by the returned
/// handle), `Ok(None)` when they cannot be read (the step declines); an empty
/// handle-less `Ok(Some(None))` when the plan reads none.
fn scope_values(plan: &Plan) -> savvy::Result<Option<Option<H>>> {
    let Some(f) = plan.scope_fn else {
        return Ok(Some(None));
    };
    // SAFETY: main thread; `f` is kept by the plan's descriptor.
    let v = unsafe {
        build(move || {
            let call = rapi::Rf_protect(rapi::Rf_lcons(f, rapi::R_NilValue));
            let res = rapi::Rf_eval(call, rapi::R_GlobalEnv);
            rapi::Rf_unprotect(1);
            res
        })
    }?;
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(v.get()) } != VECSXP {
        return Ok(None);
    }
    Ok(Some(Some(v)))
}

/// Append the scope values `idx` of `vals` to `xs`; `false` when one is missing
/// or has attributes.
fn read_scope(vals: &Option<H>, idx: &[usize], xs: &mut Vec<SEXP>) -> savvy::Result<bool> {
    if idx.is_empty() {
        return Ok(true);
    }
    let Some(v) = vals else { return Ok(false) };
    let v = v.get();
    for &k in idx {
        if k >= len(v) {
            return Ok(false);
        }
        let s = elt(v, k);
        if !all_bare(&[s])? {
            return Ok(false);
        }
        xs.push(s);
    }
    Ok(true)
}

/// R closure `f()` called for its effect.
fn call0(f: SEXP) -> savvy::Result<()> {
    // SAFETY: main thread; `f` is kept by the plan's descriptor; the value is
    // not used.
    unsafe { eval_r(f, &[]) }.map(|_| ())
}

/// `rule_fn(g, globals, i, multi)` (`rl_rule_fns()`): one rule's value from R.
fn call_rule(f: SEXP, g: SEXP, gl: SEXP, i: i32, multi: i32) -> savvy::Result<H> {
    // SAFETY: main thread; `f` kept by the descriptor, `g` and `gl` by the state;
    // everything allocated is protected until the call has run; the value is
    // kept inside the same protected call.
    unsafe {
        build(move || {
            let m = rapi::Rf_protect(rapi::Rf_ScalarInteger(multi));
            let iv = rapi::Rf_protect(rapi::Rf_ScalarInteger(i));
            let a = rapi::Rf_protect(rapi::Rf_cons(m, rapi::R_NilValue));
            let a = rapi::Rf_protect(rapi::Rf_cons(iv, a));
            let a = rapi::Rf_protect(rapi::Rf_cons(gl, a));
            let a = rapi::Rf_protect(rapi::Rf_cons(g, a));
            let call = rapi::Rf_protect(rapi::Rf_lcons(f, a));
            let res = rapi::Rf_eval(call, rapi::R_GlobalEnv);
            rapi::Rf_unprotect(7);
            res
        })
    }
}

/// An R rule's value as `assign_rule()` takes it: an atomic vector of length 1
/// or `n` with no attribute but names (which it drops); `None` otherwise.
fn r_value<'a>(x: SEXP, n: usize) -> savvy::Result<Option<Vals<'a>>> {
    // SAFETY: reading a type tag.
    let t = unsafe { rapi::TYPEOF(x) };
    if !is_atomic_sexp(t) || !(len(x) == n || len(x) == 1) || !bare_except_names(x)? {
        return Ok(None);
    }
    expr::vals_of(x, false)
}

/// Gather column `col` from the lattice's wired group (`state$lattice$on`) at
/// cell ids `cells` (`attach_cell_columns()`). `None` if unavailable or unsupported.
fn cell_col_for_cells(
    st: SEXP,
    groups: SEXP,
    cells: &[i32],
    col: &[u8],
) -> savvy::Result<Option<Vals<'static>>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let Some(lati) = find_str(st, b"lattice")? else {
        return Ok(None);
    };
    let lat = elt(st, lati);
    if lat == rapi_nil() {
        return Ok(None);
    }
    let Some(oni) = find_str(lat, b"on")? else {
        return Ok(None);
    };
    let on_s = elt(lat, oni);
    if on_s == rapi_nil() {
        return Ok(None);
    }
    let on_chars = chars(on_s)?;
    let Some(&on_name) = on_chars.first() else {
        return Ok(None);
    };
    let Some(wi) = find(names_of(groups)?, on_name) else {
        return Ok(None);
    };
    let wired = elt(groups, wi);
    let Some(ci) = find_str(wired, col)? else {
        return Ok(None);
    };
    let csexp = elt(wired, ci);
    if !st_all_bare(&[csexp])? {
        return Ok(None);
    }
    let Some(wval) = expr::vals_of(csexp, false)? else {
        return Ok(None);
    };
    let Some(widi) = find_str(wired, b".id")? else {
        return Ok(None);
    };
    let Some(wids) = store::numbers_of::<i32>(elt(wired, widi), INTSXP)? else {
        return Ok(None);
    };
    let rows_c = IdIndex::new(wids).rows_of(cells);
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    fn gather<T: Copy>(x: &[T], rows: &[u32], na: T) -> Vec<T> {
        rows.iter()
            .map(|&r| if r == NO_ROW { na } else { x[r as usize] })
            .collect()
    }
    Ok(Some(match &wval {
        Vals::Dbl(x) => Vals::Dbl(Cow::Owned(gather(x, &rows_c, na_real))),
        Vals::Int(x) => Vals::Int(Cow::Owned(gather(x, &rows_c, NA_INT))),
        Vals::Lgl(x) => Vals::Lgl(Cow::Owned(gather(x, &rows_c, NA_INT))),
        Vals::Str(x) => Vals::Str(Cow::Owned(gather(x, &rows_c, na_str))),
    }))
}

/// An in-memory standing match (`abm_match()`) kept on `RunLoop` so downstream
/// steps avoid allocating/destroying an R `tbl_df` unless an R callback runs.
pub(super) struct NativeMatch {
    pub id: Vec<i32>,
    pub partner: Vec<i32>,
    pub role: Vec<SEXP>,
    pub _role_keep: Vec<H>,
    pub gid: Vec<i32>,
    pub cost: Option<Vec<f64>>,
    pub size: i32,
    /// built on first use: models that read only `agent_mrow` never pay for it
    pub index: std::cell::OnceCell<IdIndex>,
    /// the population the match ran on (empty when `agent_id_keep` borrows the
    /// immutable single-group `.id` SEXP directly) ...
    pub agent_ids: Vec<i32>,
    /// Kept single-group `.id` SEXP (removed from `PrivateSexps` so it is immutable)
    /// with its `(ptr, len)` slice metadata; avoids copying `ids` and `memcmp`ing them.
    pub agent_id_keep: Option<(H, *const i32, usize)>,
    /// ... and each of its agents' first match row (`NO_ROW` if unmatched)
    pub agent_mrow: Vec<u32>,
    /// each agent's partner's row among the agents (`NO_ROW` if none); empty unless
    /// the pairing wrote it
    pub agent_prow: Vec<u32>,
    /// each agent's `.role` `CHARSXP` as `usize` in agent order; empty unless recorded
    pub agent_role: Vec<usize>,
    /// every agent has a match row with a group id
    pub agent_placed: bool,
    /// Per-side `(kept_id_sexp, matched_row_indices)` recorded by `exec_two_group_match`
    /// so `partner_active_mask` runs in `O(|matched|)` without building `IdIndex::Open`.
    pub two_group_matched: Option<[(H, Vec<u32>); 2]>,
    pub r_obj: Option<H>,
}

impl NativeMatch {
    #[inline]
    pub(super) fn agent_ids_slice(&self) -> &[i32] {
        if let Some((_, ptr, len)) = self.agent_id_keep {
            // SAFETY: `H` keeps the non-ALTREP `INTSXP` alive and `private_remove`
            // prevents in-place mutation for the lifetime of `self`.
            return unsafe { std::slice::from_raw_parts(ptr, len) };
        }
        &self.agent_ids
    }
    fn r_object(&mut self) -> savvy::Result<SEXP> {
        if let Some(ref h) = self.r_obj {
            return Ok(h.get());
        }
        let tbl = match_step::match_table(
            &self.id,
            &self.partner,
            &self.role,
            &self.gid,
            self.cost.as_deref(),
        )?;
        let tp = tbl.get();
        let sz = self.size;
        // SAFETY: main thread; `tp` is kept by `tbl`; the list, scalar, and
        // names are protected while built, then kept.
        let m = unsafe {
            build(move || {
                let l = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, 2));
                let size_s = rapi::Rf_ScalarInteger(sz);
                rapi::SET_VECTOR_ELT(l, 0, tp);
                rapi::SET_VECTOR_ELT(l, 1, size_s);
                let nm = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 2));
                rapi::SET_STRING_ELT(nm, 0, rapi::Rf_mkChar(c"match".as_ptr()));
                rapi::SET_STRING_ELT(nm, 1, rapi::Rf_mkChar(c"size".as_ptr()));
                rapi::Rf_setAttrib(l, rapi::R_NamesSymbol, nm);
                rapi::Rf_unprotect(2);
                l
            })
        }?;
        let ptr = m.get();
        self.r_obj = Some(m);
        Ok(ptr)
    }
}

pub(super) enum MatchIndex<'a> {
    Lazy(&'a std::cell::OnceCell<IdIndex>, &'a [i32]),
    Owned(IdIndex),
}

impl MatchIndex<'_> {
    /// First match row of each id (`NO_ROW` if absent), one variant match for all.
    pub(super) fn rows_of(&self, ids: &[i32]) -> Vec<u32> {
        match self {
            MatchIndex::Lazy(cell, m) => cell.get_or_init(|| IdIndex::new(m)).rows_of(ids),
            MatchIndex::Owned(ix) => ix.rows_of(ids),
        }
    }

    #[inline]
    pub(super) fn get(&self, id: i32) -> Option<usize> {
        match self {
            MatchIndex::Lazy(cell, ids) => cell.get_or_init(|| IdIndex::new(ids)).get(id),
            MatchIndex::Owned(ix) => ix.get(id),
        }
    }
}

pub(super) type AgentRows<'a> = (&'a [i32], &'a [u32], bool, &'a [u32], &'a [usize]);

/// Fast equality check for `.id` slices: O(1) when borrowing the same immutable SEXP.
#[inline]
pub(super) fn same_ids(a: &[i32], b: &[i32]) -> bool {
    (a.len() == b.len() && a.as_ptr() == b.as_ptr()) || a == b
}

/// Borrowed view over a standing match (`&NativeMatch` or R's `state$match`).
pub(super) struct MatchView<'a> {
    pub id: &'a [i32],
    pub partner: &'a [i32],
    pub role: &'a [SEXP],
    pub gid: &'a [i32],
    pub cost: Option<&'a [f64]>,
    pub size: i32,
    pub index: MatchIndex<'a>,
    /// `(agent ids, first match row of each, all placed, partner's agent row, agent roles)`
    /// when the match recorded them (the last two are empty unless the pairing wrote them)
    pub agent: Option<AgentRows<'a>>,
    /// Per-side `(id_sexp, matched_rows)` from `exec_two_group_match` for O(|matched|) masks.
    pub two_group_matched: Option<[(SEXP, &'a [u32]); 2]>,
}

/// Read the standing match from `cur_match` if present, else from `st$match`.
/// Returns `Ok(None)` when no standing match exists, `Ok(Some(None))` when
/// malformed (decline to R), and `Ok(Some(Some(view)))` when valid.
pub(super) fn read_match_view<'a>(
    st: SEXP,
    cur_match: Option<&'a NativeMatch>,
) -> savvy::Result<Option<Option<MatchView<'a>>>> {
    if let Some(nm) = cur_match {
        return Ok(Some(Some(MatchView {
            id: &nm.id,
            partner: &nm.partner,
            role: &nm.role,
            gid: &nm.gid,
            cost: nm.cost.as_deref(),
            size: nm.size,
            index: MatchIndex::Lazy(&nm.index, &nm.id),
            agent: Some((
                nm.agent_ids_slice(),
                &nm.agent_mrow,
                nm.agent_placed,
                &nm.agent_prow,
                &nm.agent_role,
            )),
            two_group_matched: nm
                .two_group_matched
                .as_ref()
                .map(|t| [(t[0].0.get(), &t[0].1[..]), (t[1].0.get(), &t[1].1[..])]),
        })));
    }
    let Some(mi) = find_str(st, b"match")? else {
        return Ok(None);
    };
    let ms = elt(st, mi);
    if ms == rapi_nil() {
        return Ok(None);
    }
    let (Some(ti), Some(si)) = (find_str(ms, b"match")?, find_str(ms, b"size")?) else {
        return Ok(Some(None));
    };
    let (m, size) = (elt(ms, ti), elt(ms, si));
    let size = match store::numbers_of::<i32>(size, INTSXP)? {
        Some(v) if v.len() == 1 => v[0],
        _ => match store::numbers_of::<f64>(size, rapi::REALSXP)? {
            Some(v) if v.len() == 1 => v[0] as i32,
            _ => return Ok(Some(None)),
        },
    };
    let col =
        |nm: &[u8]| -> savvy::Result<Option<SEXP>> { Ok(find_str(m, nm)?.map(|j| elt(m, j))) };
    let (Some(mid), Some(mpart), Some(mrole), Some(mgid)) = (
        col(b".id")?,
        col(b".partner")?,
        col(b".role")?,
        col(b".group_id")?,
    ) else {
        return Ok(Some(None));
    };
    let (Some(mid), Some(mpart), Some(mgid)) = (
        store::numbers_of::<i32>(mid, INTSXP)?,
        store::numbers_of::<i32>(mpart, INTSXP)?,
        store::numbers_of::<i32>(mgid, INTSXP)?,
    ) else {
        return Ok(Some(None));
    };
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(mrole) } != STRSXP {
        return Ok(Some(None));
    }
    let mrole = store::chars_of(mrole)?;
    let mcost: Option<&[f64]> = match col(b".cost")? {
        Some(c) => store::numbers_of::<f64>(c, rapi::REALSXP)?,
        None => None,
    };
    if mpart.len() != mid.len()
        || mrole.len() != mid.len()
        || mgid.len() != mid.len()
        || mcost.is_some_and(|c| c.len() != mid.len())
    {
        return Ok(Some(None));
    }
    Ok(Some(Some(MatchView {
        id: mid,
        partner: mpart,
        role: mrole,
        gid: mgid,
        cost: mcost,
        size,
        index: MatchIndex::Owned(IdIndex::new(mid)),
        agent: None,
        two_group_matched: None,
    })))
}

/// Build a length-`n` boolean mask of rows in `g` that have a non-NA `.partner`
/// (and, if `require_gid`, a non-NA `.group_id`) in `mv`, plus the hit count.
/// Returns `Ok(None)` if `g` has no integer `.id` column of length `n`.
pub(super) fn partner_active_mask(
    g: SEXP,
    n: usize,
    mv_opt: Option<&MatchView<'_>>,
    cur_match_is_some: bool,
    require_gid: bool,
) -> savvy::Result<Option<(Vec<bool>, usize)>> {
    use tidyabm_core::sample::NA_INT;
    if n == 0 {
        return Ok(Some((Vec::new(), 0)));
    }
    let Some(mv) = mv_opt else {
        return Ok(Some((Vec::new(), 0)));
    };
    if mv.id.is_empty() || mv.size != 2 {
        return Ok(Some((Vec::new(), 0)));
    }
    let Some(ii) = find_str(g, b".id")? else {
        return Ok(None);
    };
    let id_sexp = elt(g, ii);
    let Some(ids) = store::numbers_of::<i32>(id_sexp, INTSXP)? else {
        return Ok(None);
    };
    if ids.len() != n {
        return Ok(None);
    }
    let mut comb = vec![false; n];
    let mut hits = 0usize;
    if cur_match_is_some {
        if let Some(tg) = mv.two_group_matched {
            if let Some((_, rows)) = tg.iter().find(|(s, _)| *s == id_sexp) {
                for &r in *rows {
                    let idx = r as usize;
                    if !comb[idx] {
                        comb[idx] = true;
                        hits += 1;
                    }
                }
                return Ok(Some((comb, hits)));
            }
        }
    }
    let id0 = ids[0];
    let contiguous = id0 != NA_INT
        && i64::from(id0) + (n as i64 - 1) <= i64::from(i32::MAX)
        && ids[n - 1] == id0 + (n as i32 - 1)
        && ids.iter().enumerate().all(|(i, &id)| id == id0 + i as i32);
    let trust_all = cur_match_is_some && mv.size == 2;
    if contiguous {
        let id_end = id0 + (n as i32 - 1);
        for (r, &mid) in mv.id.iter().enumerate() {
            if mid >= id0
                && mid <= id_end
                && (trust_all || (mv.partner[r] != NA_INT && (!require_gid || mv.gid[r] != NA_INT)))
            {
                let idx = (mid - id0) as usize;
                if !comb[idx] {
                    comb[idx] = true;
                    hits += 1;
                }
            }
        }
    } else {
        let rows: std::borrow::Cow<[u32]> = match mv.agent {
            Some((ai, am, _, _, _)) if !ai.is_empty() && same_ids(ai, ids) => {
                std::borrow::Cow::Borrowed(am)
            }
            _ => std::borrow::Cow::Owned(mv.index.rows_of(ids)),
        };
        for (c, &r) in comb.iter_mut().zip(rows.iter()) {
            let r = r as usize;
            if r != NO_ROW as usize
                && (trust_all || (mv.partner[r] != NA_INT && (!require_gid || mv.gid[r] != NA_INT)))
            {
                *c = true;
                hits += 1;
            }
        }
    }
    Ok(Some((comb, hits)))
}

/// The columns `augment_group()` / `attach_cell_columns()` add to group `g`, in
/// the order of `names` (`.partner`, `.role`, `.group_id`, `.cost`,
/// `partner_<col>`, `cell_<col>`).
fn match_inputs(
    st: SEXP,
    groups: SEXP,
    g: SEXP,
    names: &[&[u8]],
    mv: Option<&MatchView<'_>>,
) -> savvy::Result<Option<Vec<Vals<'static>>>> {
    match_inputs_rel(st, groups, g, names, &[], None, mv, None)
}

#[allow(clippy::too_many_arguments)]
fn match_inputs_rel(
    st: SEXP,
    groups: SEXP,
    g: SEXP,
    names: &[&[u8]],
    rels: &[SeqRel],
    rels_ov: Option<SEXP>,
    mv: Option<&MatchView<'_>>,
    match_rows: Option<&[u32]>,
) -> savvy::Result<Option<Vec<Vals<'static>>>> {
    let Some(gi) = find_str(g, b".id")? else {
        return Ok(None);
    };
    let Some(gids) = store::numbers_of::<i32>(elt(g, gi), INTSXP)? else {
        return Ok(None);
    };
    let cells = if names.iter().any(|b| b.starts_with(b"cell_")) {
        let Some(ci) = find_str(g, b".cell")? else {
            return Ok(None);
        };
        let Some(cv) = store::numbers_of::<i32>(elt(g, ci), INTSXP)? else {
            return Ok(None);
        };
        Some(cv)
    } else {
        None
    };
    match_inputs_with_cells(
        st, groups, gids, cells, names, rels, rels_ov, mv, match_rows,
    )
}

/// [`match_inputs`] for the stacked population with ids `gids`.
fn match_inputs_ids(
    st: SEXP,
    groups: SEXP,
    gids: &[i32],
    names: &[&[u8]],
    mv: Option<&MatchView<'_>>,
) -> savvy::Result<Option<Vec<Vals<'static>>>> {
    match_inputs_ids_rel(st, groups, gids, names, &[], None, mv)
}

fn match_inputs_ids_rel(
    st: SEXP,
    groups: SEXP,
    gids: &[i32],
    names: &[&[u8]],
    rels: &[SeqRel],
    rels_ov: Option<SEXP>,
    mv: Option<&MatchView<'_>>,
) -> savvy::Result<Option<Vec<Vals<'static>>>> {
    let owned_cells: Option<Vec<i32>> = if names.iter().any(|b| b.starts_with(b"cell_")) {
        let sizes: Vec<usize> = (0..len(groups))
            .map(|k| rows(elt(groups, k)).unwrap_or(0))
            .collect();
        match stacked_pad_named(groups, b".cell", &sizes)? {
            Some(Vals::Int(v)) => Some(v.into_owned()),
            _ => return Ok(None),
        }
    } else {
        None
    };
    match_inputs_with_cells(
        st,
        groups,
        gids,
        owned_cells.as_deref(),
        names,
        rels,
        rels_ov,
        mv,
        None,
    )
}

fn stacked_pad_named<'a>(
    groups: SEXP,
    name: &[u8],
    sizes: &[usize],
) -> savvy::Result<Option<Vals<'a>>> {
    stacked_col_named(groups, name, sizes)
}

#[allow(clippy::too_many_arguments)]
fn match_inputs_with_cells(
    st: SEXP,
    groups: SEXP,
    gids: &[i32],
    cells: Option<&[i32]>,
    names: &[&[u8]],
    rels: &[SeqRel],
    rels_ov: Option<SEXP>,
    mv_arg: Option<&MatchView<'_>>,
    match_rows: Option<&[u32]>,
) -> savvy::Result<Option<Vec<Vals<'static>>>> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    let needs_match = names.iter().any(|b| !b.starts_with(b"cell_"));
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    let owned_mv: Option<MatchView<'_>> = if needs_match && mv_arg.is_none() {
        match read_match_view(st, None)? {
            Some(Some(v)) => Some(v),
            _ => return Ok(None),
        }
    } else {
        None
    };
    let mv = if needs_match {
        mv_arg.or(owned_mv.as_ref())
    } else {
        None
    };
    let match_data = if let Some(mv) = mv {
        let agent_hit = mv
            .agent
            .is_some_and(|a| !a.0.is_empty() && same_ids(a.0, gids));
        let idx: Cow<'_, [u32]> = match match_rows {
            Some(mr) => Cow::Borrowed(mr),
            None => match mv.agent {
                Some((_, am, _, _, _)) if agent_hit => Cow::Borrowed(am),
                _ => Cow::Owned(mv.index.rows_of(gids)),
            },
        };
        let needs_partner = names
            .iter()
            .any(|&b| b == b".partner" || rels.iter().any(|r| bytes(r.name) == b));
        let partner: Option<Vec<i32>> = if needs_partner {
            Some(
                idx.iter()
                    .map(|&r| {
                        if r == NO_ROW {
                            NA_INT
                        } else {
                            mv.partner[r as usize]
                        }
                    })
                    .collect(),
            )
        } else {
            None
        };
        Some((mv, idx, partner, agent_hit))
    } else {
        None
    };
    let mut out = Vec::with_capacity(names.len());
    // the stacked population, built once if a partner column is read
    let mut stack: Option<(Vec<usize>, Option<IdIndex>)> = None;
    // agent row -> the partner's row in the stacked population, shared by every
    // `partner_*` column
    let mut rows_p: Option<Cow<'_, [u32]>> = None;
    for &b in names {
        if let Some(ccol) = b.strip_prefix(b"cell_") {
            let Some(cs) = cells else {
                return Ok(None);
            };
            let Some(v) = cell_col_for_cells(st, groups, cs, ccol)? else {
                return Ok(None);
            };
            out.push(v);
            continue;
        }
        let (mv, ref idx, ref partner_opt, agent_hit) =
            *match_data.as_ref().ok_or_else(|| bad("match data"))?;
        if let Some(sr) = rels.iter().find(|r| bytes(r.name) == b) {
            if mv.size != 2 {
                return Ok(None);
            }
            let partner = partner_opt.as_ref().ok_or_else(|| bad("partner"))?;
            let rels_s = match rels_ov {
                Some(rs) => rs,
                None => match find_str(st, b"relations")? {
                    Some(ri) => elt(st, ri),
                    None => return Ok(None),
                },
            };
            if rels_s == rapi_nil() {
                return Ok(None);
            }
            let Some(rk) = find(names_of(rels_s)?, sr.rel) else {
                return Ok(None);
            };
            let rel = elt(rels_s, rk);
            let Some(ei) = find_str(rel, b"edges")? else {
                return Ok(None);
            };
            let edges = elt(rel, ei);
            let (Some(fi_c), Some(ti_c)) = (find_str(edges, b"from")?, find_str(edges, b"to")?)
            else {
                return Ok(None);
            };
            let (Some(ef), Some(et)) = (
                store::numbers_of::<i32>(elt(edges, fi_c), INTSXP)?,
                store::numbers_of::<i32>(elt(edges, ti_c), INTSXP)?,
            ) else {
                return Ok(None);
            };
            // Stateless L1-resident flat lookup indexed by `me` (unique per row in gids),
            // avoiding an O(E) HashMap rebuild on every tick/round.
            let mut rows_r: Vec<Option<usize>> = vec![None; gids.len()];
            let mut max_me: i32 = -1;
            let mut min_me: i32 = i32::MAX;
            let mut n_active: usize = 0;
            for (&me, &pt) in gids.iter().zip(partner) {
                if pt != NA_INT {
                    if me > max_me {
                        max_me = me;
                    }
                    if me < min_me {
                        min_me = me;
                    }
                    n_active += 1;
                }
            }
            if n_active > 0 {
                let span = (max_me as i64) - (min_me as i64) + 1;
                let mut dup_me = false;
                if min_me >= 0 && span > 0 && span <= 1_000_000 {
                    let span_u = span as usize;
                    let base = min_me;
                    let mut want_other = vec![NA_INT; span_u];
                    let mut want_row = vec![NO_ROW; span_u];
                    for (i, (&me, &pt)) in gids.iter().zip(partner).enumerate() {
                        if pt != NA_INT {
                            let u = (me - base) as usize;
                            if want_row[u] != NO_ROW {
                                dup_me = true;
                                break;
                            }
                            want_other[u] = pt;
                            want_row[u] = i as u32;
                        }
                    }
                    if !dup_me {
                        let (key_arr, oth_arr) = if sr.back { (et, ef) } else { (ef, et) };
                        let mut found = 0usize;
                        for (r, (&k, &o)) in key_arr.iter().zip(oth_arr).enumerate() {
                            if k >= base && k <= max_me {
                                let u = (k - base) as usize;
                                if want_other[u] == o {
                                    let row_slot = &mut rows_r[want_row[u] as usize];
                                    if row_slot.is_none() {
                                        *row_slot = Some(r);
                                        found += 1;
                                        if found == n_active {
                                            break;
                                        }
                                    }
                                }
                            }
                        }
                    }
                } else {
                    dup_me = true;
                }
                if dup_me {
                    let mut rmap: std::collections::HashMap<(i32, i32), usize> =
                        std::collections::HashMap::with_capacity(ef.len());
                    for (r, (&f, &t)) in ef.iter().zip(et).enumerate() {
                        rmap.entry((f, t)).or_insert(r);
                    }
                    for (i, (&me, &pt)) in gids.iter().zip(partner).enumerate() {
                        if pt != NA_INT {
                            let key = if sr.back { (pt, me) } else { (me, pt) };
                            rows_r[i] = rmap.get(&key).copied();
                        }
                    }
                }
            }
            if bytes(sr.col).is_empty() {
                out.push(Vals::Lgl(Cow::Owned(
                    rows_r.iter().map(|r| i32::from(r.is_some())).collect(),
                )));
            } else {
                let Some(ci) = find(names_of(edges)?, sr.col) else {
                    return Ok(None);
                };
                let csexp = elt(edges, ci);
                if !st_all_bare(&[csexp])? {
                    return Ok(None);
                }
                let Some(ev) = expr::vals_of(csexp, false)? else {
                    return Ok(None);
                };
                out.push(match &ev {
                    Vals::Dbl(x) => Vals::Dbl(Cow::Owned(
                        rows_r.iter().map(|r| r.map_or(na_real, |r| x[r])).collect(),
                    )),
                    Vals::Int(x) => Vals::Int(Cow::Owned(
                        rows_r.iter().map(|r| r.map_or(NA_INT, |r| x[r])).collect(),
                    )),
                    Vals::Lgl(x) => Vals::Lgl(Cow::Owned(
                        rows_r.iter().map(|r| r.map_or(NA_INT, |r| x[r])).collect(),
                    )),
                    Vals::Str(x) => Vals::Str(Cow::Owned(
                        rows_r.iter().map(|r| r.map_or(na_str, |r| x[r])).collect(),
                    )),
                });
            }
            continue;
        }
        out.push(match b {
            b".partner" => Vals::Int(Cow::Owned(
                partner_opt.as_ref().ok_or_else(|| bad("partner"))?.clone(),
            )),
            b".group_id" => Vals::Int(Cow::Owned(
                idx.iter()
                    .map(|&r| {
                        if r == NO_ROW {
                            NA_INT
                        } else {
                            mv.gid[r as usize]
                        }
                    })
                    .collect(),
            )),
            b".role" => {
                if let Some((_, _, _, _, ar)) = mv.agent.filter(|_| agent_hit) {
                    if !ar.is_empty() {
                        Vals::Str(Cow::Owned(ar.to_vec()))
                    } else if mv.role.is_empty() {
                        Vals::Str(Cow::Owned(vec![na_str; gids.len()]))
                    } else {
                        Vals::Str(Cow::Owned(
                            idx.iter()
                                .map(|&r| {
                                    if r == NO_ROW {
                                        na_str
                                    } else {
                                        mv.role[r as usize] as usize
                                    }
                                })
                                .collect(),
                        ))
                    }
                } else {
                    Vals::Str(Cow::Owned(if mv.role.is_empty() {
                        vec![na_str; gids.len()]
                    } else {
                        idx.iter()
                            .map(|&r| {
                                if r == NO_ROW {
                                    na_str
                                } else {
                                    mv.role[r as usize] as usize
                                }
                            })
                            .collect()
                    }))
                }
            }
            b".cost" => Vals::Dbl(Cow::Owned(
                idx.iter()
                    .map(|&r| match (r, mv.cost) {
                        (r, Some(mc)) if r != NO_ROW => mc[r as usize],
                        _ => na_real,
                    })
                    .collect(),
            )),
            _ => {
                let Some(c) = b.strip_prefix(b"partner_") else {
                    return Ok(None);
                };
                if mv.size != 2 {
                    return Ok(None);
                }
                if stack.is_none() {
                    let ng = len(groups);
                    let sizes: Vec<usize> =
                        (0..ng).map(|k| rows(elt(groups, k)).unwrap_or(0)).collect();
                    // fast path: single group whose `.id` already matched `mv.agent`
                    if ng == 1 && agent_hit && mv.agent.is_some_and(|a| !a.3.is_empty()) {
                        stack = Some((sizes, None));
                    } else {
                        let Some(Vals::Int(all)) = stacked_col_named(groups, b".id", &sizes)?
                        else {
                            return Ok(None);
                        };
                        let same = mv
                            .agent
                            .is_some_and(|a| agent_hit && !a.3.is_empty() && same_ids(a.0, &all));
                        stack = Some((sizes, (!same).then(|| IdIndex::new(&all))));
                    }
                }
                let (sizes, at) = stack.as_ref().ok_or_else(|| bad("stack"))?;
                let Some(v) = stacked_col_named(groups, c, sizes)? else {
                    return Ok(None);
                };
                // combined[[col]][match(partner, combined$.id)]
                let rows_p = rows_p.get_or_insert_with(|| {
                    let part = |r: u32| {
                        if r == NO_ROW {
                            NA_INT
                        } else {
                            mv.partner[r as usize]
                        }
                    };
                    match (at, mv.agent) {
                        (None, Some(a)) => Cow::Borrowed(a.3),
                        (None, None) => {
                            unreachable!("stack without an index needs the agent arrays")
                        }
                        (Some(IdIndex::Shift { min, len }), _) => {
                            let (min, len) = (*min, *len);
                            // a wrapped difference (NA included) is >= len: see `IdIndex::new`
                            Cow::Owned(
                                idx.iter()
                                    .map(|&r| {
                                        let a = part(r).wrapping_sub(min) as u32 as usize;
                                        if a < len {
                                            a as u32
                                        } else {
                                            NO_ROW
                                        }
                                    })
                                    .collect(),
                            )
                        }
                        (Some(at), _) => Cow::Owned(
                            idx.iter()
                                .map(|&r| match part(r) {
                                    NA_INT => NO_ROW,
                                    p => at.get(p).map_or(NO_ROW, |r| r as u32),
                                })
                                .collect(),
                        ),
                    }
                });
                match &v {
                    Vals::Dbl(x) => Vals::Dbl(Cow::Owned(
                        rows_p
                            .iter()
                            .map(|&r| if r == NO_ROW { na_real } else { x[r as usize] })
                            .collect(),
                    )),
                    Vals::Int(x) => Vals::Int(Cow::Owned(
                        rows_p
                            .iter()
                            .map(|&r| if r == NO_ROW { NA_INT } else { x[r as usize] })
                            .collect(),
                    )),
                    Vals::Lgl(x) => Vals::Lgl(Cow::Owned(
                        rows_p
                            .iter()
                            .map(|&r| if r == NO_ROW { NA_INT } else { x[r as usize] })
                            .collect(),
                    )),
                    Vals::Str(x) => Vals::Str(Cow::Owned(
                        rows_p
                            .iter()
                            .map(|&r| if r == NO_ROW { na_str } else { x[r as usize] })
                            .collect(),
                    )),
                }
            }
        });
    }
    Ok(Some(out))
}

/// Column `name` of every group stacked (`None` when a group lacks it, a column
/// has attributes or an unsupported type).
fn stacked_col<'a>(groups: SEXP, name: SEXP) -> savvy::Result<Option<Vals<'a>>> {
    let ng = len(groups);
    let mut parts = Vec::with_capacity(ng);
    for k in 0..ng {
        let g = elt(groups, k);
        let Some(j) = find(names_of(g)?, name) else {
            return Ok(None);
        };
        parts.push(elt(g, j));
    }
    if !st_all_bare(&parts)? {
        return Ok(None);
    }
    if ng == 1 {
        return expr::vals_of(parts[0], false);
    }
    let mut l = List::new(ng)?;
    for (k, &p) in parts.iter().enumerate() {
        l.set_value(k, Sexp(p))?;
    }
    expr::stacked(l.inner())
}

/// Column `name` of every group stacked as `vctrs::vec_rbind()` stacks it: `NA`
/// for a group that lacks it, and the common type of logical, integer and double.
/// `None` (decline) when no group has it, when some hold strings and some do not,
/// or a column has attributes.
fn stacked_pad<'a>(groups: SEXP, name: SEXP, sizes: &[usize]) -> savvy::Result<Option<Vals<'a>>> {
    stacked_pad_of(groups, name, sizes, 0..len(groups))
}

/// [`stacked_pad`] of the groups `which` alone.
fn stacked_pad_of<'a>(
    groups: SEXP,
    name: SEXP,
    sizes: &[usize],
    which: std::ops::Range<usize>,
) -> savvy::Result<Option<Vals<'a>>> {
    use std::borrow::Cow;
    let sizes = &sizes[which.clone()];
    let (ng, g0) = (which.len(), which.start);
    if ng == 1 {
        let g = elt(groups, g0);
        let Some(j) = find(names_of(g)?, name) else {
            return Ok(None);
        };
        let col = elt(g, j);
        if !st_all_bare(&[col])? {
            return Ok(None);
        }
        return expr::vals_of(col, false);
    }
    let mut parts: Vec<Option<SEXP>> = Vec::with_capacity(ng);
    for k in which {
        let g = elt(groups, k);
        parts.push(find(names_of(g)?, name).map(|j| elt(g, j)));
    }
    let present: Vec<SEXP> = parts.iter().flatten().copied().collect();
    if present.is_empty() || !st_all_bare(&present)? {
        return Ok(None);
    }
    // SAFETY: reading type tags.
    let mut types: Vec<_> = present
        .iter()
        .map(|&p| unsafe { rapi::TYPEOF(p) })
        .collect();
    let mixed = types.iter().any(|&t| t != types[0]);
    if mixed
        && !types
            .iter()
            .all(|t| [rapi::LGLSXP, INTSXP, rapi::REALSXP].contains(t))
    {
        return Ok(None);
    }
    types.sort_by_key(|&t| {
        [rapi::LGLSXP, INTSXP, rapi::REALSXP]
            .iter()
            .position(|&x| x == t)
    });
    let t = types[types.len() - 1];
    // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    let mut out: Option<Vals<'a>> = None;
    for (k, p) in parts.iter().enumerate() {
        let v: Vals<'a> = match p {
            Some(x) => match expr::vals_of(*x, false)? {
                Some(Vals::Lgl(v) | Vals::Int(v)) if mixed && t == INTSXP => Vals::Int(v),
                Some(v @ (Vals::Lgl(_) | Vals::Int(_))) if mixed => {
                    let Ok(v) = tidyabm_core::expr::as_dbl(v, na_real) else {
                        return Ok(None);
                    };
                    Vals::Dbl(v)
                }
                Some(v) => v,
                None => return Ok(None),
            },
            None => match t {
                rapi::LGLSXP => Vals::Lgl(Cow::Owned(vec![tidyabm_core::sample::NA_INT; sizes[k]])),
                INTSXP => Vals::Int(Cow::Owned(vec![tidyabm_core::sample::NA_INT; sizes[k]])),
                rapi::REALSXP => Vals::Dbl(Cow::Owned(vec![na_real; sizes[k]])),
                STRSXP => Vals::Str(Cow::Owned(vec![na_str; sizes[k]])),
                _ => return Ok(None),
            },
        };
        out = Some(match (out, v) {
            (None, v) => v,
            (Some(Vals::Lgl(mut a)), Vals::Lgl(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Lgl(a)
            }
            (Some(Vals::Int(mut a)), Vals::Int(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Int(a)
            }
            (Some(Vals::Dbl(mut a)), Vals::Dbl(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Dbl(a)
            }
            (Some(Vals::Str(mut a)), Vals::Str(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Str(a)
            }
            _ => return Ok(None),
        });
    }
    Ok(out)
}

/// [`stacked_pad`] of the column named `name` (ASCII); `None` when no group
/// has it (or as `stacked_pad` declines).
fn stacked_col_named<'a>(
    groups: SEXP,
    name: &[u8],
    sizes: &[usize],
) -> savvy::Result<Option<Vals<'a>>> {
    for k in 0..len(groups) {
        let g = elt(groups, k);
        if let Some(c) = names_of(g)?.iter().copied().find(|&c| bytes(c) == name) {
            return stacked_pad(groups, c, sizes);
        }
    }
    Ok(None)
}

/// A logical program result as `eval_condition()` makes it: recycled, `NA`
/// (and only `NA`) false. `None` for anything not logical.
fn condition(v: &Vals, n: usize) -> Option<Vec<bool>> {
    let Vals::Lgl(x) = v else { return None };
    match x.len() {
        1 => Some(vec![x[0] == 1; n]),
        l if l == n => Some(x.iter().map(|&v| v == 1).collect()),
        _ => None,
    }
}

/// The positions of the `true`s of `m`.
pub(super) fn true_rows(m: &[bool]) -> Vec<usize> {
    let mut out = vec![0usize; m.iter().filter(|&&b| b).count() + 1];
    let mut k = 0;
    for (i, &b) in m.iter().enumerate() {
        out[k] = i;
        k += usize::from(b);
    }
    out.truncate(k);
    out
}

/// The sorted values of a side column that `sort(unique())` orders the same in
/// every locale: numbers, logicals, and strings of lowercase ASCII letters only.
#[derive(Clone, Copy, PartialEq)]
enum Side {
    I(i32),
    D(f64),
    S(usize),
}

fn side_at(v: &Vals, i: usize) -> Option<Side> {
    use tidyabm_core::sample::NA_INT;
    match v {
        Vals::Int(x) | Vals::Lgl(x) => (x[i] != NA_INT).then_some(Side::I(x[i])),
        Vals::Dbl(x) => (!x[i].is_nan()).then_some(Side::D(x[i])),
        Vals::Str(x) => {
            // SAFETY: reading a static of R's.
            (x[i] != unsafe { rapi::R_NaString } as usize).then_some(Side::S(x[i]))
        }
    }
}

/// Convert numeric/logical `Vals` to `Vec<f64>` (`NA_INT -> na_real`), matching
/// R's `as.double()`. `None` for strings.
fn vals_as_f64(v: &Vals, na_real: f64) -> Option<Vec<f64>> {
    use tidyabm_core::sample::NA_INT;
    match v {
        Vals::Dbl(x) => Some(x.to_vec()),
        Vals::Int(x) | Vals::Lgl(x) => Some(
            x.iter()
                .map(|&e| if e == NA_INT { na_real } else { f64::from(e) })
                .collect(),
        ),
        Vals::Str(_) => None,
    }
}

/// Torus-aware Euclidean distance between `(x1, y1)` and `(x2, y2)`, matching
/// `space_distance()` bit-for-bit.
#[inline]
fn space_dist_pair(
    x1: f64,
    y1: Option<f64>,
    x2: f64,
    y2: Option<f64>,
    dims: &[f64],
    torus: &[bool],
) -> f64 {
    let mut dx = (x1 - x2).abs();
    if torus.first().copied().unwrap_or(false) && !dx.is_nan() {
        dx = dx.min(dims[0] - dx);
    }
    let (Some(y1), Some(y2)) = (y1, y2) else {
        return dx;
    };
    if dims.len() < 2 {
        return dx;
    }
    let mut dy = (y1 - y2).abs();
    if torus.get(1).copied().unwrap_or(false) && !dy.is_nan() {
        dy = dy.min(dims[1] - dy);
    }
    (dx * dx + dy * dy).sqrt()
}

/// A group program's inputs over rows `rows` of group `g` (all rows: `None`):
/// its columns (and the standing match's) sliced, then globals and scope values
/// whole. `None` (decline) where R would see something else.
fn entry_inputs<'a>(
    st: SEXP,
    groups: SEXP,
    g: SEXP,
    gp: &GroupPlan,
    svals: &Option<H>,
    rows: Option<&[usize]>,
) -> savvy::Result<Option<Vec<Vals<'a>>>> {
    entry_inputs_mv(st, groups, g, gp, svals, rows, None, None)
}

#[allow(clippy::too_many_arguments)]
fn entry_inputs_mv<'a>(
    st: SEXP,
    groups: SEXP,
    g: SEXP,
    gp: &GroupPlan,
    svals: &Option<H>,
    rows: Option<&[usize]>,
    mv: Option<&MatchView<'_>>,
    match_rows: Option<&[u32]>,
) -> savvy::Result<Option<Vec<Vals<'a>>>> {
    let cn = names_of(g)?;
    let mut xs = Vec::with_capacity(gp.cols.len() + gp.globs.len());
    for &c in &gp.cols {
        let Some(j) = find(cn, c) else {
            return Ok(None);
        };
        xs.push(elt(g, j));
    }
    let nc = xs.len();
    if !read_globals(st, &gp.globs, &mut xs)? || !read_scope(svals, &gp.scope, &mut xs)? {
        return Ok(None);
    }
    let Some(mut ins) = inputs(&xs)? else {
        return Ok(None);
    };
    if !gp.mcols.is_empty() {
        let mnames: Vec<&[u8]> = gp.mcols.iter().map(|&c| bytes(c)).collect();
        match match_inputs_rel(st, groups, g, &mnames, &[], None, mv, match_rows)? {
            Some(v) => ins.extend(v),
            None => return Ok(None),
        }
    }
    if let Some(r) = rows {
        let nm = gp.mcols.len();
        let ni = ins.len();
        ins = ins
            .into_iter()
            .enumerate()
            .map(|(j, v)| {
                if j < nc || j >= ni - nm {
                    tidyabm_core::expr::take(&v, r)
                } else {
                    v
                }
            })
            .collect();
    }
    Ok(Some(ins))
}

/// `x` (length 1 or `n`) as `n` values.
fn recycle<'a>(x: Vals<'a>, n: usize) -> Vals<'a> {
    if x.len() == 1 && n != 1 {
        tidyabm_core::expr::take(&x, &vec![0; n])
    } else {
        x
    }
}

fn rank(v: &Vals) -> u8 {
    match v {
        Vals::Lgl(_) => 0,
        Vals::Int(_) => 1,
        Vals::Dbl(_) => 2,
        Vals::Str(_) => 3,
    }
}

/// The first position of each id (`match(id, ids)`): arithmetic for consecutive
/// ids (the usual `1..n`, no table), a shifted dense table when the span is
/// bounded (`<= 4 * len + 256`), else a power-of-2 open-addressed table.
/// "No row" in a `Vec<u32>` of row positions.
pub(super) const NO_ROW: u32 = u32::MAX;

pub(super) enum IdIndex {
    /// `ids[i] == min + i` for every `i`: unique, so the first position is `id - min`
    Shift {
        min: i32,
        len: usize,
    },
    Dense {
        min: i32,
        table: Vec<u32>,
    },
    Open {
        mask: usize,
        keys: Vec<i32>,
        rows: Vec<u32>,
    },
}

impl IdIndex {
    pub(super) fn new(ids: &[i32]) -> IdIndex {
        use tidyabm_core::sample::NA_INT;
        if let Some(&first) = ids.first() {
            // one sequential pass; i64 so `first + i` cannot overflow
            // no wrap-around, so a wrapped match is a real one; branch-free to vectorise
            let consecutive = first != NA_INT
                && i64::from(first) + (ids.len() as i64 - 1) <= i64::from(i32::MAX)
                && ids
                    .iter()
                    .enumerate()
                    .fold(0, |acc, (i, &id)| acc | (id ^ first.wrapping_add(i as i32)))
                    == 0;
            if consecutive {
                return IdIndex::Shift {
                    min: first,
                    len: ids.len(),
                };
            }
        }
        let mut min = i32::MAX;
        let mut max = i32::MIN;
        for &id in ids {
            if id != NA_INT {
                if id < min {
                    min = id;
                }
                if id > max {
                    max = id;
                }
            }
        }
        if min > max {
            return IdIndex::Dense {
                min: 0,
                table: Vec::new(),
            };
        }
        let span = (i64::from(max) - i64::from(min) + 1) as usize;
        if span <= 4 * ids.len() + 256 {
            let mut table = vec![u32::MAX; span];
            for (i, &id) in ids.iter().enumerate().rev() {
                if id != NA_INT {
                    table[(i64::from(id) - i64::from(min)) as usize] = i as u32;
                }
            }
            IdIndex::Dense { min, table }
        } else {
            let cap = (ids.len().saturating_mul(2)).next_power_of_two().max(16);
            let mask = cap - 1;
            let mut keys = vec![NA_INT; cap];
            let mut rows = vec![0u32; cap];
            for (i, &id) in ids.iter().enumerate() {
                if id == NA_INT {
                    continue;
                }
                let mut slot = ((id as u32).wrapping_mul(0x9E37_79B9) as usize) & mask;
                loop {
                    let cur = keys[slot];
                    if cur == NA_INT {
                        keys[slot] = id;
                        rows[slot] = i as u32;
                        break;
                    }
                    if cur == id {
                        break;
                    }
                    slot = (slot + 1) & mask;
                }
            }
            IdIndex::Open { mask, keys, rows }
        }
    }
    /// `get` of every id as a row (`NO_ROW` if absent), the variant matched once.
    pub(super) fn rows_of(&self, ids: &[i32]) -> Vec<u32> {
        use tidyabm_core::sample::NA_INT;
        match self {
            IdIndex::Shift { min, len } => ids
                .iter()
                .map(|&id| {
                    // a wrapped difference (NA included) is >= len: see `IdIndex::new`
                    let a = id.wrapping_sub(*min) as u32 as usize;
                    if a < *len {
                        a as u32
                    } else {
                        NO_ROW
                    }
                })
                .collect(),
            IdIndex::Dense { min, table } => ids
                .iter()
                .map(|&id| {
                    if id == NA_INT || id < *min {
                        return NO_ROW;
                    }
                    table
                        .get((i64::from(id) - i64::from(*min)) as usize)
                        .copied()
                        .unwrap_or(NO_ROW)
                })
                .collect(),
            IdIndex::Open { .. } => ids
                .iter()
                .map(|&id| self.get(id).map_or(NO_ROW, |r| r as u32))
                .collect(),
        }
    }

    #[inline]
    pub(super) fn get(&self, id: i32) -> Option<usize> {
        use tidyabm_core::sample::NA_INT;
        if id == NA_INT {
            return None;
        }
        match self {
            IdIndex::Shift { min, len } => {
                let k = i64::from(id) - i64::from(*min);
                (0..*len as i64).contains(&k).then_some(k as usize)
            }
            IdIndex::Dense { min, table } => {
                if id < *min {
                    return None;
                }
                let k = (i64::from(id) - i64::from(*min)) as usize;
                table
                    .get(k)
                    .copied()
                    .filter(|&v| v != u32::MAX)
                    .map(|v| v as usize)
            }
            IdIndex::Open { mask, keys, rows } => {
                let mut slot = ((id as u32).wrapping_mul(0x9E37_79B9) as usize) & mask;
                loop {
                    let cur = keys[slot];
                    if cur == id {
                        return Some(rows[slot] as usize);
                    }
                    if cur == NA_INT {
                        return None;
                    }
                    slot = (slot + 1) & mask;
                }
            }
        }
    }
}

/// Does `x` carry no attribute but (possibly) names? (`all_bare()` on a copy of
/// its attributes without the names.)
fn names_only(x: SEXP) -> savvy::Result<bool> {
    // SAFETY: main thread; `x` is protected by the caller; the new vectors are
    // protected while compared.
    let bare = unsafe {
        rapi::protect_value(0, move || {
            let t = rapi::TYPEOF(x);
            let a = rapi::Rf_protect(rapi::Rf_allocVector(t, 0));
            rapi::SHALLOW_DUPLICATE_ATTRIB(a, x);
            rapi::Rf_setAttrib(a, rapi::R_NamesSymbol, rapi::R_NilValue);
            let b = rapi::Rf_protect(rapi::Rf_allocVector(t, 0));
            let same = rapi::R_compute_identical(a, b, 16);
            rapi::Rf_unprotect(2);
            same
        })
    }?;
    Ok(bare != 0)
}

/// The value at `i` of `v`, as a vector of one.
fn one_at(v: &Vals, i: usize) -> Vals<'static> {
    tidyabm_core::expr::take(v, &[i])
}

/// `x[keep, , drop = FALSE]` of a tibble (class `tbl_df`, `tbl`, `data.frame`)
/// of bare atomic columns: the rows kept, its attributes, compact row names;
/// `None` for anything else.
fn slice_tibble(x: SEXP, keep: &[bool]) -> savvy::Result<Option<H>> {
    use tidyabm_core::sample::NA_INT;
    // SAFETY: main thread; installing the symbol may allocate (protected call);
    // the attribute is kept by `x`, which the caller protects.
    let cl = unsafe {
        rapi::protect_value(rapi::R_NilValue, move || {
            rapi::Rf_getAttrib(x, rapi::Rf_install(c"class".as_ptr()))
        })
    }?;
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(cl) } != STRSXP {
        return Ok(None);
    }
    let cls: Vec<&[u8]> = store::chars_of(cl)?.iter().map(|&c| bytes(c)).collect();
    if cls != [&b"tbl_df"[..], b"tbl", b"data.frame"] {
        return Ok(None);
    }
    let ncol = len(x);
    let cols: Vec<SEXP> = (0..ncol).map(|j| elt(x, j)).collect();
    if !st_all_bare(&cols)? {
        return Ok(None);
    }
    let rows: Vec<usize> = (0..keep.len()).filter(|&i| keep[i]).collect();
    let n = rows.len();
    let mut hold = List::new(ncol)?;
    for (j, &c) in cols.iter().enumerate() {
        let Some(v) = expr::vals_of(c, false)? else {
            return Ok(None);
        };
        if v.len() != keep.len() {
            return Ok(None);
        }
        hold.set_value(j, expr::to_r(&tidyabm_core::expr::take(&v, &rows), n)?)?;
    }
    let hp = hold.inner();
    // SAFETY: main thread; `x` (protected by the caller) donates its attributes,
    // the row names are then set to `c(NA, -n)`; the new list and row names are
    // protected while built; the columns are kept by `hold`.
    let out = unsafe {
        build(move || {
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, ncol as isize));
            for j in 0..ncol {
                rapi::SET_VECTOR_ELT(y, j as isize, rapi::VECTOR_ELT(hp, j as isize));
            }
            rapi::SHALLOW_DUPLICATE_ATTRIB(y, x);
            let rn = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 2));
            let rp = rapi::DATAPTR_OR_NULL(rn) as *mut i32;
            *rp = NA_INT;
            *rp.add(1) = -(n as i32);
            rapi::Rf_setAttrib(y, rapi::Rf_install(c"row.names".as_ptr()), rn);
            rapi::Rf_unprotect(2);
            y
        })
    }?;
    Ok(Some(out))
}

/// A tibble (`tbl_df`, `tbl`, `data.frame`, compact row names) of the columns
/// held in list `o`, named `cn`, of `all_n` rows (`append_rows()`'s result).
fn tbl_frame(o: SEXP, cn: &[SEXP], all_n: usize) -> savvy::Result<H> {
    use tidyabm_core::sample::NA_INT;
    let cnp = cn.as_ptr();
    let ncol = cn.len();
    let rn_sym = cached_sym(|s| s.row_names_sym.get(), c"row.names")?;
    let cl_sym = cached_sym(|s| s.class_sym.get(), c"class")?;
    let cl_vec = if let Some(c) = active_sym(|s| s.tbl_class.get()) {
        Sexps::Borrowed(c)
    } else {
        // SAFETY: main thread; `cl` protected while filled and kept immediately.
        Sexps::Owned(unsafe {
            build(|| {
                let cl = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 3));
                for (q, s) in [c"tbl_df", c"tbl", c"data.frame"].iter().enumerate() {
                    rapi::SET_STRING_ELT(cl, q as isize, rapi::Rf_mkChar(s.as_ptr()));
                }
                rapi::Rf_unprotect(1);
                cl
            })
        }?)
    };
    let (rns, cls, clv) = (rn_sym.get(), cl_sym.get(), cl_vec.get());
    // SAFETY: main thread; `o` is protected by the caller, `cnp` points at the
    // group's names (CHARSXPs kept by the group), `rns`/`cls`/`clv` are kept;
    // the frame, its names and row names are protected while built; the frame
    // is kept before anything else allocates.
    unsafe {
        build(move || {
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, ncol as isize));
            for j in 0..ncol {
                rapi::SET_VECTOR_ELT(y, j as isize, rapi::VECTOR_ELT(o, j as isize));
            }
            let nm = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, ncol as isize));
            for j in 0..ncol {
                rapi::SET_STRING_ELT(nm, j as isize, *cnp.add(j));
            }
            rapi::Rf_setAttrib(y, rapi::R_NamesSymbol, nm);
            let rn = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 2));
            let rp = rapi::DATAPTR_OR_NULL(rn) as *mut i32;
            *rp = NA_INT;
            *rp.add(1) = -(all_n as i32);
            rapi::Rf_setAttrib(y, rns, rn);
            rapi::Rf_setAttrib(y, cls, clv);
            rapi::Rf_unprotect(3);
            y
        })
    }
}

/// [`tbl_frame`] with the names given as C strings.
fn tbl_frame_named(o: SEXP, names: &[&std::ffi::CStr], n: usize) -> savvy::Result<H> {
    let ncol = names.len();
    let np: Vec<*const std::ffi::c_char> = names.iter().map(|c| c.as_ptr()).collect();
    let npp = np.as_ptr();
    // SAFETY: main thread; the names vector is protected while filled and kept
    // before the frame is built; `npp` points at `ncol` NUL-terminated strings.
    let nm = unsafe {
        build(move || {
            let v = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, ncol as isize));
            for j in 0..ncol {
                rapi::SET_STRING_ELT(v, j as isize, rapi::Rf_mkChar(*npp.add(j)));
            }
            rapi::Rf_unprotect(1);
            v
        })
    }?;
    let cn: Vec<SEXP> = store::chars_of(nm.get())?.to_vec();
    tbl_frame(o, &cn, n)
}

fn same_side(a: Side, b: Side) -> bool {
    match (a, b) {
        (Side::D(p), Side::D(q)) => p == q,
        (p, q) => p == q,
    }
}

/// The agent count and each group's id column, when the ids stacked are `1..n`.
type RowIds<'a> = Option<(usize, Vec<&'a [i32]>)>;

/// [`RowIds`] of `groups` (protected by the caller, which the slices borrow).
fn ids_are_rows<'a>(groups: SEXP) -> savvy::Result<RowIds<'a>> {
    let mut n = 0;
    let mut out = Vec::with_capacity(len(groups));
    for k in 0..len(groups) {
        let g = elt(groups, k);
        let Some(j) = find_str(g, b".id")? else {
            return Ok(None);
        };
        let Some(ids) = store::numbers_of::<i32>(elt(g, j), INTSXP)? else {
            return Ok(None);
        };
        for &id in ids {
            n += 1;
            if usize::try_from(id).ok() != Some(n) {
                return Ok(None);
            }
        }
        out.push(ids);
    }
    Ok(Some((n, out)))
}

fn exec(plan: &Plan, st: SEXP, cur_match: Option<&NativeMatch>) -> savvy::Result<Option<H>> {
    if let Some(nb) = &plan.nb {
        return exec_nb(plan, nb, st);
    }
    if plan.pairs.is_some() {
        exec_pairs(plan, st)
    } else if plan.link.is_some() {
        exec_link(plan, st, cur_match)
    } else if plan.nbv.is_some() {
        exec_nb_view(plan, st)
    } else if plan.draw.is_some() {
        exec_draw(plan, st)
    } else if plan.cross.is_some() {
        exec_cross(plan, st)
    } else if plan.gby.is_some() {
        exec_global_by(plan, st)
    } else if plan.seq.is_some() {
        exec_seq(plan, st, cur_match)
    } else if plan.tell.is_some() {
        exec_tell(plan, st, cur_match)
    } else if plan.mv.is_some() {
        exec_move(plan, st)
    } else if plan.birth.is_some() {
        exec_birth(plan, st, cur_match)
    } else if plan.death.is_some() {
        exec_death(plan, st, cur_match)
    } else if plan.mt.is_some() {
        exec_match(plan, st)
    } else if plan.nbw.is_some() {
        exec_nbw(plan, st)
    } else if plan.nb1.is_some() {
        exec_nb1(plan, st)
    } else if plan.by.is_some() {
        exec_by(plan, st)
    } else if plan.global {
        exec_global(plan, st, false)
    } else {
        exec_rules(plan, st, cur_match)
    }
}

/// The recorded ticks stacked: `pieces[[k]]` is the `state$groups` of tick
/// `ticks[k]`; the result is the columns `rl_population()` builds from R's own
/// snapshots (`tick`, `.id`, `.group`, then every other column in order of first
/// appearance; a column a group lacks is `NA` there), as a named list, or `NULL`
/// when a column is not a bare logical/integer/double/character vector of one type
/// throughout (R then stacks the snapshots itself).
/// @noRd
#[savvy]
fn rs_stack_ticks(pieces: Sexp, ticks: IntegerSexp) -> savvy::Result<Sexp> {
    run(|| match stack_ticks(pieces.0, ticks.as_slice())? {
        Some(h) => Ok(Sexp(h.get())),
        None => Ok(NullSexp.into()),
    })
}

/// The `k`-th values of the lists in `rows` as one column per `k`: the globals or
/// the measures of every tick. A column is `NULL` unless every value is a bare
/// logical/integer/double/string of length 1, of one type; the result is `NULL` when
/// the lists differ in length or (`named`) in their names.
/// @noRd
#[savvy]
fn rs_stack_values(rows: Sexp, named: bool) -> savvy::Result<Sexp> {
    run(|| {
        let n = len(rows.0);
        let lists: Vec<SEXP> = (0..n).map(|i| elt(rows.0, i)).collect();
        let Some(&first) = lists.first() else {
            return Ok(NullSexp.into());
        };
        let width = len(first);
        let names = names_of(first)?;
        for &l in &lists {
            // SAFETY: reading a type tag.
            let list = unsafe { rapi::TYPEOF(l) } == VECSXP;
            if !list || len(l) != width || (named && names_of(l)? != names) {
                return Ok(NullSexp.into());
            }
        }
        let mut out = List::new(width)?;
        let mut cells: Vec<SEXP> = Vec::with_capacity(n);
        for k in 0..width {
            cells.clear();
            cells.extend(lists.iter().map(|&l| elt(l, k)));
            // SAFETY: reading type tags.
            let t = unsafe { rapi::TYPEOF(cells[0]) };
            let same = |&c: &SEXP| unsafe { rapi::TYPEOF(c) } == t && len(c) == 1;
            if !is_atomic_sexp(t) || !cells.iter().all(same) || !all_bare(&cells)? {
                continue;
            }
            let col = match t {
                STRSXP => Vals::Str(
                    cells
                        .iter()
                        .map(|&c| Ok(store::chars_of(c)?[0] as usize))
                        .collect::<savvy::Result<_>>()?,
                ),
                rapi::REALSXP => Vals::Dbl(first_of::<f64>(&cells, t)?.into()),
                INTSXP => Vals::Int(first_of::<i32>(&cells, t)?.into()),
                _ => Vals::Lgl(first_of::<i32>(&cells, t)?.into()),
            };
            out.set_value(k, expr::to_r(&col, n)?)?;
        }
        Ok(Sexp(out.inner()))
    })
}

/// The first value of each of `cells`, bare vectors of type `t` (`T`'s) and length 1.
fn first_of<T: Copy>(cells: &[SEXP], t: rapi::SexpType) -> savvy::Result<Vec<T>> {
    cells
        .iter()
        .map(|&c| {
            let v = store::numbers_of::<T>(c, t)?;
            v.and_then(|v| v.first().copied())
                .ok_or_else(|| bad("an unreadable value"))
        })
        .collect()
}

/// Check whether a `VECSXP` column is bare (`Some(false)`) or carries only
/// `class = "AsIs"` (`Some(true)`), returning `None` for any other attributes.
fn vec_bare_or_asis(x: SEXP) -> savvy::Result<Option<bool>> {
    // SAFETY: main thread; `x` is protected by caller; temporary empty vectors are
    // protected while compared inside `protect_value`.
    let code = unsafe {
        rapi::protect_value(-1, move || {
            let a = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, 0));
            rapi::SHALLOW_DUPLICATE_ATTRIB(a, x);
            let b = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, 0));
            if rapi::R_compute_identical(a, b, 16) != 0 {
                rapi::Rf_unprotect(2);
                return 0;
            }
            let cl_sym = rapi::Rf_install(c"class".as_ptr());
            let cl = rapi::Rf_getAttrib(a, cl_sym);
            let is_asis = rapi::TYPEOF(cl) == STRSXP
                && rapi::Rf_xlength(cl) == 1
                && same_bytes(rapi::STRING_ELT(cl, 0), b"AsIs");
            if is_asis {
                rapi::Rf_setAttrib(a, cl_sym, rapi::R_NilValue);
                let ok = rapi::R_compute_identical(a, b, 16) != 0;
                rapi::Rf_unprotect(2);
                return if ok { 1 } else { -1 };
            }
            rapi::Rf_unprotect(2);
            -1
        })
    }?;
    Ok(match code {
        0 => Some(false),
        1 => Some(true),
        _ => None,
    })
}

/// Widen numeric types across ticks (`LGLSXP < INTSXP < REALSXP`), returning `None`
/// for incompatible types.
fn common_stack_type(a: rapi::SexpType, b: rapi::SexpType) -> Option<rapi::SexpType> {
    if a == b {
        return Some(a);
    }
    match (a, b) {
        (rapi::LGLSXP, INTSXP) | (INTSXP, rapi::LGLSXP) => Some(INTSXP),
        (rapi::LGLSXP | INTSXP, rapi::REALSXP) | (rapi::REALSXP, rapi::LGLSXP | INTSXP) => {
            Some(rapi::REALSXP)
        }
        _ => None,
    }
}

fn stack_ticks(pieces: SEXP, ticks: &[i32]) -> savvy::Result<Option<H>> {
    use tidyabm_core::sample::NA_INT;
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(pieces) } != VECSXP || len(pieces) != ticks.len() {
        return Ok(None);
    }
    // pass 1: the columns (first appearance), their common widened types, the row count
    let mut names: Vec<SEXP> = Vec::new();
    let mut types: Vec<rapi::SexpType> = Vec::new();
    let mut is_asis: Vec<bool> = Vec::new();
    let mut total = 0usize;
    for p in 0..len(pieces) {
        let gs = elt(pieces, p);
        // SAFETY: reading a type tag.
        if unsafe { rapi::TYPEOF(gs) } != VECSXP {
            return Ok(None);
        }
        for k in 0..len(gs) {
            let g = elt(gs, k);
            let Some(r) = rows(g) else { return Ok(None) };
            total += r;
            let n_cols = len(g);
            let mut atomic_cols = Vec::with_capacity(n_cols);
            let mut vec_flags: Vec<(usize, bool)> = Vec::new();
            for j in 0..n_cols {
                let col = elt(g, j);
                // SAFETY: reading a type tag.
                let t = unsafe { rapi::TYPEOF(col) };
                if len(col) != r {
                    return Ok(None);
                }
                match t {
                    rapi::LGLSXP | INTSXP | rapi::REALSXP | STRSXP => atomic_cols.push(col),
                    VECSXP => {
                        let Some(asis) = vec_bare_or_asis(col)? else {
                            return Ok(None);
                        };
                        vec_flags.push((j, asis));
                    }
                    _ => return Ok(None),
                }
            }
            if !st_all_bare(&atomic_cols)? {
                return Ok(None);
            }
            for (j, &nm) in names_of(g)?.iter().enumerate() {
                let col = elt(g, j);
                // SAFETY: reading a type tag.
                let t = unsafe { rapi::TYPEOF(col) };
                let asis = t == VECSXP && vec_flags.iter().any(|&(idx, flag)| idx == j && flag);
                match find(&names, nm) {
                    Some(c) => {
                        let Some(w) = common_stack_type(types[c], t) else {
                            return Ok(None);
                        };
                        types[c] = w;
                        is_asis[c] |= asis;
                    }
                    None => {
                        if !bytes(nm).is_ascii() || bytes(nm) == b"tick" {
                            return Ok(None);
                        }
                        names.push(nm);
                        types.push(t);
                        is_asis.push(asis);
                    }
                }
            }
        }
    }
    let pos = |b: &[u8]| names.iter().position(|&c| bytes(c) == b);
    let (Some(id), Some(grp)) = (pos(b".id"), pos(b".group")) else {
        return Ok(None);
    };
    let mut order: Vec<usize> = vec![id, grp];
    order.extend((0..names.len()).filter(|&c| c != id && c != grp));
    let k = order.len() + 1;
    let mut out = OwnedListSexp::new(k, true)?;
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString) };
    let tcol = {
        // SAFETY: main thread; the new vector is stored into `out` (protected)
        // before anything else allocates.
        let x = unsafe {
            rapi::protect_value(rapi::R_NilValue, move || {
                rapi::Rf_allocVector(INTSXP, total as isize)
            })
        }?;
        out.set_value(0, Sexp(x))?;
        x
    };
    out.set_name(0, "tick")?;
    {
        // SAFETY: an integer vector of `total` elements, protected by `out`.
        let dst = unsafe { rapi::DATAPTR_OR_NULL(tcol) } as *mut i32;
        let mut at = 0usize;
        for (p, &tk) in ticks.iter().enumerate() {
            let gs = elt(pieces, p);
            for g in 0..len(gs) {
                let r = rows(elt(gs, g)).unwrap_or(0);
                for _ in 0..r {
                    // SAFETY: `at < total` (pass 1 counted these rows).
                    unsafe { *dst.add(at) = tk };
                    at += 1;
                }
            }
        }
    }
    for (slot, &c) in order.iter().enumerate() {
        let (nm, t, asis) = (names[c], types[c], is_asis[c]);
        // SAFETY: main thread; stored into `out` before anything else allocates.
        let x = unsafe {
            rapi::protect_value(rapi::R_NilValue, move || {
                let v = rapi::Rf_protect(rapi::Rf_allocVector(t, total as isize));
                if asis {
                    let cl = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 1));
                    rapi::SET_STRING_ELT(cl, 0, rapi::Rf_mkChar(c"AsIs".as_ptr()));
                    rapi::Rf_setAttrib(v, rapi::Rf_install(c"class".as_ptr()), cl);
                    rapi::Rf_unprotect(1);
                }
                rapi::Rf_unprotect(1);
                v
            })
        }?;
        out.set_value(slot + 1, Sexp(x))?;
        let name = std::str::from_utf8(bytes(nm)).map_err(|_| bad("column name"))?;
        out.set_name(slot + 1, name)?;
        let mut at = 0usize;
        for p in 0..len(pieces) {
            let gs = elt(pieces, p);
            for gk in 0..len(gs) {
                let g = elt(gs, gk);
                let r = rows(g).unwrap_or(0);
                let src = find(names_of(g)?, nm).map(|j| elt(g, j));
                // SAFETY (all arms): `x` has `total` elements of type `t`, `src`
                // (when present) has `r` elements of a type widening to `t`; `at + r <= total`.
                unsafe {
                    match t {
                        rapi::REALSXP => {
                            let d = rapi::DATAPTR_OR_NULL(x) as *mut f64;
                            match src {
                                Some(s) => match rapi::TYPEOF(s) {
                                    rapi::REALSXP => {
                                        let Some(v) = store::numbers_of::<f64>(s, rapi::REALSXP)?
                                        else {
                                            return Err(bad("unreadable real column"));
                                        };
                                        std::ptr::copy_nonoverlapping(v.as_ptr(), d.add(at), r);
                                    }
                                    INTSXP | rapi::LGLSXP => {
                                        let Some(v) = store::numbers_of::<i32>(s, rapi::TYPEOF(s))?
                                        else {
                                            return Err(bad("unreadable int/lgl column"));
                                        };
                                        for (i, &val) in v.iter().enumerate() {
                                            *d.add(at + i) = if val == NA_INT {
                                                na_real
                                            } else {
                                                f64::from(val)
                                            };
                                        }
                                    }
                                    _ => return Err(bad("unexpected widened column type")),
                                },
                                None => (0..r).for_each(|i| *d.add(at + i) = na_real),
                            }
                        }
                        rapi::LGLSXP | INTSXP => {
                            let d = rapi::DATAPTR_OR_NULL(x) as *mut i32;
                            match src {
                                Some(s) => {
                                    let stp = rapi::TYPEOF(s);
                                    let Some(v) = store::numbers_of::<i32>(s, stp)? else {
                                        return Err(bad("unreadable int/lgl column"));
                                    };
                                    std::ptr::copy_nonoverlapping(v.as_ptr(), d.add(at), r);
                                }
                                None => (0..r).for_each(|i| *d.add(at + i) = NA_INT),
                            }
                        }
                        VECSXP => {
                            if let Some(s) = src {
                                for i in 0..r {
                                    rapi::SET_VECTOR_ELT(
                                        x,
                                        (at + i) as isize,
                                        rapi::VECTOR_ELT(s, i as isize),
                                    );
                                }
                            }
                        }
                        _ => match src {
                            Some(s) => {
                                for (i, &ch) in store::chars_of(s)?.iter().enumerate() {
                                    rapi::SET_STRING_ELT(x, (at + i) as isize, ch);
                                }
                            }
                            None => (0..r)
                                .for_each(|i| rapi::SET_STRING_ELT(x, (at + i) as isize, na_str)),
                        },
                    }
                }
                at += r;
            }
        }
    }
    Ok(Some(keep(out.inner())?))
}

/// Run one native step from `prep`'s descriptor `desc` over `state`: the new
/// state, or `NULL` where the R path must run it ("both" mode's kernel; the loop
/// runs the same code).
/// @noRd
#[savvy]
fn rs_native_exec(desc: Sexp, state: Sexp) -> savvy::Result<Sexp> {
    run(|| {
        let plan = parse_plan(keep(desc.0)?)?;
        match exec(&plan, state.0, None)? {
            Some(h) => Ok(Sexp(h.get())),
            None => Ok(NullSexp.into()),
        }
    })
}

// ---- the loop ----------------------------------------------------------------

/// Consecutive run-time declines after which a step stays on R for its schema.
const DECLINES_BEFORE_SKIP: u32 = 8;

enum Slot {
    /// not compiled for the current schema yet
    Fresh,
    /// never native (static shape)
    Never,
    /// R for the schema `key`
    Skip(Vec<usize>),
    Ready(Vec<usize>, Box<Plan>),
}

/// A run driven from Rust. `kinds[i]`: 0 an R step, a positive native kind (`rl_kind()` in
/// R/run-loop.R), -1 a block begin, below -1 a block end. The state is bound as
/// `st` in `ctx`; callbacks (R closures) read it there: `prep(i)` -> descriptor,
/// `NULL` or `FALSE`; `seg(i, j, restore)` runs steps `i..j` (1-based) on the R
/// path, after restoring the saved `.Random.seed` when `restore`, and `tick(done,
/// next)` the book-keeping after tick `done` (0: none) and before tick `next` (0:
/// none) -- both bind the new state in `ctx` and return it; `tick(-done, 0)` the
/// R part of a tick closed natively (measures that do not compile, the progress
/// bar), leaving the state as it is.
#[savvy]
pub struct RunLoop {
    kinds: Vec<i32>,
    slots: Vec<[Slot; 2]>,
    prep: H,
    seg: H,
    tick: H,
    /// the environment whose `st` binds the state (its only reference, so the R
    /// engine's steps change it in place as under [run_once()])
    ctx: H,
    st_sym: SEXP,
    /// native steps run, declined, compiled; R callbacks for steps
    stats: [i32; 4],
    /// `.Random.seed` was saved for the current native attempt
    saved: bool,
    /// consecutive run-time declines per step (reset by a native success)
    declines: Vec<u32>,
    /// `mprep(k)`: the measures (1) / checks (2) program for the schema
    mprep: H,
    mslots: Vec<Slot>,
    /// time spent per step (native attempt or its R callback), in microseconds,
    /// for profiling (`RunLoop$times()`)
    times: Vec<f64>,
    /// record `times` (environment variable `TIDYABM_RUST_TIMING` set): the
    /// clock reads cost ~0.5 us per tick, measurable on short models
    timing: bool,
    /// `abm_repeat()` blocks (kind -1 begin, `-(2 + 2 max + has_until)` end):
    /// `until(k)` the block's condition after a pass, each end's begin, the
    /// passes made and the match standing when the block began
    until: H,
    begin_of: Vec<usize>,
    passes: Vec<i64>,
    stash: Vec<Option<H>>,
    stash_match: Vec<Option<NativeMatch>>,
    cur_match: Option<NativeMatch>,
    key_buf: Vec<usize>,
    base_key_len: usize,
    syms: PreInterned,
}

enum StepOutcome {
    Decline,
    SameState,
    NewState(H),
}

impl RunLoop {
    /// Step `i` natively, or `None` (declined or not native for this schema).
    /// Bind `x` as the state in the context environment.
    fn put(&self, x: SEXP) -> savvy::Result<()> {
        private_clear();
        let (sym, env) = (self.st_sym, self.ctx.get());
        // SAFETY: main thread; `x` protected by the caller, `env` kept; defineVar
        // may allocate a binding, hence `protect`.
        unsafe { rapi::protect(move || rapi::Rf_defineVar(sym, x, env)) }
    }

    /// Materialize `self.cur_match` into `st$match` before an R callback runs.
    fn materialize_match(&mut self, st: SEXP, clear_cur: bool) -> savvy::Result<Option<H>> {
        private_clear();
        // `nm` must outlive set_named(): it keeps the match table from R's collector
        let mut taken = if clear_cur {
            self.cur_match.take()
        } else {
            None
        };
        let Some(nm) = taken.as_mut().or(self.cur_match.as_mut()) else {
            return Ok(None);
        };
        let m_sexp = nm.r_object()?;
        let key = cached_char(|s| s.match_ch.get(), c"match")?;
        Ok(Some(set_named(st, key.get(), m_sexp)?))
    }

    /// Bind the current `.Random.seed` (`NULL` when there is none) as `saved` in the
    /// context environment, where `seg()` restores it from after a decline. The
    /// object itself, not a copy: R's generator writes a new one when it draws.
    fn save_seed(&self) -> savvy::Result<()> {
        let env = self.ctx.get();
        let (seed_sym, saved_sym) = (self.syms.seed_sym.get(), self.syms.saved_sym.get());
        // SAFETY: main thread; `env`, `seed_sym`, `saved_sym` kept; eval/defineVar
        // may allocate, hence `protect`; the seed is reachable from R_GlobalEnv.
        unsafe {
            rapi::protect(move || {
                let g = rapi::R_GlobalEnv;
                // (evaluating the symbol: `Rf_findVarInFrame()` is not API)
                let v = if rapi::R_existsVarInFrame(g, seed_sym) != 0 {
                    rapi::Rf_eval(seed_sym, g)
                } else {
                    rapi::R_NilValue
                };
                rapi::Rf_defineVar(saved_sym, v, env);
            })
        }
    }

    /// Run R callback `f(ints...)` that reads `ctx$st` and binds the new state
    /// there, returning it.
    fn call_state(&self, f: SEXP, ints: &[i32]) -> savvy::Result<SEXP> {
        // SAFETY: main thread; `f` is kept by `self`; the value is bound in `ctx`.
        unsafe { eval_r(f, ints) }
    }

    fn try_native(
        &mut self,
        i: usize,
        st: SEXP,
        ctx_st: &mut SEXP,
        schema_dirty: &mut bool,
    ) -> savvy::Result<StepOutcome> {
        self.saved = false;
        if *schema_dirty {
            if !fill_schema_key(st, &mut self.key_buf)? {
                return Ok(StepOutcome::Decline);
            }
            self.base_key_len = self.key_buf.len();
            *schema_dirty = false;
        } else {
            self.key_buf.truncate(self.base_key_len);
        }
        let base_len = self.base_key_len;
        let has_nbv = self.kinds[i] == 3
            && self.slots[i].iter().any(|s| {
                matches!(s, Slot::Ready(k, p) if p.nbv.is_some() && k.as_slice() == &self.key_buf[..base_len])
            });
        let nb_by_edge = self.kinds[i] == 3 && !has_nbv;
        if nb_by_edge {
            // a neighbour index is built for these edges and this many agents
            let s = st;
            let edges = find_str(s, b"edges")?.map_or(0, |e| elt(s, e) as usize);
            let sp_edges = find_str(s, b"space_edges")?.map_or(0, |e| elt(s, e) as usize);
            let gs = find_str(s, b"groups")?.map_or_else(rapi_nil, |g| elt(s, g));
            let n: usize = (0..len(gs)).map(|k| rows(elt(gs, k)).unwrap_or(0)).sum();
            self.key_buf.extend([edges, sp_edges, n]);
        }
        let slot_hit = |s: &Slot, key: &[usize]| -> bool {
            matches!(s, Slot::Skip(k) | Slot::Ready(k, _) if k.as_slice() == key)
        };
        if matches!(self.slots[i][0], Slot::Never) {
            return Ok(StepOutcome::Decline);
        }
        let stale = if slot_hit(&self.slots[i][0], &self.key_buf) {
            false
        } else if slot_hit(&self.slots[i][1], &self.key_buf) {
            self.slots[i].swap(0, 1);
            false
        } else {
            true
        };
        if stale {
            let full_key = self.key_buf.clone();
            let base_key = self.key_buf[..base_len].to_vec();
            self.stats[2] += 1;
            if *ctx_st != st {
                self.put(st)?;
                *ctx_st = st;
            }
            let d = call_r(&self.prep, &[i as i32 + 1])?;
            let x = d.get();
            // SAFETY: reading a type tag.
            let t = unsafe { rapi::TYPEOF(x) };
            if t == rapi::LGLSXP {
                self.slots[i][0] = Slot::Never;
            } else {
                let new_slot = if t == VECSXP {
                    let p = parse_plan(d)?;
                    let store_key = if p.nbv.is_some() { base_key } else { full_key };
                    Slot::Ready(store_key, Box::new(p))
                } else {
                    Slot::Skip(full_key)
                };
                let old0 = std::mem::replace(&mut self.slots[i][0], new_slot);
                if !matches!(old0, Slot::Fresh | Slot::Never) {
                    self.slots[i][1] = old0;
                }
            }
        }
        let Slot::Ready(_, plan) = &self.slots[i][0] else {
            return Ok(StepOutcome::Decline);
        };
        if plan.draws {
            self.save_seed()?;
            self.saved = true;
        }
        if plan.mt.is_some() {
            return match match_step::exec_match_native(plan, st)? {
                Some(nm) => {
                    self.stats[0] += 1;
                    self.declines[i] = 0;
                    self.cur_match = Some(nm);
                    let had_r_match =
                        find_str(st, b"match")?.is_some_and(|mi| elt(st, mi) != rapi_nil());
                    if had_r_match {
                        Ok(StepOutcome::NewState(without(st, b"match")?))
                    } else {
                        Ok(StepOutcome::SameState)
                    }
                }
                None => {
                    self.stats[1] += 1;
                    self.declines[i] += 1;
                    if self.declines[i] >= DECLINES_BEFORE_SKIP {
                        self.declines[i] = 0;
                        if let Slot::Ready(k, _) = &self.slots[i][0] {
                            self.slots[i][0] = Slot::Skip(k.clone());
                        }
                    }
                    Ok(StepOutcome::Decline)
                }
            };
        }
        let out = exec(plan, st, self.cur_match.as_ref())?;
        self.stats[if out.is_some() { 0 } else { 1 }] += 1;
        match out {
            Some(h) => {
                self.declines[i] = 0;
                *schema_dirty = match self.kinds[i] {
                    7 | 8 | 10 => *schema_dirty,
                    1 => !same_groups_key(st, h.get())?,
                    2 => !self.same_globals_key(h.get())?,
                    _ => true,
                };
                Ok(StepOutcome::NewState(h))
            }
            None => {
                // a step that keeps declining for this schema is left to R until the
                // schema changes: each attempt costs its inputs' checks for nothing
                self.declines[i] += 1;
                if self.declines[i] >= DECLINES_BEFORE_SKIP {
                    self.declines[i] = 0;
                    if let Slot::Ready(k, _) = &self.slots[i][0] {
                        self.slots[i][0] = Slot::Skip(k.clone());
                    }
                }
                Ok(StepOutcome::Decline)
            }
        }
    }

    /// The measures (`k = 0`) or checks (`k = 1`) of the state natively: a list
    /// of their values, or `None` (not native for this schema, or declined).
    fn try_tick(
        &mut self,
        k: usize,
        st: SEXP,
        ctx_st: &mut SEXP,
        schema_dirty: &mut bool,
    ) -> savvy::Result<Option<H>> {
        if *schema_dirty {
            if !fill_schema_key(st, &mut self.key_buf)? {
                return Ok(None);
            }
            self.base_key_len = self.key_buf.len();
            *schema_dirty = false;
        } else {
            self.key_buf.truncate(self.base_key_len);
        }
        let stale = match &self.mslots[k] {
            Slot::Never => return Ok(None),
            Slot::Fresh => true,
            Slot::Skip(kk) | Slot::Ready(kk, _) => kk.as_slice() != self.key_buf.as_slice(),
        };
        if stale {
            let key = self.key_buf.clone();
            if *ctx_st != st {
                self.put(st)?;
                *ctx_st = st;
            }
            let d = call_r(&self.mprep, &[k as i32 + 1])?;
            // SAFETY: reading a type tag.
            let t = unsafe { rapi::TYPEOF(d.get()) };
            self.mslots[k] = if t == rapi::LGLSXP {
                Slot::Never
            } else if t == VECSXP {
                Slot::Ready(key, Box::new(parse_plan(d)?))
            } else {
                Slot::Skip(key)
            };
        }
        let Slot::Ready(_, plan) = &self.mslots[k] else {
            return Ok(None);
        };
        exec_global(plan, st, true)
    }

    /// A recorded tick's groups into `slog` (the run's own list; stacked after
    /// the run). The R tick callback leaves them to this, so the list is only
    /// ever written here.
    fn log_groups(&self, keep_now: bool, slog: &Sexp, t: i32, st: SEXP) -> savvy::Result<()> {
        let t = t as usize;
        // SAFETY: reading a type tag.
        if !keep_now || unsafe { rapi::TYPEOF(slog.0) } != VECSXP || t >= len(slog.0) {
            return Ok(());
        }
        private_clear();
        let gs = find_str(st, b"groups")?.map_or_else(rapi_nil, |i| elt(st, i));
        // SAFETY: main thread; `slog` is the run's own log list (no other R value
        // aliases it), `t` is in range, `gs` is protected by the state.
        unsafe { rapi::SET_VECTOR_ELT(slog.0, t as isize, gs) };
        Ok(())
    }

    /// Block end `i`'s `until` on `st`: natively (a value-only program
    /// compiled per schema in `slots[i]`) when it gives one logical, else from
    /// the R callback ([repeat_until()], which raises R's errors).
    fn until_met(
        &mut self,
        i: usize,
        cur_st: &mut H,
        ctx_st: &mut SEXP,
        schema_dirty: &mut bool,
    ) -> savvy::Result<bool> {
        let st = cur_st.get();
        if *schema_dirty {
            if fill_schema_key(st, &mut self.key_buf)? {
                self.base_key_len = self.key_buf.len();
                *schema_dirty = false;
            }
        } else {
            self.key_buf.truncate(self.base_key_len);
        }
        if !*schema_dirty {
            let slot_hit = |s: &Slot, key: &[usize]| -> bool {
                matches!(s, Slot::Skip(k) | Slot::Ready(k, _) if k.as_slice() == key)
            };
            let stale = if matches!(self.slots[i][0], Slot::Never)
                || slot_hit(&self.slots[i][0], &self.key_buf)
            {
                false
            } else if slot_hit(&self.slots[i][1], &self.key_buf) {
                self.slots[i].swap(0, 1);
                false
            } else {
                true
            };
            if stale {
                let key = self.key_buf.clone();
                if *ctx_st != st {
                    self.put(st)?;
                    *ctx_st = st;
                }
                let d = call_r(&self.prep, &[i as i32 + 1])?;
                // SAFETY: reading a type tag.
                let t = unsafe { rapi::TYPEOF(d.get()) };
                if t == rapi::LGLSXP {
                    self.slots[i][0] = Slot::Never;
                } else {
                    let new_slot = if t == VECSXP {
                        Slot::Ready(key, Box::new(parse_plan(d)?))
                    } else {
                        Slot::Skip(key)
                    };
                    let old0 = std::mem::replace(&mut self.slots[i][0], new_slot);
                    if !matches!(old0, Slot::Fresh | Slot::Never) {
                        self.slots[i][1] = old0;
                    }
                }
            }
            if let Slot::Ready(_, plan) = &self.slots[i][0] {
                if let Some(b) = exec_global_bool(plan, st)? {
                    return Ok(b);
                }
            }
        }
        if let Some(h) = self.materialize_match(st, false)? {
            *cur_st = h;
        }
        if *ctx_st != cur_st.get() {
            self.put(cur_st.get())?;
            *ctx_st = cur_st.get();
        }
        let r = call_r(&self.until, &[i as i32 + 1])?;
        let rx = r.get();
        // SAFETY: reading a type tag, then a logical of length 1.
        Ok(unsafe { rapi::TYPEOF(rx) } == rapi::LGLSXP
            && len(rx) == 1
            && unsafe { *rapi::LOGICAL_RO(rx) } == 1)
    }

    /// Is the schema key of the state before an `abm_global()` step also that of `st`,
    /// the state after it? The key holds the globals' names and which are functions: a
    /// step sets bare values, so it stands when no global is new and none was a function.
    fn same_globals_key(&self, st: SEXP) -> savvy::Result<bool> {
        let (ng, named) = (self.key_buf[0], self.key_buf[1]);
        let functions = &self.key_buf[2 + named..2 + named + ng];
        let now = find_str(st, b"globals")?.map_or(0, |i| len(elt(st, i)));
        Ok(now == ng && functions.iter().all(|&f| f == 0))
    }

    fn native_now(&self, i: usize) -> bool {
        self.kinds[i] != 0 && !matches!(self.slots[i][0], Slot::Never)
    }
}

/// Whether `old_st` and `new_st` have identical group column schemas (same group count,
/// same column names and `TYPEOF`s per group), so `abm_rules` did not invalidate the schema key.
fn same_groups_key(old_st: SEXP, new_st: SEXP) -> savvy::Result<bool> {
    let (Some(gi1), Some(gi2)) = (find_str(old_st, b"groups")?, find_str(new_st, b"groups")?)
    else {
        return Ok(false);
    };
    let (g1, g2) = (elt(old_st, gi1), elt(new_st, gi2));
    if g1 == g2 {
        return Ok(true);
    }
    let ng = len(g1);
    if len(g2) != ng {
        return Ok(false);
    }
    for k in 0..ng {
        let (t1, t2) = (elt(g1, k), elt(g2, k));
        if t1 == t2 {
            continue;
        }
        let nc = len(t1);
        if len(t2) != nc {
            return Ok(false);
        }
        let (n1, n2) = (names_of(t1)?, names_of(t2)?);
        if n1 != n2 {
            return Ok(false);
        }
        for j in 0..nc {
            let (c1, c2) = (elt(t1, j), elt(t2, j));
            // SAFETY: reading type tags of protected columns.
            if c1 != c2 && unsafe { rapi::TYPEOF(c1) != rapi::TYPEOF(c2) } {
                return Ok(false);
            }
        }
    }
    Ok(true)
}

#[savvy]
impl RunLoop {
    // the R callbacks of a run, one argument each
    #[allow(clippy::too_many_arguments)]
    fn new(
        kinds: IntegerSexp,
        prep: Sexp,
        seg: Sexp,
        tick: Sexp,
        rng: Sexp,
        ctx: Sexp,
        mprep: Sexp,
        until: Sexp,
    ) -> savvy::Result<Self> {
        let _ = rng;
        run(|| {
            // SAFETY: main thread; installing a symbol may allocate, hence protect.
            let st_sym = unsafe {
                rapi::protect_value(rapi::R_NilValue, || rapi::Rf_install(c"st".as_ptr()))
            }?;
            let syms = PreInterned::new()?;
            let kinds = kinds.as_slice().to_vec();
            let n_steps = kinds.len();
            // each block end's begin (blocks nest)
            let mut begin_of = vec![0; n_steps];
            let mut open = Vec::new();
            for (i, &k) in kinds.iter().enumerate() {
                if k == -1 {
                    open.push(i);
                } else if k < -1 {
                    begin_of[i] = open
                        .pop()
                        .ok_or_else(|| bad("a block end without a begin"))?;
                }
            }
            if !open.is_empty() {
                return Err(bad("a block begin without an end"));
            }
            Ok(RunLoop {
                until: keep(until.0)?,
                begin_of,
                passes: vec![0; n_steps],
                stash: (0..n_steps).map(|_| None).collect(),
                stash_match: (0..n_steps).map(|_| None).collect(),
                cur_match: None,
                slots: kinds.iter().map(|_| [Slot::Fresh, Slot::Fresh]).collect(),
                kinds,
                prep: keep(prep.0)?,
                seg: keep(seg.0)?,
                tick: keep(tick.0)?,
                ctx: keep(ctx.0)?,
                st_sym,
                stats: [0; 4],
                saved: false,
                declines: vec![0; n_steps],
                mprep: keep(mprep.0)?,
                mslots: vec![Slot::Fresh, Slot::Fresh, Slot::Fresh],
                times: vec![0.0; n_steps],
                timing: std::env::var_os("TIDYABM_RUST_TIMING").is_some(),
                key_buf: Vec::with_capacity(64),
                base_key_len: 0,
                syms,
            })
        })
    }

    /// Rebind per-run R callbacks and reset per-run counters, keeping compiled `slots`,
    /// and `mslots` too if the run's measures, checks and `until` are the last one's.
    #[allow(clippy::too_many_arguments)]
    fn rebind(
        &mut self,
        prep: Sexp,
        seg: Sexp,
        tick: Sexp,
        ctx: Sexp,
        mprep: Sexp,
        until: Sexp,
        same_measures: bool,
    ) -> savvy::Result<()> {
        run(|| {
            if !same_measures {
                self.mslots.fill_with(|| Slot::Fresh);
            }
            self.prep = keep(prep.0)?;
            self.seg = keep(seg.0)?;
            self.tick = keep(tick.0)?;
            self.ctx = keep(ctx.0)?;
            self.mprep = keep(mprep.0)?;
            self.until = keep(until.0)?;
            self.stats = [0; 4];
            self.saved = false;
            self.declines.fill(0);
            self.passes.fill(0);
            for s in &mut self.stash {
                *s = None;
            }
            for s in &mut self.stash_match {
                *s = None;
            }
            self.cur_match = None;
            self.times.fill(0.0);
            self.timing = std::env::var_os("TIDYABM_RUST_TIMING").is_some();
            Ok(())
        })
    }

    /// Run `ticks` ticks from `state` (tick 0 already recorded); the final state.
    fn run(
        &mut self,
        state: Sexp,
        ticks: i32,
        need: LogicalSexp,
        has: LogicalSexp,
        keep_t: LogicalSexp,
        logs: Sexp,
    ) -> savvy::Result<Sexp> {
        run(|| {
            let _bare_guard = BareGuard::enter();
            let _sym_guard = SymGuard::enter(&self.syms);
            let _priv_guard = PrivateGuard::enter();
            // `logs`: the run's globals, measures and recorded-groups lists
            let lg = |k: usize| -> SEXP {
                // SAFETY: reading a type tag; `logs` is protected by savvy.
                if unsafe { rapi::TYPEOF(logs.0) } == VECSXP && len(logs.0) == 3 {
                    elt(logs.0, k)
                } else {
                    rapi_nil()
                }
            };
            let (glog, mlog, slog) = (Sexp(lg(0)), Sexp(lg(1)), Sexp(lg(2)));
            let n = self.kinds.len();
            // the ticks whose book-keeping needs R (a snapshot, measures, checks,
            // progress); the others log their globals into `glog` here
            let need: Vec<bool> = need.iter().collect();
            // SAFETY: reading a type tag.
            let glog_ok = unsafe { rapi::TYPEOF(glog.0) } == VECSXP
                && len(glog.0) == ticks as usize + 1
                // SAFETY: reading a type tag.
                && unsafe { rapi::TYPEOF(mlog.0) } == VECSXP
                && len(mlog.0) == ticks as usize + 1
                && need.len() == ticks as usize + 1;
            let has: Vec<bool> = has.iter().collect();
            // the recorded ticks: their `state$groups` go into `slog` (stacked
            // after the run, `rs_stack_ticks()`)
            let keep_t: Vec<bool> = keep_t.iter().collect();
            // SAFETY: reading a type tag.
            let glog_ok = glog_ok
                && keep_t.len() == ticks as usize + 1
                && unsafe { rapi::TYPEOF(slog.0) } == VECSXP
                && len(slog.0) == ticks as usize + 1;
            let (has_m, has_c) = (has.first() == Some(&true), has.get(1) == Some(&true));
            let has_u = has.get(2) == Some(&true);
            let record_globals = has.get(3) == Some(&true);
            let r_close = has.get(4) == Some(&true);
            let _fast = match has.get(5) {
                Some(true) => Some(crate::rng::FastScope::begin()?),
                _ => None,
            };
            self.cur_match = None;
            for s in &mut self.stash_match {
                *s = None;
            }
            self.put(state.0)?;
            let (seg, tick) = (self.seg.get(), self.tick.get());
            let mut cur_st = keep(self.call_state(tick, &[0, i32::from(ticks > 0)])?)?;
            let mut ctx_st = cur_st.get();
            KNOWN_BARE.set(state_is_all_bare(cur_st.get())?);
            let mut schema_dirty = true;
            let tick_ch = self.syms.tick_ch.get();
            for t in 1..=ticks {
                // SAFETY: main thread; `R_CheckUserInterrupt` longjmps on Ctrl-C,
                // caught by `protect` so Rust frames drop cleanly.
                unsafe { rapi::protect(|| rapi::R_CheckUserInterrupt()) }?;
                let mut i = 0;
                while i < n {
                    let k = self.kinds[i];
                    if k == -1 {
                        // [run_repeat()]: the match standing when the block begins. No R
                        // code runs here, so the private set stands; only the stashed
                        // match (now held twice) leaves it.
                        let st = cur_st.get();
                        self.stash_match[i] = self.cur_match.take();
                        self.stash[i] = if self.stash_match[i].is_some() {
                            None
                        } else {
                            match find_str(st, b"match")? {
                                Some(mi) if elt(st, mi) != rapi_nil() => {
                                    let m = elt(st, mi);
                                    private_remove_tree(m);
                                    Some(keep(m)?)
                                }
                                _ => None,
                            }
                        };
                        self.passes[i] = 0;
                        i += 1;
                        continue;
                    }
                    if k < -1 {
                        // (the private set stands: `until_met()` reaches R only through
                        // `put()` / `call_r()`, which clear it)
                        let b = self.begin_of[i];
                        let v = -i64::from(k) - 2;
                        self.passes[b] += 1;
                        if self.passes[b] % 64 == 0 {
                            // SAFETY: main thread; catches Ctrl-C inside long repeat blocks.
                            unsafe { rapi::protect(|| rapi::R_CheckUserInterrupt()) }?;
                        }
                        // `until` is asked after every pass, the last one too
                        let mut stop = self.passes[b] >= v / 2;
                        if v % 2 == 1
                            && self.until_met(i, &mut cur_st, &mut ctx_st, &mut schema_dirty)?
                        {
                            stop = true;
                        }
                        if !stop {
                            i = b + 1;
                            continue;
                        }
                        // `state$match <- outer_match`
                        if let Some(nm) = self.stash_match[b].take() {
                            self.cur_match = Some(nm);
                            self.stash[b] = None;
                            if find_str(cur_st.get(), b"match")?
                                .is_some_and(|mi| elt(cur_st.get(), mi) != rapi_nil())
                            {
                                cur_st = without(cur_st.get(), b"match")?;
                            }
                        } else {
                            self.cur_match = None;
                            match self.stash[b].take() {
                                Some(m) => {
                                    cur_st =
                                        set_named(cur_st.get(), self.syms.match_ch.get(), m.get())?;
                                }
                                None => {
                                    if find_str(cur_st.get(), b"match")?
                                        .is_some_and(|mi| elt(cur_st.get(), mi) != rapi_nil())
                                    {
                                        cur_st = without(cur_st.get(), b"match")?;
                                    }
                                }
                            }
                        }
                        i += 1;
                        continue;
                    }
                    let t0 = self.timing.then(std::time::Instant::now);
                    if self.native_now(i) {
                        match self.try_native(i, cur_st.get(), &mut ctx_st, &mut schema_dirty)? {
                            StepOutcome::SameState => {
                                if let Some(t0) = t0 {
                                    self.times[i] += t0.elapsed().as_secs_f64() * 1e6;
                                }
                                i += 1;
                                continue;
                            }
                            StepOutcome::NewState(next) => {
                                cur_st = next;
                                if let Some(t0) = t0 {
                                    self.times[i] += t0.elapsed().as_secs_f64() * 1e6;
                                }
                                i += 1;
                                continue;
                            }
                            StepOutcome::Decline => {}
                        }
                        // declined (or R for this schema): the R path, from the
                        // saved `.Random.seed` if the native attempt could draw
                        if let Some(h) = self.materialize_match(cur_st.get(), true)? {
                            cur_st = h;
                        }
                        if ctx_st != cur_st.get() {
                            self.put(cur_st.get())?;
                        }
                        let restore = self.saved;
                        self.stats[3] += 1;
                        cur_st =
                            keep(self.call_state(
                                seg,
                                &[i as i32 + 1, i as i32 + 1, i32::from(restore)],
                            )?)?;
                        ctx_st = cur_st.get();
                        KNOWN_BARE.set(state_is_all_bare(cur_st.get())?);
                        schema_dirty = true;
                        if let Some(t0) = t0 {
                            self.times[i] += t0.elapsed().as_secs_f64() * 1e6;
                        }
                        i += 1;
                        continue;
                    }
                    let mut j = i;
                    while j + 1 < n && self.kinds[j + 1] >= 0 && !self.native_now(j + 1) {
                        j += 1;
                    }
                    if let Some(h) = self.materialize_match(cur_st.get(), true)? {
                        cur_st = h;
                    }
                    if ctx_st != cur_st.get() {
                        self.put(cur_st.get())?;
                    }
                    self.stats[3] += 1;
                    cur_st = keep(self.call_state(seg, &[i as i32 + 1, j as i32 + 1, 0])?)?;
                    ctx_st = cur_st.get();
                    KNOWN_BARE.set(state_is_all_bare(cur_st.get())?);
                    schema_dirty = true;
                    // a run of R steps is booked on its first step
                    if let Some(t0) = t0 {
                        self.times[i] += t0.elapsed().as_secs_f64() * 1e6;
                    }
                    i = j + 1;
                }
                let stop_now = if has_u {
                    let nat =
                        match self.try_tick(2, cur_st.get(), &mut ctx_st, &mut schema_dirty)? {
                            Some(v) if len(v.get()) == 1 => {
                                let x = elt(v.get(), 0);
                                // SAFETY: reading a type tag, then a logical of length 1.
                                if unsafe { rapi::TYPEOF(x) } == rapi::LGLSXP && len(x) == 1 {
                                    // SAFETY: as above.
                                    Some(unsafe { *rapi::LOGICAL_RO(x) } == 1)
                                } else {
                                    None
                                }
                            }
                            _ => None,
                        };
                    match nat {
                        Some(b) => b,
                        None => {
                            if let Some(h) = self.materialize_match(cur_st.get(), false)? {
                                cur_st = h;
                            }
                            if ctx_st != cur_st.get() {
                                self.put(cur_st.get())?;
                                ctx_st = cur_st.get();
                            }
                            let r = call_r(&self.until, &[0])?;
                            let rv = r.get();
                            // SAFETY: reading a type tag, then a logical of length 1.
                            let lgl = unsafe { rapi::TYPEOF(rv) } == rapi::LGLSXP && len(rv) == 1;
                            // SAFETY: as above.
                            lgl && unsafe { *rapi::LOGICAL_RO(rv) } == 1
                        }
                    }
                } else {
                    false
                };
                let next = if !stop_now && t < ticks { t + 1 } else { 0 };
                let keep_now =
                    keep_t.get(t as usize) == Some(&true) || (stop_now && !record_globals);
                if !glog_ok || need[t as usize] {
                    if let Some(h) = self.materialize_match(cur_st.get(), true)? {
                        cur_st = h;
                    }
                    if ctx_st != cur_st.get() {
                        self.put(cur_st.get())?;
                    }
                    cur_st = keep(self.call_state(tick, &[t, next])?)?;
                    ctx_st = cur_st.get();
                    KNOWN_BARE.set(state_is_all_bare(cur_st.get())?);
                    schema_dirty = true;
                    self.log_groups(keep_now, &slog, t, cur_st.get())?;
                    if stop_now {
                        break;
                    }
                    continue;
                }
                // measures and checks natively; anything else (a decline,
                // a check that is not TRUE) closes the tick through R, which
                // computes them itself and raises what it raises
                let mvals = if has_m {
                    self.try_tick(0, cur_st.get(), &mut ctx_st, &mut schema_dirty)?
                } else {
                    None
                };
                let mut native = !has_m || mvals.is_some();
                if native && has_c {
                    native = match self.try_tick(1, cur_st.get(), &mut ctx_st, &mut schema_dirty)? {
                        Some(c) => (0..len(c.get())).all(|i| {
                            let v = elt(c.get(), i);
                            // SAFETY: reading a type tag, then a logical of length 1.
                            let lgl = unsafe { rapi::TYPEOF(v) } == rapi::LGLSXP;
                            // SAFETY: a logical vector of length 1.
                            lgl && len(v) == 1 && unsafe { *rapi::LOGICAL_RO(v) } == 1
                        }),
                        None => false,
                    };
                }
                if !native {
                    if let Some(h) = self.materialize_match(cur_st.get(), true)? {
                        cur_st = h;
                    }
                    if ctx_st != cur_st.get() {
                        self.put(cur_st.get())?;
                    }
                    cur_st = keep(self.call_state(tick, &[t, next])?)?;
                    ctx_st = cur_st.get();
                    KNOWN_BARE.set(state_is_all_bare(cur_st.get())?);
                    schema_dirty = true;
                    self.log_groups(keep_now, &slog, t, cur_st.get())?;
                    if stop_now {
                        break;
                    }
                    continue;
                }
                if r_close {
                    if let Some(h) = self.materialize_match(cur_st.get(), false)? {
                        cur_st = h;
                    }
                    if ctx_st != cur_st.get() {
                        self.put(cur_st.get())?;
                        ctx_st = cur_st.get();
                    }
                    call_r(&self.tick, &[-t, 0])?;
                }
                let st = cur_st.get();
                self.log_groups(keep_now, &slog, t, st)?;
                if let Some(m) = &mvals {
                    // SAFETY: main thread; `mlog` is the run's own log list (no
                    // other R value aliases it), `t <= ticks` is in range, `m` is
                    // kept.
                    unsafe { rapi::SET_VECTOR_ELT(mlog.0, t as isize, m.get()) };
                }
                // `global_log[[t + 1]]`'s globals, then `st$match <- NULL;
                // st$tick <- next` (as the R callback does)
                let gl = find_str(st, b"globals")?.map_or_else(rapi_nil, |i| elt(st, i));
                // SAFETY: main thread; `glog` is the run's own log list (no other R
                // value aliases it), `t <= ticks` is in range, `gl` is protected
                // by the state.
                unsafe { rapi::SET_VECTOR_ELT(glog.0, t as isize, gl) };
                self.cur_match = None;
                if stop_now {
                    break;
                }
                if next > 0 {
                    let has_r_match =
                        find_str(st, b"match")?.is_some_and(|mi| elt(st, mi) != rapi_nil());
                    let s1 = if has_r_match {
                        Some(without(st, b"match")?)
                    } else {
                        None
                    };
                    let base = s1.as_ref().map_or(st, |h| h.get());
                    let tick_idx = find(names_of(base)?, tick_ch);
                    cur_st = set_tick(base, tick_idx, next)?;
                }
            }
            if ctx_st != cur_st.get() {
                self.put(cur_st.get())?;
            }
            Ok(Sexp(cur_st.get()))
        })
    }

    /// Microseconds spent per step (a run of R steps booked on its first).
    fn times(&self) -> savvy::Result<Sexp> {
        run(|| savvy::OwnedRealSexp::try_from_slice(&self.times).map(Into::into))
    }

    /// Native steps run, declined, compiled, and R callbacks for steps.
    fn stats(&self) -> savvy::Result<Sexp> {
        run(|| savvy::OwnedIntegerSexp::try_from_slice(self.stats).map(Into::into))
    }
}
