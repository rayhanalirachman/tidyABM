//! The Rust-driven run: `RunLoop` owns the run's `state` (the R engine's own state
//! list) and drives the tick loop, running native steps here and every other step
//! through one R callback. Steps are transactional and decline to R (dev/adr/0001);
//! writes go in place only to vectors no R code can see (dev/adr/0003).

use crate::expr::{self, RxProgram};
use crate::rapi::{self, INTSXP, STRSXP, VECSXP};
use crate::store::{self, build, keep, List, H};
use crate::{reduce, run, typed_error};
use savvy::ffi::SEXP;
use savvy::{savvy, savvy_init, IntegerSexp, LogicalSexp, NullSexp, OwnedListSexp, Sexp};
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
use rules::{
    exec_by, exec_global, exec_global_bool, exec_global_by, exec_rules, na_like, one_per_group,
    put_at,
};
use seq::exec_seq;
use tell_link::{exec_draw, exec_link, exec_pairs, exec_tell};

/// Build the R call `fun(ints...)` and evaluate it in `R_GlobalEnv`.
///
/// # Safety
///
/// Must be called inside a `protect` / `build` boundary on the main thread with
/// `fun` protected by the caller.
unsafe fn eval_r_raw(fun: SEXP, p: *const i32, n: usize) -> SEXP {
    let mut args = rapi::R_NilValue;
    for k in (0..n).rev() {
        let v = rapi::Rf_protect(rapi::Rf_ScalarInteger(*p.add(k)));
        args = rapi::Rf_protect(rapi::Rf_cons(v, args));
    }
    let call = rapi::Rf_protect(rapi::Rf_lcons(fun, args));
    let res = rapi::Rf_eval(call, rapi::R_GlobalEnv);
    rapi::Rf_unprotect(2 * n as i32 + 1);
    res
}

/// `f(ints...)` evaluated in R.
///
/// # Safety
///
/// Main thread; `fun` is kept by the caller. The value is returned unprotected:
/// the caller keeps it at once, or it is already bound in the loop's context
/// environment (the state callbacks bind what they return).
unsafe fn eval_r(fun: SEXP, ints: &[i32]) -> savvy::Result<SEXP> {
    private_clear();
    crate::rng::mark_r_seed_dirty();
    let (p, n) = (ints.as_ptr(), ints.len());
    // SAFETY: caller's contract; every object allocated in `eval_r_raw` is protected
    // until evaluation returns; `p` points at `n` ints alive for this call.
    unsafe { rapi::protect_value(rapi::R_NilValue, move || eval_r_raw(fun, p, n)) }
}

/// `f(ints...)` evaluated in R, its value kept.
fn call_r(f: &H, ints: &[i32]) -> savvy::Result<H> {
    private_clear();
    crate::rng::mark_r_seed_dirty();
    let fun = f.get();
    let ints = ints.to_vec();
    let (p, n) = (ints.as_ptr(), ints.len());
    // SAFETY: main thread; `fun` kept; the value is kept inside the same protected
    // call (`build`), before anything else allocates.
    unsafe { build(move || eval_r_raw(fun, p, n)) }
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

/// Hashes an address, an id or a pair of ids with a multiply or two (asked on every
/// column write or by every agent; SipHash's DoS resistance buys nothing here).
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
    fn write_u64(&mut self, x: u64) {
        self.0 = x.wrapping_mul(0x9E37_79B9_7F4A_7C15);
    }
    fn write_i32(&mut self, x: i32) {
        self.0 = (self.0.rotate_left(32) ^ u64::from(x as u32)).wrapping_mul(0x9E37_79B9_7F4A_7C15);
    }
    fn finish(&self) -> u64 {
        // the high bits are the well mixed ones; hashbrown reads both ends
        self.0 ^ (self.0 >> 32)
    }
}
type PtrSet = FastSet<usize>;
type FastSet<T> = HashSet<T, std::hash::BuildHasherDefault<PtrHasher>>;
type FastMap<K, V> = std::collections::HashMap<K, V, std::hash::BuildHasherDefault<PtrHasher>>;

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
        tidyabm_core::segment::forget_groups();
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

/// Scatter `src` into `dst` (length `n`) over `active_rows`, `mask`, or `0..n`,
/// applying `cvt`. When `bulk_copy` is true and `S` == `D` (full-length non-aliasing),
/// uses `copy_nonoverlapping`.
///
/// # Safety
///
/// `dst` must point to `n` writable elements of `D`, indices in `active_rows` < `n`,
/// `mask` length == `n`, and `src.len()` is `1` or matches the target count.
unsafe fn scatter_in_place<S: Copy, D: Copy>(
    dst: *mut D,
    src: &[S],
    active_rows: Option<&[usize]>,
    mask: Option<&[bool]>,
    n: usize,
    mut cvt: impl FnMut(S) -> D,
    same_type: bool,
) {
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
    } else if same_type {
        let sp = src.as_ptr() as *const D;
        if sp != dst {
            std::ptr::copy_nonoverlapping(sp, dst, n);
        }
    } else {
        for (i, &x) in src.iter().enumerate() {
            *dst.add(i) = cvt(x);
        }
    }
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
            // SAFETY: `c` is private `REALSXP` of length `n`; indices verified `< n`.
            unsafe {
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut f64;
                scatter_in_place(dst, src, active_rows, mask, n, |x| x, true);
            }
        }
        (rapi::REALSXP, Vals::Int(src) | Vals::Lgl(src)) => {
            // SAFETY: reading `R_NaReal`; `c` is private `REALSXP` of length `n`.
            unsafe {
                let na_real = rapi::R_NaReal;
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut f64;
                let cvt = |x: i32| if x == NA_INT { na_real } else { f64::from(x) };
                scatter_in_place(dst, src, active_rows, mask, n, cvt, false);
            }
        }
        (INTSXP | rapi::LGLSXP, Vals::Int(src) | Vals::Lgl(src)) => {
            // SAFETY: `c` is private `INTSXP`/`LGLSXP` of length `n`.
            unsafe {
                let dst = rapi::DATAPTR_OR_NULL(c) as *mut i32;
                scatter_in_place(dst, src, active_rows, mask, n, |x| x, true);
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
    at_sym: H,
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
            at_sym: mk_sym(c"at")?,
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

/// Push atomic elements of list `x` into `out`. Returns `false` if `x` is not a
/// `VECSXP` or (`strict`) contains a non-atomic element.
fn collect_atomic_elts(x: SEXP, strict: bool, out: &mut Vec<SEXP>) -> bool {
    // SAFETY: reading type tags of protected list and its elements.
    if unsafe { rapi::TYPEOF(x) } != VECSXP {
        return false;
    }
    for j in 0..len(x) {
        let v = elt(x, j);
        if is_atomic_sexp(unsafe { rapi::TYPEOF(v) }) {
            out.push(v);
        } else if strict {
            return false;
        }
    }
    true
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
            if !collect_atomic_elts(elt(gs, k), true, &mut check) {
                return Ok(false);
            }
        }
    }
    for fname in [b"globals".as_slice(), b"edges", b"space_edges"] {
        if let Some(i) = find_str(st, fname)? {
            let v = elt(st, i);
            if v != rapi_nil() && !collect_atomic_elts(v, false, &mut check) {
                return Ok(false);
            }
        }
    }
    if let Some(ri) = find_str(st, b"relations")? {
        let rels = elt(st, ri);
        if rels != rapi_nil() {
            if unsafe { rapi::TYPEOF(rels) } != VECSXP {
                return Ok(false);
            }
            for k in 0..len(rels) {
                if let Some(ei) = find_str(elt(rels, k), b"edges")? {
                    if !collect_atomic_elts(elt(elt(rels, k), ei), false, &mut check) {
                        return Ok(false);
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

/// Replace element `i` of list `x` with `v` (in place if `x` is private).
fn replace_elt(x: SEXP, i: usize, v: SEXP) -> savvy::Result<H> {
    // SAFETY: reading static `R_BlankString`.
    with_elt(x, i, v, unsafe { rapi::R_BlankString })
}

/// `x[[nm]] <- v` on a shallow copy: replaced when the name is there, else
/// appended.
fn set_named(x: SEXP, nm: SEXP, v: SEXP) -> savvy::Result<H> {
    let i = find(names_of(x)?, nm).unwrap_or(len(x));
    with_elt(x, i, v, nm)
}

/// Row count of each group in `groups`.
fn group_sizes(groups: SEXP) -> Vec<usize> {
    (0..len(groups))
        .map(|k| rows(elt(groups, k)).unwrap_or(0))
        .collect()
}

/// Find relation `rel_name` in `rels_ov` (or `st$relations`) and return its `edges` frame.
fn find_relation_edges(
    st: SEXP,
    rels_ov: Option<SEXP>,
    rel_name: SEXP,
) -> savvy::Result<Option<SEXP>> {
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
    let Some(rk) = find(names_of(rels_s)?, rel_name) else {
        return Ok(None);
    };
    let rel = elt(rels_s, rk);
    let Some(ei) = find_str(rel, b"edges")? else {
        return Ok(None);
    };
    Ok(Some(elt(rel, ei)))
}

/// Read the integer `(from, to)` columns of an edge frame `edges`.
fn read_edge_from_to<'a>(edges: SEXP) -> savvy::Result<Option<(&'a [i32], &'a [i32])>> {
    let (Some(fi), Some(ti)) = (find_str(edges, b"from")?, find_str(edges, b"to")?) else {
        return Ok(None);
    };
    let (Some(ef), Some(et)) = (
        store::numbers_of::<i32>(elt(edges, fi), INTSXP)?,
        store::numbers_of::<i32>(elt(edges, ti), INTSXP)?,
    ) else {
        return Ok(None);
    };
    Ok(Some((ef, et)))
}

/// Gather elements of `val` at `rows` (`NO_ROW` -> typed `NA`).
fn gather_vals_or_na(val: &Vals<'_>, rows: &[u32]) -> Vals<'static> {
    use std::borrow::Cow;
    use tidyabm_core::sample::NA_INT;
    fn gather<T: Copy>(x: &[T], rows: &[u32], na: T) -> Vec<T> {
        rows.iter()
            .map(|&r| if r == NO_ROW { na } else { x[r as usize] })
            .collect()
    }
    // SAFETY: reading statics of R's.
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    match val {
        Vals::Dbl(x) => Vals::Dbl(Cow::Owned(gather(x, rows, na_real))),
        Vals::Int(x) => Vals::Int(Cow::Owned(gather(x, rows, NA_INT))),
        Vals::Lgl(x) => Vals::Lgl(Cow::Owned(gather(x, rows, NA_INT))),
        Vals::Str(x) => Vals::Str(Cow::Owned(gather(x, rows, na_str))),
    }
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

fn push_names(x: SEXP, out: &mut Vec<usize>) -> savvy::Result<()> {
    let nms = names_of(x)?;
    out.push(nms.len());
    out.extend(nms.iter().map(|&c| c as usize));
    Ok(())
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
    push_names(globals, out)?;
    for k in 0..ng {
        let v = elt(globals, k);
        // SAFETY: reading a type tag of a protected global element.
        let t = unsafe { rapi::TYPEOF(v) };
        out.push(
            if matches!(t, rapi::CLOSXP | rapi::BUILTINSXP | rapi::SPECIALSXP) {
                v as usize
            } else {
                0
            },
        );
    }

    let groups = elt(st, gi);
    let ngrp = len(groups);
    out.push(ngrp);
    push_names(groups, out)?;
    for k in 0..ngrp {
        let g = elt(groups, k);
        let nc = len(g);
        out.push(nc);
        push_names(g, out)?;
        for j in 0..nc {
            // SAFETY: reading a type tag of a protected column vector.
            out.push(unsafe { rapi::TYPEOF(elt(g, j)) } as usize);
        }
    }

    let lat = find_str(st, b"lattice")?.map_or_else(rapi_nil, |i| elt(st, i));
    out.push(if lat == rapi_nil() { 0 } else { lat as usize });

    let sp = find_str(st, b"space")?.map_or_else(rapi_nil, |i| elt(st, i));
    if sp == rapi_nil() {
        out.push(0);
    } else {
        out.push(1);
        let push_str1 = |x: SEXP, nm: &[u8], out: &mut Vec<usize>| -> savvy::Result<()> {
            let v = find_str(x, nm)?.map(|i| elt(x, i));
            // SAFETY: reading type tag of protected SEXP.
            out.push(match v {
                Some(s) if unsafe { rapi::TYPEOF(s) } == STRSXP && len(s) == 1 => {
                    store::chars_of(s)?[0] as usize
                }
                _ => 0,
            });
            Ok(())
        };
        push_str1(sp, b"type", out)?;
        if let Some(di) = find_str(sp, b"dims")? {
            let dv = elt(sp, di);
            // SAFETY: reading a type tag.
            let dt = unsafe { rapi::TYPEOF(dv) };
            out.push(dt as usize);
            if dt == rapi::REALSXP {
                if let Some(sl) = store::numbers_of::<f64>(dv, rapi::REALSXP)? {
                    out.push(sl.len());
                    out.extend(sl.iter().map(|x| x.to_bits() as usize));
                }
            } else if dt == INTSXP {
                if let Some(sl) = store::numbers_of::<i32>(dv, INTSXP)? {
                    out.push(sl.len());
                    out.extend(sl.iter().map(|&x| x as isize as usize));
                }
            }
        } else {
            out.push(0);
        }
        if let Some(tri) = find_str(sp, b"torus")? {
            let tv = elt(sp, tri);
            if let Some(sl) = store::numbers_of::<i32>(tv, rapi::LGLSXP)? {
                out.push(sl.len());
                out.extend(sl.iter().map(|&x| x as isize as usize));
            } else {
                out.push(0);
            }
        } else {
            out.push(0);
        }
        push_str1(sp, b"on", out)?;
    }

    for field_name in [b"edges".as_slice(), b"space_edges".as_slice()] {
        let ev = find_str(st, field_name)?.map_or_else(rapi_nil, |i| elt(st, i));
        if ev == rapi_nil() {
            out.push(0);
        } else {
            out.push(1);
            push_names(ev, out)?;
        }
    }
    let stale = find_str(st, b"stale_draws")?.is_some_and(|i| elt(st, i) != rapi_nil());
    out.push(usize::from(stale));

    if let Some(ri) = find_str(st, b"relations")? {
        let rels = elt(st, ri);
        if rels != rapi_nil() {
            let nr = len(rels);
            out.push(nr);
            push_names(rels, out)?;
            for k in 0..nr {
                if let Some(ei) = find_str(elt(rels, k), b"edges")? {
                    push_names(elt(elt(rels, k), ei), out)?;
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
    /// per rule in `order` (or of the global step): how the loop evaluates it in R
    direct: Vec<Option<Direct>>,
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

/// A rule R evaluates, called straight from the loop (`rl_direct_rule()`).
struct Direct {
    expr: SEXP,
    /// the enclosure of the scope made for each evaluation
    env: SEXP,
    /// names and symbols of the columns and of the globals the rule reads
    cols: Vec<(SEXP, SEXP)>,
    globs: Vec<(SEXP, SEXP)>,
    /// the symbol `n` and what makes the function bound to it
    n: Option<(SEXP, SEXP)>,
    /// the symbol `.tick`
    tick: Option<SEXP>,
    fix: SEXP,
    fix_global: SEXP,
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
    /// a call giving the same list, its environment, and whether `scope_fn()` has run well
    scope_call: Option<(SEXP, SEXP)>,
    scope_found: Cell<bool>,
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

/// The conditions of an `among` that narrow the candidates before it is evaluated; the
/// numbers are rules of the pair program.
struct AmongIx {
    /// `<col> == <value of the chooser>`
    eq: Option<(SEXP, usize)>,
    /// comparisons of one column with values of the chooser: 1 `<`, 2 `<=`, 3 `>`, 4 `>=`,
    /// 5 `abs(<col> - a) < b`, 6 `<=`; the rules of `a` and `b`
    col: Option<SEXP>,
    ops: Vec<(i32, usize, usize)>,
    /// the conditions on the candidate alone
    mask: Option<usize>,
    /// whether `among` has other conditions
    rest: bool,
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
    /// `pair = "one_of"` whose `among` compares the pair: what narrows the candidates
    among_ix: Option<AmongIx>,
    /// `cost =` as a distance: each column and whether squared, and a root over the sum
    cost_terms: Option<(Vec<(SEXP, bool)>, bool)>,
    /// the pair program's rule giving a `weight =`
    pair_weight: Option<usize>,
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
    /// No `.resolve` was given and R has not yet warned that messages were lost
    pub ask: Cell<bool>,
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
    /// `within = <cand> == own_<focal> [& ...]`: the two key columns
    key: Option<(SEXP, SEXP)>,
    /// `within = <col> <op> own_<col> [& ...]`: 1 `<`, 2 `<=`, 3 `>`, 4 `>=`
    side: Option<(SEXP, i32)>,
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

fn r_flag(v: SEXP) -> bool {
    // SAFETY: reading type tag, length, and element 0 of protected SEXP.
    unsafe { rapi::TYPEOF(v) == rapi::LGLSXP && len(v) == 1 && *rapi::LOGICAL_RO(v) == 1 }
}

fn opt_flag(x: SEXP, nm: &[u8]) -> savvy::Result<bool> {
    Ok(find_str(x, nm)?.is_some_and(|i| r_flag(elt(x, i))))
}

fn req_flag(x: SEXP, nm: &[u8]) -> savvy::Result<bool> {
    Ok(r_flag(field(x, nm)?))
}

fn req_lgl_vec(x: SEXP, nm: &[u8], what: &str) -> savvy::Result<Vec<bool>> {
    let v = field(x, nm)?;
    let sl = store::numbers_of::<i32>(v, rapi::LGLSXP)?.ok_or_else(|| bad(what))?;
    Ok(sl.iter().map(|&b| b == 1).collect())
}

fn opt_lgl_vec(x: SEXP, nm: &[u8]) -> savvy::Result<Vec<bool>> {
    Ok(match find_str(x, nm)? {
        Some(i) => store::numbers_of::<i32>(elt(x, i), rapi::LGLSXP)?
            .map(|sl| sl.iter().map(|&b| b == 1).collect())
            .unwrap_or_default(),
        None => Vec::new(),
    })
}

fn req_int1(x: SEXP, nm: &[u8], what: &str) -> savvy::Result<i32> {
    store::numbers_of::<i32>(field(x, nm)?, INTSXP)?
        .and_then(|v| v.first().copied())
        .ok_or_else(|| bad(what))
}

fn opt_int1(x: SEXP, nm: &[u8], default: i32, what: &str) -> savvy::Result<i32> {
    match find_str(x, nm)? {
        Some(i) => store::numbers_of::<i32>(elt(x, i), INTSXP)?
            .and_then(|v| v.first().copied())
            .ok_or_else(|| bad(what)),
        None => Ok(default),
    }
}

fn req_char1(x: SEXP, nm: &[u8], what: &str) -> savvy::Result<SEXP> {
    chars(field(x, nm)?)?
        .first()
        .copied()
        .ok_or_else(|| bad(what))
}

fn opt_char1(x: SEXP, nm: &[u8]) -> savvy::Result<Option<SEXP>> {
    Ok(match find_str(x, nm)? {
        Some(i) => chars(elt(x, i))?
            .first()
            .copied()
            .filter(|&c| !bytes(c).is_empty()),
        None => None,
    })
}

fn opt_char_or_nil(x: SEXP, nm: &[u8], what: &str) -> savvy::Result<SEXP> {
    match find_str(x, nm)? {
        Some(i) => chars(elt(x, i))?.first().copied().ok_or_else(|| bad(what)),
        None => Ok(rapi_nil()),
    }
}

fn opt_dims_torus(x: SEXP) -> savvy::Result<(Vec<f64>, Vec<bool>)> {
    let dims = match find_str(x, b"dims")? {
        Some(i) => store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)?
            .unwrap_or(&[])
            .to_vec(),
        None => Vec::new(),
    };
    Ok((dims, opt_lgl_vec(x, b"torus")?))
}

fn opt_rels(x: SEXP, nm: &[u8]) -> savvy::Result<Vec<SeqRel>> {
    match find_str(x, nm)? {
        Some(i) => parse_rels(elt(x, i)),
        None => Ok(Vec::new()),
    }
}

fn parse_nb(nb: SEXP) -> savvy::Result<NbPlan> {
    let mean = req_lgl_vec(nb, b"mean", "nb mean")?;
    let k = mean.len();
    let cl = field(nb, b"cols")?;
    let cols = (0..len(cl)).map(|j| elt(cl, j)).collect();
    let n = req_int1(nb, b"n", "nb n")?;
    let anyall = match find_str(nb, b"anyall")? {
        Some(i) => store::numbers_of::<i32>(elt(nb, i), INTSXP)?
            .unwrap_or(&[])
            .to_vec(),
        None => vec![0; k],
    };
    let narm = match find_str(nb, b"narm")? {
        Some(_) => req_lgl_vec(nb, b"narm", "nb narm")?,
        None => vec![false; k],
    };
    if anyall.len() != k || narm.len() != k {
        return Err(bad("nb any/all"));
    }
    let plan = NbPlan {
        anyall,
        narm,
        mean,
        targets: chars(field(nb, b"targets")?)?,
        cols,
        cnt: field(nb, b"cnt")?,
        cache: field(nb, b"cache")?,
        cache_name: req_char1(nb, b"cache_name", "nb cache name")?,
        efield: opt_char_or_nil(nb, b"efield", "nb efield")?,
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
    if r == rapi_nil() {
        return Ok(Vec::new());
    }
    let rnames = chars(field(r, b"names")?)?;
    let rrel = chars(field(r, b"rel")?)?;
    let rcol = chars(field(r, b"col")?)?;
    let rback = req_lgl_vec(r, b"back", "rel spec")?;
    if rback.len() != rnames.len() || rrel.len() != rnames.len() || rcol.len() != rnames.len() {
        return Err(bad("rel spec"));
    }
    Ok((0..rnames.len())
        .map(|j| SeqRel {
            name: rnames[j],
            rel: rrel[j],
            col: rcol[j],
            back: rback[j],
        })
        .collect())
}

/// Decode `prep`'s descriptor: `list(kind, scope_match, groups = list(list(name,
/// prog, cols, globs, targets), ...))`, `prog` an `RxProgram`'s external pointer.
fn parse_plan(desc: H) -> savvy::Result<Plan> {
    let d = desc.get();
    let kind = req_int1(d, b"kind", "kind")?;
    let scope_match = req_flag(d, b"scope_match")?;
    let has_when = opt_flag(d, b"has_when")?;
    let gs = field(d, b"groups")?;
    let mut groups = Vec::with_capacity(len(gs));
    let mut draws = false;
    for k in 0..len(gs) {
        let g = elt(gs, k);
        let ptr = field(g, b"prog")?;
        // SAFETY: an external pointer made by savvy for an `RxProgram`, kept alive
        // by the descriptor (and `R/rust-expr.R`'s memo); `NULL` means no program.
        let prog = if ptr == rapi_nil() {
            std::ptr::null()
        } else {
            unsafe { savvy::get_external_pointer_addr(ptr) }? as *const RxProgram
        };
        if !prog.is_null() {
            // SAFETY: as above; the program is not mutated while borrowed.
            draws |= unsafe { &*prog }.draws_any();
        }
        let scope = store::numbers_of::<i32>(field(g, b"scope")?, INTSXP)?
            .unwrap_or(&[])
            .iter()
            .map(|&k| usize::try_from(k).map_err(|_| bad("scope index")))
            .collect::<savvy::Result<Vec<_>>>()?;
        let ints = |nm: &[u8]| -> savvy::Result<Vec<i32>> {
            Ok(match find_str(g, nm)? {
                Some(i) => store::numbers_of::<i32>(elt(g, i), INTSXP)?
                    .unwrap_or(&[])
                    .to_vec(),
                None => Vec::new(),
            })
        };
        let opt_chars = |nm: &[u8]| -> savvy::Result<Vec<SEXP>> {
            match find_str(g, nm)? {
                Some(i) => chars(elt(g, i)),
                None => Ok(Vec::new()),
            }
        };
        let part = match opt_char1(g, b"part")?.map(bytes) {
            Some(b"times") => 1,
            Some(b"cost") => 2,
            Some(b"inherit") => 3,
            Some(b"order") => 4,
            Some(b"when") if kind != 9 => 5,
            Some(b"range") | Some(b"rng_unif") => 6,
            _ => 0,
        };
        groups.push(GroupPlan {
            wslot: ints(b"wslot")?,
            when_partner: opt_flag(g, b"when_partner")?,
            part,
            rew: opt_lgl_vec(g, b"rew")?,
            mcols: opt_chars(b"mcols")?,
            order: ints(b"order")?,
            ridx: ints(b"ridx")?,
            boxed: ints(b"boxed")?,
            all_targets: opt_chars(b"all_targets")?,
            direct: match find_str(g, b"direct")?.map(|i| elt(g, i)) {
                Some(l) if l != rapi_nil() => (0..len(l))
                    .map(|i| parse_direct(elt(l, i)))
                    .collect::<savvy::Result<_>>()?,
                _ => Vec::new(),
            },
            name: req_char1(g, b"name", "name")?,
            prog,
            cols: chars(field(g, b"cols")?)?,
            globs: chars(field(g, b"globs")?)?,
            targets: chars(field(g, b"targets")?)?,
            scope,
            ew: req_flag(g, b"ew")?,
        });
    }
    let scope_fn = find_str(d, b"scope_fn")?.map(|i| elt(d, i));
    let scope_call = match (find_str(d, b"scope_call")?, find_str(d, b"scope_env")?) {
        (Some(c), Some(e)) => Some((elt(d, c), elt(d, e))),
        _ => None,
    };
    let mixed = match find_str(d, b"rule_fn")? {
        Some(i) => Some(Mixed {
            rule_fn: elt(d, i),
            rng_save: field(d, b"rng_save")?,
            rng_restore: field(d, b"rng_restore")?,
        }),
        None => None,
    };
    let nb_default = find_str(d, b"nb_default")?
        .map(|i| elt(d, i))
        .filter(|&v| v != rapi_nil());
    // an R-evaluated rule may draw
    let draws = draws || mixed.is_some();
    let mut plan = Plan {
        pairs: None,
        link: None,
        rules_rels: Vec::new(),
        nbv: None,
        draw: None,
        cross: None,
        count: None,
        attach: None,
        gby: None,
        seq: None,
        tell: None,
        mv: None,
        mixed,
        nb1: None,
        nbw: None,
        mt: None,
        death: None,
        birth: None,
        birth_group: None,
        birth_wired: None,
        by: None,
        global: kind == 2,
        nb: None,
        nb_default,
        scope_match,
        has_when,
        draws,
        groups,
        scope_fn,
        scope_call,
        scope_found: Cell::new(false),
        _desc: desc,
    };
    match kind {
        1 => plan.rules_rels = opt_rels(d, b"rel")?,
        3 => plan.nb = Some(parse_nb(field(d, b"nb")?)?),
        4 => plan.by = Some(req_char1(d, b"by", "by")?),
        5 => {
            let x = field(d, b"nb1")?;
            let cand = req_char1(x, b"cand", "nb1")?;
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
            let counts = req_lgl_vec(x, b"counts", "nb1 logical")?;
            if counts.len() != fns.len() {
                return Err(bad("nb1 rules"));
            }
            plan.nb1 = Some(Nb1Plan {
                focal: req_char1(x, b"focal", "nb1")?,
                cand,
                cand_is_id: bytes(cand) == b".id",
                rest: req_lgl_vec(x, b"rest", "nb1 logical")?
                    .first()
                    .copied()
                    .unwrap_or(false),
                fns,
                counts,
            });
        }
        6 => {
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
            plan.nbw = Some(NbwPlan {
                on: req_char1(x, b"on", "nbw on")?,
                dir: field(x, b"dir")?,
                lattice: field(x, b"lattice")?,
                fns,
            });
        }
        7 => {
            let x = field(d, b"mt")?;
            let size_n = req_int1(x, b"size", "match int")?;
            let (dims, torus) = opt_dims_torus(x)?;
            let among_rel = opt_char1(x, b"among_rel")?
                .map(|rn| Ok::<_, savvy::Error>((rn, opt_flag(x, b"among_back")?)))
                .transpose()?;
            let active_groups = if opt_flag(x, b"prune_groups")? {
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
                                let kind =
                                    u8::try_from(ks[idx]).map_err(|_| bad("two_group kind"))?;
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
            let among_ix = match find_str(x, b"among_ix")? {
                Some(i) if elt(x, i) != rapi_nil() => {
                    let a = elt(x, i);
                    let rule = |v: i32| usize::try_from(v).map_err(|_| bad("among_ix rule"));
                    let ints = |nm: &[u8]| -> savvy::Result<Vec<i32>> {
                        Ok(store::numbers_of::<i32>(field(a, nm)?, INTSXP)?
                            .ok_or_else(|| bad("among_ix ints"))?
                            .to_vec())
                    };
                    let (op, r1, r2) = (ints(b"op")?, ints(b"r1")?, ints(b"r2")?);
                    if r1.len() != op.len() || r2.len() != op.len() {
                        return Err(bad("among_ix ops"));
                    }
                    let eq_col = opt_char1(a, b"eq_col")?;
                    let eq_rule = ints(b"eq_rule")?;
                    Some(AmongIx {
                        eq: match (eq_col, eq_rule.first()) {
                            (Some(c), Some(&k)) => Some((c, rule(k)?)),
                            _ => None,
                        },
                        col: opt_char1(a, b"col")?,
                        ops: (0..op.len())
                            .map(|k| Ok((op[k], rule(r1[k])?, rule(r2[k])?)))
                            .collect::<savvy::Result<_>>()?,
                        mask: ints(b"mask")?.first().map(|&k| rule(k)).transpose()?,
                        rest: opt_flag(a, b"rest")?,
                    })
                }
                _ => None,
            };
            let pair_weight = match find_str(x, b"pair_weight")? {
                Some(i) => store::numbers_of::<i32>(elt(x, i), INTSXP)?
                    .and_then(|v| v.first().copied())
                    .map(|k| usize::try_from(k).map_err(|_| bad("pair_weight")))
                    .transpose()?,
                None => None,
            };
            let cost_terms = match find_str(x, b"cost_terms")? {
                Some(i) if elt(x, i) != rapi_nil() => {
                    let c = elt(x, i);
                    let sq = store::numbers_of::<i32>(field(c, b"sq")?, rapi::LGLSXP)?
                        .ok_or_else(|| bad("cost_terms sq"))?;
                    let cols = chars(field(c, b"cols")?)?;
                    if sq.len() != cols.len() {
                        return Err(bad("cost_terms"));
                    }
                    Some((
                        cols.into_iter().zip(sq.iter().map(|&s| s == 1)).collect(),
                        opt_flag(c, b"root")?,
                    ))
                }
                _ => None,
            };
            let mp = MatchPlan {
                cost_terms,
                pair: req_int1(x, b"pair", "match int")?,
                size_n: usize::try_from(size_n).map_err(|_| bad("match size"))?,
                by: chars(field(x, b"by")?)?,
                dot_by: chars(field(x, b"dot_by")?)?.first().copied(),
                eligible: req_flag(x, b"eligible")?,
                among: req_flag(x, b"among")?,
                among_dist: opt_flag(x, b"among_dist")?,
                among_dist_strict: opt_flag(x, b"among_dist_strict")?,
                among_dist_only: opt_flag(x, b"among_dist_only")?,
                among_ix,
                pair_weight,
                roles: chars(field(x, b"roles")?)?,
                among_rel,
                cost_rels: opt_rels(x, b"cost_rel")?,
                cost_ew: opt_flag(x, b"cost_ew")?,
                has_weight: opt_flag(x, b"has_weight")?,
                use_torus: opt_flag(x, b"use_torus")?,
                dims,
                torus,
                active_groups,
                two_group,
            };
            // a drawing match (non-nearest, or nearest with drawing cost) needs RNG save
            plan.draws |= mp.pair != 5;
            plan.mt = Some(mp);
        }
        8 => {
            let x = field(d, b"death")?;
            plan.death = Some((req_flag(x, b"prune")?, opt_char1(x, b"wired")?));
        }
        9 => {
            let x = field(d, b"birth")?;
            let ptr = field(x, b"round")?;
            // SAFETY: an external pointer made by savvy for an `RxProgram`, kept by descriptor.
            plan.birth =
                Some(unsafe { savvy::get_external_pointer_addr(ptr) }? as *const RxProgram);
            plan.attach = match req_int1(x, b"attach", "birth attach")? {
                0 => None,
                m => Some((
                    m as u8,
                    usize::try_from(req_int1(x, b"links", "birth attach")?)
                        .map_err(|_| bad("links"))?,
                )),
            };
            plan.count = store::numbers_of::<i32>(field(x, b"count")?, INTSXP)?
                .and_then(|v| v.first().copied())
                .and_then(|c| usize::try_from(c).ok());
            plan.birth_group = opt_char1(x, b"group")?;
            plan.birth_wired = opt_char1(x, b"wired")?;
            // attaching newborns draws, and so does drawing templates or statically-false rng_unif burn
            plan.draws |= plan.attach.is_some()
                || plan.count.is_some()
                || plan.groups.iter().any(|g| g.part == 6);
        }
        10 => {
            let x = field(d, b"mv")?;
            let mode = u8::try_from(opt_int1(x, b"mode", 0, "move mode")?)
                .map_err(|_| bad("move mode"))?;
            let range = usize::try_from(opt_int1(x, b"range", 1, "move range")?)
                .ok()
                .filter(|&r| r >= 1)
                .ok_or_else(|| bad("move range"))?;
            let (dims, torus) = opt_dims_torus(x)?;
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
                        if s.contains(&tidyabm_core::sample::NA_INT)
                            || u32::try_from(idx.len() + s.len()).is_err()
                        {
                            ok = false;
                            break;
                        }
                        idx.extend_from_slice(s);
                        off.push(idx.len() as u32);
                    } else {
                        ok = false;
                        break;
                    }
                }
                ok.then_some((off, idx))
            } else {
                None
            };
            plan.draws |= !matches!(mode, 1 | 5 | 6);
            plan.mv = Some(MovePlan {
                mode,
                who: chars(field(x, b"who")?)?,
                avoid: opt_flag(x, b"avoid")?,
                lattice: field(x, b"lattice")?,
                nb,
                nb_csr,
                x: field(x, b"x")?,
                y: find_str(x, b"y")?.map_or_else(rapi_nil, |i| elt(x, i)),
                ncell: req_int1(x, b"ncell", "move ncell")?,
                dir: find_str(x, b"dir")?.map_or_else(rapi_nil, |i| elt(x, i)),
                range,
                axes: opt_flag(x, b"axes")?,
                grad: opt_int1(x, b"grad", 0, "move grad")?,
                on: opt_char1(x, b"on")?,
                has_when: opt_flag(x, b"has_when")?,
                has_range: opt_flag(x, b"has_range")?,
                space: find_str(x, b"space")?.map_or_else(rapi_nil, |i| elt(x, i)),
                dims,
                torus,
            });
        }
        11 => {
            let x = field(d, b"tell")?;
            let resolve = match bytes(req_char1(x, b"resolve", "tell resolve")?) {
                b"last" => 0,
                b"first" => 1,
                b"sum" => 2,
                b"mean" => 3,
                b"error" => 4,
                b"collect" => 5,
                b"min" => 6,
                b"max" => 7,
                b"add" => 8,
                _ => return Err(bad("tell resolve")),
            };
            plan.tell = Some(TellPlan {
                when: opt_flag(x, b"when")?,
                resolve,
                ask: Cell::new(opt_flag(x, b"ask")?),
                to_nb: opt_flag(x, b"nb")?,
                has_order: opt_flag(x, b"order")?,
                efield: opt_char_or_nil(x, b"efield", "tell efield")?,
                to_list_col: opt_char1(x, b"to_list_col")?,
                to_unlist: opt_flag(x, b"to_unlist")?,
            });
        }
        12 => {
            let x = field(d, b"seq")?;
            let order = opt_flag(x, b"order")?;
            // a sequential step without `.order` shuffles its agents
            plan.draws |= !order;
            plan.seq = Some(SeqPlan {
                order,
                scope_pop: opt_flag(x, b"scope_pop")?,
                has_when: opt_flag(x, b"when")?,
                rels: opt_rels(x, b"rel")?,
            });
        }
        13 => {
            let x = field(d, b"gby")?;
            plan.gby = Some((
                req_char1(x, b"by", "gby by")?,
                req_int1(x, b"src", "gby src")?,
            ));
        }
        14 => {
            let x = field(d, b"cross")?;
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
            let narm = req_lgl_vec(x, b"narm", "cross narm")?;
            if narm.len() != fns.len() {
                return Err(bad("cross narm"));
            }
            let post_add = match find_str(x, b"post_add")? {
                Some(i) => match store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)? {
                    Some(v) if v.len() == fns.len() => {
                        v.iter().map(|&d| d.is_finite().then_some(d)).collect()
                    }
                    _ => vec![None; fns.len()],
                },
                None => vec![None; fns.len()],
            };
            let (dims, torus) = opt_dims_torus(x)?;
            let shift = match find_str(x, b"shift")? {
                Some(i) => store::numbers_of::<f64>(elt(x, i), rapi::REALSXP)?
                    .and_then(|s| s.first().copied())
                    .unwrap_or(0.0),
                None => 0.0,
            };
            let cand_only_raw = opt_lgl_vec(x, b"cand_only")?;
            let cand_only = if cand_only_raw.len() == fns.len() {
                cand_only_raw
            } else {
                vec![false; fns.len()]
            };
            let fused_ops = match find_str(x, b"fused_ops")? {
                Some(i) => match store::numbers_of::<i32>(elt(x, i), INTSXP)? {
                    Some(v) if v.len() == fns.len() => v.iter().map(|&k| k as i8).collect(),
                    _ => vec![-1i8; fns.len()],
                },
                None => vec![-1i8; fns.len()],
            };
            let fused_cols = match find_str(x, b"fused_cols")? {
                Some(i) => chars(elt(x, i))?,
                None => Vec::new(),
            };
            plan.cross = Some(CrossPlan {
                fns,
                narm,
                post_add,
                cand_only,
                rules_need_dist: opt_flag(x, b"rules_need_dist")?,
                fused_ops,
                fused_cols,
                has_dist: opt_flag(x, b"has_dist")?,
                dims,
                torus,
                shift,
                dist_bucket: opt_flag(x, b"dist_bucket")?,
                band_col: opt_char1(x, b"band_col")?,
                dist_strict: opt_flag(x, b"dist_strict")?,
                dist_excl_self: opt_flag(x, b"dist_excl_self")?,
                dist_cand_rest: opt_flag(x, b"dist_cand_rest")?,
                dist_has_rest: opt_flag(x, b"dist_has_rest")?,
                key: opt_char1(x, b"key_focal")?.zip(opt_char1(x, b"key_cand")?),
                side: match opt_char1(x, b"side_col")? {
                    Some(c) => Some((c, req_int1(x, b"side_op", "side_op")?)),
                    None => None,
                },
            });
        }
        16 => {
            let x = field(d, b"draw")?;
            plan.draw = Some((
                req_flag(x, b"endpoint")?,
                opt_char_or_nil(x, b"efield", "draw efield")?,
            ));
        }
        17 => {
            let x = field(d, b"nbv")?;
            let fns = store::numbers_of::<i32>(field(x, b"fns")?, INTSXP)?
                .ok_or_else(|| bad("nbv fns"))?
                .iter()
                .map(|&f| u8::try_from(f).map_err(|_| bad("nbv fn")))
                .collect::<savvy::Result<Vec<_>>>()?;
            let narm = req_lgl_vec(x, b"narm", "nbv narm")?;
            if narm.len() != fns.len() {
                return Err(bad("nbv narm"));
            }
            let vkind = store::numbers_of::<i32>(field(x, b"vkind")?, INTSXP)?
                .unwrap_or(&[])
                .to_vec();
            let vback = chars(field(x, b"vback")?)?;
            if vkind.len() != vback.len() {
                return Err(bad("nbv inputs"));
            }
            plan.nbv = Some(NbvPlan {
                fns,
                narm,
                vkind,
                vback,
                efield: opt_char_or_nil(x, b"efield", "nbv efield")?,
                cache_name: opt_char_or_nil(x, b"cache_name", "nbv cache_name")?,
                rel_name: opt_char1(x, b"rel_name")?,
                rel_back: opt_flag(x, b"rel_back")?,
            });
        }
        18 => {
            let x = field(d, b"link")?;
            plan.link = Some(LinkPlan {
                drop: opt_flag(x, b"drop")?,
                has_when: opt_flag(x, b"when")?,
                via: opt_char1(x, b"via")?,
                has_to: opt_flag(x, b"has_to")?,
                rels: opt_rels(x, b"rel")?,
            });
        }
        19 => {
            let x = field(d, b"pairs")?;
            plan.pairs = Some((req_char1(x, b"via", "pairs via")?, req_flag(x, b"when")?));
        }
        _ => {}
    }
    Ok(plan)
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
    if let (Some((call, env)), true) = (plan.scope_call, plan.scope_found.get()) {
        // SAFETY: main thread; both are kept by the plan's descriptor.
        return Ok(Some(Some(unsafe {
            build(move || rapi::Rf_eval(call, env))
        }?)));
    }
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
    plan.scope_found.set(true);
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

/// `rule_fn(g, globals, i, multi, tick)` (`rl_rule_fns()`): one rule's value from R.
fn call_rule(f: SEXP, g: SEXP, gl: SEXP, i: i32, multi: i32, tick: i32) -> savvy::Result<H> {
    crate::rng::mark_r_seed_dirty();
    // SAFETY: main thread; `f` kept by the descriptor, `g` and `gl` by the state;
    // everything allocated is protected until the call has run; the value is
    // kept inside the same protected call.
    unsafe {
        build(move || {
            let tv = rapi::Rf_protect(rapi::Rf_ScalarInteger(tick));
            let m = rapi::Rf_protect(rapi::Rf_ScalarInteger(multi));
            let iv = rapi::Rf_protect(rapi::Rf_ScalarInteger(i));
            let a = rapi::Rf_protect(rapi::Rf_cons(tv, rapi::R_NilValue));
            let a = rapi::Rf_protect(rapi::Rf_cons(m, a));
            let a = rapi::Rf_protect(rapi::Rf_cons(iv, a));
            let a = rapi::Rf_protect(rapi::Rf_cons(gl, a));
            let a = rapi::Rf_protect(rapi::Rf_cons(g, a));
            let call = rapi::Rf_protect(rapi::Rf_lcons(f, a));
            let res = rapi::Rf_eval(call, rapi::R_GlobalEnv);
            rapi::Rf_unprotect(9);
            res
        })
    }
}

impl Plan {
    /// Does R evaluate every rule of the step (`rl_prep_direct()`)?
    fn r_step(&self) -> bool {
        !self.groups.is_empty()
            && (self.groups.iter()).all(|g| !g.direct.is_empty() && g.order.iter().all(|&o| o < 0))
    }
}

fn parse_direct(d: SEXP) -> savvy::Result<Option<Direct>> {
    let nil = rapi_nil();
    if d == nil {
        return Ok(None);
    }
    let reads = |names: &[u8], syms: &[u8]| -> savvy::Result<Vec<(SEXP, SEXP)>> {
        let (names, syms) = (chars(field(d, names)?)?, field(d, syms)?);
        Ok((names.iter().enumerate())
            .map(|(i, &c)| (c, elt(syms, i)))
            .collect())
    };
    let (n, tick) = (field(d, b"n")?, field(d, b"tick")?);
    Ok(Some(Direct {
        expr: field(d, b"expr")?,
        env: field(d, b"env")?,
        cols: reads(b"cols", b"col_syms")?,
        globs: reads(b"globs", b"glob_syms")?,
        n: (n != nil).then(|| (elt(n, 0), elt(n, 1))),
        tick: (tick != nil).then_some(tick),
        fix: field(d, b"fix")?,
        fix_global: field(d, b"fix_global")?,
    }))
}

/// Rule `d`'s value, evaluated by R in a scope of its own holding `vars`, `n()`
/// (`n` rows) and `.tick`. R may keep any of `vars`: none stays private. An error
/// is not caught (`run_once_loop()` reports it with the step in `ctx$at`).
fn eval_direct(d: &Direct, vars: &[(SEXP, SEXP)], n: usize, tick: i32) -> savvy::Result<H> {
    for &(_, v) in vars {
        private_remove_tree(v);
    }
    let (expr, env, nf, tick_sym) = (d.expr, d.env, d.n, d.tick);
    let (p, k, n) = (vars.as_ptr(), vars.len(), n as i32);
    // SAFETY: main thread; the rule's objects are kept by the plan's descriptor and
    // the variables by the caller; everything allocated is protected while used;
    // `p` points at `k` pairs alive for this call.
    unsafe {
        build(move || {
            let e = rapi::Rf_protect(rapi::R_NewEnv(env, 0, 0));
            for i in 0..k {
                let (sym, v) = *p.add(i);
                rapi::Rf_defineVar(sym, v, e);
            }
            if let Some((sym, make)) = nf {
                let f = rapi::Rf_protect(eval_r_raw(make, &n, 1));
                rapi::Rf_defineVar(sym, f, e);
                rapi::Rf_unprotect(1);
            }
            if let Some(sym) = tick_sym {
                let t = rapi::Rf_protect(rapi::Rf_ScalarInteger(tick));
                rapi::Rf_defineVar(sym, t, e);
                rapi::Rf_unprotect(1);
            }
            let v = rapi::Rf_eval(expr, e);
            rapi::Rf_unprotect(1);
            v
        })
    }
}

/// `f(x)` or `f(x, n)` of an R function kept by the descriptor.
fn call_fix(f: SEXP, x: SEXP, n: Option<usize>) -> savvy::Result<H> {
    // SAFETY: main thread; `f` kept by the descriptor, `x` by the caller; everything
    // allocated is protected until the call has run.
    unsafe {
        build(move || {
            let mut a = rapi::R_NilValue;
            if let Some(n) = n {
                a = rapi::Rf_cons(rapi::Rf_protect(rapi::Rf_ScalarInteger(n as i32)), a);
                rapi::Rf_unprotect(1);
            }
            let a = rapi::Rf_protect(a);
            let a = rapi::Rf_protect(rapi::Rf_cons(x, a));
            let call = rapi::Rf_protect(rapi::Rf_lcons(f, a));
            let v = rapi::Rf_eval(call, rapi::R_GlobalEnv);
            rapi::Rf_unprotect(3);
            v
        })
    }
}

/// The variables of rule `d` in list `x`, or `None` when one is not there.
fn direct_vars(
    x: SEXP,
    reads: &[(SEXP, SEXP)],
    vars: &mut Vec<(SEXP, SEXP)>,
) -> savvy::Result<bool> {
    let names = names_of(x)?;
    for &(name, sym) in reads {
        let Some(i) = find(names, name) else {
            return Ok(false);
        };
        vars.push((sym, elt(x, i)));
    }
    Ok(true)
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
    Ok(Some(gather_vals_or_na(&wval, &rows_c)))
}

/// An in-memory standing match (`abm_match()`) kept on `RunLoop` so downstream
/// steps avoid allocating/destroying an R `tbl_df` unless an R callback runs.
pub(super) struct NativeMatch {
    /// read through [NativeMatch::table()]: random pairs lay it out on first use, as
    /// most rules need only the `agent_*` rows
    pub table: std::cell::OnceCell<MatchTable>,
    /// what an unset `table` is made from
    pairs: Option<match_step::PairSrc>,
    pub _role_keep: Vec<H>,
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
    /// The rows `exec_two_group_match` paired, from which `table` is made, and
    /// `partner_active_mask` in `O(|matched|)` without building `IdIndex::Open`.
    two_group_matched: Option<match_step::TwoGroupRows>,
    pub r_obj: Option<H>,
}

/// The columns of `state$match$match`, one row per member (`role` empty without roles).
#[derive(Default)]
pub(super) struct MatchTable {
    pub id: Vec<i32>,
    pub partner: Vec<i32>,
    pub role: Vec<SEXP>,
    pub gid: Vec<i32>,
}

impl NativeMatch {
    fn table(&self) -> &MatchTable {
        self.table
            .get_or_init(|| match (&self.pairs, &self.two_group_matched) {
                (Some(p), _) => p.table(),
                (None, Some(t)) => t.table(),
                _ => MatchTable::default(),
            })
    }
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
        let t = self.table();
        let tbl =
            match_step::match_table(&t.id, &t.partner, &t.role, &t.gid, self.cost.as_deref())?;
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

/// A column of a standing match, read as a slice; one of a native match is laid out
/// when first read.
#[derive(Clone, Copy)]
pub(super) enum MatchCol<'a, T> {
    Of(&'a NativeMatch, fn(&MatchTable) -> &Vec<T>),
    Is(&'a [T]),
}

impl<'a, T> MatchCol<'a, T> {
    pub(super) fn get(&self) -> &'a [T] {
        match *self {
            MatchCol::Of(nm, col) => col(nm.table()),
            MatchCol::Is(x) => x,
        }
    }
}

impl<T> std::ops::Deref for MatchCol<'_, T> {
    type Target = [T];
    fn deref(&self) -> &[T] {
        self.get()
    }
}

pub(super) enum MatchIndex<'a> {
    Lazy(&'a std::cell::OnceCell<IdIndex>, MatchCol<'a, i32>),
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
    /// no member at all
    pub empty: bool,
    pub id: MatchCol<'a, i32>,
    pub partner: MatchCol<'a, i32>,
    pub role: MatchCol<'a, SEXP>,
    pub gid: MatchCol<'a, i32>,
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
            empty: match &nm.pairs {
                Some(p) => p.rows() == 0,
                None => nm.two_group_matched.is_none() && nm.table().id.is_empty(),
            },
            id: MatchCol::Of(nm, |t| &t.id),
            partner: MatchCol::Of(nm, |t| &t.partner),
            role: MatchCol::Of(nm, |t| &t.role),
            gid: MatchCol::Of(nm, |t| &t.gid),
            cost: nm.cost.as_deref(),
            size: nm.size,
            index: MatchIndex::Lazy(&nm.index, MatchCol::Of(nm, |t| &t.id)),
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
                .map(|t| t.sides.each_ref().map(|(id, rows)| (id.get(), &rows[..]))),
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
        empty: mid.is_empty(),
        id: MatchCol::Is(mid),
        partner: MatchCol::Is(mpart),
        role: MatchCol::Is(mrole),
        gid: MatchCol::Is(mgid),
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
    if mv.empty || mv.size != 2 {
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
        let sizes = group_sizes(groups);
        match stacked_col_named(groups, b".cell", &sizes)? {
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
            let Some(edges) = find_relation_edges(st, rels_ov, sr.rel)? else {
                return Ok(None);
            };
            let Some((ef, et)) = read_edge_from_to(edges)? else {
                return Ok(None);
            };
            // Stateless L1-resident flat lookup indexed by `me` (unique per row in gids),
            // avoiding an O(E) HashMap rebuild on every tick/round.
            let mut rows_r: Vec<u32> = vec![NO_ROW; gids.len()];
            let mut max_me: i32 = -1;
            let mut min_me: i32 = i32::MAX;
            let mut n_active: usize = 0;
            for (&me, &pt) in gids.iter().zip(partner) {
                if pt != NA_INT {
                    max_me = max_me.max(me);
                    min_me = min_me.min(me);
                    n_active += 1;
                }
            }
            if n_active > 0 {
                let span = (max_me as i64) - (min_me as i64) + 1;
                let mut dup_me = false;
                if min_me >= 0 && span > 0 && span <= 1_000_000 {
                    let base = min_me;
                    let mut want_other = vec![NA_INT; span as usize];
                    let mut want_row = vec![NO_ROW; span as usize];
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
                                    let slot = &mut rows_r[want_row[u] as usize];
                                    if *slot == NO_ROW {
                                        *slot = r as u32;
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
                    let mut rmap: std::collections::HashMap<(i32, i32), u32> =
                        std::collections::HashMap::with_capacity(ef.len());
                    for (r, (&f, &t)) in ef.iter().zip(et).enumerate() {
                        rmap.entry((f, t)).or_insert(r as u32);
                    }
                    for (i, (&me, &pt)) in gids.iter().zip(partner).enumerate() {
                        if pt != NA_INT {
                            let key = if sr.back { (pt, me) } else { (me, pt) };
                            if let Some(&r) = rmap.get(&key) {
                                rows_r[i] = r;
                            }
                        }
                    }
                }
            }
            if bytes(sr.col).is_empty() {
                out.push(Vals::Lgl(Cow::Owned(
                    rows_r.iter().map(|&r| i32::from(r != NO_ROW)).collect(),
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
                out.push(gather_vals_or_na(&ev, &rows_r));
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
                if let Some((_, _, _, _, ar)) = mv.agent.filter(|a| agent_hit && !a.4.is_empty()) {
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
                    let sizes = group_sizes(groups);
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
                gather_vals_or_na(&v, rows_p)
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
    let total_sz: usize = sizes.iter().sum();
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
            (None, Vals::Lgl(b)) => {
                let mut vec = Vec::with_capacity(total_sz);
                vec.extend_from_slice(&b);
                Vals::Lgl(Cow::Owned(vec))
            }
            (None, Vals::Int(b)) => {
                let mut vec = Vec::with_capacity(total_sz);
                vec.extend_from_slice(&b);
                Vals::Int(Cow::Owned(vec))
            }
            (None, Vals::Dbl(b)) => {
                let mut vec = Vec::with_capacity(total_sz);
                vec.extend_from_slice(&b);
                Vals::Dbl(Cow::Owned(vec))
            }
            (None, Vals::Str(b)) => {
                let mut vec = Vec::with_capacity(total_sz);
                vec.extend_from_slice(&b);
                Vals::Str(Cow::Owned(vec))
            }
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
    let mut out = Vec::new();
    tidyabm_core::sample::true_positions(m, &mut out, |i| i);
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
        use std::borrow::Cow;
        match x {
            Vals::Lgl(v) => Vals::Lgl(Cow::Owned(vec![v[0]; n])),
            Vals::Int(v) => Vals::Int(Cow::Owned(vec![v[0]; n])),
            Vals::Dbl(v) => Vals::Dbl(Cow::Owned(vec![v[0]; n])),
            Vals::Str(v) => Vals::Str(Cow::Owned(vec![v[0]; n])),
        }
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

/// The value at `i` of `v`, as a vector of one.
fn one_at(v: &Vals, i: usize) -> Vals<'static> {
    tidyabm_core::expr::take(v, &[i])
}

/// Cached `c("tbl_df", "tbl", "data.frame")` class vector.
fn cached_tbl_class() -> savvy::Result<Sexps> {
    if let Some(c) = active_sym(|s| s.tbl_class.get()) {
        return Ok(Sexps::Borrowed(c));
    }
    // SAFETY: main thread; `cl` protected while filled and kept immediately.
    Ok(Sexps::Owned(unsafe {
        build(|| {
            let cl = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 3));
            for (q, s) in [c"tbl_df", c"tbl", c"data.frame"].iter().enumerate() {
                rapi::SET_STRING_ELT(cl, q as isize, rapi::Rf_mkChar(s.as_ptr()));
            }
            rapi::Rf_unprotect(1);
            cl
        })
    }?))
}

/// Set compact `row.names = c(NA_integer_, -n)` on `y`.
///
/// # Safety
///
/// Must be called inside a protected `build` / `protect` block with `y` and `rns` protected.
unsafe fn set_compact_row_names(y: SEXP, rns: SEXP, n: usize) {
    let rn = rapi::Rf_protect(rapi::Rf_allocVector(INTSXP, 2));
    let rp = rapi::DATAPTR_OR_NULL(rn) as *mut i32;
    *rp = tidyabm_core::sample::NA_INT;
    *rp.add(1) = -(n as i32);
    rapi::Rf_setAttrib(y, rns, rn);
    rapi::Rf_unprotect(1);
}

/// Is `x` of class `c("tbl_df", "tbl", "data.frame")`?
fn is_tibble(x: SEXP) -> savvy::Result<bool> {
    let cl_sym = cached_sym(|s| s.class_sym.get(), c"class")?;
    let cls_s = cl_sym.get();
    // SAFETY: main thread; `x` and `cls_s` are protected.
    let cl =
        unsafe { rapi::protect_value(rapi::R_NilValue, move || rapi::Rf_getAttrib(x, cls_s)) }?;
    // SAFETY: reading a type tag.
    if unsafe { rapi::TYPEOF(cl) } != STRSXP {
        return Ok(false);
    }
    let cls: Vec<&[u8]> = store::chars_of(cl)?.iter().map(|&c| bytes(c)).collect();
    Ok(cls == [&b"tbl_df"[..], b"tbl", b"data.frame"])
}

/// Does data frame `x` consist of bare columns of `n` rows, atomic ones or (`lists`)
/// lists, as [`drop_rows`] needs?
fn bare_columns(x: SEXP, n: usize, lists: bool) -> savvy::Result<bool> {
    let cols: Vec<SEXP> = (0..len(x)).map(|j| elt(x, j)).collect();
    Ok(!cols.is_empty()
        && cols.iter().all(|&c| {
            // SAFETY: reading a type tag.
            let t = unsafe { rapi::TYPEOF(c) };
            (is_atomic_sexp(t) || (lists && t == VECSXP)) && len(c) == n
        })
        && st_all_bare(&cols)?)
}

/// A column of a frame whose rows change: `in_place` when it is private (reached from
/// the run's state only) and its length can be set, else a new vector takes its place.
#[derive(Clone, Copy)]
struct RowsCol {
    col: SEXP,
    ty: rapi::SexpType,
    /// its data (null for a list)
    src: *const std::ffi::c_void,
    in_place: bool,
}

/// The columns of `x` ([`bare_columns`]), those of a private frame `in_place` where they
/// can get `need` rows.
fn rows_cols(x: SEXP, own: bool, need: usize) -> savvy::Result<Vec<RowsCol>> {
    (0..len(x))
        .map(|j| {
            let col = elt(x, j);
            // SAFETY: reading the type tag of a protected vector.
            let ty = unsafe { rapi::TYPEOF(col) };
            let src = match ty {
                rapi::REALSXP => store::numbers_of::<f64>(col, ty)?.map(|v| v.as_ptr().cast()),
                INTSXP | rapi::LGLSXP => {
                    store::numbers_of::<i32>(col, ty)?.map(|v| v.as_ptr().cast())
                }
                STRSXP => Some(store::chars_of(col)?.as_ptr().cast()),
                _ => None,
            };
            Ok(RowsCol {
                col,
                ty,
                src: src.unwrap_or(std::ptr::null()),
                // SAFETY: reads the header of a protected vector.
                in_place: own
                    && private_contains(col)
                    && unsafe { rapi::tidyabm_room(col) } as usize >= need,
            })
        })
        .collect()
}

/// The private `frame` whose columns `cols` have been given other rows, and the columns
/// it has now, registered as private.
fn register_rows(frame: SEXP, cols: &[RowsCol]) {
    // every replaced address leaves before the new ones enter: it may be in use again
    for c in cols.iter().filter(|c| !c.in_place) {
        private_remove(c.col);
    }
    register_group_frame(frame);
}

/// The elements of `src` that stay into `dst` (`src` itself, or another vector): the
/// `first` ones, then those at `rest`.
///
/// # Safety
///
/// `rest` ascends from `first` on, below the length of `src`; `dst` has room for them all.
unsafe fn keep_rows<T: Copy>(src: *const T, dst: *mut T, first: usize, rest: &[u32]) {
    if src != dst.cast_const() {
        std::ptr::copy_nonoverlapping(src, dst, first);
    }
    let mut at = dst.add(first);
    // four at a time: the compiler does not unroll it, as `dst` may be `src`
    let mut four = rest.chunks_exact(4);
    for r in &mut four {
        *at = *src.add(r[0] as usize);
        *at.add(1) = *src.add(r[1] as usize);
        *at.add(2) = *src.add(r[2] as usize);
        *at.add(3) = *src.add(r[3] as usize);
        at = at.add(4);
    }
    for &r in four.remainder() {
        *at = *src.add(r as usize);
        at = at.add(1);
    }
}

/// Data frame `x` ([`bare_columns`]) without its `dead` rows, in a new frame. A private
/// `group` frame is changed itself, and the columns of a group that are not shortened in
/// place are new ones with room for the rows they had.
fn drop_rows(x: SEXP, dead: &[bool], group: bool) -> savvy::Result<H> {
    let (n, ncol, own) = (dead.len(), len(x), group && private_contains(x));
    let first = dead.iter().position(|&d| d).unwrap_or(n);
    // the rows that stay after the first dead one (branch-free: a dead one is written over)
    let mut rest = vec![0u32; n - first + 1];
    let mut m = first;
    for (i, &d) in dead.iter().enumerate().skip(first) {
        rest[m - first] = i as u32;
        m += usize::from(!d);
    }
    let rest = &rest[..m - first];
    if ncol == 0 || len(elt(x, 0)) != n {
        return Err(bad("rows to drop from another frame"));
    }
    let cap = if group { n } else { m };
    let cols = rows_cols(x, own, n)?;
    let out = if own { keep(x)? } else { frame_like(x)? };
    let (y, cp) = (out.get(), cols.as_ptr());
    let rn_sym = cached_sym(|s| s.row_names_sym.get(), c"row.names")?;
    let rns = rn_sym.get();
    // SAFETY: main thread; `y` is kept, `cp` points at `ncol` elements that outlive the
    // call. A new column is protected while it is filled, from a column
    // `y` still holds. One changed in place is private and has `n` elements.
    unsafe {
        rapi::protect(move || {
            for j in 0..ncol {
                let c = *cp.add(j);
                let v = if c.in_place {
                    c.col
                } else {
                    rapi::tidyabm_alloc_room(c.ty, m as isize, cap as isize)
                };
                rapi::Rf_protect(v);
                let dst = rapi::DATAPTR_OR_NULL(v).cast_mut();
                match c.ty {
                    rapi::REALSXP => keep_rows(c.src.cast::<f64>(), dst.cast(), first, rest),
                    rapi::LGLSXP | INTSXP => {
                        keep_rows(c.src.cast::<i32>(), dst.cast(), first, rest)
                    }
                    STRSXP => {
                        let (src, dst) = (c.src.cast::<SEXP>(), dst.cast_const().cast::<SEXP>());
                        if !c.in_place {
                            for i in 0..first {
                                rapi::SET_STRING_ELT(v, i as isize, *src.add(i));
                            }
                        }
                        for (k, &i) in rest.iter().enumerate() {
                            // (most often the same string: `.group`)
                            let s = *src.add(i as usize);
                            if *dst.add(first + k) != s {
                                rapi::SET_STRING_ELT(v, (first + k) as isize, s);
                            }
                        }
                    }
                    _ => {
                        for (k, i) in (0..first)
                            .chain(rest.iter().map(|&i| i as usize))
                            .enumerate()
                        {
                            let s = rapi::VECTOR_ELT(c.col, i as isize);
                            rapi::SET_VECTOR_ELT(v, k as isize, s);
                        }
                    }
                }
                if c.in_place {
                    rapi::tidyabm_set_length(v, m as isize);
                } else {
                    rapi::SET_VECTOR_ELT(y, j as isize, v);
                }
                rapi::Rf_unprotect(1);
            }
            set_compact_row_names(y, rns, m);
        })
    }?;
    if own {
        register_rows(y, &cols);
    }
    Ok(out)
}

/// A new list with the attributes and the elements of `x`.
fn frame_like(x: SEXP) -> savvy::Result<H> {
    let ncol = len(x);
    // SAFETY: main thread; `x` is protected by the caller, `y` while it is filled.
    unsafe {
        build(move || {
            let y = rapi::Rf_protect(rapi::Rf_allocVector(VECSXP, ncol as isize));
            for j in 0..ncol as isize {
                rapi::SET_VECTOR_ELT(y, j, rapi::VECTOR_ELT(x, j));
            }
            rapi::SHALLOW_DUPLICATE_ATTRIB(y, x);
            rapi::Rf_unprotect(1);
            y
        })
    }
}

/// `x[keep, , drop = FALSE]` of a tibble (class `tbl_df`, `tbl`, `data.frame`)
/// of bare atomic columns: the rows kept, its attributes, compact row names;
/// `None` for anything else.
fn slice_tibble(x: SEXP, keep: &[bool]) -> savvy::Result<Option<H>> {
    if !is_tibble(x)? || !bare_columns(x, keep.len(), false)? {
        return Ok(None);
    }
    let dead: Vec<bool> = keep.iter().map(|&k| !k).collect();
    drop_rows(x, &dead, false).map(Some)
}

/// A tibble (`tbl_df`, `tbl`, `data.frame`, compact row names) of the columns
/// held in list `o`, named `cn`, of `all_n` rows (`append_rows()`'s result).
fn tbl_frame(o: SEXP, cn: &[SEXP], all_n: usize) -> savvy::Result<H> {
    let cnp = cn.as_ptr();
    let ncol = cn.len();
    let rn_sym = cached_sym(|s| s.row_names_sym.get(), c"row.names")?;
    let cl_sym = cached_sym(|s| s.class_sym.get(), c"class")?;
    let cl_vec = cached_tbl_class()?;
    let (rns, cls, clv) = (rn_sym.get(), cl_sym.get(), cl_vec.get());
    // SAFETY: main thread; `o` protected by caller, `cnp` points at kept CHARSXPs,
    // `rns`/`cls`/`clv` kept; new frame and names protected while built.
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
            set_compact_row_names(y, rns, all_n);
            rapi::Rf_setAttrib(y, cls, clv);
            rapi::Rf_unprotect(2);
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

/// The agent count and each group's id column, when the ids stacked are `1..n`.
type RowIds<'a> = Option<(usize, Vec<&'a [i32]>)>;

/// [`RowIds`] of `groups` (protected by the caller, which the slices borrow).
fn ids_are_rows<'a>(groups: SEXP) -> savvy::Result<RowIds<'a>> {
    use std::cell::Cell;
    thread_local! {
        static VERIFIED_ID_COL: Cell<(usize, usize)> = const { Cell::new((0, 0)) };
    }
    if len(groups) == 1 {
        let g = elt(groups, 0);
        let Some(j) = find_str(g, b".id")? else {
            return Ok(None);
        };
        let col = elt(g, j);
        let Some(ids) = store::numbers_of::<i32>(col, INTSXP)? else {
            return Ok(None);
        };
        let k = ids.len();
        let ptr = col as usize;
        if !private_contains(col) && VERIFIED_ID_COL.with(|c| c.get() == (ptr, k)) {
            return Ok(Some((k, vec![ids])));
        }
        for (idx, &id) in ids.iter().enumerate() {
            if usize::try_from(id).ok() != Some(idx + 1) {
                return Ok(None);
            }
        }
        if !private_contains(col) {
            VERIFIED_ID_COL.with(|c| c.set((ptr, k)));
        }
        return Ok(Some((k, vec![ids])));
    }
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

/// `list(places, distinct strings)` of a text column a run recorded (src/chr.c), or
/// `NULL` for any other vector.
/// @noRd
#[savvy]
fn rs_chr_parts(x: Sexp) -> savvy::Result<Sexp> {
    // SAFETY: main thread; `x` is an argument of the call.
    unsafe { rapi::protect_value(rapi::R_NilValue, move || rapi::tidyabm_chr_parts(x.0)) }.map(Sexp)
}

/// `words[at]`, laid out when its data is first asked for (src/chr.c).
/// @noRd
#[savvy]
fn rs_chr_new(at: IntegerSexp, words: savvy::StringSexp) -> savvy::Result<Sexp> {
    let n = words.len();
    if at.as_slice().iter().any(|&k| k < 1 || k as usize > n) {
        return Err(bad("a place outside the strings"));
    }
    let (at, words) = (at.inner(), words.inner());
    // SAFETY: main thread; both are arguments of the call.
    unsafe { rapi::protect_value(rapi::R_NilValue, move || rapi::tidyabm_chr_new(at, words)) }
        .map(Sexp)
}

/// Text columns of recorded runs end to end, or `NULL` when one is something else.
/// @noRd
#[savvy]
fn rs_chr_stack(xs: Sexp) -> savvy::Result<Sexp> {
    run(|| {
        let n = len(xs.0);
        let mut parts = List::new(n)?;
        for i in 0..n {
            let x = elt(xs.0, i);
            // SAFETY: main thread; `x` is protected by `xs`.
            let p = unsafe {
                rapi::protect_value(rapi::R_NilValue, move || rapi::tidyabm_chr_parts(x))
            }?;
            if p == rapi_nil() {
                return Ok(NullSexp.into());
            }
            parts.set_value(i, Sexp(p))?;
        }
        let part = |i: usize, k: usize| elt(elt(parts.inner(), i), k);
        let total = (0..n).map(|i| len(part(i, 0))).sum();
        let mut words = Words::default();
        let mut out = savvy::OwnedIntegerSexp::new(total)?;
        let mut rest = out.as_mut_slice();
        for i in 0..n {
            let new = store::chars_of(part(i, 1))?
                .iter()
                .map(|&ch| words.place(ch))
                .collect::<savvy::Result<Vec<_>>>()?;
            let at = store::numbers_of::<i32>(part(i, 0), INTSXP)?;
            let at = at.ok_or_else(|| bad("the places of a text column"))?;
            let (here, after) = std::mem::take(&mut rest).split_at_mut(at.len());
            for (o, &k) in here.iter_mut().zip(at) {
                *o = new[k as usize - 1];
            }
            rest = after;
        }
        words.vector(out.inner())
    })
}

#[savvy_init]
fn init_chr(dll: *mut savvy::ffi::DllInfo) -> savvy::Result<()> {
    // SAFETY: called once by `R_init_tidyABM()`.
    unsafe { rapi::tidyabm_chr_init(dll) };
    Ok(())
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

/// GC-rooted pool of distinct `CHARSXP` pointers stored inside Rust buffers across ticks.
struct CharPool {
    hold: Option<List>,
    len: usize,
    cap: usize,
    last: SEXP,
    seen: std::collections::HashSet<usize>,
}

impl CharPool {
    fn new() -> Self {
        Self {
            hold: None,
            len: 0,
            cap: 0,
            last: unsafe { rapi::R_NaString },
            seen: std::collections::HashSet::new(),
        }
    }

    #[inline]
    fn ensure(&mut self, ch: SEXP) -> savvy::Result<()> {
        // SAFETY: reading static `R_NaString`.
        if ch == self.last
            || ch == unsafe { rapi::R_NaString }
            || self.seen.contains(&(ch as usize))
        {
            self.last = ch;
            return Ok(());
        }
        self.insert_slow(ch)
    }

    fn insert_slow(&mut self, ch: SEXP) -> savvy::Result<()> {
        if self.hold.is_none() {
            self.hold = Some(List::new(1)?);
        }
        let hold = self.hold.as_mut().expect("hold initialized");
        if self.len == self.cap {
            let new_cap = (self.cap * 2).max(16);
            let old_s = if self.cap > 0 {
                elt(hold.inner(), 0)
            } else {
                rapi_nil()
            };
            let old_len = self.len;
            // SAFETY: main thread; `old_s` protected by `hold`; `new_s` stored immediately.
            let new_s = unsafe {
                rapi::protect_value(rapi::R_NilValue, move || {
                    let v = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, new_cap as isize));
                    for i in 0..old_len {
                        rapi::SET_STRING_ELT(v, i as isize, rapi::STRING_ELT(old_s, i as isize));
                    }
                    rapi::Rf_unprotect(1);
                    v
                })
            }?;
            hold.set_value(0, Sexp(new_s))?;
            self.cap = new_cap;
        }
        let cur_s = elt(hold.inner(), 0);
        // SAFETY: `cur_s` is a protected `STRSXP` of length `self.cap > self.len`; `ch` is a live `CHARSXP`.
        unsafe { rapi::SET_STRING_ELT(cur_s, self.len as isize, ch) };
        self.len += 1;
        self.seen.insert(ch as usize);
        self.last = ch;
        Ok(())
    }
}

/// Column-wise global log: keeps `state$globals` and its scalar globals private across
/// ticks (even when mixed with character or list/vector globals) so `exec_global` mutates
/// scalars in place with zero R allocations.
enum GCol {
    Dbl(Vec<f64>),
    Int(Vec<i32>),
    Lgl(Vec<i32>),
    Str(Vec<SEXP>),
    /// Bare 1-element list global (`list(x)`): stores `.subset2(1L)` per tick.
    List1(List),
    /// Non-length-1 value without `dim` (`lengths(v) != 1` & `is.null(dim)`): stored per tick.
    VecCell(List),
}

struct GlobalCols {
    names_s: H,
    names: Vec<SEXP>,
    cols: Vec<GCol>,
    chars: CharPool,
    nrows: usize,
}

impl GlobalCols {
    fn try_init(st: SEXP, cap: usize) -> savvy::Result<Option<Self>> {
        let Some(gi) = find_str(st, b"globals")? else {
            return Ok(None);
        };
        Self::try_init_list(elt(st, gi), cap)
    }

    fn try_init_list(gl: SEXP, cap: usize) -> savvy::Result<Option<Self>> {
        // SAFETY: reading type tag and names attribute of protected list.
        if unsafe { rapi::TYPEOF(gl) } != VECSXP {
            return Ok(None);
        }
        let k = len(gl);
        if k == 0 {
            return Ok(None);
        }
        let ns = unsafe { rapi::Rf_getAttrib(gl, rapi::R_NamesSymbol) };
        if unsafe { rapi::TYPEOF(ns) } != STRSXP || len(ns) != k {
            return Ok(None);
        }
        let names_s = keep(ns)?;
        let mut names = Vec::with_capacity(k);
        let na_str = unsafe { rapi::R_NaString };
        for j in 0..k {
            let c = unsafe { rapi::STRING_ELT(ns, j as isize) };
            let bs = bytes(c);
            if c == na_str || bs.is_empty() || bs == b"tick" || names.contains(&c) {
                return Ok(None);
            }
            names.push(c);
        }
        let mut cols = Vec::with_capacity(k);
        let mut chars = CharPool::new();
        for j in 0..k {
            let e = elt(gl, j);
            let tp = unsafe { rapi::TYPEOF(e) };
            if len(e) == 1 {
                if !st_all_bare(&[e])? {
                    return Ok(None);
                }
                match tp {
                    rapi::REALSXP => {
                        let mut v = Vec::with_capacity(cap);
                        v.push(unsafe { *rapi::REAL_RO(e) });
                        cols.push(GCol::Dbl(v));
                    }
                    INTSXP => {
                        let mut v = Vec::with_capacity(cap);
                        v.push(unsafe { *rapi::INTEGER_RO(e) });
                        cols.push(GCol::Int(v));
                    }
                    rapi::LGLSXP => {
                        let mut v = Vec::with_capacity(cap);
                        v.push(unsafe { *rapi::LOGICAL_RO(e) });
                        cols.push(GCol::Lgl(v));
                    }
                    STRSXP => {
                        let ch = unsafe { rapi::STRING_ELT(e, 0) };
                        chars.ensure(ch)?;
                        let mut v = Vec::with_capacity(cap);
                        v.push(ch);
                        cols.push(GCol::Str(v));
                    }
                    VECSXP => {
                        let inner = elt(e, 0);
                        private_remove_tree(inner);
                        let mut list = List::new(cap)?;
                        list.set_value(0, Sexp(inner))?;
                        cols.push(GCol::List1(list));
                    }
                    _ => return Ok(None),
                }
            } else {
                let mut list = List::new(cap)?;
                private_remove_tree(e);
                list.set_value(0, Sexp(e))?;
                cols.push(GCol::VecCell(list));
            }
        }
        Ok(Some(Self {
            names_s,
            names,
            cols,
            chars,
            nrows: 1,
        }))
    }

    fn try_push(&mut self, gl: SEXP) -> savvy::Result<bool> {
        let k = self.names.len();
        // SAFETY: reading type tag and names attribute of protected list.
        if unsafe { rapi::TYPEOF(gl) } != VECSXP || len(gl) != k {
            return Ok(false);
        }
        let ns = unsafe { rapi::Rf_getAttrib(gl, rapi::R_NamesSymbol) };
        if unsafe { rapi::TYPEOF(ns) } != STRSXP || len(ns) != k {
            return Ok(false);
        }
        for j in 0..k {
            if unsafe { rapi::STRING_ELT(ns, j as isize) } != self.names[j] {
                return Ok(false);
            }
            let e = elt(gl, j);
            let tp = unsafe { rapi::TYPEOF(e) };
            let ok = match self.cols[j] {
                GCol::Dbl(_) => len(e) == 1 && tp == rapi::REALSXP && st_all_bare(&[e])?,
                GCol::Int(_) => len(e) == 1 && tp == INTSXP && st_all_bare(&[e])?,
                GCol::Lgl(_) => len(e) == 1 && tp == rapi::LGLSXP && st_all_bare(&[e])?,
                GCol::Str(_) => len(e) == 1 && tp == STRSXP && st_all_bare(&[e])?,
                GCol::List1(_) => len(e) == 1 && tp == VECSXP && st_all_bare(&[e])?,
                GCol::VecCell(_) => len(e) != 1,
            };
            if !ok {
                return Ok(false);
            }
        }
        let row_idx = self.nrows;
        for (j, col) in self.cols.iter_mut().enumerate() {
            let e = elt(gl, j);
            // SAFETY: verified above.
            match col {
                GCol::Dbl(v) => v.push(unsafe { *rapi::REAL_RO(e) }),
                GCol::Int(v) => v.push(unsafe { *rapi::INTEGER_RO(e) }),
                GCol::Lgl(v) => v.push(unsafe { *rapi::LOGICAL_RO(e) }),
                GCol::Str(v) => {
                    let ch = unsafe { rapi::STRING_ELT(e, 0) };
                    self.chars.ensure(ch)?;
                    v.push(ch);
                }
                GCol::List1(list) => {
                    let inner = elt(e, 0);
                    private_remove_tree(inner);
                    list.set_value(row_idx, Sexp(inner))?;
                }
                GCol::VecCell(list) => {
                    private_remove_tree(e);
                    list.set_value(row_idx, Sexp(e))?;
                }
            }
        }
        self.nrows += 1;
        Ok(true)
    }

    /// Append native scalar/boxed measure values directly into `self.cols` without
    /// allocating per-tick R `SEXP`s.
    fn try_push_vals(&mut self, res: &[Vals<'static>], boxed: &[i32]) -> savvy::Result<bool> {
        if res.len() != self.cols.len() {
            return Ok(false);
        }
        for (j, (col, v)) in self.cols.iter().zip(res).enumerate() {
            let is_box = boxed.get(j) == Some(&1);
            let ok = match (col, v, is_box) {
                (GCol::Dbl(_), Vals::Dbl(x), false) => x.len() == 1,
                (GCol::Int(_), Vals::Int(x), false) => x.len() == 1,
                (GCol::Lgl(_), Vals::Lgl(x), false) => x.len() == 1,
                (GCol::Str(_), Vals::Str(x), false) => x.len() == 1,
                (GCol::List1(_), _, true) => true,
                _ => false,
            };
            if !ok {
                return Ok(false);
            }
        }
        let row_idx = self.nrows;
        for (j, (col, v)) in self.cols.iter_mut().zip(res).enumerate() {
            match (col, v) {
                (GCol::Dbl(dst), Vals::Dbl(x)) => dst.push(x[0]),
                (GCol::Int(dst), Vals::Int(x)) | (GCol::Lgl(dst), Vals::Lgl(x)) => dst.push(x[0]),
                (GCol::Str(dst), Vals::Str(x)) => {
                    let ch = x[0] as SEXP;
                    self.chars.ensure(ch)?;
                    dst.push(ch);
                }
                (GCol::List1(list), _) if boxed.get(j) == Some(&1) => {
                    list.set_value(row_idx, expr::to_r(v, v.len())?)?;
                }
                _ => unreachable!("validated above"),
            }
        }
        self.nrows += 1;
        Ok(true)
    }

    fn set_names(&self, obj: SEXP) -> savvy::Result<()> {
        let nm = self.names_s.get();
        // SAFETY: both `obj` and `nm` are protected.
        unsafe {
            rapi::protect(|| {
                rapi::Rf_setAttrib(obj, rapi::R_NamesSymbol, nm);
            })
        }
    }

    /// Spill ticks `1..self.nrows` into `glog` as R lists (when falling back to R).
    fn spill(&self, glog: SEXP) -> savvy::Result<()> {
        let k = self.names.len();
        for t in 1..self.nrows {
            let mut row = List::new(k)?;
            for (j, col) in self.cols.iter().enumerate() {
                let s: savvy::Sexp = match col {
                    GCol::Dbl(v) => savvy::OwnedRealSexp::try_from_scalar(v[t])?.into(),
                    GCol::Int(v) => savvy::OwnedIntegerSexp::try_from_scalar(v[t])?.into(),
                    GCol::Lgl(v) => {
                        let o = savvy::OwnedLogicalSexp::new(1)?;
                        unsafe { *rapi::LOGICAL(o.inner()) = v[t] };
                        o.into()
                    }
                    GCol::Str(v) => {
                        let ch = v[t];
                        let s = unsafe {
                            rapi::protect_value(rapi::R_NilValue, move || {
                                let sv = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, 1));
                                rapi::SET_STRING_ELT(sv, 0, ch);
                                rapi::Rf_unprotect(1);
                                sv
                            })
                        }?;
                        Sexp(s)
                    }
                    GCol::List1(list) => {
                        let mut one = List::new(1)?;
                        one.set_value(0, Sexp(elt(list.inner(), t)))?;
                        Sexp(one.inner())
                    }
                    GCol::VecCell(list) => Sexp(elt(list.inner(), t)),
                };
                row.set_value(j, s)?;
            }
            self.set_names(row.inner())?;
            // SAFETY: `glog` is the run's log list, `t` is in range.
            unsafe { rapi::SET_VECTOR_ELT(glog, t as isize, row.inner()) };
        }
        Ok(())
    }

    /// Materialize stacked columns for ticks `0..self.nrows` into `glog[[1]]`.
    fn finish(self, glog: SEXP) -> savvy::Result<()> {
        let nrows = self.nrows;
        if nrows < 2 {
            return Ok(());
        }
        let k = self.names.len();
        let mut out = List::new(k)?;
        for (j, col) in self.cols.iter().enumerate() {
            let s: savvy::Sexp = match col {
                GCol::Dbl(v) => savvy::OwnedRealSexp::try_from_slice(v)?.into(),
                GCol::Int(v) => savvy::OwnedIntegerSexp::try_from_slice(v)?.into(),
                GCol::Lgl(v) => {
                    let o = savvy::OwnedLogicalSexp::new(v.len())?;
                    if !v.is_empty() {
                        // SAFETY: `o` has length `v.len()` of `i32` logicals.
                        unsafe {
                            std::ptr::copy_nonoverlapping(
                                v.as_ptr(),
                                rapi::LOGICAL(o.inner()),
                                v.len(),
                            );
                        }
                    }
                    o.into()
                }
                GCol::Str(v) => {
                    let vp = v.as_ptr();
                    let vl = v.len();
                    // SAFETY: all `CHARSXP`s in `v` are kept alive by `self.chars`.
                    let sv = unsafe {
                        rapi::protect_value(rapi::R_NilValue, move || {
                            let s = rapi::Rf_protect(rapi::Rf_allocVector(STRSXP, vl as isize));
                            for i in 0..vl {
                                rapi::SET_STRING_ELT(s, i as isize, *vp.add(i));
                            }
                            rapi::Rf_unprotect(1);
                            s
                        })
                    }?;
                    Sexp(sv)
                }
                GCol::List1(list) | GCol::VecCell(list) => {
                    if len(list.inner()) == nrows {
                        Sexp(list.inner())
                    } else {
                        let mut trimmed = List::new(nrows)?;
                        for t in 0..nrows {
                            trimmed.set_value(t, Sexp(elt(list.inner(), t)))?;
                        }
                        Sexp(trimmed.inner())
                    }
                }
            };
            out.set_value(j, s)?;
        }
        self.set_names(out.inner())?;
        // SAFETY: `glog` is the run's log list (slot 0 unused until now).
        unsafe { rapi::SET_VECTOR_ELT(glog, 0, out.inner()) };
        Ok(())
    }
}

enum SCol {
    Lgl(Vec<i32>),
    Int(Vec<i32>),
    Dbl(Vec<f64>),
    /// places (from 1) in [`SnapCols::chars`]
    Str(Vec<i32>),
}

impl SCol {
    fn sexp_type(&self) -> rapi::SexpType {
        match self {
            SCol::Lgl(_) => rapi::LGLSXP,
            SCol::Int(_) => INTSXP,
            SCol::Dbl(_) => rapi::REALSXP,
            SCol::Str(_) => STRSXP,
        }
    }

    fn widen_to(&mut self, want: rapi::SexpType, na_real: f64) {
        use tidyabm_core::sample::NA_INT;
        if self.sexp_type() == want {
            return;
        }
        match (std::mem::replace(self, SCol::Lgl(Vec::new())), want) {
            (SCol::Lgl(v), INTSXP) => *self = SCol::Int(v),
            (SCol::Lgl(v) | SCol::Int(v), rapi::REALSXP) => {
                let d: Vec<f64> = v
                    .into_iter()
                    .map(|x| if x == NA_INT { na_real } else { f64::from(x) })
                    .collect();
                *self = SCol::Dbl(d);
            }
            _ => unreachable!("common_stack_type validated widening"),
        }
    }
}

/// The distinct strings of the recorded text columns, numbered from 1 as they come.
struct Words {
    pool: CharPool,
    at: std::collections::HashMap<usize, i32>,
    /// the last string seen of each hash, and its number
    recent: [(usize, i32); 64],
}

impl Default for Words {
    fn default() -> Self {
        Words {
            pool: CharPool::new(),
            at: std::collections::HashMap::new(),
            recent: [(0, 0); 64],
        }
    }
}

impl Words {
    #[inline]
    fn place(&mut self, ch: SEXP) -> savvy::Result<i32> {
        let p = ch as usize;
        let slot = (p >> 4 ^ p >> 10) & 63;
        if self.recent[slot].0 != p {
            self.recent[slot] = (p, self.look_up(ch)?);
        }
        Ok(self.recent[slot].1)
    }

    fn look_up(&mut self, ch: SEXP) -> savvy::Result<i32> {
        if let Some(&k) = self.at.get(&(ch as usize)) {
            return Ok(k);
        }
        self.pool.insert_slow(ch)?;
        let k = i32::try_from(self.pool.len).map_err(|_| bad("too many strings"))?;
        self.at.insert(ch as usize, k);
        Ok(k)
    }

    /// The strings at `at` as R's vector (src/chr.c).
    fn vector(&self, at: SEXP) -> savvy::Result<Sexp> {
        let Some(words) = &self.pool.hold else {
            return Ok(savvy::OwnedStringSexp::new(0)?.into());
        };
        let words = elt(words.inner(), 0);
        // SAFETY: main thread; both are protected (`at` by the caller), every place is in range.
        let x = unsafe {
            rapi::protect_value(rapi::R_NilValue, move || rapi::tidyabm_chr_new(at, words))
        }?;
        Ok(Sexp(x))
    }
}

fn rapi_na_str() -> SEXP {
    // SAFETY: reading a static of R's.
    unsafe { rapi::R_NaString }
}

/// Streaming recorded-population column accumulator: appends bare atomic group columns
/// directly into Rust `Vec`s at each recorded tick without clearing `PRIVATE_SEXPS` or
/// retaining live per-tick R tibbles on the GC heap.
struct SnapCols {
    names: Vec<SEXP>,
    cols: Vec<SCol>,
    ticks_col: Vec<i32>,
    /// `(tick_slot, row_start, row_end)` for each buffered tick, for `spill()` fallback.
    spans: Vec<(usize, usize, usize)>,
    total_rows: usize,
    rem_ticks: usize,
    chars: Words,
}

impl SnapCols {
    fn new(n_keep_hint: usize) -> Self {
        Self {
            names: Vec::new(),
            cols: Vec::new(),
            ticks_col: Vec::new(),
            spans: Vec::with_capacity(n_keep_hint),
            total_rows: 0,
            rem_ticks: n_keep_hint,
            chars: Words::default(),
        }
    }

    fn try_push(&mut self, st: SEXP, tick_slot: usize) -> savvy::Result<bool> {
        use tidyabm_core::sample::NA_INT;
        let Some(gi) = find_str(st, b"groups")? else {
            return Ok(false);
        };
        let gs = elt(st, gi);
        // SAFETY: reading type tag.
        if unsafe { rapi::TYPEOF(gs) } != VECSXP {
            return Ok(false);
        }
        let ng = len(gs);
        let mut tick_rows = 0usize;
        // Pass 1: validate bare atomic columns across all groups before mutating `self`.
        for gk in 0..ng {
            let g = elt(gs, gk);
            let Some(r) = rows(g) else {
                return Ok(false);
            };
            tick_rows += r;
            let nc = len(g);
            let mut atomic_cols = Vec::with_capacity(nc);
            for j in 0..nc {
                let col = elt(g, j);
                let tp = unsafe { rapi::TYPEOF(col) };
                if len(col) != r || !matches!(tp, rapi::LGLSXP | INTSXP | rapi::REALSXP | STRSXP) {
                    return Ok(false);
                }
                atomic_cols.push(col);
            }
            if !st_all_bare(&atomic_cols)? {
                return Ok(false);
            }
            for (j, &nm) in names_of(g)?.iter().enumerate() {
                let tp = unsafe { rapi::TYPEOF(elt(g, j)) };
                match find(&self.names, nm) {
                    Some(c) => {
                        if common_stack_type(self.cols[c].sexp_type(), tp).is_none() {
                            return Ok(false);
                        }
                    }
                    None => {
                        if !bytes(nm).is_ascii() || bytes(nm) == b"tick" {
                            return Ok(false);
                        }
                    }
                }
            }
        }
        // Pass 2: apply schema additions/widenings and append rows.
        let na_real = unsafe { rapi::R_NaReal };
        let cap_hint = self.total_rows + tick_rows * self.rem_ticks.max(1);
        if self.ticks_col.is_empty() && cap_hint > 0 {
            self.ticks_col.reserve(cap_hint);
        }
        for gk in 0..ng {
            let g = elt(gs, gk);
            let gnms = names_of(g)?;
            for (j, &nm) in gnms.iter().enumerate() {
                let tp = unsafe { rapi::TYPEOF(elt(g, j)) };
                match find(&self.names, nm) {
                    Some(c) => {
                        let w = common_stack_type(self.cols[c].sexp_type(), tp)
                            .expect("validated in pass 1");
                        self.cols[c].widen_to(w, na_real);
                    }
                    None => {
                        let prev = self.total_rows;
                        let cap = cap_hint.max(prev);
                        let scol = match tp {
                            rapi::LGLSXP => {
                                let mut v = Vec::with_capacity(cap);
                                v.resize(prev, NA_INT);
                                SCol::Lgl(v)
                            }
                            INTSXP => {
                                let mut v = Vec::with_capacity(cap);
                                v.resize(prev, NA_INT);
                                SCol::Int(v)
                            }
                            rapi::REALSXP => {
                                let mut v = Vec::with_capacity(cap);
                                v.resize(prev, na_real);
                                SCol::Dbl(v)
                            }
                            STRSXP => {
                                let mut v = Vec::with_capacity(cap);
                                if prev > 0 {
                                    v.resize(prev, self.chars.place(rapi_na_str())?);
                                }
                                SCol::Str(v)
                            }
                            _ => unreachable!("validated atomic"),
                        };
                        self.names.push(nm);
                        self.cols.push(scol);
                    }
                }
            }
        }
        let row_start = self.total_rows;
        fn reserve_tail<T>(v: &mut Vec<T>, add: usize, rem_ticks: usize, tick_rows: usize) {
            if v.len() + add > v.capacity() {
                let extra = add.max(rem_ticks.max(1).saturating_mul(tick_rows));
                v.reserve_exact(extra);
            }
        }
        reserve_tail(&mut self.ticks_col, tick_rows, self.rem_ticks, tick_rows);
        self.ticks_col
            .resize(self.total_rows + tick_rows, tick_slot as i32);
        let rem_t = self.rem_ticks;
        for gk in 0..ng {
            let g = elt(gs, gk);
            let r = rows(g).unwrap_or(0);
            if r == 0 {
                continue;
            }
            let gnms = names_of(g)?;
            for (c, &nm) in self.names.iter().enumerate() {
                let src = find(gnms, nm).map(|j| elt(g, j));
                match (&mut self.cols[c], src) {
                    (SCol::Lgl(dst) | SCol::Int(dst), Some(s)) => {
                        let stp = unsafe { rapi::TYPEOF(s) };
                        let sl = store::numbers_of::<i32>(s, stp)?.expect("bare int/lgl");
                        reserve_tail(dst, r, rem_t, tick_rows);
                        dst.extend_from_slice(sl);
                    }
                    (SCol::Lgl(dst) | SCol::Int(dst), None) => {
                        reserve_tail(dst, r, rem_t, tick_rows);
                        dst.resize(dst.len() + r, NA_INT);
                    }
                    (SCol::Dbl(dst), Some(s)) => {
                        let stp = unsafe { rapi::TYPEOF(s) };
                        reserve_tail(dst, r, rem_t, tick_rows);
                        if stp == rapi::REALSXP {
                            let sl = store::numbers_of::<f64>(s, rapi::REALSXP)?.expect("bare dbl");
                            dst.extend_from_slice(sl);
                        } else {
                            let sl = store::numbers_of::<i32>(s, stp)?.expect("bare int/lgl");
                            dst.extend(sl.iter().map(|&x| {
                                if x == NA_INT {
                                    na_real
                                } else {
                                    f64::from(x)
                                }
                            }));
                        }
                    }
                    (SCol::Dbl(dst), None) => {
                        reserve_tail(dst, r, rem_t, tick_rows);
                        dst.resize(dst.len() + r, na_real);
                    }
                    (SCol::Str(dst), Some(s)) => {
                        let sl = store::chars_of(s)?;
                        reserve_tail(dst, r, rem_t, tick_rows);
                        let (mut last, mut at) = (std::ptr::null_mut(), 0);
                        for &ch in sl {
                            if ch != last {
                                (last, at) = (ch, self.chars.place(ch)?);
                            }
                            dst.push(at);
                        }
                    }
                    (SCol::Str(dst), None) => {
                        reserve_tail(dst, r, rem_t, tick_rows);
                        dst.resize(dst.len() + r, self.chars.place(rapi_na_str())?);
                    }
                }
            }
        }
        self.total_rows += tick_rows;
        self.spans.push((tick_slot, row_start, self.total_rows));
        self.rem_ticks = self.rem_ticks.saturating_sub(1);
        Ok(true)
    }

    /// Materialize buffered ticks `> 0` back into `slog` as 1-group tibbles if a later tick
    /// introduces a list or classed column (tick 0 is already in `slog[[1]]`).
    fn spill(&self, slog: SEXP) -> savvy::Result<()> {
        let ncols = self.names.len();
        for &(tslot, r0, r1) in &self.spans {
            if tslot == 0 {
                continue;
            }
            let nr = r1 - r0;
            let mut cols = OwnedListSexp::new(ncols, false)?;
            for (c, scol) in self.cols.iter().enumerate() {
                let s: Sexp = match scol {
                    SCol::Dbl(v) => savvy::OwnedRealSexp::try_from_slice(&v[r0..r1])?.into(),
                    SCol::Int(v) => savvy::OwnedIntegerSexp::try_from_slice(&v[r0..r1])?.into(),
                    SCol::Lgl(v) => {
                        let o = savvy::OwnedLogicalSexp::new(nr)?;
                        if nr > 0 {
                            unsafe {
                                std::ptr::copy_nonoverlapping(
                                    v[r0..r1].as_ptr(),
                                    rapi::LOGICAL(o.inner()),
                                    nr,
                                );
                            }
                        }
                        o.into()
                    }
                    SCol::Str(v) => self
                        .chars
                        .vector(savvy::OwnedIntegerSexp::try_from_slice(&v[r0..r1])?.inner())?,
                };
                cols.set_value(c, s)?;
            }
            let df = tbl_frame(cols.inner(), &self.names, nr)?;
            let mut gs = List::new(1)?;
            gs.set_value(0, Sexp(df.get()))?;
            // SAFETY: `slog` is the run's log list; `tslot` is in range.
            unsafe { rapi::SET_VECTOR_ELT(slog, tslot as isize, gs.inner()) };
        }
        Ok(())
    }

    /// Materialize the complete stacked column list (`tick`, `.id`, `.group`, ...) into `slog[[1]]`.
    fn finish(mut self, slog: SEXP) -> savvy::Result<()> {
        if self.spans.is_empty() {
            return Ok(());
        }
        let pos = |b: &[u8]| self.names.iter().position(|&c| bytes(c) == b);
        let (Some(id), Some(grp)) = (pos(b".id"), pos(b".group")) else {
            self.spill(slog)?;
            return Ok(());
        };
        let mut order: Vec<usize> = vec![id, grp];
        order.extend((0..self.names.len()).filter(|&c| c != id && c != grp));
        let k = order.len() + 1;
        let total = self.total_rows;
        let mut out = OwnedListSexp::new(k, true)?;
        let ticks_v = std::mem::take(&mut self.ticks_col);
        let tcol: Sexp = savvy::OwnedIntegerSexp::try_from_slice(&ticks_v)?.into();
        drop(ticks_v);
        out.set_value(0, tcol)?;
        out.set_name(0, "tick")?;
        for (slot, &c) in order.iter().enumerate() {
            let nm = self.names[c];
            let name = std::str::from_utf8(bytes(nm)).map_err(|_| bad("column name"))?;
            let scol = std::mem::replace(&mut self.cols[c], SCol::Lgl(Vec::new()));
            let x: Sexp = match scol {
                SCol::Dbl(v) => savvy::OwnedRealSexp::try_from_slice(&v)?.into(),
                SCol::Int(v) => savvy::OwnedIntegerSexp::try_from_slice(&v)?.into(),
                SCol::Lgl(v) => {
                    let o = savvy::OwnedLogicalSexp::new(total)?;
                    if total > 0 {
                        unsafe {
                            std::ptr::copy_nonoverlapping(
                                v.as_ptr(),
                                rapi::LOGICAL(o.inner()),
                                total,
                            );
                        }
                    }
                    o.into()
                }
                SCol::Str(v) => self
                    .chars
                    .vector(savvy::OwnedIntegerSexp::try_from_slice(&v)?.inner())?,
            };
            out.set_value(slot + 1, x)?;
            out.set_name(slot + 1, name)?;
        }
        // Clear any pre-filled slot 0 (`state$groups` from tick 0) and store the pre-stacked column list.
        // SAFETY: `slog` is a protected `VECSXP` of length `>= 1`.
        unsafe { rapi::SET_VECTOR_ELT(slog, 0, out.inner()) };
        Ok(())
    }
}

/// Remove `st$match` when non-NULL, returning `Some(new_st)` if modified.
fn clear_r_match(st: SEXP) -> savvy::Result<Option<H>> {
    if find_str(st, b"match")?.is_some_and(|mi| elt(st, mi) != rapi_nil()) {
        Ok(Some(without(st, b"match")?))
    } else {
        Ok(None)
    }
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

    /// Materialize any native match and ensure `ctx$st` matches `cur_st`.
    fn sync_for_r(
        &mut self,
        cur_st: &mut H,
        ctx_st: &mut SEXP,
        clear_match: bool,
    ) -> savvy::Result<()> {
        if let Some(h) = self.materialize_match(cur_st.get(), clear_match)? {
            *cur_st = h;
        }
        if *ctx_st != cur_st.get() {
            self.put(cur_st.get())?;
            *ctx_st = cur_st.get();
        }
        Ok(())
    }

    /// Run an R callback that updates state (`seg` or `tick`), updating `cur_st`,
    /// `ctx_st`, `KNOWN_BARE`, and `schema_dirty`.
    fn run_r_state(
        &mut self,
        f: SEXP,
        ints: &[i32],
        cur_st: &mut H,
        ctx_st: &mut SEXP,
        schema_dirty: &mut bool,
    ) -> savvy::Result<()> {
        self.sync_for_r(cur_st, ctx_st, true)?;
        *cur_st = keep(self.call_state(f, ints)?)?;
        *ctx_st = cur_st.get();
        KNOWN_BARE.set(state_is_all_bare(cur_st.get())?);
        *schema_dirty = true;
        Ok(())
    }

    /// Populate or truncate `self.key_buf` to the current base schema key.
    fn ensure_schema_key(&mut self, st: SEXP, schema_dirty: &mut bool) -> savvy::Result<bool> {
        if *schema_dirty {
            if !fill_schema_key(st, &mut self.key_buf)? {
                return Ok(false);
            }
            self.base_key_len = self.key_buf.len();
            *schema_dirty = false;
        } else {
            self.key_buf.truncate(self.base_key_len);
        }
        Ok(true)
    }

    /// Lookup/populate 2-slot cache `self.slots[i]` for `self.key_buf`. Returns `false` if `Never`.
    fn prepare_slot(
        &mut self,
        i: usize,
        st: SEXP,
        ctx_st: &mut SEXP,
        base_len: usize,
        count_compile: bool,
    ) -> savvy::Result<bool> {
        let slot_hit = |s: &Slot, key: &[usize]| -> bool {
            matches!(s, Slot::Skip(k) | Slot::Ready(k, _) if k.as_slice() == key)
        };
        if matches!(self.slots[i][0], Slot::Never) {
            return Ok(false);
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
            if count_compile {
                self.stats[2] += 1;
            }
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
        Ok(true)
    }

    fn record_decline(&mut self, i: usize, st: SEXP, ctx_st: &mut SEXP) -> savvy::Result<()> {
        self.stats[1] += 1;
        // a step that keeps declining for this schema is left to R until the
        // schema changes: each attempt costs its inputs' checks for nothing
        self.declines[i] += 1;
        if self.declines[i] >= DECLINES_BEFORE_SKIP {
            self.declines[i] = 0;
            let (key, r_step) = match &self.slots[i][0] {
                Slot::Ready(k, p) => (k.clone(), p.r_step()),
                _ => return Ok(()),
            };
            self.slots[i][0] = Slot::Skip(key.clone());
            // rules and globals: R evaluates the formulas, still from this loop
            if matches!(self.kinds[i], 1 | 2) && !r_step {
                if *ctx_st != st {
                    self.put(st)?;
                    *ctx_st = st;
                }
                let d = call_r(&self.prep, &[-(i as i32) - 1])?;
                if d.get() != rapi_nil() {
                    self.slots[i][0] = Slot::Ready(key, Box::new(parse_plan(d)?));
                }
            }
        }
        Ok(())
    }

    /// Bind the current `.Random.seed` (`NULL` when there is none) as `saved` in the
    /// context environment, where `seg()` restores it from after a decline. The
    /// object itself, not a copy: R's generator writes a new one when it draws.
    fn save_seed(&self) -> savvy::Result<()> {
        if crate::rng::is_fast_active() && crate::rng::is_r_seed_clean() {
            return Ok(());
        }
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
        }?;
        if crate::rng::is_fast_active() {
            crate::rng::mark_r_seed_clean();
        }
        Ok(())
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
        if !self.ensure_schema_key(st, schema_dirty)? {
            return Ok(StepOutcome::Decline);
        }
        let base_len = self.base_key_len;
        let has_nbv = self.kinds[i] == 3
            && self.slots[i].iter().any(|s| {
                matches!(s, Slot::Ready(k, p) if p.nbv.is_some() && k.as_slice() == &self.key_buf[..base_len])
            });
        if self.kinds[i] == 3 && !has_nbv {
            // a neighbour index is built for these edges and this many agents
            let edges = find_str(st, b"edges")?.map_or(0, |e| elt(st, e) as usize);
            let sp_edges = find_str(st, b"space_edges")?.map_or(0, |e| elt(st, e) as usize);
            let gs = find_str(st, b"groups")?.map_or_else(rapi_nil, |g| elt(st, g));
            let n: usize = group_sizes(gs).into_iter().sum();
            self.key_buf.extend([edges, sp_edges, n]);
        }
        if !self.prepare_slot(i, st, ctx_st, base_len, true)? {
            return Ok(StepOutcome::Decline);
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
                    Ok(match clear_r_match(st)? {
                        Some(h) => StepOutcome::NewState(h),
                        None => StepOutcome::SameState,
                    })
                }
                None => {
                    self.record_decline(i, st, ctx_st)?;
                    Ok(StepOutcome::Decline)
                }
            };
        }
        let direct = plan.groups.iter().any(|g| !g.direct.is_empty());
        if direct {
            // what an R error raised by one of its rules is reported with
            let (at_sym, st_sym, env) = (self.syms.at_sym.get(), self.st_sym, self.ctx.get());
            // SAFETY: main thread; the symbols, the context and `st` are kept.
            unsafe {
                rapi::protect(move || {
                    let at = rapi::Rf_protect(rapi::Rf_ScalarInteger(i as i32 + 1));
                    rapi::Rf_defineVar(at_sym, at, env);
                    rapi::Rf_defineVar(st_sym, st, env);
                    rapi::Rf_unprotect(1);
                })
            }?;
            *ctx_st = st;
        }
        let done = exec(plan, st, self.cur_match.as_ref())?;
        if direct {
            let (at_sym, env) = (self.syms.at_sym.get(), self.ctx.get());
            // SAFETY: as above.
            unsafe { rapi::protect(move || rapi::Rf_defineVar(at_sym, rapi::R_NilValue, env)) }?;
        }
        match done {
            Some(h) => {
                self.stats[if plan.r_step() { 3 } else { 0 }] += 1;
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
                self.record_decline(i, st, ctx_st)?;
                Ok(StepOutcome::Decline)
            }
        }
    }

    /// The measures (`k = 0`), checks (`k = 1`), or `until` (`k = 2`) of the state
    /// natively as raw `Vals` (zero R allocations), or `None`.
    fn try_tick_vals(
        &mut self,
        k: usize,
        st: SEXP,
        ctx_st: &mut SEXP,
        schema_dirty: &mut bool,
    ) -> savvy::Result<Option<(Vec<Vals<'static>>, Vec<i32>)>> {
        if !self.ensure_schema_key(st, schema_dirty)? {
            return Ok(None);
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
        rules::eval_tick_vals(plan, st)
    }

    /// A recorded tick's groups into `scols` (streaming column buffers, keeping `PRIVATE_SEXPS`
    /// intact across ticks) or `slog` (fallback list stacked after the run).
    fn log_groups(
        &self,
        keep_now: bool,
        slog: &Sexp,
        scols: &mut Option<SnapCols>,
        t: i32,
        st: SEXP,
    ) -> savvy::Result<()> {
        let t = t as usize;
        // SAFETY: reading a type tag.
        if !keep_now || unsafe { rapi::TYPEOF(slog.0) } != VECSXP || t >= len(slog.0) {
            return Ok(());
        }
        if let Some(ref mut sc) = scols {
            if sc.try_push(st, t)? {
                return Ok(());
            }
            let old = scols.take().expect("scols present");
            old.spill(slog.0)?;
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
        if self.ensure_schema_key(st, schema_dirty)?
            && self.prepare_slot(i, st, ctx_st, self.base_key_len, false)?
        {
            if let Slot::Ready(_, plan) = &self.slots[i][0] {
                if let Some(b) = exec_global_bool(plan, st)? {
                    return Ok(b);
                }
            }
        }
        self.sync_for_r(cur_st, ctx_st, false)?;
        let r = call_r(&self.until, &[i as i32 + 1])?;
        Ok(r_flag(r.get()))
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
            let mut gcols = if glog_ok && ticks > 0 {
                GlobalCols::try_init(cur_st.get(), ticks as usize + 1)?
            } else {
                None
            };
            let mut mcols = if glog_ok && ticks > 0 && has_m && !r_close {
                let m0 = elt(mlog.0, 0);
                // SAFETY: `mlog` is the run's own list of length `ticks + 1 >= 2`.
                unsafe { rapi::SET_VECTOR_ELT(mlog.0, 0, rapi_nil()) };
                if m0 != rapi_nil() {
                    GlobalCols::try_init_list(m0, ticks as usize + 1)?
                } else {
                    None
                }
            } else {
                if glog_ok {
                    unsafe { rapi::SET_VECTOR_ELT(mlog.0, 0, rapi_nil()) };
                }
                None
            };
            let n_keep = keep_t.iter().filter(|&&b| b).count();
            let mut scols = if glog_ok
                && ticks > 0
                && (n_keep >= 2 || (has_u && !record_globals && n_keep >= 1))
            {
                let mut sc = SnapCols::new(n_keep.max(2));
                if keep_t.first() == Some(&true) && !sc.try_push(cur_st.get(), 0)? {
                    None
                } else {
                    Some(sc)
                }
            } else {
                None
            };
            for t in 1..=ticks {
                if (t & 63) == 1 {
                    // SAFETY: main thread; `R_CheckUserInterrupt` longjmps on Ctrl-C,
                    // caught by `protect` so Rust frames drop cleanly.
                    unsafe { rapi::protect(|| rapi::R_CheckUserInterrupt()) }?;
                }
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
                            if let Some(h) = clear_r_match(cur_st.get())? {
                                cur_st = h;
                            }
                        } else {
                            self.cur_match = None;
                            if let Some(m) = self.stash[b].take() {
                                cur_st =
                                    set_named(cur_st.get(), self.syms.match_ch.get(), m.get())?;
                            } else if let Some(h) = clear_r_match(cur_st.get())? {
                                cur_st = h;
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
                        let restore = i32::from(self.saved);
                        self.stats[3] += 1;
                        self.run_r_state(
                            seg,
                            &[i as i32 + 1, i as i32 + 1, restore],
                            &mut cur_st,
                            &mut ctx_st,
                            &mut schema_dirty,
                        )?;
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
                    self.stats[3] += 1;
                    self.run_r_state(
                        seg,
                        &[i as i32 + 1, j as i32 + 1, 0],
                        &mut cur_st,
                        &mut ctx_st,
                        &mut schema_dirty,
                    )?;
                    // a run of R steps is booked on its first step
                    if let Some(t0) = t0 {
                        self.times[i] += t0.elapsed().as_secs_f64() * 1e6;
                    }
                    i = j + 1;
                }
                let stop_now = if has_u {
                    let nat = match self.try_tick_vals(
                        2,
                        cur_st.get(),
                        &mut ctx_st,
                        &mut schema_dirty,
                    )? {
                        Some((res, boxed)) if res.len() == 1 && boxed.first() != Some(&1) => {
                            match &res[0] {
                                Vals::Lgl(b) if b.len() == 1 => Some(b[0] == 1),
                                _ => None,
                            }
                        }
                        _ => None,
                    };
                    match nat {
                        Some(b) => b,
                        None => {
                            self.sync_for_r(&mut cur_st, &mut ctx_st, false)?;
                            r_flag(call_r(&self.until, &[0])?.get())
                        }
                    }
                } else {
                    false
                };
                let next = if !stop_now && t < ticks { t + 1 } else { 0 };
                let keep_now =
                    keep_t.get(t as usize) == Some(&true) || (stop_now && !record_globals);
                // measures and checks natively; anything else (a decline,
                // a check that is not TRUE) closes the tick through R, which
                // computes them itself and raises what it raises
                let mvals = if glog_ok && !need[t as usize] && has_m {
                    self.try_tick_vals(0, cur_st.get(), &mut ctx_st, &mut schema_dirty)?
                } else {
                    None
                };
                let mut native = glog_ok && !need[t as usize] && (!has_m || mvals.is_some());
                if native && has_c {
                    native = match self.try_tick_vals(
                        1,
                        cur_st.get(),
                        &mut ctx_st,
                        &mut schema_dirty,
                    )? {
                        Some((res, boxed)) => res.iter().enumerate().all(|(i, v)| {
                            boxed.get(i) != Some(&1)
                                && matches!(v, Vals::Lgl(b) if b.len() == 1 && b[0] == 1)
                        }),
                        None => false,
                    };
                }
                if !native {
                    if let Some(gc) = gcols.take() {
                        gc.spill(glog.0)?;
                    }
                    if let Some(mc) = mcols.take() {
                        mc.spill(mlog.0)?;
                    }
                    self.run_r_state(
                        tick,
                        &[t, next],
                        &mut cur_st,
                        &mut ctx_st,
                        &mut schema_dirty,
                    )?;
                    self.log_groups(keep_now, &slog, &mut scols, t, cur_st.get())?;
                    if stop_now {
                        break;
                    }
                    continue;
                }
                if r_close {
                    self.sync_for_r(&mut cur_st, &mut ctx_st, false)?;
                    call_r(&self.tick, &[-t, 0])?;
                }
                let st = cur_st.get();
                self.log_groups(keep_now, &slog, &mut scols, t, st)?;
                if let Some((ref res, ref boxed)) = mvals {
                    let pushed_m = if let Some(ref mut mc) = mcols {
                        if mc.try_push_vals(res, boxed)? {
                            true
                        } else {
                            mc.spill(mlog.0)?;
                            mcols = None;
                            false
                        }
                    } else {
                        false
                    };
                    if !pushed_m {
                        let m = rules::tick_vals_to_r_list(res, boxed)?;
                        // SAFETY: main thread; `mlog` is the run's own log list, `t <= ticks`.
                        unsafe { rapi::SET_VECTOR_ELT(mlog.0, t as isize, m.get()) };
                    }
                }
                // `global_log[[t + 1]]`'s globals, then `st$match <- NULL;
                // st$tick <- next` (as the R callback does)
                let gl = find_str(st, b"globals")?.map_or_else(rapi_nil, |i| elt(st, i));
                let pushed = if let Some(ref mut gc) = gcols {
                    if gc.try_push(gl)? {
                        true
                    } else {
                        gc.spill(glog.0)?;
                        gcols = None;
                        false
                    }
                } else {
                    false
                };
                if !pushed {
                    private_remove_tree(gl);
                    // SAFETY: main thread; `glog` is the run's own log list (no other R
                    // value aliases it), `t <= ticks` is in range, `gl` is protected
                    // by the state.
                    unsafe { rapi::SET_VECTOR_ELT(glog.0, t as isize, gl) };
                }
                self.cur_match = None;
                if stop_now {
                    break;
                }
                if next > 0 {
                    let s1 = clear_r_match(st)?;
                    let base = s1.as_ref().map_or(st, |h| h.get());
                    let tick_idx = find(names_of(base)?, tick_ch);
                    cur_st = set_tick(base, tick_idx, next)?;
                }
            }
            if let Some(gc) = gcols.take() {
                gc.finish(glog.0)?;
            }
            if let Some(mc) = mcols.take() {
                mc.finish(mlog.0)?;
            }
            if let Some(sc) = scols.take() {
                sc.finish(slog.0)?;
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
