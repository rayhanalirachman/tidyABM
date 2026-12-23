//! A fused kernel for elementwise rules: a rule's [`Node`] tree compiled into a typed
//! register program that runs over chunks of [`CHUNK`] rows, so the intermediates stay in
//! the cache and nothing is allocated but the results. It reproduces `expr::eval` bit
//! for bit; whatever it cannot (an unsupported node, or a value where `eval` declines)
//! is left to the tree evaluator, which is told so by [`Fallback`].

use crate::calls::Fun;
use crate::expr::{
    ext1, libm_in_place, libm_warns, Bin, Host, Konst, Libm, Node, Red, Sc, Un, Vals,
};
use crate::sample::{DrawTest, Gated, NA_INT};
use std::borrow::Cow;
use std::cell::{Cell, RefCell};
use std::sync::OnceLock;

/// Rows per chunk: eight registers of doubles fit the L1 cache.
pub const CHUNK: usize = 1024;

/// The program cannot give `eval`'s answer here; run the tree evaluator.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Fallback;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Ty {
    Lgl,
    Int,
    Dbl,
    Str,
}

impl Ty {
    fn bank(self) -> usize {
        match self {
            Ty::Lgl | Ty::Int => 0,
            Ty::Dbl => 1,
            Ty::Str => 2,
        }
    }

    fn of(v: &Vals<'_>) -> Ty {
        match v {
            Vals::Lgl(_) => Ty::Lgl,
            Vals::Int(_) => Ty::Int,
            Vals::Dbl(_) => Ty::Dbl,
            Vals::Str(_) => Ty::Str,
        }
    }

    fn int_like(self) -> bool {
        matches!(self, Ty::Lgl | Ty::Int)
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Src {
    /// a register (a virtual one while compiling)
    Reg(usize),
    In(usize),
    /// the k-th pre-drawn `runif` site
    Site(usize),
    /// a result buffer of an earlier rule
    Out(usize),
    /// a row value an earlier phase kept
    Spill(usize),
    KI(i32),
    KD(f64),
    KS(usize),
}

/// An operand: where it is, its type, and whether it is one value for all rows.
#[derive(Clone, Copy, Debug)]
struct Opd {
    src: Src,
    ty: Ty,
    sc: bool,
}

impl Opd {
    fn same(&self, o: &Opd) -> bool {
        self.ty == o.ty
            && match (self.src, o.src) {
                // 0 and -0 are two constants
                (Src::KD(a), Src::KD(b)) => a.to_bits() == b.to_bits(),
                (a, b) => a == b,
            }
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum K {
    NegD,
    NegI,
    NotL,
    AndL,
    OrL,
    /// `Add`, `Sub`, `Mul` of integers, declining on overflow
    IntArith(Bin),
    DivI,
    DblArith(Bin),
    /// two of them: `(a . b) . c`, or `c . (a . b)` when not `true`
    DblArith2(Bin, Bin, bool),
    CmpI(Bin),
    CmpD(Bin),
    CmpS(Bin),
    IsNa(Ty),
    IsFinite(Ty),
    IsInf(Ty),
    IsNaN(Ty),
    I2D,
    D2I,
    Libm(Libm),
    AbsI,
    AbsD,
    Round0,
    Pow2D,
    Pow2I,
    PMinMaxI(bool),
    PMinMaxD(bool),
    /// `if_else` over the bank
    Sel(usize),
    /// `case_when` over the bank with this many conditions and a default or not
    Case(usize, usize, bool),
    /// base `if` among single values over the bank (declines an `NA` condition)
    If(usize),
    /// `min()`/`max()` of single values: want `max`, `na.rm`, whether doubles
    Ext(bool, bool, bool),
    /// a reduction of the first operand (at the rows of the second): `na.rm`, and the
    /// first operand's type; one value, known once a phase has seen every row
    Red(RedKind, bool, Ty),
    Store,
    /// keep a row value for a later phase
    Spill,
}

#[derive(Clone, Debug)]
struct Op {
    k: K,
    s: Vec<Opd>,
    /// the register written (the result buffer for `Store`)
    d: usize,
    /// the result is one value, computed once
    sc: bool,
}

#[derive(Clone, Copy, Debug)]
enum OutSpec {
    /// a result buffer of `bank`, of type `ty`
    Buf(Ty, usize),
    /// one value
    One(Opd),
    /// an input, unchanged
    Pass(usize),
}

/// The inputs' types and which are one value (not one per row).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct InSig(Ty, bool);

/// A pass over all rows that ends in the reductions `reds`.
#[derive(Debug)]
struct Phase {
    pro: Vec<Op>,
    body: Vec<Op>,
    reds: Vec<Op>,
}

/// A compiled set of rules over inputs of the types it was compiled for.
#[derive(Debug)]
pub struct FusedProg {
    sig: Vec<InSig>,
    /// the passes before the last, each giving reductions the ones after it read
    pre: Vec<Phase>,
    nspills: [usize; 3],
    /// operations computing one value, run once
    pro: Vec<Op>,
    /// operations over each chunk
    body: Vec<Op>,
    nregs: [usize; 3],
    nouts: [usize; 3],
    outs: Vec<OutSpec>,
    sites: usize,
    na_real: f64,
    na_str: usize,
    nan: f64,
    infallible: bool,
    cond: Option<CondSpec>,
    gate: Option<GateSpec>,
    red: Option<RedSpec>,
    in_place: OnceLock<InPlace>,
    into_outs: OnceLock<Vec<(Op, bool)>>,
}

/// How the last pass writes its results into the columns ([`FusedProg::eval_into_cols`]).
#[derive(Debug)]
struct InPlace {
    target_ins: Vec<Option<usize>>,
    masked: bool,
    /// for each operation: whether it runs at all
    runs: Vec<bool>,
    /// for each operation: the result it writes straight into its column
    direct: Vec<Option<usize>>,
    /// for each operation: the condition without which its value is not used
    guard: Vec<Option<usize>>,
    /// for each operation: the condition it computes
    gives: Vec<Option<usize>>,
    conds: Vec<Opd>,
    /// for each result: the register it is in at the end of a chunk, if one
    reg: Vec<Option<usize>>,
    /// for each result `if_else(c, new, <its column>)`: `c`
    out_guard: Vec<Option<usize>>,
}

#[derive(Clone, Copy, Debug)]
struct CondSpec {
    cond: Opd,
    new: Opd,
    target: usize,
}

#[derive(Clone, Copy, Debug)]
struct GateSpec {
    cond: Opd,
    auto_true: Option<Opd>,
    thresh: Opd,
    thresh_exp: bool,
    op: Bin,
    runif_left: bool,
    new: Opd,
    target: usize,
}

impl GateSpec {
    /// [`Gated::decide`] on one chunk.
    fn decide<'g>(
        &self,
        run: &Run<'_, '_>,
        c0: usize,
        len: usize,
        draw: &mut impl FnMut(&mut [f64]),
        gated: &'g mut Gated,
    ) -> Option<(&'g [i32], &'g [u32])> {
        let Vw::V(g) = run.v::<i32>(self.cond, c0, len) else {
            return None;
        };
        let auto = self.auto_true.map(|a| match run.v::<i32>(a, c0, len) {
            Vw::V(a) => Cow::Borrowed(a),
            Vw::S(a) => Cow::Owned(vec![a; len]),
        });
        let (lt, gt) = (
            matches!(self.op, Bin::Lt | Bin::Le),
            matches!(self.op, Bin::Gt | Bin::Ge),
        );
        let test = DrawTest {
            lt: if self.runif_left { lt } else { gt },
            eq: matches!(self.op, Bin::Le | Bin::Ge),
            gt: if self.runif_left { gt } else { lt },
            exp: self.thresh_exp,
        };
        let thresh = run.v::<f64>(self.thresh, c0, len);
        let thresh = match &thresh {
            Vw::V(x) => x,
            Vw::S(x) => std::slice::from_ref(x),
        };
        Some(gated.decide(g, auto.as_deref(), thresh, test, draw))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum RedKind {
    Sum,
    Mean,
    Any,
    All,
}

#[derive(Clone, Copy, Debug)]
struct RedSpec {
    kind: RedKind,
    na_rm: bool,
    val: Opd,
    mask: Option<Opd>,
}

/// What a reduction has seen so far.
#[derive(Clone, Copy, Default)]
struct Acc {
    dbl: f64,
    int: i64,
    cnt: usize,
    has_na: bool,
    hit: bool,
}

/// Destination slice for direct in-place chunked writes (`eval_into_cols`).
pub enum OutSlice<'a> {
    Dbl(&'a mut [f64]),
    Int(&'a mut [i32]),
    Lgl(&'a mut [i32]),
}

impl OutSlice<'_> {
    #[inline]
    fn len(&self) -> usize {
        match self {
            OutSlice::Dbl(s) => s.len(),
            OutSlice::Int(s) | OutSlice::Lgl(s) => s.len(),
        }
    }

    #[inline]
    fn ty(&self) -> Ty {
        match self {
            OutSlice::Dbl(_) => Ty::Dbl,
            OutSlice::Int(_) => Ty::Int,
            OutSlice::Lgl(_) => Ty::Lgl,
        }
    }

    fn chunk(&mut self, c0: usize, len: usize) -> OutSlice<'_> {
        match self {
            OutSlice::Dbl(s) => OutSlice::Dbl(&mut s[c0..c0 + len]),
            OutSlice::Int(s) => OutSlice::Int(&mut s[c0..c0 + len]),
            OutSlice::Lgl(s) => OutSlice::Lgl(&mut s[c0..c0 + len]),
        }
    }

    fn view(&self, c0: usize, len: usize) -> InChunk<'_> {
        match self {
            OutSlice::Dbl(s) => InChunk::Dbl(&s[c0..c0 + len]),
            OutSlice::Int(s) | OutSlice::Lgl(s) => InChunk::Int(&s[c0..c0 + len]),
        }
    }
}

/// Read-only per-chunk override for an input column that aliases one of `dsts`.
#[derive(Clone, Copy)]
enum InChunk<'a> {
    Dbl(&'a [f64]),
    Int(&'a [i32]),
}

/// The rows a conditional update changes, and their new values.
#[derive(Debug)]
pub struct Sparse {
    pub rows: Vec<u32>,
    pub vals: Vals<'static>,
}

impl Sparse {
    /// The whole column `target` with these changes made.
    pub fn expand(&self, target: &Vals<'_>) -> Vals<'static> {
        fn put<T: Copy>(old: &[T], rows: &[u32], new: &[T]) -> Vec<T> {
            let mut o = old.to_vec();
            for (&r, &v) in rows.iter().zip(new) {
                o[r as usize] = v;
            }
            o
        }
        match (target, &self.vals) {
            (Vals::Lgl(t), Vals::Lgl(v)) => Vals::Lgl(Cow::Owned(put(t, &self.rows, v))),
            (Vals::Int(t), Vals::Int(v)) => Vals::Int(Cow::Owned(put(t, &self.rows, v))),
            (Vals::Dbl(t), Vals::Dbl(v)) => Vals::Dbl(Cow::Owned(put(t, &self.rows, v))),
            (Vals::Str(t), Vals::Str(v)) => Vals::Str(Cow::Owned(put(t, &self.rows, v))),
            _ => unreachable!("a conditional update keeps the target's type"),
        }
    }
}

/// Registers and result buffers by bank (`i32`, `f64`, string addresses).
#[derive(Default)]
struct Regs {
    i: Vec<Vec<i32>>,
    d: Vec<Vec<f64>>,
    s: Vec<Vec<usize>>,
}

impl Regs {
    fn ensure_chunks(&mut self, n: [usize; 3]) {
        fn grow<T: Default + Clone>(v: &mut Vec<Vec<T>>, k: usize) {
            while v.len() < k {
                v.push(vec![T::default(); CHUNK]);
            }
        }
        grow(&mut self.i, n[0]);
        grow(&mut self.d, n[1]);
        grow(&mut self.s, n[2]);
    }
}

/// Registers and reusable buffers kept between runs.
#[derive(Default)]
pub struct FusedScratch {
    regs: Regs,
    /// Per-chunk `runif` site buffers for zero-allocation fast-RNG chunk evaluation.
    site_chunks: Vec<Vec<f64>>,
    /// Per-chunk output staging buffers for multi-target in-place writes.
    out_chunks: Regs,
    /// Reusable full-length output buffers for chunked segment reductions (`eval_into_scratch`).
    out_bufs: Regs,
    gated: Option<Box<Gated>>,
    /// Full-length row values kept from one phase to a later one.
    spills: Regs,
}

#[derive(Clone, Copy)]
enum Vw<'a, T> {
    S(T),
    V(&'a [T]),
}

#[inline(always)]
fn at<T: Copy>(v: Vw<'_, T>, i: usize) -> T {
    match v {
        Vw::S(x) => x,
        Vw::V(s) => s[i],
    }
}

trait Lane: Copy + 'static {
    fn regs(r: &Regs) -> &Vec<Vec<Self>>;
    fn regs_mut(r: &mut Regs) -> &mut Vec<Vec<Self>>;
    fn of<'v>(v: &'v Vals<'_>) -> &'v [Self];
    fn k(s: Src) -> Self;
    fn site(s: &[f64]) -> &[Self];
    fn dst(d: OutSlice<'_>) -> &mut [Self];
    fn same(a: Self, b: Self) -> bool;
    /// `a` if `c`, else `b`, without a branch (a random condition mispredicts one in two).
    fn pick(c: bool, a: Self, b: Self) -> Self;
}

impl Lane for i32 {
    fn regs(r: &Regs) -> &Vec<Vec<i32>> {
        &r.i
    }
    fn regs_mut(r: &mut Regs) -> &mut Vec<Vec<i32>> {
        &mut r.i
    }
    fn of<'v>(v: &'v Vals<'_>) -> &'v [i32] {
        match v {
            Vals::Lgl(x) | Vals::Int(x) => x,
            _ => unreachable!("input types are checked against the signature"),
        }
    }
    fn k(s: Src) -> i32 {
        match s {
            Src::KI(x) => x,
            _ => unreachable!("a constant of another type"),
        }
    }
    fn site(_: &[f64]) -> &[i32] {
        unreachable!("sites are doubles")
    }
    fn dst(d: OutSlice<'_>) -> &mut [i32] {
        match d {
            OutSlice::Int(s) | OutSlice::Lgl(s) => s,
            OutSlice::Dbl(_) => unreachable!("column types are checked against the results"),
        }
    }
    fn same(a: i32, b: i32) -> bool {
        a == b
    }
    fn pick(c: bool, a: i32, b: i32) -> i32 {
        let m = -i32::from(c);
        (a & m) | (b & !m)
    }
}

impl Lane for f64 {
    fn regs(r: &Regs) -> &Vec<Vec<f64>> {
        &r.d
    }
    fn regs_mut(r: &mut Regs) -> &mut Vec<Vec<f64>> {
        &mut r.d
    }
    fn of<'v>(v: &'v Vals<'_>) -> &'v [f64] {
        match v {
            Vals::Dbl(x) => x,
            _ => unreachable!("input types are checked against the signature"),
        }
    }
    fn k(s: Src) -> f64 {
        match s {
            Src::KD(x) => x,
            _ => unreachable!("a constant of another type"),
        }
    }
    fn site(s: &[f64]) -> &[f64] {
        s
    }
    fn dst(d: OutSlice<'_>) -> &mut [f64] {
        match d {
            OutSlice::Dbl(s) => s,
            _ => unreachable!("column types are checked against the results"),
        }
    }
    fn same(a: f64, b: f64) -> bool {
        a.to_bits() == b.to_bits()
    }
    fn pick(c: bool, a: f64, b: f64) -> f64 {
        let m = 0u64.wrapping_sub(u64::from(c));
        f64::from_bits((a.to_bits() & m) | (b.to_bits() & !m))
    }
}

impl Lane for usize {
    fn regs(r: &Regs) -> &Vec<Vec<usize>> {
        &r.s
    }
    fn regs_mut(r: &mut Regs) -> &mut Vec<Vec<usize>> {
        &mut r.s
    }
    fn of<'v>(v: &'v Vals<'_>) -> &'v [usize] {
        match v {
            Vals::Str(x) => x,
            _ => unreachable!("input types are checked against the signature"),
        }
    }
    fn k(s: Src) -> usize {
        match s {
            Src::KS(x) => x,
            _ => unreachable!("a constant of another type"),
        }
    }
    fn site(_: &[f64]) -> &[usize] {
        unreachable!("sites are doubles")
    }
    fn dst(_: OutSlice<'_>) -> &mut [usize] {
        unreachable!("strings are not written in place")
    }
    fn same(a: usize, b: usize) -> bool {
        a == b
    }
    fn pick(c: bool, a: usize, b: usize) -> usize {
        let m = 0usize.wrapping_sub(usize::from(c));
        (a & m) | (b & !m)
    }
}

// Registers always hold CHUNK elements, so the loops below write a fixed-length slice
// and vectorise.
#[inline(never)]
fn m1<A: Copy, O: Copy>(a: Vw<'_, A>, len: usize, o: &mut [O], mut f: impl FnMut(A) -> O) {
    let o = &mut o[..len];
    match a {
        Vw::S(x) => o.fill(f(x)),
        Vw::V(s) => {
            for (d, &x) in o.iter_mut().zip(s) {
                *d = f(x);
            }
        }
    }
}

#[inline(never)]
fn m2<A: Copy, B: Copy, O: Copy>(
    a: Vw<'_, A>,
    b: Vw<'_, B>,
    len: usize,
    o: &mut [O],
    mut f: impl FnMut(A, B) -> O,
) {
    let o = &mut o[..len];
    match (a, b) {
        (Vw::S(x), Vw::S(y)) => o.fill(f(x, y)),
        (Vw::S(x), Vw::V(t)) => {
            for (d, &y) in o.iter_mut().zip(t) {
                *d = f(x, y);
            }
        }
        (Vw::V(s), Vw::S(y)) => {
            for (d, &x) in o.iter_mut().zip(s) {
                *d = f(x, y);
            }
        }
        (Vw::V(s), Vw::V(t)) => {
            for ((d, &x), &y) in o.iter_mut().zip(s).zip(t) {
                *d = f(x, y);
            }
        }
    }
}

/// `f(a, b, c)` per row, `a` and `b` not both one value.
#[inline(never)]
fn m3(
    a: Vw<'_, f64>,
    b: Vw<'_, f64>,
    c: Vw<'_, f64>,
    len: usize,
    o: &mut [f64],
    f: impl Fn(f64, f64, f64) -> f64,
) {
    let o = &mut o[..len];
    match (a, b, c) {
        (Vw::V(a), Vw::V(b), Vw::V(c)) => {
            for (((d, &a), &b), &c) in o.iter_mut().zip(a).zip(b).zip(c) {
                *d = f(a, b, c);
            }
        }
        (Vw::V(a), Vw::V(b), Vw::S(c)) => {
            for ((d, &a), &b) in o.iter_mut().zip(a).zip(b) {
                *d = f(a, b, c);
            }
        }
        (Vw::V(a), Vw::S(b), Vw::V(c)) => {
            for ((d, &a), &c) in o.iter_mut().zip(a).zip(c) {
                *d = f(a, b, c);
            }
        }
        (Vw::V(a), Vw::S(b), Vw::S(c)) => {
            for (d, &a) in o.iter_mut().zip(a) {
                *d = f(a, b, c);
            }
        }
        (Vw::S(a), Vw::V(b), Vw::V(c)) => {
            for ((d, &b), &c) in o.iter_mut().zip(b).zip(c) {
                *d = f(a, b, c);
            }
        }
        (Vw::S(a), Vw::V(b), Vw::S(c)) => {
            for (d, &b) in o.iter_mut().zip(b) {
                *d = f(a, b, c);
            }
        }
        (Vw::S(a), Vw::S(b), _) => {
            for (i, d) in o.iter_mut().enumerate() {
                *d = f(a, b, at(c, i));
            }
        }
    }
}

/// `f(...f(f(a1, a2), a3)...)` per row, one argument after the other.
#[inline(always)]
fn fold<'a, T: Lane>(
    mut args: impl Iterator<Item = Vw<'a, T>>,
    len: usize,
    o: &mut [T],
    f: impl Fn(T, T) -> T,
) {
    let o = &mut o[..len];
    let two = match (args.next(), args.next()) {
        (Some(p), Some(q)) => (p, q),
        _ => unreachable!("pmin()/pmax() of one or none is not compiled"),
    };
    match two {
        (Vw::S(p), Vw::S(q)) => o.fill(f(p, q)),
        (Vw::S(p), Vw::V(t)) => o.iter_mut().zip(t).for_each(|(r, &q)| *r = f(p, q)),
        (Vw::V(s), Vw::S(q)) => o.iter_mut().zip(s).for_each(|(r, &p)| *r = f(p, q)),
        (Vw::V(s), Vw::V(t)) => {
            for ((r, &p), &q) in o.iter_mut().zip(s).zip(t) {
                *r = f(p, q);
            }
        }
    }
    for a in args {
        match a {
            Vw::S(q) => o.iter_mut().for_each(|r| *r = f(*r, q)),
            Vw::V(s) => o.iter_mut().zip(s).for_each(|(r, &q)| *r = f(*r, q)),
        }
    }
}

/// Whether a condition (`TRUE`, `FALSE`, `NA`) is `NA` somewhere.
fn has_na(c: &[i32]) -> bool {
    c.iter().fold(0, |any, &c| any | c) < 0
}

/// `if_else()`'s pick per row.
fn sel2<T: Lane>(c: Vw<'_, i32>, t: Vw<'_, T>, f: Vw<'_, T>, na: T, len: usize, o: &mut [T]) {
    let pick = |ci: i32, tv: T, fv: T| T::pick(ci != 0, tv, fv);
    let o = &mut o[..len];
    match c {
        Vw::V(c) if !has_na(c) => sel_by(c, t, f, o, pick),
        Vw::V(c) => sel_by(c, t, f, o, |ci, tv, fv| {
            T::pick(ci == NA_INT, na, pick(ci, tv, fv))
        }),
        // a scalar condition: all three are one value (checked by the compiler)
        Vw::S(c) => o.fill(T::pick(c == NA_INT, na, pick(c, at(t, 0), at(f, 0)))),
    }
}

#[inline(never)]
fn sel_by<T: Lane>(
    c: &[i32],
    t: Vw<'_, T>,
    f: Vw<'_, T>,
    o: &mut [T],
    sel: impl Fn(i32, T, T) -> T,
) {
    match (t, f) {
        (Vw::V(t), Vw::V(f)) => {
            for (((d, &c), &t), &f) in o.iter_mut().zip(c).zip(t).zip(f) {
                *d = sel(c, t, f);
            }
        }
        (Vw::V(t), Vw::S(f)) => {
            for ((d, &c), &t) in o.iter_mut().zip(c).zip(t) {
                *d = sel(c, t, f);
            }
        }
        (Vw::S(t), Vw::V(f)) => {
            for ((d, &c), &f) in o.iter_mut().zip(c).zip(f) {
                *d = sel(c, t, f);
            }
        }
        (Vw::S(t), Vw::S(f)) => {
            for (d, &c) in o.iter_mut().zip(c) {
                *d = sel(c, t, f);
            }
        }
    }
}

/// [`sel2`] where the value for `FALSE` is the one in place.
fn sel_into<T: Lane>(c: &[i32], t: Vw<'_, T>, na: T, o: &mut [T]) {
    #[inline(never)]
    fn by<T: Lane>(c: &[i32], t: Vw<'_, T>, o: &mut [T], sel: impl Fn(i32, T, T) -> T) {
        match t {
            Vw::V(t) => {
                for ((d, &c), &t) in o.iter_mut().zip(c).zip(t) {
                    *d = sel(c, t, *d);
                }
            }
            Vw::S(t) => {
                for (d, &c) in o.iter_mut().zip(c) {
                    *d = sel(c, t, *d);
                }
            }
        }
    }
    let pick = |ci: i32, tv: T, fv: T| T::pick(ci != 0, tv, fv);
    if has_na(c) {
        by(c, t, o, |ci, tv, fv| {
            T::pick(ci == NA_INT, na, pick(ci, tv, fv))
        });
    } else {
        by(c, t, o, pick);
    }
}

macro_rules! cmp_dispatch {
    ($op:expr, $a:expr, $b:expr, $len:expr, $o:expr, $isna:expr) => {{
        let isna = $isna;
        match $op {
            Bin::Lt => m2($a, $b, $len, $o, |p, q| {
                i32::pick(isna(p) | isna(q), NA_INT, i32::from(p < q))
            }),
            Bin::Gt => m2($a, $b, $len, $o, |p, q| {
                i32::pick(isna(p) | isna(q), NA_INT, i32::from(p > q))
            }),
            Bin::Le => m2($a, $b, $len, $o, |p, q| {
                i32::pick(isna(p) | isna(q), NA_INT, i32::from(p <= q))
            }),
            Bin::Ge => m2($a, $b, $len, $o, |p, q| {
                i32::pick(isna(p) | isna(q), NA_INT, i32::from(p >= q))
            }),
            Bin::Eq => m2($a, $b, $len, $o, |p, q| {
                i32::pick(isna(p) | isna(q), NA_INT, i32::from(p == q))
            }),
            _ => m2($a, $b, $len, $o, |p, q| {
                i32::pick(isna(p) | isna(q), NA_INT, i32::from(p != q))
            }),
        }
    }};
}

// ---------------------------------------------------------------------------------
// Compilation
// ---------------------------------------------------------------------------------

struct Cx {
    sig: Vec<InSig>,
    cur: Vec<Opd>,
    ops: Vec<Op>,
    nv: [usize; 3],
    cse: Vec<Option<Opd>>,
    locals: Vec<Option<Opd>>,
    sites: usize,
    nouts: [usize; 3],
    na_real: f64,
    na_str: usize,
    /// whether reductions (and base `if`, `min()`, `max()` of single values) compile
    reds: bool,
}

/// The common type of branch values `if_else()`/`case_when()` select among. A bare
/// `NA` joins any type (vctrs' unspecified); other logicals do not join strings.
fn merge(vals: &[Opd]) -> Option<Ty> {
    if vals.iter().any(|v| v.ty == Ty::Str) {
        let ok = vals
            .iter()
            .all(|v| v.ty == Ty::Str || matches!((v.ty, v.src), (Ty::Lgl, Src::KI(NA_INT))));
        return ok.then_some(Ty::Str);
    }
    let rank = |t: Ty| match t {
        Ty::Lgl => 0,
        Ty::Int => 1,
        _ => 2,
    };
    let top = vals.iter().map(|v| rank(v.ty)).max()?;
    Some([Ty::Lgl, Ty::Int, Ty::Dbl][top])
}

impl Cx {
    fn reg(&mut self, ty: Ty) -> usize {
        let r = self.nv[ty.bank()];
        self.nv[ty.bank()] += 1;
        r
    }

    /// The value of operation `k` on `s`, worked out once however often it is asked for.
    fn emit(&mut self, k: K, s: Vec<Opd>, ty: Ty, sc: bool) -> Opd {
        let same = |a: &[Opd]| a.len() == s.len() && a.iter().zip(&s).all(|(a, b)| a.same(b));
        if let Some(o) = self.ops.iter().find(|o| o.k == k && same(&o.s)) {
            return Opd {
                src: Src::Reg(o.d),
                ty,
                sc,
            };
        }
        let d = self.reg(ty);
        self.ops.push(Op { k, s, d, sc });
        Opd {
            src: Src::Reg(d),
            ty,
            sc,
        }
    }

    fn as_dbl(&mut self, v: Opd) -> Option<Opd> {
        match v.ty {
            Ty::Dbl => Some(v),
            Ty::Str => None,
            _ => Some(match v.src {
                Src::KI(x) => Opd {
                    src: Src::KD(if x == NA_INT {
                        self.na_real
                    } else {
                        f64::from(x)
                    }),
                    ty: Ty::Dbl,
                    sc: true,
                },
                _ => self.emit(K::I2D, vec![v], Ty::Dbl, v.sc),
            }),
        }
    }

    fn cast_to(&mut self, v: Opd, to: Ty) -> Option<Opd> {
        if v.ty == to {
            return Some(v);
        }
        match (v.ty, to) {
            (Ty::Lgl, Ty::Int) => Some(Opd { ty: Ty::Int, ..v }),
            (Ty::Lgl | Ty::Int, Ty::Dbl) => self.as_dbl(v),
            (Ty::Lgl, Ty::Str) if matches!(v.src, Src::KI(NA_INT)) => Some(Opd {
                src: Src::KS(self.na_str),
                ty: Ty::Str,
                sc: true,
            }),
            _ => None,
        }
    }

    fn cmp(&mut self, op: Bin, a: Opd, b: Opd) -> Option<Opd> {
        let sc = a.sc && b.sc;
        if a.ty == Ty::Str || b.ty == Ty::Str {
            if a.ty != b.ty || !matches!(op, Bin::Eq | Bin::Ne) {
                return None;
            }
            return Some(self.emit(K::CmpS(op), vec![a, b], Ty::Lgl, sc));
        }
        if a.ty.int_like() && b.ty.int_like() {
            return Some(self.emit(K::CmpI(op), vec![a, b], Ty::Lgl, sc));
        }
        let (a, b) = (self.as_dbl(a)?, self.as_dbl(b)?);
        Some(self.emit(K::CmpD(op), vec![a, b], Ty::Lgl, sc))
    }

    fn and(&mut self, or: bool, a: Opd, b: Opd) -> Option<Opd> {
        if a.ty != Ty::Lgl || b.ty != Ty::Lgl {
            return None;
        }
        let k = if or { K::OrL } else { K::AndL };
        Some(self.emit(k, vec![a, b], Ty::Lgl, a.sc && b.sc))
    }

    /// The operands and type of a reduction of row values.
    fn red(&mut self, node: &Node) -> Option<RedSpec> {
        let (kind, na_rm, inner) = match node {
            Node::Reduce(Red::Sum, x) => (RedKind::Sum, false, x.as_ref()),
            Node::Reduce(Red::Mean, x) => (RedKind::Mean, false, x.as_ref()),
            Node::ReduceNaRm(Red::Sum, x) => (RedKind::Sum, true, x.as_ref()),
            Node::ReduceNaRm(Red::Mean, x) => (RedKind::Mean, true, x.as_ref()),
            Node::AnyAll(any, narm, x) => (
                if *any { RedKind::Any } else { RedKind::All },
                *narm,
                x.as_ref(),
            ),
            _ => return None,
        };
        let (val, mask) = match inner {
            Node::Index(v, m) => {
                let vo = self.node(v)?;
                let mo = self.node(m)?;
                if mo.ty != Ty::Lgl || mo.sc {
                    return None;
                }
                (vo, Some(mo))
            }
            other => (self.node(other)?, None),
        };
        // one value is reduced as one value, not once per row
        if val.sc || val.ty == Ty::Str {
            return None;
        }
        // Check platform precision / exactness constraints:
        // - Any/All require logical input.
        // - Mean on double needs two-pass residual correction, so keep Mean for Int/Lgl.
        // - Sum on double is exact in f64 on aarch64/windows (where long double == double);
        //   on x86_64 Unix, defer double sum to the C long-double helper.
        match kind {
            RedKind::Any | RedKind::All => {
                if val.ty != Ty::Lgl {
                    return None;
                }
            }
            RedKind::Mean => {
                if !val.ty.int_like() {
                    return None;
                }
            }
            RedKind::Sum =>
            {
                #[cfg(not(any(target_arch = "aarch64", target_os = "windows")))]
                if val.ty == Ty::Dbl {
                    return None;
                }
            }
        }
        Some(RedSpec {
            kind,
            na_rm,
            val,
            mask,
        })
    }

    fn node(&mut self, node: &Node) -> Option<Opd> {
        match node {
            Node::Reduce(..) | Node::ReduceNaRm(..) | Node::AnyAll(..) if self.reds => {
                let r = self.red(node)?;
                let ty = match (r.kind, r.val.ty) {
                    (RedKind::Any | RedKind::All, _) => Ty::Lgl,
                    (RedKind::Sum, Ty::Int | Ty::Lgl) => Ty::Int,
                    _ => Ty::Dbl,
                };
                let s = std::iter::once(r.val).chain(r.mask).collect();
                Some(self.emit(K::Red(r.kind, r.na_rm, r.val.ty), s, ty, true))
            }
            // both branches are computed: they are single values, and neither draws nor
            // binds a local
            Node::If(c, t, Some(f))
                if self.reds
                    && !node.any_node(&mut |x| matches!(x, Node::Runif | Node::Let(..))) =>
            {
                let c = self.node(c)?;
                let t = self.node(t)?;
                let f = self.node(f)?;
                if !(c.sc && t.sc && f.sc && c.ty.int_like() && t.ty == f.ty) {
                    return None;
                }
                Some(self.emit(K::If(t.ty.bank()), vec![c, t, f], t.ty, true))
            }
            Node::Extreme(max, na_rm, args) if self.reds && (1..=8).contains(&args.len()) => {
                let mut s = Vec::with_capacity(args.len());
                for a in args {
                    s.push(self.node(a)?);
                }
                if s.iter().any(|a| !a.sc || a.ty == Ty::Str) {
                    return None;
                }
                let dbl = s.iter().any(|a| a.ty == Ty::Dbl);
                if dbl {
                    s = s
                        .into_iter()
                        .map(|a| self.as_dbl(a))
                        .collect::<Option<_>>()?;
                }
                let ty = if dbl { Ty::Dbl } else { Ty::Int };
                Some(self.emit(K::Ext(*max, *na_rm, dbl), s, ty, true))
            }
            Node::Cse(slot, last, inner) => {
                if *slot >= self.cse.len() {
                    self.cse.resize(*slot + 1, None);
                }
                let hit = if *last {
                    self.cse[*slot].take()
                } else {
                    self.cse[*slot]
                };
                if let Some(h) = hit {
                    return Some(h);
                }
                let v = self.node(inner)?;
                if !*last {
                    self.cse[*slot] = Some(v);
                }
                Some(v)
            }
            Node::Const(k) => Some(match *k {
                Konst::Lgl(x) => Opd {
                    src: Src::KI(x),
                    ty: Ty::Lgl,
                    sc: true,
                },
                Konst::Int(x) => Opd {
                    src: Src::KI(x),
                    ty: Ty::Int,
                    sc: true,
                },
                Konst::Dbl(x) => Opd {
                    src: Src::KD(x),
                    ty: Ty::Dbl,
                    sc: true,
                },
                Konst::Str(x) => Opd {
                    src: Src::KS(x),
                    ty: Ty::Str,
                    sc: true,
                },
            }),
            Node::Block(stmts) => {
                let (last, init) = stmts.split_last()?;
                for s in init {
                    self.node(s)?;
                }
                self.node(last)
            }
            Node::Let(slot, rhs) => {
                let v = self.node(rhs)?;
                if self.locals.len() <= *slot {
                    self.locals.resize(*slot + 1, None);
                }
                self.locals[*slot] = Some(v);
                Some(v)
            }
            Node::Local(slot) => self.locals.get(*slot).copied().flatten(),
            Node::Input(k) => self.cur.get(*k).copied(),
            Node::Runif => {
                let k = self.sites;
                self.sites += 1;
                Some(Opd {
                    src: Src::Site(k),
                    ty: Ty::Dbl,
                    sc: false,
                })
            }
            Node::Unary(op, x) => {
                let x = self.node(x)?;
                let sc = x.sc;
                match (*op, x.ty) {
                    (Un::Neg, Ty::Dbl) => Some(self.emit(K::NegD, vec![x], Ty::Dbl, sc)),
                    (Un::Neg, Ty::Int | Ty::Lgl) => Some(self.emit(K::NegI, vec![x], Ty::Int, sc)),
                    (Un::Not, Ty::Lgl) => Some(self.emit(K::NotL, vec![x], Ty::Lgl, sc)),
                    (Un::IsNa, t) => Some(self.emit(K::IsNa(t), vec![x], Ty::Lgl, sc)),
                    (Un::IsFinite, t) => Some(self.emit(K::IsFinite(t), vec![x], Ty::Lgl, sc)),
                    (Un::IsInfinite, t) => Some(self.emit(K::IsInf(t), vec![x], Ty::Lgl, sc)),
                    (Un::IsNaN, t) => Some(self.emit(K::IsNaN(t), vec![x], Ty::Lgl, sc)),
                    _ => None,
                }
            }
            Node::Bin(op, a, b) => {
                let a = self.node(a)?;
                let b = self.node(b)?;
                let sc = a.sc && b.sc;
                match op {
                    Bin::And | Bin::Or => self.and(*op == Bin::Or, a, b),
                    Bin::Lt | Bin::Gt | Bin::Le | Bin::Ge | Bin::Eq | Bin::Ne => {
                        self.cmp(*op, a, b)
                    }
                    Bin::Add | Bin::Sub | Bin::Mul | Bin::Div => {
                        if a.ty.int_like() && b.ty.int_like() {
                            return Some(if *op == Bin::Div {
                                self.emit(K::DivI, vec![a, b], Ty::Dbl, sc)
                            } else {
                                self.emit(K::IntArith(*op), vec![a, b], Ty::Int, sc)
                            });
                        }
                        let (a, b) = (self.as_dbl(a)?, self.as_dbl(b)?);
                        Some(self.emit(K::DblArith(*op), vec![a, b], Ty::Dbl, sc))
                    }
                }
            }
            Node::IfElse(c, t, f) => {
                let c = self.node(c)?;
                let t = self.node(t)?;
                let f = self.node(f)?;
                self.if_else(c, t, f)
            }
            Node::CaseWhen(pairs, def) => {
                let mut conds = Vec::with_capacity(pairs.len());
                let mut vals = Vec::with_capacity(pairs.len());
                for (c, v) in pairs {
                    conds.push(self.node(c)?);
                    vals.push(self.node(v)?);
                }
                let def = match def {
                    Some(d) => Some(self.node(d)?),
                    None => None,
                };
                self.case_when(conds, vals, def)
            }
            Node::PMinMax(max, args) => {
                if args.len() < 2 || args.len() > 8 {
                    return None;
                }
                let mut vals = Vec::with_capacity(args.len());
                for a in args {
                    vals.push(self.node(a)?);
                }
                let sc = vals.iter().all(|v| v.sc);
                if vals.iter().any(|v| v.ty == Ty::Str) {
                    return None;
                }
                if vals.iter().all(|v| v.ty.int_like()) {
                    return Some(self.emit(K::PMinMaxI(*max), vals, Ty::Int, sc));
                }
                let vals = vals
                    .into_iter()
                    .map(|v| self.as_dbl(v))
                    .collect::<Option<Vec<_>>>()?;
                Some(self.emit(K::PMinMaxD(*max), vals, Ty::Dbl, sc))
            }
            Node::Libm(f, x) => {
                let x = self.node(x)?;
                let x = self.as_dbl(x)?;
                Some(self.emit(K::Libm(*f), vec![x], Ty::Dbl, x.sc))
            }
            Node::Abs(x) => {
                let x = self.node(x)?;
                match x.ty {
                    Ty::Dbl => Some(self.emit(K::AbsD, vec![x], Ty::Dbl, x.sc)),
                    Ty::Int | Ty::Lgl => Some(self.emit(K::AbsI, vec![x], Ty::Int, x.sc)),
                    Ty::Str => None,
                }
            }
            Node::Cast(to_int, x) => {
                let x = self.node(x)?;
                match (*to_int, x.ty) {
                    (_, Ty::Str) => None,
                    (false, Ty::Dbl) => Some(x),
                    (false, _) => self.as_dbl(x),
                    (true, Ty::Dbl) => Some(self.emit(K::D2I, vec![x], Ty::Int, x.sc)),
                    (true, _) => Some(Opd { ty: Ty::Int, ..x }),
                }
            }
            Node::Between(x, lo, hi) => {
                let x = self.node(x)?;
                let lo = self.node(lo)?;
                let hi = self.node(hi)?;
                if [x, lo, hi].iter().any(|v| v.ty == Ty::Str) {
                    return None;
                }
                let ge = self.cmp(Bin::Ge, x, lo)?;
                let le = self.cmp(Bin::Le, x, hi)?;
                self.and(false, ge, le)
            }
            Node::Fun(Fun::Pow, args) if args.len() == 2 => {
                let is_int = matches!(&args[1], Node::Const(Konst::Int(2)));
                if !is_int && !matches!(&args[1], Node::Const(Konst::Dbl(d)) if *d == 2.0) {
                    return None;
                }
                let x = self.node(&args[0])?;
                self.node(&args[1])?;
                match x.ty {
                    Ty::Str => None,
                    Ty::Dbl => Some(self.emit(K::Pow2D, vec![x], Ty::Dbl, x.sc)),
                    // `^` of two integers keeps an `NA` operand as R's own `NA_real_`
                    _ if is_int => Some(self.emit(K::Pow2I, vec![x], Ty::Dbl, x.sc)),
                    _ => {
                        let x = self.as_dbl(x)?;
                        Some(self.emit(K::Pow2D, vec![x], Ty::Dbl, x.sc))
                    }
                }
            }
            Node::Fun(Fun::Round(false), args) if args.len() == 2 => {
                let zero = matches!(&args[1], Node::Const(Konst::Int(0)))
                    || matches!(&args[1], Node::Const(Konst::Dbl(d)) if *d == 0.0);
                if !zero {
                    return None;
                }
                let x = self.node(&args[0])?;
                self.node(&args[1])?;
                let x = self.as_dbl(x)?;
                Some(self.emit(K::Round0, vec![x], Ty::Dbl, x.sc))
            }
            _ => None,
        }
    }

    fn if_else(&mut self, c: Opd, t: Opd, f: Opd) -> Option<Opd> {
        if c.ty != Ty::Lgl || (c.sc && !(t.sc && f.sc)) {
            return None;
        }
        let to = merge(&[t, f])?;
        let (t, f) = (self.cast_to(t, to)?, self.cast_to(f, to)?);
        Some(self.emit(K::Sel(to.bank()), vec![c, t, f], to, c.sc && t.sc && f.sc))
    }

    fn case_when(
        &mut self,
        mut conds: Vec<Opd>,
        mut vals: Vec<Opd>,
        mut def: Option<Opd>,
    ) -> Option<Opd> {
        if conds.is_empty() || conds.iter().any(|c| c.ty != Ty::Lgl) {
            return None;
        }
        let (c_sc, v_sc) = (conds.iter().all(|c| c.sc), vals.iter().all(|v| v.sc));
        // dplyr declines a scalar condition with vector values; a scalar result
        // needs a scalar default too
        if (c_sc && !v_sc) || (c_sc && def.is_some_and(|d| !d.sc)) {
            return None;
        }
        // a last `TRUE ~ value` is the default
        if def.is_none() && conds.len() > 1 && matches!(conds.last()?.src, Src::KI(1)) {
            conds.pop();
            def = vals.pop();
        }
        let mut all = vals.clone();
        all.extend(def);
        let to = merge(&all)?;
        let mut s = conds.clone();
        for v in &vals {
            s.push(self.cast_to(*v, to)?);
        }
        if let Some(d) = def {
            s.push(self.cast_to(d, to)?);
        }
        let n = conds.len();
        Some(self.emit(K::Case(to.bank(), n, def.is_some()), s, to, c_sc && v_sc))
    }
}

/// Registers reused once their last reader has run; scalar registers keep their own.
/// `keep` operands stay live to the end and are renamed like the rest.
fn allocate(pro: &mut [Op], body: &mut [Op], nv: [usize; 3], keep: &mut [Opd]) -> [usize; 3] {
    let mut phys = [
        vec![usize::MAX; nv[0]],
        vec![usize::MAX; nv[1]],
        vec![usize::MAX; nv[2]],
    ];
    let mut total = [0usize; 3];
    for op in pro.iter().chain(body.iter()) {
        if op.sc {
            let b = result_bank(op);
            phys[b][op.d] = total[b];
            total[b] += 1;
        }
    }
    let mut last = [
        vec![0usize; nv[0]],
        vec![0usize; nv[1]],
        vec![0usize; nv[2]],
    ];
    let mut def = [
        vec![0usize; nv[0]],
        vec![0usize; nv[1]],
        vec![0usize; nv[2]],
    ];
    for (i, op) in body.iter().enumerate() {
        for s in &op.s {
            if let (Src::Reg(r), false) = (s.src, s.sc) {
                last[s.ty.bank()][r] = i;
            }
        }
        if op.k_writes_reg() && !op.sc {
            def[result_bank(op)][op.d] = i;
        }
    }
    for s in keep.iter() {
        if let (Src::Reg(r), false) = (s.src, s.sc) {
            last[s.ty.bank()][r] = body.len();
        }
    }
    let mut free: [Vec<usize>; 3] = [vec![], vec![], vec![]];
    for (i, op) in body.iter().enumerate() {
        if op.k_writes_reg() && !op.sc {
            let b = result_bank(op);
            let p = free[b].pop().unwrap_or_else(|| {
                total[b] += 1;
                total[b] - 1
            });
            phys[b][op.d] = p;
        }
        let mut seen: Vec<(usize, usize)> = Vec::new();
        for s in &op.s {
            if let (Src::Reg(r), false) = (s.src, s.sc) {
                let b = s.ty.bank();
                if last[b][r] == i && !seen.contains(&(b, r)) {
                    seen.push((b, r));
                    free[b].push(phys[b][r]);
                }
            }
        }
        if op.k_writes_reg() && !op.sc {
            let (b, d) = (result_bank(op), op.d);
            // a result nobody reads
            if last[b][d] <= def[b][d] {
                free[b].push(phys[b][d]);
            }
        }
    }
    let rename = |s: &mut Opd| {
        if let Src::Reg(r) = s.src {
            s.src = Src::Reg(phys[s.ty.bank()][r]);
        }
    };
    for op in pro.iter_mut().chain(body.iter_mut()) {
        op.s.iter_mut().for_each(rename);
        if op.k_writes_reg() {
            op.d = phys[result_bank(op)][op.d];
        }
    }
    keep.iter_mut().for_each(rename);
    total
}

/// An arithmetic operation whose value only another one in `body` reads becomes part of
/// that one (each register is still written once).
fn join_arith(body: &mut Vec<Op>, reds: &[Op], kept: &[Opd]) {
    let mut j = 0;
    while j < body.len() {
        let hit = [0, 1].into_iter().find_map(|side| {
            let (K::DblArith(k2), Src::Reg(r), false) =
                (body[j].k, body[j].s.get(side)?.src, body[j].sc)
            else {
                return None;
            };
            let is_r = |o: &&Opd| o.ty == Ty::Dbl && matches!(o.src, Src::Reg(q) if q == r);
            let i = body[..j]
                .iter()
                .position(|o| o.k_writes_reg() && result_bank(o) == 1 && o.d == r)?;
            let K::DblArith(k1) = body[i].k else {
                return None;
            };
            let read = body.iter().chain(reds).flat_map(|o| &o.s).chain(kept);
            (read.filter(is_r).count() == 1).then_some((i, side, K::DblArith2(k1, k2, side == 0)))
        });
        let Some((i, side, k)) = hit else {
            j += 1;
            continue;
        };
        let c = body[j].s[1 - side];
        body[j].k = k;
        body[j].s = vec![body[i].s[0], body[i].s[1], c];
        body.remove(i);
    }
}

/// The operations in passes: those reading a reduction come after the pass over all rows
/// that computes it; row values a later pass reads are kept (`K::Spill`).
fn phases(ops: Vec<Op>, nv: [usize; 3]) -> (Vec<Phase>, [usize; 3]) {
    let mut nspills = [0; 3];
    // the first pass each register and each operation can be in
    let mut reg = nv.map(|k| vec![0usize; k]);
    let mut out: [Vec<usize>; 3] = Default::default();
    let mut at = Vec::with_capacity(ops.len());
    for op in &ops {
        let l = op.s.iter().map(|o| match o.src {
            Src::Reg(r) => reg[o.ty.bank()][r],
            Src::Out(i) => out[o.ty.bank()][i],
            _ => 0,
        });
        let l = l.max().unwrap_or(0);
        let b = result_bank(op);
        match op.k {
            K::Red(..) => reg[b][op.d] = l + 1,
            K::Store => {
                out[b].resize(out[b].len().max(op.d + 1), 0);
                out[b][op.d] = l;
            }
            _ => reg[b][op.d] = l,
        }
        at.push(l);
    }
    // each in the pass of its first reader
    let mut need = nv.map(|k| vec![usize::MAX; k]);
    for (op, l) in ops.iter().zip(&mut at).rev() {
        if !matches!(op.k, K::Red(..) | K::Store) {
            let first = need[result_bank(op)][op.d];
            if first != usize::MAX {
                *l = first;
            }
            reg[result_bank(op)][op.d] = *l;
        }
        for o in &op.s {
            if let Src::Reg(r) = o.src {
                let q = &mut need[o.ty.bank()][r];
                *q = (*q).min(*l);
            }
        }
    }
    let np = at.iter().max().map_or(0, |l| l + 1);
    let mut ph: Vec<Phase> = (0..np)
        .map(|_| Phase {
            pro: Vec::new(),
            body: Vec::new(),
            reds: Vec::new(),
        })
        .collect();
    let mut kept = nv.map(|k| vec![None; k]);
    for (mut op, l) in ops.into_iter().zip(at) {
        for o in &mut op.s {
            let (Src::Reg(r), false) = (o.src, o.sc) else {
                continue;
            };
            let b = o.ty.bank();
            if reg[b][r] < l {
                let k = *kept[b][r].get_or_insert_with(|| {
                    ph[reg[b][r]].body.push(Op {
                        k: K::Spill,
                        s: vec![*o],
                        d: nspills[b],
                        sc: false,
                    });
                    nspills[b] += 1;
                    nspills[b] - 1
                });
                o.src = Src::Spill(k);
            }
        }
        match op.k {
            K::Red(..) => ph[l].reds.push(op),
            _ if op.sc => ph[l].pro.push(op),
            _ => ph[l].body.push(op),
        }
    }
    (ph, nspills)
}

impl Op {
    fn k_writes_reg(&self) -> bool {
        !matches!(self.k, K::Store | K::Spill)
    }
}

/// The bank an operation's result lives in.
fn result_bank(op: &Op) -> usize {
    match op.k {
        K::NegD
        | K::DivI
        | K::DblArith(_)
        | K::DblArith2(..)
        | K::I2D
        | K::Libm(_)
        | K::AbsD
        | K::Round0
        | K::Pow2D
        | K::Pow2I
        | K::PMinMaxD(_) => 1,
        K::Sel(b) | K::Case(b, ..) | K::If(b) => b,
        K::Ext(_, _, dbl) => usize::from(dbl),
        K::Red(RedKind::Sum, _, ty) => ty.bank(),
        K::Red(RedKind::Mean, ..) => 1,
        K::Red(..) => 0,
        K::NegI
        | K::NotL
        | K::AndL
        | K::OrL
        | K::IntArith(_)
        | K::CmpI(_)
        | K::CmpD(_)
        | K::CmpS(_)
        | K::IsNa(_)
        | K::IsFinite(_)
        | K::IsInf(_)
        | K::IsNaN(_)
        | K::D2I
        | K::AbsI
        | K::PMinMaxI(_) => 0,
        K::Store | K::Spill => op.s[0].ty.bank(),
    }
}

impl FusedProg {
    /// The signature key of `ins` over `n` rows, or `None` where the kernel does not
    /// apply: a length other than 1 or `n`, fewer than 2 rows, or too many inputs.
    pub fn key(ins: &[Vals<'_>], n: usize) -> Option<u128> {
        if n < 2 || ins.len() > 42 {
            return None;
        }
        let mut key = 1u128;
        for (j, v) in ins.iter().enumerate() {
            let l = v.len();
            if l != 1 && l != n {
                return None;
            }
            key |= (((Ty::of(v) as u128) << 1) | u128::from(l == 1)) << (1 + 3 * j);
        }
        Some(key)
    }

    fn sig_of(ins: &[Vals<'_>]) -> Vec<InSig> {
        ins.iter().map(|v| InSig(Ty::of(v), v.len() == 1)).collect()
    }

    fn cx(ins: &[Vals<'_>], h: &dyn Host) -> Cx {
        let sig = Self::sig_of(ins);
        let cur = sig
            .iter()
            .enumerate()
            .map(|(k, s)| Opd {
                src: Src::In(k),
                ty: s.0,
                sc: s.1,
            })
            .collect();
        Cx {
            sig,
            cur,
            ops: Vec::new(),
            nv: [0; 3],
            cse: Vec::new(),
            locals: Vec::new(),
            sites: 0,
            nouts: [0; 3],
            na_real: h.na_real(),
            na_str: h.na_str(),
            reds: false,
        }
    }

    fn finish(
        mut cx: Cx,
        mut outs: Vec<OutSpec>,
        cond: Option<CondSpec>,
        gate: Option<GateSpec>,
        red: Option<RedSpec>,
        h: &dyn Host,
    ) -> Self {
        let (mut ph, nspills) = phases(std::mem::take(&mut cx.ops), cx.nv);
        for p in &mut ph {
            // several double sums are added up side by side, so a masked one becomes the
            // sum of its values and zeros
            let side = |o: &&mut Op| matches!(o.k, K::Red(RedKind::Sum, false, Ty::Dbl));
            if p.reds.iter_mut().filter(side).count() > 1 {
                for o in p.reds.iter_mut().filter(side).filter(|o| o.s.len() == 2) {
                    let zero = Opd {
                        src: Src::KD(0.0),
                        ty: Ty::Dbl,
                        sc: true,
                    };
                    let d = cx.nv[1];
                    cx.nv[1] += 1;
                    p.body.push(Op {
                        k: K::Sel(1),
                        s: vec![o.s[1], o.s[0], zero],
                        d,
                        sc: false,
                    });
                    o.s = vec![Opd {
                        src: Src::Reg(d),
                        ty: Ty::Dbl,
                        sc: false,
                    }];
                }
            }
        }
        let mut kept: Vec<Opd> = cond.iter().flat_map(|c| [c.cond, c.new]).collect();
        kept.extend(gate.iter().flat_map(|g| [g.thresh, g.new]));
        kept.extend(red.iter().map(|r| r.val));
        for p in &mut ph {
            join_arith(&mut p.body, &p.reds, &kept);
        }
        let sizes: Vec<[usize; 3]> = (ph.iter())
            .map(|p| [p.pro.len(), p.body.len(), p.reds.len()])
            .collect();
        let (mut pro, mut body) = (Vec::new(), Vec::new());
        for p in ph {
            pro.extend(p.pro);
            body.extend(p.body);
            body.extend(p.reds);
        }
        let mut keep: Vec<Opd> = cond.iter().flat_map(|c| [c.cond, c.new]).collect();
        let n_cond = keep.len();
        if let Some(g) = gate {
            keep.push(g.cond);
            keep.push(g.thresh);
            keep.push(g.new);
            if let Some(a) = g.auto_true {
                keep.push(a);
            }
        }
        let n_gate = keep.len();
        if let Some(r) = red {
            keep.push(r.val);
            if let Some(m) = r.mask {
                keep.push(m);
            }
        }
        let n_head = keep.len();
        keep.extend(outs.iter().filter_map(|o| match o {
            OutSpec::One(v) => Some(*v),
            _ => None,
        }));
        let nregs = allocate(&mut pro, &mut body, cx.nv, &mut keep);
        let cond = cond.map(|c| CondSpec {
            cond: keep[0],
            new: keep[1],
            target: c.target,
        });
        let gate = gate.map(|g| GateSpec {
            cond: keep[n_cond],
            thresh: keep[n_cond + 1],
            new: keep[n_cond + 2],
            auto_true: g.auto_true.map(|_| keep[n_cond + 3]),
            thresh_exp: g.thresh_exp,
            op: g.op,
            runif_left: g.runif_left,
            target: g.target,
        });
        let red = red.map(|r| RedSpec {
            kind: r.kind,
            na_rm: r.na_rm,
            val: keep[n_gate],
            mask: r.mask.map(|_| keep[n_gate + 1]),
        });
        let mut renamed = keep.into_iter().skip(n_head);
        for o in &mut outs {
            if let OutSpec::One(v) = o {
                *v = renamed.next().expect("one operand per one-value result");
            }
        }
        let na_str = h.na_str();
        let op_infallible = |op: &Op| match op.k {
            K::IntArith(_) | K::D2I => false,
            K::If(_) | K::Ext(..) => false,
            K::Red(kind, _, ty) => kind != RedKind::Sum || ty == Ty::Dbl,
            K::Libm(f) => !crate::expr::libm_can_warn(f),
            K::CmpS(_) => {
                // infallible when one operand is a known ASCII non-NA string constant
                op.s.iter()
                    .any(|o| matches!(o.src, Src::KS(sv) if sv != na_str && h.str_ascii(sv)))
            }
            _ => true,
        };
        let infallible = pro.iter().all(op_infallible) && body.iter().all(op_infallible);
        // the last pass has no reductions unless nothing follows them
        let mut pre = Vec::new();
        for [p, b, r] in sizes {
            if r > 0 {
                let rest = (pro.split_off(p), body.split_off(b + r));
                let reds = body.split_off(b);
                pre.push(Phase { pro, body, reds });
                (pro, body) = rest;
            }
        }
        FusedProg {
            sig: cx.sig,
            pre,
            nspills,
            pro,
            body,
            nregs,
            nouts: cx.nouts,
            outs,
            sites: cx.sites,
            na_real: h.na_real(),
            na_str,
            nan: h.nan(),
            infallible,
            cond,
            gate,
            red,
            in_place: OnceLock::new(),
            into_outs: OnceLock::new(),
        }
    }

    /// Compile `rules` over inputs like `ins` (`writes[k]`: the input rule `k`
    /// overwrites for the rules after it); `None` where a node is not covered.
    pub fn compile(
        rules: &[Node],
        writes: &[Option<usize>],
        ins: &[Vals<'_>],
        h: &dyn Host,
    ) -> Option<Self> {
        let mut cx = Self::cx(ins, h);
        cx.reds = true;
        let mut outs = Vec::with_capacity(rules.len());
        for (r, rule) in rules.iter().enumerate() {
            cx.locals.clear();
            let res = cx.node(rule)?;
            let spec = match res.src {
                _ if res.sc => OutSpec::One(res),
                Src::In(k) if cx.sig[k].0 == res.ty => OutSpec::Pass(k),
                _ => {
                    let b = res.ty.bank();
                    let idx = cx.nouts[b];
                    cx.nouts[b] += 1;
                    cx.ops.push(Op {
                        k: K::Store,
                        s: vec![res],
                        d: idx,
                        sc: false,
                    });
                    OutSpec::Buf(res.ty, idx)
                }
            };
            outs.push(spec);
            if let Some(w) = writes.get(r).copied().flatten() {
                if w >= cx.cur.len() {
                    return None;
                }
                cx.cur[w] = match spec {
                    OutSpec::Buf(ty, idx) => Opd {
                        src: Src::Out(idx),
                        ty,
                        sc: false,
                    },
                    _ => res,
                };
            }
        }
        Some(Self::finish(cx, outs, None, None, None, h))
    }

    /// Compile `if_else(c, new, <input target>)` as a conditional update of the
    /// target column; `None` for any other rule, or where the new value's type is not
    /// the target's.
    pub fn compile_cond(
        rule: &Node,
        target: usize,
        ins: &[Vals<'_>],
        h: &dyn Host,
    ) -> Option<Self> {
        let Node::IfElse(c, t, f) = rule else {
            return None;
        };
        if !matches!(&**f, Node::Input(k) if *k == target) {
            return None;
        }
        let mut cx = Self::cx(ins, h);
        let old = *cx.cur.get(target)?;
        if old.sc {
            return None;
        }
        let c = cx.node(c)?;
        let t = cx.node(t)?;
        if c.ty != Ty::Lgl || c.sc || merge(&[t, old])? != old.ty {
            return None;
        }
        let new = cx.cast_to(t, old.ty)?;
        let spec = CondSpec {
            cond: c,
            new,
            target,
        };
        Some(Self::finish(cx, Vec::new(), Some(spec), None, None, h))
    }

    /// Compile `if_else(gate & (runif(n()) <op> p), new, <input target>)` or
    /// `if_else(gate & (auto_true | (runif(n()) <op> p)), new, <input target>)`
    /// (including `Node::Block` with `Let` bindings, e.g. Ising Metropolis) so that
    /// under the fast generator, `runif` (and a trailing `exp(...)` on `p`) runs only
    /// for rows where `gate` is not `FALSE` and `auto_true` is not `TRUE`.
    pub fn compile_cond_gated(
        rule: &Node,
        target: usize,
        ins: &[Vals<'_>],
        h: &dyn Host,
    ) -> Option<Self> {
        let mut cx = Self::cx(ins, h);
        let old = *cx.cur.get(target)?;
        if old.sc {
            return None;
        }
        let (init_lets, tail) = match rule {
            Node::Block(stmts) => {
                let (last, init) = stmts.split_last()?;
                (init, last)
            }
            other => (&[][..], other),
        };
        // Inline `Let` bindings that contain `Node::Runif` into `tail`; compile pure
        // `Let` bindings (like `Ediff <- 2 * spin * nbr`) once into `cx.locals`.
        let mut runif_lets: Vec<(usize, Node)> = Vec::new();
        for stmt in init_lets {
            let Node::Let(slot, rhs) = stmt else {
                return None;
            };
            let rhs_sub = subst_locals(rhs, &runif_lets);
            if node_has_runif(&rhs_sub) {
                runif_lets.push((*slot, rhs_sub));
            } else {
                let v = cx.node(&rhs_sub)?;
                if cx.locals.len() <= *slot {
                    cx.locals.resize(*slot + 1, None);
                }
                cx.locals[*slot] = Some(v);
            }
        }
        let tail_sub = if runif_lets.is_empty() {
            tail.clone()
        } else {
            subst_locals(tail, &runif_lets)
        };
        let Node::IfElse(c, t, f) = tail_sub else {
            return None;
        };
        if !matches!(*f, Node::Input(k) if k == target) {
            return None;
        }
        let (gate_node, auto_node, op, runif_left, thresh_node) = extract_runif_gate(&c)?;
        let cond = cx.node(&gate_node)?;
        let auto_true = match auto_node {
            Some(ref an) => {
                let a = cx.node(an)?;
                if a.ty != Ty::Lgl {
                    return None;
                }
                Some(a)
            }
            None => None,
        };
        let (thresh_exp, thresh_inner) = match thresh_node {
            Node::Libm(Libm::Exp, inner) => (true, *inner),
            other => (false, other),
        };
        let thresh = cx.node(&thresh_inner)?;
        let thresh = cx.as_dbl(thresh)?;
        let t = cx.node(&t)?;
        if cx.sites != 0 || cond.ty != Ty::Lgl || cond.sc || merge(&[t, old])? != old.ty {
            return None;
        }
        let new = cx.cast_to(t, old.ty)?;
        let spec = GateSpec {
            cond,
            auto_true,
            thresh,
            thresh_exp,
            op,
            runif_left,
            new,
            target,
        };
        Some(Self::finish(cx, Vec::new(), None, Some(spec), None, h))
    }

    /// Compile a single scalar reduction (`sum`/`mean`/`any`/`all`, optionally with
    /// logical subsetting `x[cond]`) for zero-allocation chunked evaluation.
    pub fn compile_reduce(node: &Node, ins: &[Vals<'_>], h: &dyn Host) -> Option<Self> {
        let mut cx = Self::cx(ins, h);
        let spec = cx.red(node)?;
        if cx.sites != 0 {
            return None;
        }
        Some(Self::finish(cx, Vec::new(), None, None, Some(spec), h))
    }

    /// Whether every rule output is non-string (`Dbl`/`Int`/`Lgl`), infallible, and
    /// independent of earlier `Src::Out` buffers (so all targets can be written in place
    /// chunk by chunk via [`FusedProg::eval_into_cols`]).
    pub fn can_write_cols_in_place(&self) -> bool {
        self.infallible
            && !self.outs.is_empty()
            && self.outs.iter().all(|o| match o {
                OutSpec::Buf(ty, _) => *ty != Ty::Str,
                OutSpec::One(opd) => opd.ty != Ty::Str,
                OutSpec::Pass(k) => self.sig.get(*k).is_some_and(|s| s.0 != Ty::Str),
            })
            && !self
                .body
                .iter()
                .any(|op| op.s.iter().any(|o| matches!(o.src, Src::Out(_))))
    }

    /// Does `ins` have the signature this program was compiled for?
    pub fn can_run(&self, ins: &[Vals<'_>], n: usize) -> bool {
        ins.len() == self.sig.len()
            && ins
                .iter()
                .zip(&self.sig)
                .all(|(v, s)| Ty::of(v) == s.0 && v.len() == if s.1 { 1 } else { n })
    }

    /// Does the program read input `k`?
    pub fn reads(&self, k: usize) -> bool {
        let of = |o: &Opd| matches!(o.src, Src::In(j) if j == k);
        let pre = (self.pre.iter()).flat_map(|p| p.pro.iter().chain(&p.body).chain(&p.reds));
        let mut ops = pre.chain(&self.pro).chain(&self.body);
        ops.any(|o| o.s.iter().any(of))
            || self.outs.iter().any(|o| match o {
                OutSpec::Pass(j) => *j == k,
                OutSpec::One(o) => of(o),
                OutSpec::Buf(..) => false,
            })
    }

    /// The number of `runif(n)` draws to supply to [`FusedProg::eval`].
    pub fn sites(&self) -> usize {
        self.sites
    }

    /// Elementwise operations per row; a lone one gains nothing from fusing.
    pub fn row_ops(&self) -> usize {
        (self.pre.iter())
            .flat_map(|p| p.body.iter().chain(&p.reds))
            .chain(&self.body)
            .map(|o| match o.k {
                K::Store | K::Spill => 0,
                K::DblArith2(..) => 2,
                _ => 1,
            })
            .sum()
    }
}

// ---------------------------------------------------------------------------------
// Evaluation
// ---------------------------------------------------------------------------------

struct Run<'a, 'v> {
    ins: &'a [Vals<'v>],
    /// Optional per-chunk overrides for multiple input columns aliasing `dsts` in `eval_into_cols`.
    target_ins: &'a [(usize, InChunk<'a>)],
    sites: &'a [Vec<f64>],
    /// When `Some`, `Src::Site(k)` reads `&site_chunks[k][..len]` (chunk-local fast RNG).
    site_chunks: Option<&'a [Vec<f64>]>,
    /// When `true`, `K::Store` writes `outs[d][..len]`, not the chunk's own rows.
    store_chunk: bool,
    regs: Regs,
    outs: Regs,
    spills: Regs,
    /// where the next operation writes, if not into its register
    direct: Option<OutSlice<'a>>,
    /// the next operation writes into its result buffer, from this row on
    into_out: Option<usize>,
    h: &'a dyn Host,
    na_real: f64,
    na_str: usize,
    nan: f64,
    ascii: RefCell<Vec<(usize, bool)>>,
    bad: Cell<bool>,
}

impl<'a, 'v> Run<'a, 'v> {
    fn v<T: Lane>(&self, o: Opd, c0: usize, len: usize) -> Vw<'_, T> {
        match o.src {
            Src::KI(_) | Src::KD(_) | Src::KS(_) => Vw::S(T::k(o.src)),
            Src::In(k) => {
                if !self.target_ins.is_empty() {
                    for &(tk, ic) in self.target_ins {
                        if tk == k {
                            return match ic {
                                InChunk::Dbl(s) => Vw::V(T::site(s)),
                                InChunk::Int(s) => {
                                    // SAFETY: `InChunk::Int` is only paired with `Ty::Int`/`Ty::Lgl`
                                    // slots, for which `T` is `i32`.
                                    debug_assert_eq!(
                                        std::any::TypeId::of::<T>(),
                                        std::any::TypeId::of::<i32>()
                                    );
                                    let sl = unsafe {
                                        std::slice::from_raw_parts(s.as_ptr() as *const T, s.len())
                                    };
                                    Vw::V(sl)
                                }
                            };
                        }
                    }
                }
                let s = T::of(&self.ins[k]);
                if o.sc {
                    Vw::S(s[0])
                } else {
                    Vw::V(&s[c0..c0 + len])
                }
            }
            Src::Site(k) => match self.site_chunks {
                Some(sc) => Vw::V(&T::site(&sc[k])[..len]),
                None => Vw::V(&T::site(&self.sites[k])[c0..c0 + len]),
            },
            Src::Reg(r) => {
                let s = &T::regs(&self.regs)[r];
                if o.sc {
                    Vw::S(s[0])
                } else {
                    Vw::V(&s[..len])
                }
            }
            Src::Out(i) => Vw::V(&T::regs(&self.outs)[i][c0..c0 + len]),
            Src::Spill(i) => Vw::V(&T::regs(&self.spills)[i][c0..c0 + len]),
        }
    }

    fn with_dst<T: Lane>(&mut self, d: usize, f: impl FnOnce(&Self, &mut [T])) {
        if let Some(o) = self.direct.take() {
            return f(self, T::dst(o));
        }
        if let Some(c0) = self.into_out.take() {
            let mut o = std::mem::take(&mut T::regs_mut(&mut self.outs)[d]);
            f(self, &mut o[c0..]);
            T::regs_mut(&mut self.outs)[d] = o;
            return;
        }
        let mut o = std::mem::take(&mut T::regs_mut(&mut self.regs)[d]);
        f(self, &mut o);
        T::regs_mut(&mut self.regs)[d] = o;
    }

    /// `if_else()` whose value for `FALSE` is what its column holds.
    fn sel_own<T: Lane>(&mut self, s: &[Opd], na: T, c0: usize, len: usize) {
        let o = self.direct.take();
        if let (Vw::V(c), Some(o)) = (self.v::<i32>(s[0], c0, len), o) {
            sel_into(c, self.v::<T>(s[1], c0, len), na, T::dst(o));
        }
    }

    fn is_ascii(&self, s: usize) -> bool {
        let mut seen = self.ascii.borrow_mut();
        match seen.iter().find(|e| e.0 == s) {
            Some(e) => e.1,
            None => {
                let a = self.h.str_ascii(s);
                seen.push((s, a));
                a
            }
        }
    }

    fn exec(&mut self, op: &Op, c0: usize, len: usize) {
        let s = &op.s;
        let (na_real, na_str, nan) = (self.na_real, self.na_str, self.nan);
        let na_low = na_real.to_bits() & 0xFFFF_FFFF;
        match op.k {
            K::NegD => {
                self.with_dst::<f64>(op.d, |st, o| m1(st.v::<f64>(s[0], c0, len), len, o, |x| -x))
            }
            K::NegI => self.with_dst::<i32>(op.d, |st, o| {
                m1(st.v::<i32>(s[0], c0, len), len, o, |x| {
                    if x == NA_INT {
                        NA_INT
                    } else {
                        -x
                    }
                })
            }),
            K::NotL => self.with_dst::<i32>(op.d, |st, o| {
                m1(st.v::<i32>(s[0], c0, len), len, o, |x| {
                    if x == NA_INT {
                        NA_INT
                    } else {
                        (x == 0) as i32
                    }
                })
            }),
            K::AndL => self.with_dst::<i32>(op.d, |st, o| {
                m2(
                    st.v::<i32>(s[0], c0, len),
                    st.v::<i32>(s[1], c0, len),
                    len,
                    o,
                    // less one, unsigned: `TRUE` < `NA` < `FALSE`
                    |p, q| {
                        let (p, q) = (p.wrapping_sub(1) as u32, q.wrapping_sub(1) as u32);
                        (p.max(q) as i32).wrapping_add(1)
                    },
                )
            }),
            K::OrL => self.with_dst::<i32>(op.d, |st, o| {
                m2(
                    st.v::<i32>(s[0], c0, len),
                    st.v::<i32>(s[1], c0, len),
                    len,
                    o,
                    |p, q| {
                        let (p, q) = (p.wrapping_sub(1) as u32, q.wrapping_sub(1) as u32);
                        (p.min(q) as i32).wrapping_add(1)
                    },
                )
            }),
            K::IntArith(bop) => self.with_dst::<i32>(op.d, |st, o| {
                let (a, b) = (st.v::<i32>(s[0], c0, len), st.v::<i32>(s[1], c0, len));
                // one loop per operation, without a branch in it: they vectorise
                let mut bad = 0;
                let mut put = |p: i32, q: i32, r: i32, over: bool| {
                    let na = (p == NA_INT) | (q == NA_INT);
                    bad |= i32::from(!na & (over | (r == NA_INT)));
                    i32::pick(na, NA_INT, r)
                };
                match bop {
                    Bin::Add => m2(a, b, len, o, |p, q| {
                        let r = p.wrapping_add(q);
                        put(p, q, r, (p ^ r) & (q ^ r) < 0)
                    }),
                    Bin::Sub => m2(a, b, len, o, |p, q| {
                        let r = p.wrapping_sub(q);
                        put(p, q, r, (p ^ q) & (p ^ r) < 0)
                    }),
                    _ => m2(a, b, len, o, |p, q| {
                        let w = i64::from(p) * i64::from(q);
                        put(p, q, w as i32, w != i64::from(w as i32))
                    }),
                }
                if bad != 0 {
                    st.bad.set(true);
                }
            }),
            K::DivI => self.with_dst::<f64>(op.d, |st, o| {
                m2(
                    st.v::<i32>(s[0], c0, len),
                    st.v::<i32>(s[1], c0, len),
                    len,
                    o,
                    |p, q| {
                        if p == NA_INT || q == NA_INT {
                            na_real
                        } else {
                            f64::from(p) / f64::from(q)
                        }
                    },
                )
            }),
            K::DblArith(bop) => self.with_dst::<f64>(op.d, |st, o| {
                let (a, b) = (st.v::<f64>(s[0], c0, len), st.v::<f64>(s[1], c0, len));
                match bop {
                    Bin::Add => m2(a, b, len, o, |p, q| p + q),
                    Bin::Sub => m2(a, b, len, o, |p, q| p - q),
                    Bin::Mul => m2(a, b, len, o, |p, q| p * q),
                    _ => m2(a, b, len, o, |p, q| p / q),
                }
            }),
            K::DblArith2(k1, k2, first) => self.with_dst::<f64>(op.d, |st, o| {
                let [a, b, c] = [0, 1, 2].map(|i| st.v::<f64>(s[i], c0, len));
                macro_rules! with {
                    ($f:expr) => {
                        match (k2, first) {
                            (Bin::Add, true) => m3(a, b, c, len, o, |a, b, c| $f(a, b) + c),
                            (Bin::Add, _) => m3(a, b, c, len, o, |a, b, c| c + $f(a, b)),
                            (Bin::Sub, true) => m3(a, b, c, len, o, |a, b, c| $f(a, b) - c),
                            (Bin::Sub, _) => m3(a, b, c, len, o, |a, b, c| c - $f(a, b)),
                            (Bin::Mul, true) => m3(a, b, c, len, o, |a, b, c| $f(a, b) * c),
                            (Bin::Mul, _) => m3(a, b, c, len, o, |a, b, c| c * $f(a, b)),
                            (_, true) => m3(a, b, c, len, o, |a, b, c| $f(a, b) / c),
                            _ => m3(a, b, c, len, o, |a, b, c| c / $f(a, b)),
                        }
                    };
                }
                match k1 {
                    Bin::Add => with!(|p: f64, q: f64| p + q),
                    Bin::Sub => with!(|p: f64, q: f64| p - q),
                    Bin::Mul => with!(|p: f64, q: f64| p * q),
                    _ => with!(|p: f64, q: f64| p / q),
                }
            }),
            K::CmpI(bop) => self.with_dst::<i32>(op.d, |st, o| {
                let (a, b) = (st.v::<i32>(s[0], c0, len), st.v::<i32>(s[1], c0, len));
                cmp_dispatch!(bop, a, b, len, o, |v: i32| v == NA_INT)
            }),
            K::CmpD(bop) => self.with_dst::<i32>(op.d, |st, o| {
                let (a, b) = (st.v::<f64>(s[0], c0, len), st.v::<f64>(s[1], c0, len));
                cmp_dispatch!(bop, a, b, len, o, |v: f64| v.is_nan())
            }),
            K::CmpS(bop) => self.with_dst::<i32>(op.d, |st, o| {
                let (a, b) = (st.v::<usize>(s[0], c0, len), st.v::<usize>(s[1], c0, len));
                let eq = bop == Bin::Eq;
                // against one ASCII string: check both scalar positions so this matches
                // `op_infallible`'s `.any(...)` check even when both operands are scalars
                let one = match (a, b) {
                    (_, Vw::S(y)) if y != na_str && st.is_ascii(y) => Some((a, y)),
                    (Vw::S(x), _) if x != na_str && st.is_ascii(x) => Some((b, x)),
                    _ => None,
                };
                if let Some((many, sv)) = one {
                    if eq {
                        m1(many, len, o, |p| {
                            i32::pick(p == na_str, NA_INT, i32::from(p == sv))
                        });
                    } else {
                        m1(many, len, o, |p| {
                            i32::pick(p == na_str, NA_INT, i32::from(p != sv))
                        });
                    }
                    return;
                }
                for (i, d) in o[..len].iter_mut().enumerate() {
                    let (p, q) = (at(a, i), at(b, i));
                    *d = if p == na_str || q == na_str {
                        NA_INT
                    } else if p == q {
                        i32::from(eq)
                    } else if st.is_ascii(p) && st.is_ascii(q) {
                        i32::from(!eq)
                    } else {
                        // eval declines; the rest of the chunk is not looked at
                        st.bad.set(true);
                        return;
                    };
                }
            }),
            K::IsNa(t) => self.with_dst::<i32>(op.d, |st, o| match t {
                Ty::Dbl => m1(st.v::<f64>(s[0], c0, len), len, o, |x| {
                    i32::from(x.is_nan())
                }),
                Ty::Str => m1(st.v::<usize>(s[0], c0, len), len, o, |x| {
                    i32::from(x == na_str)
                }),
                _ => m1(st.v::<i32>(s[0], c0, len), len, o, |x| {
                    i32::from(x == NA_INT)
                }),
            }),
            K::IsFinite(t) => self.with_dst::<i32>(op.d, |st, o| match t {
                Ty::Dbl => m1(st.v::<f64>(s[0], c0, len), len, o, |x| {
                    i32::from(x.is_finite())
                }),
                Ty::Str => m1(st.v::<usize>(s[0], c0, len), len, o, |_| 0),
                _ => m1(st.v::<i32>(s[0], c0, len), len, o, |x| {
                    i32::from(x != NA_INT)
                }),
            }),
            K::IsInf(t) => self.with_dst::<i32>(op.d, |st, o| match t {
                Ty::Dbl => m1(st.v::<f64>(s[0], c0, len), len, o, |x| {
                    i32::from(x.is_infinite())
                }),
                Ty::Str => m1(st.v::<usize>(s[0], c0, len), len, o, |_| 0),
                _ => m1(st.v::<i32>(s[0], c0, len), len, o, |_| 0),
            }),
            K::IsNaN(t) => self.with_dst::<i32>(op.d, |st, o| match t {
                Ty::Dbl => m1(st.v::<f64>(s[0], c0, len), len, o, |x| {
                    i32::from(x.is_nan() && (x.to_bits() & 0xFFFF_FFFF) != na_low)
                }),
                Ty::Str => m1(st.v::<usize>(s[0], c0, len), len, o, |_| 0),
                _ => m1(st.v::<i32>(s[0], c0, len), len, o, |_| 0),
            }),
            K::I2D => self.with_dst::<f64>(op.d, |st, o| {
                m1(st.v::<i32>(s[0], c0, len), len, o, |x| {
                    if x == NA_INT {
                        na_real
                    } else {
                        f64::from(x)
                    }
                })
            }),
            K::D2I => self.with_dst::<i32>(op.d, |st, o| {
                let mut bad = false;
                m1(st.v::<f64>(s[0], c0, len), len, o, |d| {
                    if d.is_nan() {
                        return NA_INT;
                    }
                    let t = d.trunc();
                    if !(-2147483647.0..=2147483647.0).contains(&t) {
                        bad = true;
                        return 0;
                    }
                    t as i32
                });
                if bad {
                    st.bad.set(true);
                }
            }),
            K::Libm(f) => self.with_dst::<f64>(op.d, |st, o| {
                let one;
                let xs: &[f64] = match st.v::<f64>(s[0], c0, len) {
                    Vw::V(x) => x,
                    Vw::S(x) => {
                        one = [x];
                        &one
                    }
                };
                if libm_warns(f, xs) {
                    st.bad.set(true);
                }
                let o = &mut o[..xs.len()];
                o.copy_from_slice(xs);
                libm_in_place(f, o);
            }),
            K::AbsI => self.with_dst::<i32>(op.d, |st, o| {
                m1(st.v::<i32>(s[0], c0, len), len, o, |e| {
                    if e == NA_INT {
                        e
                    } else {
                        e.abs()
                    }
                })
            }),
            K::AbsD => self.with_dst::<f64>(op.d, |st, o| {
                m1(st.v::<f64>(s[0], c0, len), len, o, f64::abs)
            }),
            K::Round0 => self.with_dst::<f64>(op.d, |st, o| match st.v::<f64>(s[0], c0, len) {
                Vw::S(v) => {
                    let r = if !v.is_nan() {
                        v.round_ties_even()
                    } else if (v.to_bits() & 0xFFFF_FFFF) == na_low {
                        na_real
                    } else {
                        nan
                    };
                    o[..len].fill(r);
                }
                Vw::V(xs) => {
                    let mut any_nan = false;
                    for (d, &v) in o[..len].iter_mut().zip(xs) {
                        any_nan |= v.is_nan();
                        *d = v.round_ties_even();
                    }
                    if any_nan {
                        for (d, &v) in o[..len].iter_mut().zip(xs) {
                            if v.is_nan() {
                                *d = if (v.to_bits() & 0xFFFF_FFFF) == na_low {
                                    na_real
                                } else {
                                    nan
                                };
                            }
                        }
                    }
                }
            }),
            K::Pow2D => self.with_dst::<f64>(op.d, |st, o| {
                m1(st.v::<f64>(s[0], c0, len), len, o, |v| v * v)
            }),
            K::Pow2I => self.with_dst::<f64>(op.d, |st, o| {
                m1(st.v::<i32>(s[0], c0, len), len, o, |x| {
                    if x == NA_INT {
                        na_real
                    } else {
                        f64::from(x) * f64::from(x)
                    }
                })
            }),
            K::PMinMaxI(max) => self.with_dst::<i32>(op.d, |st, o| {
                let args = s.iter().map(|a| st.v::<i32>(*a, c0, len));
                if max {
                    fold(args, len, o, |r, q| {
                        i32::pick((r == NA_INT) | (q == NA_INT), NA_INT, r.max(q))
                    })
                } else {
                    // `NA` is the least integer
                    fold(args, len, o, |r, q| r.min(q))
                }
            }),
            K::PMinMaxD(max) => self.with_dst::<f64>(op.d, |st, o| {
                let args = s.iter().map(|a| st.v::<f64>(*a, c0, len));
                if max {
                    fold(args, len, o, |r, q| f64::pick(q.is_nan() | (q > r), q, r))
                } else {
                    fold(args, len, o, |r, q| f64::pick(q.is_nan() | (q < r), q, r))
                }
            }),
            K::Sel(0) => self.with_dst::<i32>(op.d, |st, o| {
                sel2(
                    st.v(s[0], c0, len),
                    st.v(s[1], c0, len),
                    st.v(s[2], c0, len),
                    NA_INT,
                    len,
                    o,
                )
            }),
            K::Sel(1) => self.with_dst::<f64>(op.d, |st, o| {
                sel2(
                    st.v(s[0], c0, len),
                    st.v(s[1], c0, len),
                    st.v(s[2], c0, len),
                    na_real,
                    len,
                    o,
                )
            }),
            K::Sel(_) => self.with_dst::<usize>(op.d, |st, o| {
                sel2(
                    st.v(s[0], c0, len),
                    st.v(s[1], c0, len),
                    st.v(s[2], c0, len),
                    na_str,
                    len,
                    o,
                )
            }),
            K::Case(0, nc, has_def) => {
                self.with_dst::<i32>(op.d, |st, o| st.case(s, nc, has_def, NA_INT, c0, len, o))
            }
            K::Case(1, nc, has_def) => {
                self.with_dst::<f64>(op.d, |st, o| st.case(s, nc, has_def, na_real, c0, len, o))
            }
            K::Case(_, nc, has_def) => {
                self.with_dst::<usize>(op.d, |st, o| st.case(s, nc, has_def, na_str, c0, len, o))
            }
            K::If(b) => {
                let c = at(self.v::<i32>(s[0], c0, 1), 0);
                if c == NA_INT {
                    self.bad.set(true);
                }
                let x = s[1 + usize::from(c == 0)];
                match b {
                    0 => self.regs.i[op.d][0] = at(self.v(x, c0, 1), 0),
                    1 => self.regs.d[op.d][0] = at(self.v(x, c0, 1), 0),
                    _ => self.regs.s[op.d][0] = at(self.v(x, c0, 1), 0),
                }
            }
            K::Ext(max, na_rm, dbl) => {
                let mut vals = [Sc::Lgl(0); 8];
                for (d, &a) in vals.iter_mut().zip(s) {
                    *d = if dbl {
                        Sc::Dbl(at(self.v::<f64>(a, c0, 1), 0))
                    } else {
                        Sc::Int(at(self.v::<i32>(a, c0, 1), 0))
                    };
                }
                match ext1(max, na_rm, &vals[..s.len()], na_real) {
                    Some(Sc::Dbl(x)) => self.regs.d[op.d][0] = x,
                    Some(Sc::Int(x)) => self.regs.i[op.d][0] = x,
                    _ => self.bad.set(true),
                }
            }
            K::Red(..) => unreachable!("reductions run at the end of a phase"),
            K::Spill => match s[0].ty.bank() {
                0 => self.spill::<i32>(s[0], op.d, c0, len),
                1 => self.spill::<f64>(s[0], op.d, c0, len),
                _ => self.spill::<usize>(s[0], op.d, c0, len),
            },
            K::Store => match s[0].ty.bank() {
                0 => self.store::<i32>(s[0], op.d, c0, len),
                1 => self.store::<f64>(s[0], op.d, c0, len),
                _ => self.store::<usize>(s[0], op.d, c0, len),
            },
        }
    }

    fn spill<T: Lane>(&mut self, src: Opd, d: usize, c0: usize, len: usize) {
        let mut o = std::mem::take(&mut T::regs_mut(&mut self.spills)[d]);
        o.truncate(c0);
        if let Vw::V(x) = self.v::<T>(src, c0, len) {
            o.extend_from_slice(x);
        }
        T::regs_mut(&mut self.spills)[d] = o;
    }

    fn store<T: Lane>(&mut self, src: Opd, d: usize, c0: usize, len: usize) {
        let mut o = std::mem::take(&mut T::regs_mut(&mut self.outs)[d]);
        let to = if self.store_chunk { 0 } else { c0 };
        match self.v::<T>(src, c0, len) {
            Vw::V(x) => o[to..to + len].copy_from_slice(x),
            Vw::S(x) => o[to..to + len].fill(x),
        }
        T::regs_mut(&mut self.outs)[d] = o;
    }

    /// `case_when()`'s pick per row: the first `TRUE` condition's value, else the
    /// default, else `na`.
    #[allow(clippy::too_many_arguments)]
    fn case<T: Lane>(
        &self,
        s: &[Opd],
        nc: usize,
        has_def: bool,
        na: T,
        c0: usize,
        len: usize,
        o: &mut [T],
    ) {
        let o = &mut o[..len];
        let def = if has_def {
            self.v::<T>(s[2 * nc], c0, len)
        } else {
            Vw::S(na)
        };
        if nc == 2 {
            let (k0, k1) = (self.v::<i32>(s[0], c0, len), self.v::<i32>(s[1], c0, len));
            let (v0, v1) = (self.v::<T>(s[2], c0, len), self.v::<T>(s[3], c0, len));
            if let (Vw::V(c0s), Vw::V(c1s)) = (k0, k1) {
                let (c0s, c1s) = (&c0s[..len], &c1s[..len]);
                match (v0, v1, def) {
                    (Vw::S(x), Vw::S(y), Vw::V(z)) => {
                        for (((d, &a), &b), &z) in o.iter_mut().zip(c0s).zip(c1s).zip(z) {
                            *d = T::pick(a == 1, x, T::pick(b == 1, y, z));
                        }
                    }
                    _ => {
                        for i in 0..len {
                            let r1 = T::pick(c1s[i] == 1, at(v1, i), at(def, i));
                            o[i] = T::pick(c0s[i] == 1, at(v0, i), r1);
                        }
                    }
                }
                return;
            }
        }
        match def {
            Vw::V(d) => o.copy_from_slice(d),
            Vw::S(d) => o.fill(d),
        }
        self.case_over(s, nc, c0, len, o);
    }

    /// [`Run::case`] over a default that is in place already.
    fn case_over<T: Lane>(&self, s: &[Opd], nc: usize, c0: usize, len: usize, o: &mut [T]) {
        for j in (0..nc).rev() {
            let c = self.v::<i32>(s[j], c0, len);
            let v = self.v::<T>(s[nc + j], c0, len);
            match (c, v) {
                (Vw::S(c), Vw::S(x)) => {
                    if c == 1 {
                        o.fill(x);
                    }
                }
                (Vw::S(c), Vw::V(x)) => {
                    if c == 1 {
                        o.copy_from_slice(x);
                    }
                }
                (Vw::V(c), Vw::S(x)) => {
                    for (r, &ci) in o.iter_mut().zip(c) {
                        *r = T::pick(ci == 1, x, *r);
                    }
                }
                (Vw::V(c), Vw::V(x)) => {
                    for ((r, &ci), &xi) in o.iter_mut().zip(c).zip(x) {
                        *r = T::pick(ci == 1, xi, *r);
                    }
                }
            }
        }
    }
}

/// The columns `xs` added up side by side, each in row order: a sum waits for each of
/// its additions, so several cost little more than one.
#[inline(never)]
#[allow(clippy::needless_range_loop)]
fn sum_cols<const N: usize>(xs: [&[f64]; N], s: &mut [f64; N]) {
    let len = xs[0].len();
    let xs = xs.map(|x| &x[..len]);
    let mut t = *s;
    for i in 0..len {
        for j in 0..N {
            t[j] += xs[j][i];
        }
    }
    *s = t;
}

/// The sum of the values at `TRUE` (no `NA` among `ms`) added to `s`, stretches
/// without one skipped.
#[inline(never)]
fn sum_at(xs: &[f64], ms: &[i32], mut s: f64) -> f64 {
    for (x, m) in xs.chunks(32).zip(ms.chunks(32)) {
        if m.iter().fold(0, |any, &m| any | m) != 0 {
            for (&v, &m) in x.iter().zip(m) {
                s += if m == 1 { v } else { 0.0 };
            }
        }
    }
    s
}

/// The sum of the integers that are not `NA`, and how many they are.
#[inline(never)]
fn sum_ints(xs: &[i32]) -> (i64, usize) {
    let (mut s, mut na) = (0i64, 0u32);
    for &v in xs {
        s += i64::from(v);
        na += u32::from(v == NA_INT);
    }
    (
        s - i64::from(na) * i64::from(NA_INT),
        xs.len() - na as usize,
    )
}

impl RedSpec {
    /// The reduction `op` of a phase.
    fn of(op: &Op) -> Option<RedSpec> {
        let K::Red(kind, na_rm, _) = op.k else {
            return None;
        };
        Some(RedSpec {
            kind,
            na_rm,
            val: op.s[0],
            mask: op.s.get(1).copied(),
        })
    }

    /// Add one chunk to `acc`.
    fn chunk(&self, run: &Run<'_, '_>, acc: &mut Acc, c0: usize, len: usize) {
        let ms = match self.mask.map(|m| run.v::<i32>(m, c0, len)) {
            Some(Vw::V(ms)) => Some(ms),
            None => None,
            Some(Vw::S(_)) => return run.bad.set(true),
        };
        if self.val.ty == Ty::Dbl {
            let Vw::V(xs) = run.v::<f64>(self.val, c0, len) else {
                return run.bad.set(true);
            };
            let s = &mut acc.dbl;
            match ms {
                None if !self.na_rm => {
                    let mut one = [*s];
                    sum_cols([xs], &mut one);
                    [*s] = one;
                }
                None => {
                    for &v in xs {
                        if !v.is_nan() {
                            *s += v;
                        }
                    }
                }
                Some(ms) if self.na_rm => {
                    for (&m, &v) in ms.iter().zip(xs) {
                        *s += if m == 1 && !v.is_nan() { v } else { 0.0 };
                    }
                }
                Some(ms) if !ms.contains(&NA_INT) => *s = sum_at(xs, ms, *s),
                Some(ms) => {
                    for (&m, &v) in ms.iter().zip(xs) {
                        if m == 1 {
                            *s += v;
                        } else if m == NA_INT {
                            *s += run.na_real;
                        }
                    }
                }
            }
            return;
        }
        let Vw::V(xs) = run.v::<i32>(self.val, c0, len) else {
            return run.bad.set(true);
        };
        if matches!(self.kind, RedKind::Any | RedKind::All) {
            let want = i32::from(self.kind == RedKind::Any);
            let Some(ms) = ms else {
                for xs in xs.chunks(128) {
                    let (mut hit, mut na) = (0, 0);
                    for &v in xs {
                        hit |= i32::from(v == want);
                        na |= i32::from(v == NA_INT);
                    }
                    acc.has_na |= na != 0;
                    if hit != 0 {
                        acc.hit = true;
                        return;
                    }
                }
                return;
            };
            for (&m, &v) in ms.iter().zip(xs) {
                match m {
                    0 => {}
                    1 if v == want => {
                        acc.hit = true;
                        return;
                    }
                    m => acc.has_na |= m == NA_INT || v == NA_INT,
                }
            }
            return;
        }
        match ms {
            None => {
                let (s, k) = sum_ints(xs);
                acc.int += s;
                acc.cnt += k;
                acc.has_na |= k < xs.len() && !self.na_rm;
            }
            Some(ms) => {
                for (&m, &v) in ms.iter().zip(xs) {
                    let na = m == NA_INT || (m != 0 && v == NA_INT);
                    let on = m == 1 && v != NA_INT;
                    acc.has_na |= na && !self.na_rm;
                    acc.int += if on { i64::from(v) } else { 0 };
                    acc.cnt += usize::from(on);
                }
            }
        }
    }

    /// The reduction once every row is in `acc`; `None` where the sum of integers
    /// leaves their range.
    fn value(&self, acc: &Acc, na_real: f64, h: &dyn Host) -> Option<Sc> {
        Some(match self.kind {
            RedKind::Sum if self.val.ty == Ty::Dbl => Sc::Dbl(acc.dbl),
            RedKind::Sum if acc.has_na => Sc::Int(NA_INT),
            RedKind::Sum if acc.int.abs() > i64::from(i32::MAX) => return None,
            RedKind::Sum => Sc::Int(acc.int as i32),
            RedKind::Mean if acc.has_na => Sc::Dbl(na_real),
            RedKind::Mean if acc.cnt == 0 => Sc::Dbl(h.mean_int(&[])),
            RedKind::Mean => Sc::Dbl(acc.int as f64 / acc.cnt as f64),
            _ if !self.na_rm && !acc.hit && acc.has_na => Sc::Lgl(NA_INT),
            RedKind::Any => Sc::Lgl(i32::from(acc.hit)),
            RedKind::All => Sc::Lgl(i32::from(!acc.hit)),
        })
    }
}

impl Phase {
    fn start(&self, run: &mut Run<'_, '_>) -> Vec<Acc> {
        for op in &self.pro {
            run.exec(op, 0, 1);
        }
        vec![Acc::default(); self.reds.len()]
    }

    /// Whether the rows not seen yet change nothing: every `any()` / `all()` is settled.
    fn decided(&self, accs: &[Acc]) -> bool {
        accs.iter().all(|a| a.hit) && !self.body.iter().any(|o| matches!(o.k, K::Spill))
    }

    fn chunk(&self, run: &mut Run<'_, '_>, accs: &mut [Acc], c0: usize, len: usize) {
        for op in &self.body {
            run.exec(op, c0, len);
        }
        if run.bad.get() {
            return;
        }
        let mut cols: [(usize, &[f64]); 4] = [(0, &[]); 4];
        let mut k = 0;
        for (j, op) in self.reds.iter().enumerate() {
            let r = RedSpec::of(op).expect("a phase ends in reductions");
            if k < 4 && matches!(op.k, K::Red(RedKind::Sum, false, Ty::Dbl)) && r.mask.is_none() {
                if let Vw::V(xs) = run.v::<f64>(r.val, c0, len) {
                    cols[k] = (j, xs);
                    k += 1;
                    continue;
                }
            }
            r.chunk(run, &mut accs[j], c0, len);
        }
        fn add<const N: usize>(cols: &[(usize, &[f64])], accs: &mut [Acc]) {
            let mut s = std::array::from_fn(|i| accs[cols[i].0].dbl);
            sum_cols::<N>(std::array::from_fn(|i| cols[i].1), &mut s);
            for (c, s) in cols.iter().zip(s) {
                accs[c.0].dbl = s;
            }
        }
        match k {
            0 => {}
            1 => add::<1>(&cols[..1], accs),
            2 => add::<2>(&cols[..2], accs),
            3 => add::<3>(&cols[..3], accs),
            _ => add::<4>(&cols, accs),
        }
    }

    /// The reductions' values put where the later passes read them.
    fn end(&self, run: &mut Run<'_, '_>, accs: &[Acc]) {
        for (op, acc) in self.reds.iter().zip(accs) {
            let r = RedSpec::of(op).expect("a phase ends in reductions");
            match r.value(acc, run.na_real, run.h) {
                Some(Sc::Dbl(x)) => run.regs.d[op.d][0] = x,
                Some(Sc::Int(x) | Sc::Lgl(x)) => run.regs.i[op.d][0] = x,
                None => run.bad.set(true),
            }
        }
    }
}

impl FusedProg {
    #[allow(clippy::too_many_arguments)]
    fn make_run<'a, 'v>(
        &self,
        ins: &'a [Vals<'v>],
        target_ins: &'a [(usize, InChunk<'a>)],
        sites: &'a [Vec<f64>],
        site_chunks: Option<&'a [Vec<f64>]>,
        store_chunk: bool,
        regs: Regs,
        outs: Regs,
        h: &'a dyn Host,
        ascii: Vec<(usize, bool)>,
    ) -> Run<'a, 'v> {
        Run {
            ins,
            target_ins,
            sites,
            site_chunks,
            store_chunk,
            regs,
            outs,
            spills: Regs::default(),
            direct: None,
            into_out: None,
            h,
            na_real: self.na_real,
            na_str: self.na_str,
            nan: self.nan,
            ascii: RefCell::new(ascii),
            bad: Cell::new(false),
        }
    }

    /// How the last pass writes into the columns of the inputs `target_ins`.
    fn plan_in_place(&self, target_ins: &[Option<usize>], masked: bool) -> InPlace {
        let body = &self.body;
        let n = body.len();
        // the operation a row register read by operation `j` comes from
        let from = |j: usize, o: &Opd| match (o.src, o.sc) {
            (Src::Reg(r), false) => body[..j]
                .iter()
                .rposition(|p| p.k_writes_reg() && p.d == r && result_bank(p) == o.ty.bank()),
            _ => None,
        };
        let same_src = |a: &Opd, b: &Opd| match (a.src, b.src) {
            (Src::In(a), Src::In(b)) | (Src::Spill(a), Src::Spill(b)) => a == b,
            _ => false,
        };
        let mut keep = vec![false; n];
        let mut plan = InPlace {
            target_ins: target_ins.to_vec(),
            masked,
            runs: vec![true; n],
            direct: vec![None; n],
            guard: vec![None; n],
            gives: vec![None; n],
            conds: Vec::new(),
            reg: vec![None; self.outs.len()],
            out_guard: vec![None; self.outs.len()],
        };
        for (r, spec) in self.outs.iter().enumerate() {
            let OutSpec::Buf(ty, idx) = *spec else {
                continue;
            };
            let store =
                |o: &Op| matches!(o.k, K::Store) && o.d == idx && o.s[0].ty.bank() == ty.bank();
            let Some(p) = body.iter().position(store) else {
                continue;
            };
            let Some(q) = from(p, &body[p].s[0]) else {
                continue;
            };
            let same_reg =
                |o: &Op| o.k_writes_reg() && o.d == body[q].d && result_bank(o) == ty.bank();
            if !body[q + 1..].iter().any(same_reg) {
                plan.reg[r] = Some(body[q].d);
                plan.runs[p] = false;
            }
            let uses = (q + 1..n).flat_map(|j| body[j].s.iter().map(move |o| (j, o)));
            if masked || uses.filter(|(j, o)| from(*j, o) == Some(q)).count() != 1 {
                continue;
            }
            let own = |o: &Opd| matches!((o.src, target_ins[r]), (Src::In(k), Some(t)) if k == t);
            let last = &body[q];
            let keeps = matches!(last.k, K::Sel(_))
                && !last.s[0].sc
                && own(&last.s[2])
                && !last.s[..2].iter().any(own);
            if keeps {
                let c = last.s[0];
                let f = from(q, &c);
                let known = match f {
                    Some(f) => plan.gives[f],
                    None => plan.conds.iter().position(|d| same_src(d, &c)),
                };
                let g = known.unwrap_or_else(|| {
                    plan.conds.push(c);
                    plan.conds.len() - 1
                });
                if let Some(f) = f {
                    plan.gives[f] = Some(g);
                }
                keep[q] = true;
                plan.out_guard[r] = Some(g);
                plan.guard[q] = Some(g);
                plan.guard[p] = Some(g);
            }
            // `case_when()` whose default is what the column holds
            let over = matches!(last.k, K::Case(_, _, true))
                && last
                    .s
                    .split_last()
                    .is_some_and(|(d, s)| own(d) && !s.iter().any(own));
            if (keeps || over || !last.s.iter().any(own))
                && !body[q + 1..].iter().any(|o| o.s.iter().any(own))
            {
                plan.direct[q] = Some(r);
                plan.runs[p] = false;
            }
        }
        // a value only used under one condition is only computed where it holds
        #[derive(Clone, Copy, PartialEq)]
        enum Use {
            Not,
            Under(usize),
            Always,
        }
        let mut used = vec![Use::Not; n];
        for j in (0..n).rev() {
            let u = match (plan.guard[j], used[j]) {
                (Some(g), _) => Use::Under(g),
                (None, Use::Not) => Use::Always,
                (None, u) => u,
            };
            if let Use::Under(g) = u {
                let known = (0..j).any(|i| plan.gives[i] == Some(g));
                plan.guard[j] = (known || !matches!(plan.conds[g].src, Src::Reg(_))).then_some(g);
            }
            for (i, o) in body[j].s.iter().enumerate() {
                let Some(q) = from(j, o) else { continue };
                let cond = i == 0 && keep[j];
                let u = if cond { Use::Always } else { u };
                used[q] = match used[q] {
                    Use::Not => u,
                    v if v == u => v,
                    _ => Use::Always,
                };
            }
        }
        plan
    }

    /// `f` on a run over the registers and buffers in `scratch`.
    #[allow(clippy::too_many_arguments)]
    fn with_run<R>(
        &self,
        ins: &[Vals<'_>],
        own: &[(usize, InChunk<'_>)],
        sites: &[Vec<f64>],
        direct: Option<OutSlice<'_>>,
        h: &dyn Host,
        ascii: &mut Vec<(usize, bool)>,
        scratch: &mut FusedScratch,
        f: impl FnOnce(&mut Run<'_, '_>) -> R,
    ) -> R {
        let (regs, outs) = (
            std::mem::take(&mut scratch.regs),
            std::mem::take(&mut scratch.out_chunks),
        );
        let seen = std::mem::take(ascii);
        let mut run = self.make_run(ins, own, &[], Some(sites), true, regs, outs, h, seen);
        run.spills = std::mem::take(&mut scratch.spills);
        run.direct = direct;
        let r = f(&mut run);
        debug_assert!(!run.bad.get());
        scratch.regs = run.regs;
        scratch.out_chunks = run.outs;
        scratch.spills = run.spills;
        *ascii = run.ascii.into_inner();
        r
    }

    /// The buffers for row values kept between passes.
    fn spills(&self, scratch: &mut FusedScratch) -> Regs {
        fn grow<T>(v: &mut Vec<Vec<T>>, k: usize) {
            v.resize_with(v.len().max(k), Vec::new);
        }
        let mut s = std::mem::take(&mut scratch.spills);
        grow(&mut s.i, self.nspills[0]);
        grow(&mut s.d, self.nspills[1]);
        grow(&mut s.s, self.nspills[2]);
        s
    }

    fn run<'a, 'v>(
        &self,
        ins: &'a [Vals<'v>],
        sites: &'a [Vec<f64>],
        h: &'a dyn Host,
        scratch: &mut FusedScratch,
        n: usize,
        mut per_chunk: impl FnMut(&Run<'a, 'v>, usize, usize),
    ) -> Result<Regs, Fallback> {
        if !self.can_run(ins, n)
            || sites.len() != self.sites
            || sites.iter().any(|s| s.len() != n)
            || u32::try_from(n).is_err()
        {
            return Err(Fallback);
        }
        let mut regs = std::mem::take(&mut scratch.regs);
        regs.ensure_chunks(self.nregs);
        fn buffers<T: Default + Clone>(k: usize, n: usize) -> Vec<Vec<T>> {
            (0..k).map(|_| vec![T::default(); n]).collect()
        }
        let outs = Regs {
            i: buffers(self.nouts[0], n),
            d: buffers(self.nouts[1], n),
            s: buffers(self.nouts[2], n),
        };
        let mut run = self.make_run(ins, &[], sites, None, false, regs, outs, h, Vec::new());
        run.spills = self.spills(scratch);
        for p in &self.pre {
            let mut accs = p.start(&mut run);
            let mut c0 = 0;
            while c0 < n && !run.bad.get() && !(self.infallible && p.decided(&accs)) {
                let len = CHUNK.min(n - c0);
                p.chunk(&mut run, &mut accs, c0, len);
                c0 += len;
            }
            p.end(&mut run, &accs);
        }
        for op in &self.pro {
            run.exec(op, 0, 1);
        }
        let mut c0 = 0;
        while c0 < n && !run.bad.get() {
            let len = CHUNK.min(n - c0);
            self.chunk_into_outs(&mut run, c0, len);
            per_chunk(&run, c0, len);
            c0 += len;
        }
        let Run {
            regs,
            outs,
            spills,
            bad,
            ..
        } = run;
        scratch.regs = regs;
        scratch.spills = spills;
        if bad.get() {
            return Err(Fallback);
        }
        Ok(outs)
    }

    /// One chunk of the last pass, results written straight into their full-length buffers.
    fn chunk_into_outs(&self, run: &mut Run<'_, '_>, c0: usize, len: usize) {
        for (op, into) in self.into_outs.get_or_init(|| self.plan_into_outs()) {
            run.into_out = into.then_some(c0);
            run.exec(op, c0, len);
        }
    }

    /// The last pass with each stored row value computed in its result buffer, where the
    /// operations after it read it too: no copy (`true`: it writes there).
    fn plan_into_outs(&self) -> Vec<(Op, bool)> {
        let body = &self.body;
        let mut ops: Vec<_> = body.iter().map(|o| Some((o.clone(), false))).collect();
        for (p, st) in body.iter().enumerate() {
            let (
                K::Store,
                Some(&Opd {
                    src: Src::Reg(r),
                    ty,
                    sc: false,
                }),
            ) = (st.k, st.s.first())
            else {
                continue;
            };
            let sets = |o: &Op| o.k_writes_reg() && o.d == r && result_bank(o) == ty.bank();
            let Some(q) = body[..p].iter().rposition(sets) else {
                continue;
            };
            match &mut ops[q] {
                Some((op, into)) if !*into => (op.d, *into) = (st.d, true),
                _ => continue,
            }
            ops[p] = None;
            let end = (q + 1..body.len()).find(|&j| sets(&body[j]));
            for (op, _) in ops[q + 1..end.map_or(body.len(), |j| j + 1)]
                .iter_mut()
                .flatten()
            {
                for o in &mut op.s {
                    if matches!(o.src, Src::Reg(k) if k == r) && !o.sc && o.ty.bank() == ty.bank() {
                        o.src = Src::Out(st.d);
                    }
                }
            }
        }
        ops.into_iter().flatten().collect()
    }

    /// Every rule's result over `n` rows, with `sites` the `runif(n)` draws in call
    /// order. `Err(Fallback)` where `expr::eval` declines or the program does not
    /// apply; nothing is drawn here, so the tree evaluator can run on the same draws.
    pub fn eval<'a>(
        &self,
        ins: &[Vals<'a>],
        n: usize,
        h: &dyn Host,
        sites: &[Vec<f64>],
        scratch: &mut FusedScratch,
    ) -> Result<Vec<Vals<'a>>, Fallback> {
        let mut outs = self.run(ins, sites, h, scratch, n, |_, _, _| {})?;
        let mut res = Vec::with_capacity(self.outs.len());
        for spec in &self.outs {
            res.push(match *spec {
                OutSpec::Pass(k) => ins[k].clone(),
                OutSpec::Buf(ty, idx) => match ty {
                    Ty::Lgl => Vals::Lgl(Cow::Owned(std::mem::take(&mut outs.i[idx]))),
                    Ty::Int => Vals::Int(Cow::Owned(std::mem::take(&mut outs.i[idx]))),
                    Ty::Dbl => Vals::Dbl(Cow::Owned(std::mem::take(&mut outs.d[idx]))),
                    Ty::Str => Vals::Str(Cow::Owned(std::mem::take(&mut outs.s[idx]))),
                },
                OutSpec::One(o) => self.scalar(o, ins, scratch),
            });
        }
        Ok(res)
    }

    /// The value of a one-value operand after a run.
    fn scalar<'a>(&self, o: Opd, ins: &[Vals<'a>], scratch: &FusedScratch) -> Vals<'a> {
        macro_rules! one {
            ($lane:ty, $reg:ident) => {
                match o.src {
                    Src::KI(_) | Src::KD(_) | Src::KS(_) => <$lane as Lane>::k(o.src),
                    Src::In(k) => <$lane as Lane>::of(&ins[k])[0],
                    Src::Reg(r) => scratch.regs.$reg[r][0],
                    _ => unreachable!("a one-value result is a constant, input or register"),
                }
            };
        }
        match o.ty {
            Ty::Lgl => Vals::Lgl(Cow::Owned(vec![one!(i32, i)])),
            Ty::Int => Vals::Int(Cow::Owned(vec![one!(i32, i)])),
            Ty::Dbl => Vals::Dbl(Cow::Owned(vec![one!(f64, d)])),
            Ty::Str => Vals::Str(Cow::Owned(vec![one!(usize, s)])),
        }
    }

    /// Shared driver for sparse conditional updates (`eval_cond` and `eval_cond_gated`).
    #[allow(clippy::too_many_arguments)]
    fn run_sparse(
        &self,
        ins: &[Vals<'_>],
        sites: &[Vec<f64>],
        h: &dyn Host,
        scratch: &mut FusedScratch,
        n: usize,
        ty: Ty,
        target: usize,
        mut emit: impl SparseEmit,
    ) -> Result<Sparse, Fallback> {
        let mut rows: Vec<u32> = Vec::new();
        let mut ni: Vec<i32> = Vec::new();
        let mut nd: Vec<f64> = Vec::new();
        let mut ns: Vec<usize> = Vec::new();
        let (na_real, na_str) = (self.na_real, self.na_str);
        self.run(ins, sites, h, scratch, n, |run, c0, len| match ty {
            Ty::Dbl => emit.emit(
                run,
                f64::of(&ins[target]),
                na_real,
                c0,
                len,
                &mut rows,
                &mut nd,
            ),
            Ty::Str => emit.emit(
                run,
                usize::of(&ins[target]),
                na_str,
                c0,
                len,
                &mut rows,
                &mut ns,
            ),
            _ => emit.emit(
                run,
                i32::of(&ins[target]),
                NA_INT,
                c0,
                len,
                &mut rows,
                &mut ni,
            ),
        })?;
        Ok(Sparse {
            rows,
            vals: match ty {
                Ty::Lgl => Vals::Lgl(Cow::Owned(ni)),
                Ty::Int => Vals::Int(Cow::Owned(ni)),
                Ty::Dbl => Vals::Dbl(Cow::Owned(nd)),
                Ty::Str => Vals::Str(Cow::Owned(ns)),
            },
        })
    }

    /// A conditional update: the rows where the condition is not `FALSE` and the
    /// value differs from the target's, with the new values (`NA` for an `NA`
    /// condition).
    pub fn eval_cond(
        &self,
        ins: &[Vals<'_>],
        n: usize,
        h: &dyn Host,
        sites: &[Vec<f64>],
        scratch: &mut FusedScratch,
    ) -> Result<Sparse, Fallback> {
        let spec = self.cond.ok_or(Fallback)?;
        struct Emit(CondSpec);
        impl SparseEmit for Emit {
            #[inline(always)]
            fn emit<T: Lane>(
                &mut self,
                run: &Run<'_, '_>,
                old: &[T],
                na: T,
                c0: usize,
                len: usize,
                rows: &mut Vec<u32>,
                vals: &mut Vec<T>,
            ) {
                let Vw::V(c) = run.v::<i32>(self.0.cond, c0, len) else {
                    return;
                };
                let new = run.v::<T>(self.0.new, c0, len);
                for (i, &ci) in c.iter().enumerate() {
                    if ci == 0 {
                        continue;
                    }
                    let v = if ci == NA_INT { na } else { at(new, i) };
                    if !T::same(v, old[c0 + i]) {
                        rows.push((c0 + i) as u32);
                        vals.push(v);
                    }
                }
            }
        }
        self.run_sparse(
            ins,
            sites,
            h,
            scratch,
            n,
            spec.new.ty,
            spec.target,
            Emit(spec),
        )
    }

    /// Evaluate a multi-rule infallible non-string program directly into private
    /// column slices `dsts` chunk by chunk (zero output allocation, zero copy,
    /// zero length-`n` `runif` tape under fast RNG). `target_ins[r] = Some(k)`
    /// marks that `dsts[r]` aliases input slot `k` (temporarily replaced in `ins`).
    #[allow(clippy::too_many_arguments, clippy::type_complexity)]
    pub fn eval_into_cols(
        &self,
        ins: &[Vals<'_>],
        target_ins: &[Option<usize>],
        dsts: &mut [OutSlice<'_>],
        mask: Option<&[bool]>,
        h: &dyn Host,
        mut fill_site: Option<&mut dyn FnMut(&mut [f64])>,
        scratch: &mut FusedScratch,
    ) -> Result<(), Fallback> {
        if !self.can_write_cols_in_place()
            || dsts.len() != self.outs.len()
            || target_ins.len() != dsts.len()
            || ins.len() != self.sig.len()
            || (self.sites > 0 && fill_site.is_none())
            // reductions come before any draw and are over the rows of the mask alone
            || (!self.pre.is_empty() && (self.sites > 0 || mask.is_some()))
        {
            return Err(Fallback);
        }
        let n = dsts[0].len();
        if n < 2
            || dsts.iter().any(|d| d.len() != n)
            || mask.is_some_and(|m| m.len() != n)
            || u32::try_from(n).is_err()
        {
            return Err(Fallback);
        }
        for (r, (spec, d)) in self.outs.iter().zip(dsts.iter()).enumerate() {
            let want = match *spec {
                OutSpec::Buf(ty, _) => ty,
                OutSpec::One(o) => {
                    if let Src::In(k) = o.src {
                        if target_ins.contains(&Some(k)) {
                            return Err(Fallback);
                        }
                    }
                    o.ty
                }
                OutSpec::Pass(k) => {
                    if let Some(pos) = target_ins.iter().position(|&t| t == Some(k)) {
                        if pos != r {
                            return Err(Fallback);
                        }
                    }
                    self.sig[k].0
                }
            };
            if want != d.ty() {
                return Err(Fallback);
            }
        }
        for (j, (v, s)) in ins.iter().zip(&self.sig).enumerate() {
            if let Some(pos) = target_ins.iter().position(|&t| t == Some(j)) {
                if dsts[pos].ty() != s.0 || s.1 {
                    return Err(Fallback);
                }
            } else if Ty::of(v) != s.0 || v.len() != if s.1 { 1 } else { n } {
                return Err(Fallback);
            }
        }
        let mut site_chunks = std::mem::take(&mut scratch.site_chunks);
        scratch.regs.ensure_chunks(self.nregs);
        (scratch.out_chunks).ensure_chunks([self.nouts[0], self.nouts[1], 0]);
        scratch.spills = self.spills(scratch);
        while site_chunks.len() < self.sites {
            site_chunks.push(vec![0.0; CHUNK]);
        }
        let mut ascii = Vec::new();
        // what the columns being written hold now, for the operations that read them
        fn own<'s>(
            dsts: impl Iterator<Item = (usize, &'s OutSlice<'s>)>,
            target_ins: &[Option<usize>],
            c0: usize,
            len: usize,
        ) -> Vec<(usize, InChunk<'s>)> {
            dsts.filter_map(|(r, d)| Some((target_ins[r]?, d.view(c0, len))))
                .collect()
        }
        for p in &self.pre {
            let mut accs = self.with_run(ins, &[], &[], None, h, &mut ascii, scratch, |run| {
                p.start(run)
            });
            let mut c0 = 0;
            while c0 < n {
                let len = CHUNK.min(n - c0);
                let own = own(dsts.iter().enumerate(), target_ins, c0, len);
                self.with_run(ins, &own, &[], None, h, &mut ascii, scratch, |run| {
                    p.chunk(run, &mut accs, c0, len)
                });
                c0 += len;
            }
            self.with_run(ins, &[], &[], None, h, &mut ascii, scratch, |run| {
                p.end(run, &accs)
            });
        }
        if !self.pro.is_empty() {
            self.with_run(ins, &[], &[], None, h, &mut ascii, scratch, |run| {
                for op in &self.pro {
                    run.exec(op, 0, 1);
                }
            });
        }
        let masked = mask.is_some();
        let other;
        let mut plan = (self.in_place).get_or_init(|| self.plan_in_place(target_ins, masked));
        if plan.target_ins != target_ins || plan.masked != masked {
            other = self.plan_in_place(target_ins, masked);
            plan = &other;
        }
        let holds = |run: &Run<'_, '_>, g: usize, c0: usize, len: usize| match run.v::<i32>(
            plan.conds[g],
            c0,
            len,
        ) {
            Vw::V(c) => (c.chunks(128)).any(|c| c.iter().fold(0, |any, &x| any | x) != 0),
            Vw::S(c) => c != 0,
        };
        let mut on = vec![true; plan.conds.len()];
        let mut c0 = 0;
        while c0 < n {
            let len = CHUNK.min(n - c0);
            if let Some(ref mut f) = fill_site {
                for sc in site_chunks.iter_mut().take(self.sites) {
                    f(&mut sc[..len]);
                }
            }
            let mut j = 0;
            while j < self.body.len() {
                // up to the next operation that writes into a column
                let e = (j..self.body.len())
                    .find(|&i| plan.direct[i].is_some())
                    .unwrap_or(self.body.len());
                if (j == 0 && !plan.conds.is_empty()) || plan.runs[j..e].contains(&true) {
                    let all = own(dsts.iter().enumerate(), target_ins, c0, len);
                    self.with_run(
                        ins,
                        &all,
                        &site_chunks,
                        None,
                        h,
                        &mut ascii,
                        scratch,
                        |run| {
                            if j == 0 {
                                for (g, c) in plan.conds.iter().enumerate() {
                                    if !matches!(c.src, Src::Reg(_)) {
                                        on[g] = holds(run, g, c0, len);
                                    }
                                }
                            }
                            for i in j..e {
                                if plan.runs[i] && plan.guard[i].map_or(true, |g| on[g]) {
                                    run.exec(&self.body[i], c0, len);
                                    if let Some(g) = plan.gives[i] {
                                        on[g] = holds(run, g, c0, len);
                                    }
                                }
                            }
                        },
                    );
                }
                if let Some(op) = self.body.get(e) {
                    if plan.guard[e].map_or(true, |g| on[g]) {
                        let r = plan.direct[e].expect("found by it");
                        let (a, b) = dsts.split_at_mut(r);
                        let (d, b) = b.split_first_mut().expect("a column per result");
                        let rest = (a.iter().enumerate())
                            .chain(b.iter().enumerate().map(|(i, d)| (r + 1 + i, d)));
                        let rest = own(rest, target_ins, c0, len);
                        let d = d.chunk(c0, len);
                        let def = op.s.last().map(|o| o.src);
                        let over =
                            matches!((def, target_ins[r]), (Some(Src::In(k)), Some(t)) if k == t);
                        self.with_run(
                            ins,
                            &rest,
                            &site_chunks,
                            Some(d),
                            h,
                            &mut ascii,
                            scratch,
                            |run| {
                                if let (K::Case(b, nc, true), true) = (op.k, over) {
                                    let o = run.direct.take().expect("the column");
                                    match b {
                                        0 => run.case_over(&op.s, nc, c0, len, i32::dst(o)),
                                        _ => run.case_over(&op.s, nc, c0, len, f64::dst(o)),
                                    }
                                } else if plan.out_guard[r].is_none() {
                                    run.exec(op, c0, len);
                                } else if op.s[1].ty.bank() == 1 {
                                    run.sel_own::<f64>(&op.s, self.na_real, c0, len);
                                } else {
                                    run.sel_own::<i32>(&op.s, NA_INT, c0, len);
                                }
                            },
                        );
                    }
                }
                j = e + 1;
            }
            let mchunk = mask.map(|m| &m[c0..c0 + len]);
            fn write_sl<T: Lane>(src: &[T], dst_c: &mut [T], mc: Option<&[bool]>) {
                if let Some(mc) = mc {
                    for (d, (&s, &b)) in dst_c.iter_mut().zip(src.iter().zip(mc)) {
                        *d = T::pick(b, s, *d);
                    }
                } else {
                    dst_c.copy_from_slice(src);
                }
            }
            fn write_sc<T: Lane>(v: T, dst_c: &mut [T], mc: Option<&[bool]>) {
                if let Some(mc) = mc {
                    for (d, &b) in dst_c.iter_mut().zip(mc) {
                        *d = T::pick(b, v, *d);
                    }
                } else {
                    dst_c.fill(v);
                }
            }
            let (regs, out_chunks) = (&scratch.regs, &scratch.out_chunks);
            for (r, spec) in self.outs.iter().enumerate() {
                if plan.direct.contains(&Some(r)) || plan.out_guard[r].is_some_and(|g| !on[g]) {
                    continue;
                }
                match *spec {
                    OutSpec::Buf(_, idx) => match &mut dsts[r] {
                        OutSlice::Dbl(d) => {
                            let s = plan.reg[r].map_or(&out_chunks.d[idx], |k| &regs.d[k]);
                            write_sl(&s[..len], &mut d[c0..c0 + len], mchunk)
                        }
                        OutSlice::Int(d) | OutSlice::Lgl(d) => {
                            let s = plan.reg[r].map_or(&out_chunks.i[idx], |k| &regs.i[k]);
                            write_sl(&s[..len], &mut d[c0..c0 + len], mchunk)
                        }
                    },
                    OutSpec::One(o) => match &mut dsts[r] {
                        OutSlice::Dbl(d) => {
                            let v = match o.src {
                                Src::KD(x) => x,
                                Src::In(k) => f64::of(&ins[k])[0],
                                Src::Reg(rg) => regs.d[rg][0],
                                _ => unreachable!("scalar dbl out"),
                            };
                            write_sc(v, &mut d[c0..c0 + len], mchunk);
                        }
                        OutSlice::Int(d) | OutSlice::Lgl(d) => {
                            let v = match o.src {
                                Src::KI(x) => x,
                                Src::In(k) => i32::of(&ins[k])[0],
                                Src::Reg(rg) => regs.i[rg][0],
                                _ => unreachable!("scalar int out"),
                            };
                            write_sc(v, &mut d[c0..c0 + len], mchunk);
                        }
                    },
                    OutSpec::Pass(k) => {
                        if target_ins[r] == Some(k) {
                            continue;
                        }
                        match &mut dsts[r] {
                            OutSlice::Dbl(d) => {
                                let s = f64::of(&ins[k]);
                                if s.len() == 1 {
                                    write_sc(s[0], &mut d[c0..c0 + len], mchunk);
                                } else {
                                    write_sl(&s[c0..c0 + len], &mut d[c0..c0 + len], mchunk);
                                }
                            }
                            OutSlice::Int(d) | OutSlice::Lgl(d) => {
                                let s = i32::of(&ins[k]);
                                if s.len() == 1 {
                                    write_sc(s[0], &mut d[c0..c0 + len], mchunk);
                                } else {
                                    write_sl(&s[c0..c0 + len], &mut d[c0..c0 + len], mchunk);
                                }
                            }
                        }
                    }
                }
            }
            c0 += len;
        }
        scratch.site_chunks = site_chunks;
        Ok(())
    }

    /// Evaluate every rule over `n` rows into reusable buffers inside `scratch`,
    /// invoking `consume` with borrowed `Vals` views (zero per-call output `Vec`
    /// allocations, ideal for chunked pair-view evaluations like Flocking).
    pub fn eval_into_scratch<R>(
        &self,
        ins: &[Vals<'_>],
        n: usize,
        h: &dyn Host,
        scratch: &mut FusedScratch,
        consume: impl FnOnce(&[Vals<'_>]) -> R,
    ) -> Result<R, Fallback> {
        // (rows given in pieces: a reduction is not one over all of them)
        if !self.can_run(ins, n)
            || self.sites != 0
            || !self.pre.is_empty()
            || u32::try_from(n).is_err()
        {
            return Err(Fallback);
        }
        fn size_out<T: Default + Clone>(v: &mut Vec<Vec<T>>, k: usize, n: usize) {
            v.resize_with(v.len().max(k), Vec::new);
            for b in v.iter_mut().take(k).filter(|b| b.len() < n) {
                b.resize(n, T::default());
            }
        }
        let mut regs = std::mem::take(&mut scratch.regs);
        let mut outs = std::mem::take(&mut scratch.out_bufs);
        regs.ensure_chunks(self.nregs);
        size_out(&mut outs.i, self.nouts[0], n);
        size_out(&mut outs.d, self.nouts[1], n);
        size_out(&mut outs.s, self.nouts[2], n);
        let mut run = self.make_run(ins, &[], &[], None, false, regs, outs, h, Vec::new());
        for op in &self.pro {
            run.exec(op, 0, 1);
        }
        let mut c0 = 0;
        while c0 < n && !run.bad.get() {
            let len = CHUNK.min(n - c0);
            self.chunk_into_outs(&mut run, c0, len);
            c0 += len;
        }
        let Run {
            regs, outs, bad, ..
        } = run;
        scratch.regs = regs;
        scratch.out_bufs = outs;
        if bad.get() {
            return Err(Fallback);
        }
        let mut res = Vec::with_capacity(self.outs.len());
        for spec in &self.outs {
            res.push(match *spec {
                OutSpec::Pass(k) => crate::expr::lend(&ins[k], None),
                OutSpec::Buf(ty, idx) => match ty {
                    Ty::Lgl => Vals::Lgl(Cow::Borrowed(&scratch.out_bufs.i[idx][..n])),
                    Ty::Int => Vals::Int(Cow::Borrowed(&scratch.out_bufs.i[idx][..n])),
                    Ty::Dbl => Vals::Dbl(Cow::Borrowed(&scratch.out_bufs.d[idx][..n])),
                    Ty::Str => Vals::Str(Cow::Borrowed(&scratch.out_bufs.s[idx][..n])),
                },
                OutSpec::One(o) => self.scalar(o, ins, scratch),
            });
        }
        Ok(consume(&res))
    }

    /// Evaluate a compiled scalar reduction (`compile_reduce`) over `n` rows in L1
    /// chunks with zero heap allocations.
    pub fn eval_reduce(
        &self,
        ins: &[Vals<'_>],
        n: usize,
        h: &dyn Host,
        scratch: &mut FusedScratch,
    ) -> Result<Vals<'static>, Fallback> {
        let spec = self.red.ok_or(Fallback)?;
        if !self.can_run(ins, n) || self.sites != 0 || u32::try_from(n).is_err() {
            return Err(Fallback);
        }
        let mut regs = std::mem::take(&mut scratch.regs);
        regs.ensure_chunks(self.nregs);
        let mut run = self.make_run(
            ins,
            &[],
            &[],
            None,
            false,
            regs,
            Regs::default(),
            h,
            Vec::new(),
        );
        for op in &self.pro {
            run.exec(op, 0, 1);
        }
        if run.bad.get() {
            scratch.regs = run.regs;
            return Err(Fallback);
        }
        let mut acc = Acc::default();
        let mut c0 = 0;
        while c0 < n && !run.bad.get() && !acc.hit {
            let len = CHUNK.min(n - c0);
            for op in &self.body {
                run.exec(op, c0, len);
            }
            if !run.bad.get() {
                spec.chunk(&run, &mut acc, c0, len);
            }
            c0 += len;
        }
        let bad = run.bad.get();
        scratch.regs = run.regs;
        if bad {
            return Err(Fallback);
        }
        let v = spec.value(&acc, self.na_real, h).ok_or(Fallback)?;
        Ok(v.to_vals())
    }

    /// Gated conditional update under the fast generator: evaluates `gate`, and has
    /// `draw` fill in a uniform for each row where `gate` is not `FALSE`.
    pub fn eval_cond_gated(
        &self,
        ins: &[Vals<'_>],
        n: usize,
        h: &dyn Host,
        draw: impl FnMut(&mut [f64]),
        scratch: &mut FusedScratch,
    ) -> Result<Sparse, Fallback> {
        let spec = self.gate.ok_or(Fallback)?;
        struct Emit<'b, F>(GateSpec, F, &'b mut Gated);
        impl<F: FnMut(&mut [f64])> SparseEmit for Emit<'_, F> {
            #[inline(always)]
            fn emit<T: Lane>(
                &mut self,
                run: &Run<'_, '_>,
                old: &[T],
                na: T,
                c0: usize,
                len: usize,
                rows: &mut Vec<u32>,
                vals: &mut Vec<T>,
            ) {
                let Some((dec, drew)) = self.0.decide(run, c0, len, &mut self.1, self.2) else {
                    return;
                };
                let new = run.v::<T>(self.0.new, c0, len);
                let old = &old[c0..c0 + len];
                let at = drew.iter().map(|&i| i as usize);
                if self.0.auto_true.is_some() {
                    push_changes(0..len, dec, new, old, na, c0, rows, vals);
                } else {
                    push_changes(at, dec, new, old, na, c0, rows, vals);
                }
            }
        }
        /// The rows of `at` decided to change whose value does, without a branch.
        #[allow(clippy::too_many_arguments)]
        #[inline(never)]
        fn push_changes<T: Lane>(
            at_rows: impl ExactSizeIterator<Item = usize>,
            dec: &[i32],
            new: Vw<'_, T>,
            old: &[T],
            na: T,
            c0: usize,
            rows: &mut Vec<u32>,
            vals: &mut Vec<T>,
        ) {
            let mut k = rows.len();
            rows.resize(k + at_rows.len(), 0);
            vals.resize(k + at_rows.len(), na);
            for i in at_rows {
                let v = T::pick(dec[i] == NA_INT, na, at(new, i));
                rows[k] = (c0 + i) as u32;
                vals[k] = v;
                k += usize::from((dec[i] != 0) & !T::same(v, old[i]));
            }
            rows.truncate(k);
            vals.truncate(k);
        }
        let mut gated = scratch.gated.take().unwrap_or_default();
        let out = self.run_sparse(
            ins,
            &[],
            h,
            scratch,
            n,
            spec.new.ty,
            spec.target,
            Emit(spec, draw, &mut gated),
        );
        scratch.gated = Some(gated);
        out
    }

    /// Zero-allocation in-place gated conditional update into a private target slice `dst`
    /// (`ins[spec.target]` may be an empty placeholder to avoid aliasing `dst`).
    pub fn eval_cond_gated_into(
        &self,
        ins: &[Vals<'_>],
        mut dst: OutSlice<'_>,
        n: usize,
        h: &dyn Host,
        mut draw: impl FnMut(&mut [f64]),
        scratch: &mut FusedScratch,
    ) -> Result<(), Fallback> {
        let spec = self.gate.ok_or(Fallback)?;
        if !self.infallible
            || self.sites != 0
            || u32::try_from(n).is_err()
            || dst.len() != n
            || dst.ty() != spec.new.ty
            || ins.len() != self.sig.len()
        {
            return Err(Fallback);
        }
        let reads_target_directly = |o: Opd| matches!(o.src, Src::In(k) if k == spec.target);
        if reads_target_directly(spec.cond)
            || spec.auto_true.is_some_and(reads_target_directly)
            || reads_target_directly(spec.thresh)
            || reads_target_directly(spec.new)
        {
            return Err(Fallback);
        }
        for (j, (v, s)) in ins.iter().zip(&self.sig).enumerate() {
            if j == spec.target {
                if dst.ty() != s.0 || s.1 {
                    return Err(Fallback);
                }
            } else if Ty::of(v) != s.0 || v.len() != if s.1 { 1 } else { n } {
                return Err(Fallback);
            }
        }
        #[inline(never)]
        fn write_changes<T: Lane>(rows: &[u32], dec: &[i32], new: Vw<'_, T>, na: T, out: &mut [T]) {
            for &i in rows {
                let i = i as usize;
                let v = T::pick(dec[i] == NA_INT, na, at(new, i));
                out[i] = T::pick(dec[i] != 0, v, out[i]);
            }
        }
        #[inline(never)]
        fn write_all<T: Lane>(dec: &[i32], new: Vw<'_, T>, na: T, out: &mut [T]) {
            let v = |d: i32, x: T, o: T| T::pick(d == NA_INT, na, T::pick(d != 0, x, o));
            match new {
                Vw::V(x) => {
                    for ((o, &d), &x) in out.iter_mut().zip(dec).zip(x) {
                        *o = v(d, x, *o);
                    }
                }
                Vw::S(x) => {
                    for (o, &d) in out.iter_mut().zip(dec) {
                        *o = v(d, x, *o);
                    }
                }
            }
        }
        fn apply_chunk<T: Lane>(
            run: &Run<'_, '_>,
            spec: GateSpec,
            na: T,
            c0: usize,
            out: &mut [T],
            draw: &mut impl FnMut(&mut [f64]),
            gated: &mut Gated,
        ) {
            let len = out.len();
            let Some((dec, drew)) = spec.decide(run, c0, len, draw, gated) else {
                return;
            };
            let new = run.v::<T>(spec.new, c0, len);
            if spec.auto_true.is_none() {
                write_changes(drew, dec, new, na, out);
                return;
            }
            write_all(dec, new, na, out);
        }
        let mut gated = scratch.gated.take().unwrap_or_default();
        let mut regs = std::mem::take(&mut scratch.regs);
        regs.ensure_chunks(self.nregs);
        let mut pro_run = self.make_run(
            ins,
            &[],
            &[],
            None,
            false,
            regs,
            Regs::default(),
            h,
            Vec::new(),
        );
        for op in &self.pro {
            pro_run.exec(op, 0, 1);
        }
        debug_assert!(!pro_run.bad.get());
        let mut regs = pro_run.regs;
        let mut ascii = pro_run.ascii.into_inner();
        let mut c0 = 0;
        while c0 < n {
            let len = CHUNK.min(n - c0);
            {
                let ic = match &dst {
                    OutSlice::Dbl(s) => InChunk::Dbl(&s[c0..c0 + len]),
                    OutSlice::Int(s) | OutSlice::Lgl(s) => InChunk::Int(&s[c0..c0 + len]),
                };
                let ov = [(spec.target, ic)];
                let mut chunk_run = self.make_run(
                    ins,
                    &ov,
                    &[],
                    None,
                    false,
                    std::mem::take(&mut regs),
                    Regs::default(),
                    h,
                    std::mem::take(&mut ascii),
                );
                for op in &self.body {
                    chunk_run.exec(op, c0, len);
                }
                debug_assert!(!chunk_run.bad.get());
                regs = chunk_run.regs;
                ascii = chunk_run.ascii.into_inner();
            }
            let view_run = self.make_run(
                ins,
                &[],
                &[],
                None,
                false,
                std::mem::take(&mut regs),
                Regs::default(),
                h,
                std::mem::take(&mut ascii),
            );
            match &mut dst {
                OutSlice::Dbl(s) => apply_chunk(
                    &view_run,
                    spec,
                    self.na_real,
                    c0,
                    &mut s[c0..c0 + len],
                    &mut draw,
                    &mut gated,
                ),
                OutSlice::Int(s) | OutSlice::Lgl(s) => apply_chunk(
                    &view_run,
                    spec,
                    NA_INT,
                    c0,
                    &mut s[c0..c0 + len],
                    &mut draw,
                    &mut gated,
                ),
            }
            regs = view_run.regs;
            ascii = view_run.ascii.into_inner();
            c0 += len;
        }
        scratch.gated = Some(gated);
        scratch.regs = regs;
        Ok(())
    }
}

trait SparseEmit {
    #[allow(clippy::too_many_arguments)]
    fn emit<T: Lane>(
        &mut self,
        run: &Run<'_, '_>,
        old: &[T],
        na: T,
        c0: usize,
        len: usize,
        rows: &mut Vec<u32>,
        vals: &mut Vec<T>,
    );
}

fn node_has_runif(n: &Node) -> bool {
    match n {
        Node::Runif => true,
        Node::Const(_) | Node::Input(_) | Node::ConstVec(_) | Node::Local(_) => false,
        Node::Unary(_, x) | Node::Libm(_, x) | Node::Cast(_, x) | Node::Abs(x) => node_has_runif(x),
        Node::Cse(_, _, x) | Node::Let(_, x) => node_has_runif(x),
        Node::Bin(_, a, b) => node_has_runif(a) || node_has_runif(b),
        Node::IfElse(a, b, c) | Node::Between(a, b, c) => {
            node_has_runif(a) || node_has_runif(b) || node_has_runif(c)
        }
        Node::CaseWhen(p, d) => {
            p.iter()
                .any(|(c, v)| node_has_runif(c) || node_has_runif(v))
                || d.as_deref().is_some_and(node_has_runif)
        }
        Node::PMinMax(_, a) | Node::Coalesce(a) | Node::Block(a) => a.iter().any(node_has_runif),
        _ => true,
    }
}

fn subst_locals(n: &Node, map: &[(usize, Node)]) -> Node {
    if map.is_empty() {
        return n.clone();
    }
    match n {
        Node::Local(s) => match map.iter().rev().find(|(k, _)| k == s) {
            Some((_, v)) => v.clone(),
            None => n.clone(),
        },
        Node::Const(_) | Node::Input(_) | Node::ConstVec(_) | Node::Runif => n.clone(),
        Node::Unary(op, x) => Node::Unary(*op, Box::new(subst_locals(x, map))),
        Node::Libm(f, x) => Node::Libm(*f, Box::new(subst_locals(x, map))),
        Node::Cast(i, x) => Node::Cast(*i, Box::new(subst_locals(x, map))),
        Node::Abs(x) => Node::Abs(Box::new(subst_locals(x, map))),
        Node::Cse(s, l, x) => Node::Cse(*s, *l, Box::new(subst_locals(x, map))),
        Node::Bin(op, a, b) => Node::Bin(
            *op,
            Box::new(subst_locals(a, map)),
            Box::new(subst_locals(b, map)),
        ),
        Node::IfElse(a, b, c) => Node::IfElse(
            Box::new(subst_locals(a, map)),
            Box::new(subst_locals(b, map)),
            Box::new(subst_locals(c, map)),
        ),
        Node::Between(a, b, c) => Node::Between(
            Box::new(subst_locals(a, map)),
            Box::new(subst_locals(b, map)),
            Box::new(subst_locals(c, map)),
        ),
        _ => n.clone(),
    }
}

/// Split `cond` into `(gate_without_runif, optional_auto_true, cmp_op, runif_on_left, threshold)`
/// when `cond` is a conjunction of at least two terms where exactly one term is either
/// `runif(n()) <op> p` (or `p <op> runif(n())`) or `auto_true | (runif(n()) <op> p)`
/// with `<op>` in `<, <=, >, >=` and no other term contains `Node::Runif`.
fn extract_runif_gate(cond: &Node) -> Option<(Node, Option<Node>, Bin, bool, Node)> {
    fn match_cmp(t: &Node) -> Option<(Bin, bool, Node)> {
        let Node::Bin(op @ (Bin::Lt | Bin::Le | Bin::Gt | Bin::Ge), a, b) = t else {
            return None;
        };
        if matches!(**a, Node::Runif) && !node_has_runif(b) {
            Some((*op, true, (**b).clone()))
        } else if matches!(**b, Node::Runif) && !node_has_runif(a) {
            Some((*op, false, (**a).clone()))
        } else {
            None
        }
    }
    fn collect_and<'a>(n: &'a Node, out: &mut Vec<&'a Node>) {
        match n {
            Node::Bin(Bin::And, a, b) => {
                collect_and(a, out);
                collect_and(b, out);
            }
            other => out.push(other),
        }
    }
    let mut terms = Vec::new();
    collect_and(cond, &mut terms);
    if terms.len() < 2 {
        return None;
    }
    let mut draw_idx: Option<(usize, Option<Node>, Bin, bool, Node)> = None;
    for (i, &t) in terms.iter().enumerate() {
        if !node_has_runif(t) {
            continue;
        }
        if draw_idx.is_some() {
            return None;
        }
        if let Some((op, rl, th)) = match_cmp(t) {
            draw_idx = Some((i, None, op, rl, th));
        } else if let Node::Bin(Bin::Or, a, b) = t {
            if !node_has_runif(a) {
                let (op, rl, th) = match_cmp(b)?;
                draw_idx = Some((i, Some((**a).clone()), op, rl, th));
            } else if !node_has_runif(b) {
                let (op, rl, th) = match_cmp(a)?;
                draw_idx = Some((i, Some((**b).clone()), op, rl, th));
            } else {
                return None;
            }
        } else {
            return None;
        }
    }
    let (di, auto_true, op, runif_left, thresh) = draw_idx?;
    let mut gate: Option<Node> = None;
    for (i, &t) in terms.iter().enumerate() {
        if i == di {
            continue;
        }
        gate = Some(match gate {
            None => t.clone(),
            Some(prev) => Node::Bin(Bin::And, Box::new(prev), Box::new(t.clone())),
        });
    }
    Some((gate?, auto_true, op, runif_left, thresh))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::expr::tests::{na_real, Plain, NON_ASCII};
    use crate::expr::{compile_cse, eval_cse, Decline};
    use crate::xoshiro::Xoshiro;

    const NA_STR: usize = 0;

    struct Gen {
        rng: Xoshiro,
        /// the type of each input
        tys: Vec<Ty>,
        pool: Vec<(Ty, Node)>,
        runifs: usize,
    }

    impl Gen {
        fn below(&mut self, n: usize) -> usize {
            self.rng.index(n as u64) as usize
        }

        fn pick<T: Copy>(&mut self, v: &[T]) -> T {
            v[self.below(v.len())]
        }

        fn input(&mut self, ty: Ty) -> Node {
            let ks: Vec<usize> = (0..self.tys.len()).filter(|&k| self.tys[k] == ty).collect();
            Node::Input(self.pick(&ks))
        }

        fn konst(&mut self, ty: Ty) -> Node {
            Node::Const(match ty {
                Ty::Lgl => Konst::Lgl(self.pick(&[0, 1, NA_INT])),
                Ty::Int => Konst::Int(self.pick(&[0, 1, -1, 2, 7, NA_INT, i32::MAX, 46341])),
                Ty::Dbl => {
                    Konst::Dbl(self.pick(&[0.0, -0.0, 1.0, 2.0, -0.5, 100.0, na_real(), f64::NAN]))
                }
                Ty::Str => Konst::Str(self.pick(&[NA_STR, 1, 2, 3])),
            })
        }

        fn num(&mut self, d: usize) -> Node {
            let t = self.pick(&[Ty::Dbl, Ty::Dbl, Ty::Int, Ty::Lgl]);
            self.gen(t, d)
        }

        fn gen(&mut self, ty: Ty, d: usize) -> Node {
            if d > 0 && !self.pool.is_empty() && self.below(100) < 12 {
                let same: Vec<usize> = (0..self.pool.len())
                    .filter(|&i| self.pool[i].0 == ty)
                    .collect();
                if !same.is_empty() {
                    let i = self.pick(&same);
                    return self.pool[i].1.clone();
                }
            }
            let node = self.gen_new(ty, d);
            if d > 0 && !matches!(node, Node::Input(_) | Node::Const(_)) {
                self.pool.push((ty, node.clone()));
            }
            node
        }

        fn gen_new(&mut self, ty: Ty, d: usize) -> Node {
            let bx = |n: Node| Box::new(n);
            if d == 0 || self.below(100) < 15 {
                return if self.below(100) < 70 {
                    self.input(ty)
                } else {
                    self.konst(ty)
                };
            }
            let d = d - 1;
            let cond = |g: &mut Gen| g.gen(Ty::Lgl, d);
            // a branch value of `ty`, now and then a bare NA (vctrs' unspecified)
            let branch = |g: &mut Gen| {
                if g.below(100) < 8 {
                    Node::Const(Konst::Lgl(NA_INT))
                } else if ty == Ty::Dbl && g.below(100) < 25 {
                    g.gen(Ty::Int, d)
                } else if ty == Ty::Int && g.below(100) < 15 {
                    g.gen(Ty::Lgl, d)
                } else {
                    g.gen(ty, d)
                }
            };
            match ty {
                Ty::Dbl => match self.below(15) {
                    0 => Node::Unary(Un::Neg, bx(self.gen(Ty::Dbl, d))),
                    1..=3 => {
                        let op = self.pick(&[Bin::Add, Bin::Sub, Bin::Mul, Bin::Div]);
                        Node::Bin(op, bx(self.num(d)), bx(self.gen(Ty::Dbl, d)))
                    }
                    4 => {
                        let op = self.pick(&[Bin::Add, Bin::Sub, Bin::Mul, Bin::Div]);
                        Node::Bin(op, bx(self.gen(Ty::Dbl, d)), bx(self.num(d)))
                    }
                    5 => Node::Bin(Bin::Div, bx(self.gen(Ty::Int, d)), bx(self.gen(Ty::Int, d))),
                    6 => {
                        let f = self.pick(&[
                            Libm::Sqrt,
                            Libm::Exp,
                            Libm::Ln,
                            Libm::Floor,
                            Libm::Sin,
                            Libm::Log1p,
                            Libm::Tanh,
                            Libm::Sign,
                            Libm::Log(2.5),
                            Libm::Acos,
                        ]);
                        Node::Libm(f, bx(self.num(d)))
                    }
                    7 => Node::Abs(bx(self.gen(Ty::Dbl, d))),
                    8 => {
                        let c = cond(self);
                        Node::IfElse(bx(c), bx(branch(self)), bx(branch(self)))
                    }
                    9 => {
                        let k = 1 + self.below(3);
                        let pairs = (0..k)
                            .map(|_| {
                                let c = cond(self);
                                (c, branch(self))
                            })
                            .collect();
                        let def = if self.below(2) == 0 {
                            Some(bx(branch(self)))
                        } else {
                            None
                        };
                        Node::CaseWhen(pairs, def)
                    }
                    10 => {
                        let k = 2 + self.below(2);
                        let args = (0..k).map(|_| self.num(d)).collect();
                        Node::PMinMax(self.below(2) == 0, args)
                    }
                    11 => Node::Cast(false, bx(self.num(d))),
                    12 => Node::Fun(
                        Fun::Round(false),
                        vec![
                            self.num(d),
                            Node::Const(self.pick(&[Konst::Dbl(0.0), Konst::Int(0)])),
                        ],
                    ),
                    13 => Node::Fun(
                        Fun::Pow,
                        vec![
                            self.num(d),
                            Node::Const(self.pick(&[Konst::Dbl(2.0), Konst::Int(2)])),
                        ],
                    ),
                    _ => {
                        if self.runifs < 3 {
                            self.runifs += 1;
                            Node::Runif
                        } else {
                            self.input(Ty::Dbl)
                        }
                    }
                },
                Ty::Int => match self.below(8) {
                    0 => Node::Unary(Un::Neg, bx(self.gen(Ty::Int, d))),
                    1..=3 => {
                        let op = self.pick(&[Bin::Add, Bin::Sub, Bin::Mul]);
                        let ta = self.pick(&[Ty::Int, Ty::Int, Ty::Lgl]);
                        Node::Bin(op, bx(self.gen(ta, d)), bx(self.gen(Ty::Int, d)))
                    }
                    4 => Node::Abs(bx(self.gen(Ty::Int, d))),
                    5 => {
                        let c = cond(self);
                        Node::IfElse(bx(c), bx(branch(self)), bx(branch(self)))
                    }
                    6 => {
                        let k = 2 + self.below(2);
                        let args = (0..k).map(|_| self.gen(Ty::Int, d)).collect();
                        Node::PMinMax(self.below(2) == 0, args)
                    }
                    _ => Node::Cast(true, bx(self.num(d))),
                },
                Ty::Lgl => match self.below(12) {
                    0 => Node::Unary(Un::Not, bx(self.gen(Ty::Lgl, d))),
                    1 | 2 => {
                        let op = self.pick(&[Bin::And, Bin::Or]);
                        Node::Bin(op, bx(self.gen(Ty::Lgl, d)), bx(self.gen(Ty::Lgl, d)))
                    }
                    3..=5 => {
                        let op = self.pick(&[Bin::Lt, Bin::Gt, Bin::Le, Bin::Ge, Bin::Eq, Bin::Ne]);
                        Node::Bin(op, bx(self.num(d)), bx(self.num(d)))
                    }
                    6 => {
                        let op = self.pick(&[Bin::Eq, Bin::Ne, Bin::Eq, Bin::Ne, Bin::Lt]);
                        Node::Bin(op, bx(self.gen(Ty::Str, d)), bx(self.gen(Ty::Str, d)))
                    }
                    7 => {
                        let u = self.pick(&[Un::IsNa, Un::IsFinite, Un::IsInfinite, Un::IsNaN]);
                        let t = self.pick(&[Ty::Dbl, Ty::Int, Ty::Lgl, Ty::Str]);
                        Node::Unary(u, bx(self.gen(t, d)))
                    }
                    8 => Node::Between(bx(self.num(d)), bx(self.num(d)), bx(self.num(d))),
                    9 => {
                        let c = cond(self);
                        Node::IfElse(bx(c), bx(branch(self)), bx(branch(self)))
                    }
                    10 => {
                        let c = cond(self);
                        Node::CaseWhen(vec![(c, branch(self))], Some(bx(branch(self))))
                    }
                    _ => self.input(Ty::Lgl),
                },
                Ty::Str => {
                    let c = cond(self);
                    let a = if self.below(100) < 10 {
                        Node::Const(Konst::Lgl(NA_INT))
                    } else {
                        self.gen(Ty::Str, d)
                    };
                    Node::IfElse(bx(c), bx(a), bx(self.gen(Ty::Str, d)))
                }
            }
        }
    }

    fn column(rng: &mut Xoshiro, ty: Ty, n: usize, one: bool) -> Vals<'static> {
        let len = if one { 1 } else { n };
        let mut pick = |k: usize| rng.index(k as u64) as usize;
        match ty {
            Ty::Dbl => {
                let pool = [
                    0.0,
                    -0.0,
                    1.0,
                    -1.0,
                    0.5,
                    2.5,
                    -2.5,
                    1e300,
                    -1e300,
                    f64::INFINITY,
                    f64::NEG_INFINITY,
                    f64::NAN,
                    na_real(),
                    3.0,
                    4.0,
                    1e-300,
                    0.1,
                    7.0,
                ];
                Vals::Dbl(Cow::Owned(
                    (0..len).map(|_| pool[pick(pool.len())]).collect(),
                ))
            }
            Ty::Int => {
                let pool = [
                    NA_INT,
                    0,
                    1,
                    -1,
                    2,
                    5,
                    -7,
                    i32::MAX,
                    i32::MAX - 1,
                    -i32::MAX,
                    100_000,
                    46_341,
                    3,
                    4,
                ];
                Vals::Int(Cow::Owned(
                    (0..len).map(|_| pool[pick(pool.len())]).collect(),
                ))
            }
            Ty::Lgl => {
                let pool = [0, 1, NA_INT];
                Vals::Lgl(Cow::Owned(
                    (0..len).map(|_| pool[pick(pool.len())]).collect(),
                ))
            }
            Ty::Str => {
                let pool = [NA_STR, 1, 2, 3, 1, 2, NON_ASCII];
                let top = if pick(10) == 0 {
                    pool.len()
                } else {
                    pool.len() - 1
                };
                Vals::Str(Cow::Owned((0..len).map(|_| pool[pick(top)]).collect()))
            }
        }
    }

    /// `loose`: arithmetic on two NaNs gives the CPU's pick of payload (NA or NaN), which
    /// the optimiser's operand order decides, so only NaN-ness is compared then.
    fn same(a: &Vals, b: &Vals, loose: bool) -> bool {
        match (a, b) {
            (Vals::Lgl(x), Vals::Lgl(y)) | (Vals::Int(x), Vals::Int(y)) => x == y,
            (Vals::Dbl(x), Vals::Dbl(y)) => {
                x.len() == y.len()
                    && x.iter().zip(y.iter()).all(|(p, q)| {
                        p.to_bits() == q.to_bits() || (loose && p.is_nan() && q.is_nan())
                    })
            }
            (Vals::Str(x), Vals::Str(y)) => x == y,
            _ => false,
        }
    }

    fn loose(rules: &[Node]) -> bool {
        let d = format!("{rules:?}");
        ["Add,", "Sub,", "Mul,", "Div,"]
            .iter()
            .any(|k| d.contains(&format!("Bin({k}")))
    }

    /// The tree evaluator over the rules, as `RxProgram::compute` runs it.
    fn tree(
        rules: &[Node],
        writes: &[Option<usize>],
        ins: &[Vals<'static>],
        n: usize,
        slots: usize,
        h: &mut Plain,
    ) -> Result<Vec<Vals<'static>>, Decline> {
        let mut ins = ins.to_vec();
        let mut cache = vec![None; slots];
        let mut res = Vec::new();
        for (rule, w) in rules.iter().zip(writes) {
            let v = eval_cse(rule, &ins, n, h, &mut cache)?;
            if let Some(k) = *w {
                ins[k] = v.clone();
            }
            res.push(v);
        }
        Ok(res)
    }

    fn sites_of(fp: &FusedProg, n: usize, h: &mut Plain) -> Vec<Vec<f64>> {
        (0..fp.sites()).map(|_| h.runif(n).unwrap()).collect()
    }

    use crate::expr::Host;

    #[test]
    fn fused_matches_eval_bit_for_bit() {
        let mut rng = Xoshiro::seeded(20_261_205, 7);
        let h0 = Plain { draws: vec![] };
        let (mut compiled, mut refused, mut agreed, mut declined) = (0, 0, 0, 0);
        let mut multi_chunk = 0;
        for case in 0..30_000 {
            let n = [2, 3, 17, CHUNK - 1, CHUNK, CHUNK + 1, CHUNK * 2 + 8][rng.index(7) as usize];
            let tys = vec![
                Ty::Dbl,
                Ty::Dbl,
                Ty::Dbl,
                Ty::Int,
                Ty::Int,
                Ty::Lgl,
                Ty::Lgl,
                Ty::Str,
                Ty::Str,
            ];
            let ins: Vec<Vals<'static>> = tys
                .iter()
                .enumerate()
                .map(|(k, &t)| {
                    let one = matches!(k, 2 | 4 | 6 | 8) && rng.index(2) == 0 || rng.index(12) == 0;
                    column(&mut rng, t, n, one)
                })
                .collect();
            let mut g = Gen {
                rng: Xoshiro::seeded(case, 99),
                tys: tys.clone(),
                pool: vec![],
                runifs: 0,
            };
            let nr = 1 + g.below(3);
            let mut rules = Vec::new();
            let mut writes = Vec::new();
            for _ in 0..nr {
                let t = g.pick(&[Ty::Dbl, Ty::Dbl, Ty::Int, Ty::Lgl, Ty::Str]);
                rules.push(g.gen(t, 4));
                let same_ty: Vec<usize> = (0..tys.len()).filter(|&k| tys[k] == t).collect();
                writes.push(if g.below(4) == 0 {
                    Some(g.pick(&same_ty))
                } else {
                    None
                });
            }
            let slots = compile_cse(&mut rules, &writes);
            let draws: Vec<f64> = (0..n * 20).map(|_| g.rng.unif()).collect();
            let mut th = Plain {
                draws: draws.clone(),
            };
            let want = tree(&rules, &writes, &ins, n, slots, &mut th);
            let Some(fp) = FusedProg::compile(&rules, &writes, &ins, &h0) else {
                refused += 1;
                continue;
            };
            compiled += 1;
            if n > CHUNK {
                multi_chunk += 1;
            }
            let mut fh = Plain { draws };
            let sites = sites_of(&fp, n, &mut fh);
            let mut scratch = FusedScratch::default();
            // twice, to see that reused registers carry nothing over
            for _ in 0..2 {
                match (fp.eval(&ins, n, &h0, &sites, &mut scratch), &want) {
                    (Ok(got), Ok(want)) => {
                        assert_eq!(got.len(), want.len());
                        for (r, (a, b)) in got.iter().zip(want).enumerate() {
                            assert!(same(a, b, loose(&rules)), "case {case} rule {r}: {a:?} vs {b:?}\n{rules:?}\n{ins:?}");
                        }
                        agreed += 1;
                    }
                    (Err(Fallback), Ok(_)) => {
                        panic!("case {case}: fell back where eval succeeds\n{rules:?}\n{ins:?}");
                    }
                    (Err(Fallback), Err(_)) => declined += 1,
                    (Ok(got), Err(d)) => panic!("case {case}: eval declines ({d:?}) but fused gives {got:?}\n{rules:?}\n{ins:?}"),
                }
            }
        }
        assert!(
            compiled > 12_000,
            "too few programs compiled: {compiled} of 30000 ({refused} refused)"
        );
        assert!(
            agreed > 10_000 && declined > 100,
            "agreed {agreed}, declined {declined}"
        );
        assert!(multi_chunk > 3_000);
    }

    #[test]
    fn conditional_update_matches_if_else() {
        let mut rng = Xoshiro::seeded(5, 11);
        let h0 = Plain { draws: vec![] };
        let (mut ran, mut changed) = (0, 0);
        for case in 0..12_000 {
            let n = [2, 5, 256, 300, 600][rng.index(5) as usize];
            let tys = vec![
                Ty::Dbl,
                Ty::Dbl,
                Ty::Int,
                Ty::Lgl,
                Ty::Str,
                Ty::Dbl,
                Ty::Str,
            ];
            let ins: Vec<Vals<'static>> =
                tys.iter().map(|&t| column(&mut rng, t, n, false)).collect();
            let mut g = Gen {
                rng: Xoshiro::seeded(case, 3),
                tys: tys.clone(),
                pool: vec![],
                runifs: 0,
            };
            let target = g.below(5);
            let t = tys[target];
            let c = g.gen(Ty::Lgl, 3);
            let new = g.gen(t, 3);
            let rule = Node::IfElse(Box::new(c), Box::new(new), Box::new(Node::Input(target)));
            let draws: Vec<f64> = (0..n * 20).map(|_| g.rng.unif()).collect();
            let mut th = Plain {
                draws: draws.clone(),
            };
            let want = tree(std::slice::from_ref(&rule), &[None], &ins, n, 0, &mut th);
            let Some(fp) = FusedProg::compile_cond(&rule, target, &ins, &h0) else {
                continue;
            };
            let mut fh = Plain { draws };
            let sites = sites_of(&fp, n, &mut fh);
            let mut scratch = FusedScratch::default();
            match (fp.eval_cond(&ins, n, &h0, &sites, &mut scratch), want) {
                (Ok(sp), Ok(mut want)) => {
                    let want = want.pop().unwrap();
                    ran += 1;
                    changed += sp.rows.len();
                    assert_eq!(sp.vals.len(), sp.rows.len());
                    let mut col = ins[target].clone();
                    for (q, &r) in sp.rows.iter().enumerate() {
                        let r = r as usize;
                        match (&mut col, &sp.vals) {
                            (Vals::Lgl(c) | Vals::Int(c), Vals::Lgl(v) | Vals::Int(v)) => {
                                c.to_mut()[r] = v[q]
                            }
                            (Vals::Dbl(c), Vals::Dbl(v)) => c.to_mut()[r] = v[q],
                            (Vals::Str(c), Vals::Str(v)) => c.to_mut()[r] = v[q],
                            _ => panic!("case {case}: update of another type"),
                        }
                    }
                    assert!(
                        same(&col, &want, loose(std::slice::from_ref(&rule))),
                        "case {case}: {col:?} vs {want:?}\n{rule:?}\n{ins:?}"
                    );
                }
                (Err(Fallback), Err(_)) => {}
                (Err(Fallback), Ok(w)) => {
                    panic!("case {case}: fell back where eval succeeds: {w:?}\n{rule:?}")
                }
                (Ok(_), Err(d)) => {
                    panic!("case {case}: eval declines ({d:?}) but the update runs\n{rule:?}")
                }
            }
        }
        assert!(
            ran > 3_000 && changed > 10_000,
            "ran {ran}, changed {changed}"
        );
    }

    #[test]
    fn eval_into_dbl_matches_eval_with_and_without_mask() {
        let h = Plain { draws: Vec::new() };
        let x: Vec<f64> = (0..600).map(|i| (i as f64) * 0.1 - 15.0).collect();
        let y: Vec<f64> = (0..600)
            .map(|i| ((i * 7) % 600) as f64 * 0.1 - 15.0)
            .collect();
        let rule = Node::IfElse(
            Box::new(Node::Bin(
                Bin::Lt,
                Box::new(Node::Abs(Box::new(Node::Bin(
                    Bin::Sub,
                    Box::new(Node::Input(0)),
                    Box::new(Node::Input(1)),
                )))),
                Box::new(Node::Const(Konst::Dbl(5.0))),
            )),
            Box::new(Node::Bin(
                Bin::Add,
                Box::new(Node::Input(0)),
                Box::new(Node::Bin(
                    Bin::Mul,
                    Box::new(Node::Const(Konst::Dbl(0.5))),
                    Box::new(Node::Bin(
                        Bin::Sub,
                        Box::new(Node::Input(1)),
                        Box::new(Node::Input(0)),
                    )),
                )),
            )),
            Box::new(Node::Input(0)),
        );
        let ins = vec![Vals::Dbl(Cow::Borrowed(&x)), Vals::Dbl(Cow::Borrowed(&y))];
        let prog = FusedProg::compile(&[rule], &[None], &ins, &h).unwrap();
        assert!(prog.can_write_cols_in_place());
        let mut sc = FusedScratch::default();
        let expected = match &prog.eval(&ins, x.len(), &h, &[], &mut sc).unwrap()[0] {
            Vals::Dbl(v) => v.to_vec(),
            _ => unreachable!(),
        };
        // Full write in place (target_ins = [Some(0)])
        let mut dst = x.clone();
        let ins_ph = vec![Vals::Dbl(Cow::Borrowed(&[])), Vals::Dbl(Cow::Borrowed(&y))];
        let mut dsts = vec![OutSlice::Dbl(&mut dst)];
        prog.eval_into_cols(&ins_ph, &[Some(0)], &mut dsts, None, &h, None, &mut sc)
            .unwrap();
        assert_eq!(dst.len(), expected.len());
        for i in 0..dst.len() {
            assert_eq!(dst[i].to_bits(), expected[i].to_bits(), "full row {i}");
        }
        // Masked write in place
        let mask: Vec<bool> = (0..x.len()).map(|i| i % 3 != 0).collect();
        let mut dst_m = x.clone();
        let mut dsts_m = vec![OutSlice::Dbl(&mut dst_m)];
        prog.eval_into_cols(
            &ins_ph,
            &[Some(0)],
            &mut dsts_m,
            Some(&mask),
            &h,
            None,
            &mut sc,
        )
        .unwrap();
        for i in 0..dst_m.len() {
            let want = if mask[i] { expected[i] } else { x[i] };
            assert_eq!(dst_m[i].to_bits(), want.to_bits(), "masked row {i}");
        }
        // Regression test: ASCII constant on LHS compared against a vector containing
        // non-ASCII strings must take the fast ASCII path without setting `bad`.
        let rule_s = Node::IfElse(
            Box::new(Node::Bin(
                Bin::Eq,
                Box::new(Node::Const(Konst::Str(1))),
                Box::new(Node::Input(1)),
            )),
            Box::new(Node::Bin(
                Bin::Add,
                Box::new(Node::Input(0)),
                Box::new(Node::Const(Konst::Dbl(1.0))),
            )),
            Box::new(Node::Input(0)),
        );
        let non_ascii = vec![NON_ASCII; x.len()];
        let ins_s = vec![
            Vals::Dbl(Cow::Borrowed(&x)),
            Vals::Str(Cow::Borrowed(&non_ascii)),
        ];
        let prog_s = FusedProg::compile(&[rule_s], &[None], &ins_s, &h).unwrap();
        assert!(prog_s.can_write_cols_in_place());
        let mut dst_s = x.clone();
        let ins_sph = vec![
            Vals::Dbl(Cow::Borrowed(&[])),
            Vals::Str(Cow::Borrowed(&non_ascii)),
        ];
        let mut dsts_s = vec![OutSlice::Dbl(&mut dst_s)];
        prog_s
            .eval_into_cols(&ins_sph, &[Some(0)], &mut dsts_s, None, &h, None, &mut sc)
            .unwrap();
        assert_eq!(dst_s, x);
    }

    #[test]
    fn eval_cond_gated_draws_only_on_active_rows_and_respects_na() {
        let h = Plain { draws: Vec::new() };
        // state == 1 & partner == 2 & runif(n()) < p  (with NA in state and NaN in p)
        let state = vec![1, 0, 1, NA_INT, 1, 0, 1, NA_INT];
        let partner = vec![2, 2, 0, 2, 2, 2, 2, 2];
        let p = vec![0.5, 0.5, 0.5, 0.5, 0.5, 0.5, na_real(), 0.5];
        let rule = Node::IfElse(
            Box::new(Node::Bin(
                Bin::And,
                Box::new(Node::Bin(
                    Bin::And,
                    Box::new(Node::Bin(
                        Bin::Eq,
                        Box::new(Node::Input(0)),
                        Box::new(Node::Const(Konst::Int(1))),
                    )),
                    Box::new(Node::Bin(
                        Bin::Eq,
                        Box::new(Node::Input(1)),
                        Box::new(Node::Const(Konst::Int(2))),
                    )),
                )),
                Box::new(Node::Bin(
                    Bin::Lt,
                    Box::new(Node::Runif),
                    Box::new(Node::Input(2)),
                )),
            )),
            Box::new(Node::Const(Konst::Int(9))),
            Box::new(Node::Input(0)),
        );
        let ins = vec![
            Vals::Int(Cow::Borrowed(&state)),
            Vals::Int(Cow::Borrowed(&partner)),
            Vals::Dbl(Cow::Borrowed(&p)),
        ];
        let prog = FusedProg::compile_cond_gated(&rule, 0, &ins, &h).unwrap();
        // Only rows 0 (1&1), 3 (NA&1), 4 (1&1), 6 (1&1, p=NA), 7 (NA&1) pass gate != 0 -> 5 draws!
        let fixed = [0.2, 0.2, 0.8, 0.1, 0.8];
        let mut drawn = 0usize;
        let mut sc = FusedScratch::default();
        let sp = prog
            .eval_cond_gated(
                &ins,
                state.len(),
                &h,
                |u| {
                    u.copy_from_slice(&fixed[drawn..drawn + u.len()]);
                    drawn += u.len();
                },
                &mut sc,
            )
            .unwrap();
        assert_eq!(drawn, 5);
        // Row 0: true & 0.2 < 0.5 -> 9
        // Row 3: NA & 0.2 < 0.5 -> NA (same as old NA -> skipped!)
        // Row 4: true & 0.8 < 0.5 -> false -> unchanged
        // Row 6: true & (0.1 < NaN = NA) -> NA (differs from 1 -> written!)
        // Row 7: NA & (0.8 < 0.5 = false) -> false -> unchanged
        assert_eq!(sp.rows, vec![0, 6]);
        let Vals::Int(v) = sp.vals else {
            panic!("expected Int");
        };
        assert_eq!(&v[..], &[9, NA_INT]);
    }

    #[test]
    fn fused_ising_block_matches_eval() {
        let n = 600;
        let spin: Vec<f64> = (0..n)
            .map(|i| if i % 3 == 0 { -1.0 } else { 1.0 })
            .collect();
        let nbr: Vec<f64> = (0..n).map(|i| ((i % 5) as f64 - 2.0) * 2.0).collect();
        let black: Vec<i32> = (0..n).map(|i| (i % 2) as i32).collect();
        let ins = vec![
            Vals::Dbl(Cow::Owned(spin)),
            Vals::Dbl(Cow::Owned(nbr)),
            Vals::Dbl(Cow::Owned(vec![2.27])), // temp
            Vals::Int(Cow::Owned(black)),
            Vals::Int(Cow::Owned(vec![1])), // side
        ];
        // { Ediff <- 2 * spin * nbr;
        //   accept <- (Ediff <= 0) | (runif(n()) < exp(-Ediff / temp));
        //   if_else(black == side & accept, -spin, spin) }
        let rule = Node::Block(vec![
            Node::Let(
                0,
                Box::new(Node::Bin(
                    Bin::Mul,
                    Box::new(Node::Bin(
                        Bin::Mul,
                        Box::new(Node::Const(Konst::Dbl(2.0))),
                        Box::new(Node::Input(0)),
                    )),
                    Box::new(Node::Input(1)),
                )),
            ),
            Node::Let(
                1,
                Box::new(Node::Bin(
                    Bin::Or,
                    Box::new(Node::Bin(
                        Bin::Le,
                        Box::new(Node::Local(0)),
                        Box::new(Node::Const(Konst::Dbl(0.0))),
                    )),
                    Box::new(Node::Bin(
                        Bin::Lt,
                        Box::new(Node::Runif),
                        Box::new(Node::Libm(
                            Libm::Exp,
                            Box::new(Node::Bin(
                                Bin::Div,
                                Box::new(Node::Unary(Un::Neg, Box::new(Node::Local(0)))),
                                Box::new(Node::Input(2)),
                            )),
                        )),
                    )),
                )),
            ),
            Node::IfElse(
                Box::new(Node::Bin(
                    Bin::And,
                    Box::new(Node::Bin(
                        Bin::Eq,
                        Box::new(Node::Input(3)),
                        Box::new(Node::Input(4)),
                    )),
                    Box::new(Node::Local(1)),
                )),
                Box::new(Node::Unary(Un::Neg, Box::new(Node::Input(0)))),
                Box::new(Node::Input(0)),
            ),
        ]);
        let mut rng = Xoshiro::seeded(42, 7);
        let draws: Vec<f64> = (0..n).map(|_| rng.unif()).collect();
        let h0 = Plain { draws: vec![] };
        let fp = FusedProg::compile(std::slice::from_ref(&rule), &[None], &ins, &h0)
            .expect("Ising block compiles into FusedProg");
        assert_eq!(fp.sites(), 1);
        let mut th = Plain {
            draws: draws.clone(),
        };
        let want = crate::expr::eval(&rule, &ins, n, &mut th).unwrap();
        let mut sc = FusedScratch::default();
        let got = fp.eval(&ins, n, &h0, &[draws], &mut sc).unwrap();
        assert_eq!(got.len(), 1);
        assert!(same(&got[0], &want, false));

        // Gated conditional compilation on the same Ising block: draws only when
        // `black == side` is not FALSE and `Ediff <= 0` is not TRUE.
        let gp = FusedProg::compile_cond_gated(&rule, 0, &ins, &h0)
            .expect("Ising block compiles into gated cond");
        let mut draw_count = 0usize;
        let mut rng2 = Xoshiro::seeded(42, 7);
        let sp = gp
            .eval_cond_gated(
                &ins,
                n,
                &h0,
                |u| {
                    draw_count += u.len();
                    rng2.fill_unif(u);
                },
                &mut sc,
            )
            .expect("gated eval succeeds");
        let (Vals::Dbl(ref spin_v), Vals::Dbl(ref nbr_v), Vals::Int(ref black_v)) =
            (&ins[0], &ins[1], &ins[3])
        else {
            unreachable!()
        };
        let is_draw_row = |i: usize| black_v[i] == 1 && (2.0 * spin_v[i] * nbr_v[i] > 0.0);
        let expected_draws = (0..n).filter(|&i| is_draw_row(i)).count();
        assert_eq!(draw_count, expected_draws);
        let expanded = sp.expand(&ins[0]);
        // Re-verify against `expr::eval` by feeding the exact same draws into active rows.
        let mut rng3 = Xoshiro::seeded(42, 7);
        let aligned_draws: Vec<f64> = (0..n)
            .map(|i| if is_draw_row(i) { rng3.unif() } else { 0.5 })
            .collect();
        let mut th2 = Plain {
            draws: aligned_draws,
        };
        let want2 = crate::expr::eval(&rule, &ins, n, &mut th2).unwrap();
        assert!(same(&expanded, &want2, false));
    }

    #[test]
    fn eval_into_cols_multi_target_and_pass_aliasing() {
        let n = 300;
        let h0 = Plain { draws: vec![] };
        let mut x: Vec<f64> = (0..n).map(|i| i as f64 * 0.5).collect();
        let y: Vec<i32> = (0..n).map(|i| (i % 7) as i32).collect();
        let mut flag: Vec<i32> = (0..n).map(|i| i32::from(i % 2 == 0)).collect();
        let ins_orig = vec![
            Vals::Dbl(Cow::Owned(x.clone())),
            Vals::Int(Cow::Owned(y.clone())),
            Vals::Lgl(Cow::Owned(flag.clone())),
        ];
        // Rule 0: x ~ x + 1.5; Rule 1: flag ~ (x > 10.0) & flag
        let rules = vec![
            Node::Bin(
                Bin::Add,
                Box::new(Node::Input(0)),
                Box::new(Node::Const(Konst::Dbl(1.5))),
            ),
            Node::Bin(
                Bin::And,
                Box::new(Node::Bin(
                    Bin::Gt,
                    Box::new(Node::Input(0)),
                    Box::new(Node::Const(Konst::Dbl(10.0))),
                )),
                Box::new(Node::Input(2)),
            ),
        ];
        let fp = FusedProg::compile(&rules, &[None, None], &ins_orig, &h0).unwrap();
        assert!(fp.can_write_cols_in_place());
        let mut sc = FusedScratch::default();
        let want = fp.eval(&ins_orig, n, &h0, &[], &mut sc).unwrap();
        let mask: Vec<bool> = (0..n).map(|i| i % 3 != 0).collect();
        let ins_dummy = vec![
            Vals::Dbl(Cow::Borrowed(&[])),
            Vals::Int(Cow::Owned(y.clone())),
            Vals::Lgl(Cow::Borrowed(&[])),
        ];
        let mut dsts = vec![OutSlice::Dbl(&mut x), OutSlice::Lgl(&mut flag)];
        fp.eval_into_cols(
            &ins_dummy,
            &[Some(0), Some(2)],
            &mut dsts,
            Some(&mask),
            &h0,
            None,
            &mut sc,
        )
        .unwrap();
        let (Vals::Dbl(wx), Vals::Lgl(wf)) = (&want[0], &want[1]) else {
            unreachable!()
        };
        for i in 0..n {
            let ex = if mask[i] { wx[i] } else { i as f64 * 0.5 };
            let ef = if mask[i] {
                wf[i]
            } else {
                i32::from(i % 2 == 0)
            };
            assert_eq!(x[i].to_bits(), ex.to_bits());
            assert_eq!(flag[i], ef);
        }
        // Pass aliasing another rule's target must safely return Err(Fallback).
        let pass_rules = vec![
            Node::Bin(
                Bin::Add,
                Box::new(Node::Input(0)),
                Box::new(Node::Const(Konst::Dbl(1.0))),
            ),
            Node::Input(0),
        ];
        let fp_pass = FusedProg::compile(&pass_rules, &[None, None], &ins_orig, &h0).unwrap();
        let mut x2 = vec![0.0; n];
        let mut dsts2 = vec![OutSlice::Dbl(&mut x), OutSlice::Dbl(&mut x2)];
        assert!(fp_pass
            .eval_into_cols(
                &ins_dummy,
                &[Some(0), None],
                &mut dsts2,
                None,
                &h0,
                None,
                &mut sc
            )
            .is_err());
        let _ = y.len();
    }

    #[test]
    fn eval_into_scratch_and_eval_reduce_match_eval() {
        let n = 400;
        let mut h = Plain { draws: vec![] };
        let x: Vec<f64> = (0..n)
            .map(|i| {
                if i % 53 == 0 {
                    -0.0
                } else {
                    (i as f64 - 120.0) * 0.37
                }
            })
            .collect();
        let sparse_m: Vec<i32> = (0..n).map(|i| i32::from(i == 17 || i == 311)).collect();
        let dense_m: Vec<i32> = (0..n).map(|i| i32::from((i * 7) % 3 == 0)).collect();
        let na_m: Vec<i32> = (0..n)
            .map(|i| {
                if i == 99 {
                    NA_INT
                } else {
                    i32::from(i % 4 == 0)
                }
            })
            .collect();
        let ins = vec![
            Vals::Dbl(Cow::Owned(x)),
            Vals::Lgl(Cow::Owned(sparse_m)),
            Vals::Lgl(Cow::Owned(dense_m)),
            Vals::Lgl(Cow::Owned(na_m)),
        ];
        let mut sc = FusedScratch::default();
        // `eval_into_scratch` across two calls reusing buffers
        let r = vec![Node::Bin(
            Bin::Mul,
            Box::new(Node::Input(0)),
            Box::new(Node::Const(Konst::Dbl(2.5))),
        )];
        let fp = FusedProg::compile(&r, &[None], &ins, &h).unwrap();
        let want_s = fp.eval(&ins, n, &h, &[], &mut sc).unwrap();
        for _ in 0..2 {
            let ok = fp
                .eval_into_scratch(&ins, n, &h, &mut sc, |vs| same(&vs[0], &want_s[0], false))
                .unwrap();
            assert!(ok);
        }
        // `eval_reduce`: sparse, dense, NA, na.rm
        for &m_idx in &[1usize, 2, 3] {
            for na_rm in [false, true] {
                let inner = Node::Index(Box::new(Node::Input(0)), Box::new(Node::Input(m_idx)));
                let node = if na_rm {
                    Node::ReduceNaRm(Red::Sum, Box::new(inner))
                } else {
                    Node::Reduce(Red::Sum, Box::new(inner))
                };
                if let Some(rp) = FusedProg::compile_reduce(&node, &ins, &h) {
                    let got = rp.eval_reduce(&ins, n, &h, &mut sc).unwrap();
                    let want = crate::expr::eval(&node, &ins, n, &mut h).unwrap();
                    assert!(
                        same(&got, &want, false),
                        "reduce mismatch m_idx={m_idx} na_rm={na_rm}: got={got:?} want={want:?}"
                    );
                }
            }
        }
    }
}
