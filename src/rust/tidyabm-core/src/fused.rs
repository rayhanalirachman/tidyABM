//! A fused kernel for elementwise rules: a rule's [`Node`] tree compiled into a typed
//! register program that runs over chunks of [`CHUNK`] rows, so the intermediates stay in
//! the cache and nothing is allocated but the results. It reproduces `expr::eval` bit
//! for bit; whatever it cannot (an unsupported node, or a value where `eval` declines)
//! is left to the tree evaluator, which is told so by [`Fallback`].

use crate::calls::Fun;
use crate::expr::{any_of, libm_into, libm_warns, Bin, Host, Konst, Libm, Node, Un, Vals};
use crate::sample::NA_INT;
use std::borrow::Cow;
use std::cell::{Cell, RefCell};

/// Rows per chunk: eight registers of doubles fit the L1 cache.
pub const CHUNK: usize = 256;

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

#[derive(Clone, Copy, Debug)]
enum Src {
    /// a register (a virtual one while compiling)
    Reg(usize),
    In(usize),
    /// the k-th pre-drawn `runif` site
    Site(usize),
    /// a result buffer of an earlier rule
    Out(usize),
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

#[derive(Clone, Copy, Debug)]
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
    Store,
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

/// A compiled set of rules over inputs of the types it was compiled for.
#[derive(Debug)]
pub struct FusedProg {
    sig: Vec<InSig>,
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
    cond: Option<CondSpec>,
}

#[derive(Clone, Copy, Debug)]
struct CondSpec {
    cond: Opd,
    new: Opd,
    target: usize,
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

/// Registers kept between runs.
#[derive(Default)]
pub struct FusedScratch {
    regs: Regs,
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
#[inline(always)]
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

#[inline(always)]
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

/// `if_else()`'s pick per row.
#[inline(always)]
fn sel2<T: Lane>(c: Vw<'_, i32>, t: Vw<'_, T>, f: Vw<'_, T>, na: T, len: usize, o: &mut [T]) {
    let sel = |ci: i32, tv: T, fv: T| T::pick(ci == NA_INT, na, T::pick(ci != 0, tv, fv));
    let o = &mut o[..len];
    match (c, t, f) {
        (Vw::V(c), Vw::V(t), Vw::V(f)) => {
            for (((d, &c), &t), &f) in o.iter_mut().zip(c).zip(t).zip(f) {
                *d = sel(c, t, f);
            }
        }
        (Vw::V(c), Vw::V(t), Vw::S(f)) => {
            for ((d, &c), &t) in o.iter_mut().zip(c).zip(t) {
                *d = sel(c, t, f);
            }
        }
        (Vw::V(c), Vw::S(t), Vw::V(f)) => {
            for ((d, &c), &f) in o.iter_mut().zip(c).zip(f) {
                *d = sel(c, t, f);
            }
        }
        (Vw::V(c), Vw::S(t), Vw::S(f)) => {
            for (d, &c) in o.iter_mut().zip(c) {
                *d = sel(c, t, f);
            }
        }
        // a scalar condition: all three are one value (checked by the compiler)
        (Vw::S(c), Vw::S(t), Vw::S(f)) => o.fill(sel(c, t, f)),
        _ => unreachable!("a scalar condition selects among scalars"),
    }
}

macro_rules! cmp_dispatch {
    ($op:expr, $a:expr, $b:expr, $len:expr, $o:expr, $isna:expr) => {{
        let isna = $isna;
        match $op {
            Bin::Lt => m2($a, $b, $len, $o, |p, q| {
                if isna(p) || isna(q) {
                    NA_INT
                } else {
                    (p < q) as i32
                }
            }),
            Bin::Gt => m2($a, $b, $len, $o, |p, q| {
                if isna(p) || isna(q) {
                    NA_INT
                } else {
                    (p > q) as i32
                }
            }),
            Bin::Le => m2($a, $b, $len, $o, |p, q| {
                if isna(p) || isna(q) {
                    NA_INT
                } else {
                    (p <= q) as i32
                }
            }),
            Bin::Ge => m2($a, $b, $len, $o, |p, q| {
                if isna(p) || isna(q) {
                    NA_INT
                } else {
                    (p >= q) as i32
                }
            }),
            Bin::Eq => m2($a, $b, $len, $o, |p, q| {
                if isna(p) || isna(q) {
                    NA_INT
                } else {
                    (p == q) as i32
                }
            }),
            _ => m2($a, $b, $len, $o, |p, q| {
                if isna(p) || isna(q) {
                    NA_INT
                } else {
                    (p != q) as i32
                }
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
    sites: usize,
    nouts: [usize; 3],
    na_real: f64,
    na_str: usize,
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

    fn emit(&mut self, k: K, s: Vec<Opd>, ty: Ty, sc: bool) -> Opd {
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

    fn node(&mut self, node: &Node) -> Option<Opd> {
        match node {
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

    fn case_when(&mut self, conds: Vec<Opd>, vals: Vec<Opd>, def: Option<Opd>) -> Option<Opd> {
        if conds.is_empty() || conds.iter().any(|c| c.ty != Ty::Lgl) {
            return None;
        }
        let (c_sc, v_sc) = (conds.iter().all(|c| c.sc), vals.iter().all(|v| v.sc));
        // dplyr declines a scalar condition with vector values; a scalar result
        // needs a scalar default too
        if (c_sc && !v_sc) || (c_sc && def.is_some_and(|d| !d.sc)) {
            return None;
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
        if op.k_writes_reg() {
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
        if op.k_writes_reg() {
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
        if op.k_writes_reg() {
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

impl Op {
    fn k_writes_reg(&self) -> bool {
        !matches!(self.k, K::Store)
    }
}

/// The bank an operation's result lives in.
fn result_bank(op: &Op) -> usize {
    match op.k {
        K::NegD
        | K::DivI
        | K::DblArith(_)
        | K::I2D
        | K::Libm(_)
        | K::AbsD
        | K::Round0
        | K::Pow2D
        | K::Pow2I
        | K::PMinMaxD(_) => 1,
        K::Sel(b) | K::Case(b, ..) => b,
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
        K::Store => op.s[0].ty.bank(),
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
            sites: 0,
            nouts: [0; 3],
            na_real: h.na_real(),
            na_str: h.na_str(),
        }
    }

    fn finish(cx: Cx, mut outs: Vec<OutSpec>, cond: Option<CondSpec>, h: &dyn Host) -> Self {
        let (mut pro, mut body): (Vec<Op>, Vec<Op>) = cx.ops.into_iter().partition(|o| o.sc);
        let mut keep: Vec<Opd> = cond.iter().flat_map(|c| [c.cond, c.new]).collect();
        let ones = keep.len();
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
        let mut renamed = keep.into_iter().skip(ones);
        for o in &mut outs {
            if let OutSpec::One(v) = o {
                *v = renamed.next().expect("one operand per one-value result");
            }
        }
        FusedProg {
            sig: cx.sig,
            pro,
            body,
            nregs,
            nouts: cx.nouts,
            outs,
            sites: cx.sites,
            na_real: h.na_real(),
            na_str: h.na_str(),
            nan: h.nan(),
            cond,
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
        let mut outs = Vec::with_capacity(rules.len());
        for (r, rule) in rules.iter().enumerate() {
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
        Some(Self::finish(cx, outs, None, h))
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
        Some(Self::finish(cx, Vec::new(), Some(spec), h))
    }

    /// Does `ins` have the signature this program was compiled for?
    pub fn can_run(&self, ins: &[Vals<'_>], n: usize) -> bool {
        n >= 2
            && ins.len() == self.sig.len()
            && ins
                .iter()
                .zip(&self.sig)
                .all(|(v, s)| Ty::of(v) == s.0 && v.len() == if s.1 { 1 } else { n })
    }

    /// The number of `runif(n)` draws to supply to [`FusedProg::eval`].
    pub fn sites(&self) -> usize {
        self.sites
    }

    /// Elementwise operations per row; a lone one gains nothing from fusing.
    pub fn row_ops(&self) -> usize {
        self.body
            .iter()
            .filter(|o| !matches!(o.k, K::Store))
            .count()
    }

    pub fn is_cond(&self) -> bool {
        self.cond.is_some()
    }
}

// ---------------------------------------------------------------------------------
// Evaluation
// ---------------------------------------------------------------------------------

struct Run<'a, 'v> {
    ins: &'a [Vals<'v>],
    sites: &'a [Vec<f64>],
    regs: Regs,
    outs: Regs,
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
                let s = T::of(&self.ins[k]);
                if o.sc {
                    Vw::S(s[0])
                } else {
                    Vw::V(&s[c0..c0 + len])
                }
            }
            Src::Site(k) => Vw::V(&T::site(&self.sites[k])[c0..c0 + len]),
            Src::Reg(r) => {
                let s = &T::regs(&self.regs)[r];
                if o.sc {
                    Vw::S(s[0])
                } else {
                    Vw::V(&s[..len])
                }
            }
            Src::Out(i) => Vw::V(&T::regs(&self.outs)[i][c0..c0 + len]),
        }
    }

    fn with_dst<T: Lane>(&mut self, d: usize, f: impl FnOnce(&Self, &mut Vec<T>)) {
        let mut o = std::mem::take(&mut T::regs_mut(&mut self.regs)[d]);
        f(self, &mut o);
        T::regs_mut(&mut self.regs)[d] = o;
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
                    |p, q| {
                        if p == 0 || q == 0 {
                            0
                        } else if p == NA_INT || q == NA_INT {
                            NA_INT
                        } else {
                            1
                        }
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
                        if p == 1 || q == 1 {
                            1
                        } else if p == NA_INT || q == NA_INT {
                            NA_INT
                        } else {
                            0
                        }
                    },
                )
            }),
            K::IntArith(bop) => self.with_dst::<i32>(op.d, |st, o| {
                let mut ovf = false;
                m2(
                    st.v::<i32>(s[0], c0, len),
                    st.v::<i32>(s[1], c0, len),
                    len,
                    o,
                    |p, q| {
                        if p == NA_INT || q == NA_INT {
                            return NA_INT;
                        }
                        let r = match bop {
                            Bin::Add => i64::from(p) + i64::from(q),
                            Bin::Sub => i64::from(p) - i64::from(q),
                            _ => i64::from(p) * i64::from(q),
                        };
                        match i32::try_from(r) {
                            Ok(r) if r != NA_INT => r,
                            _ => {
                                ovf = true;
                                0
                            }
                        }
                    },
                );
                if ovf {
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
                // against one ASCII string: a pointer test per element
                let one = match (a, b) {
                    (_, Vw::S(y)) => Some((a, y)),
                    (Vw::S(x), _) => Some((b, x)),
                    _ => None,
                };
                if let Some((many, sv)) = one.filter(|&(_, sv)| sv != na_str && st.is_ascii(sv)) {
                    m1(many, len, o, |p| {
                        if p == na_str {
                            NA_INT
                        } else {
                            i32::from((p == sv) == eq)
                        }
                    });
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
                libm_into(f, xs, o);
                o.resize(CHUNK, 0.0);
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
            K::Round0 => self.with_dst::<f64>(op.d, |st, o| {
                m1(st.v::<f64>(s[0], c0, len), len, o, |v| {
                    if !v.is_nan() {
                        v.round_ties_even()
                    } else if (v.to_bits() & 0xFFFF_FFFF) == na_low {
                        na_real
                    } else {
                        nan
                    }
                })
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
                let mut vs = [Vw::S(0i32); 8];
                for (j, a) in s.iter().enumerate() {
                    vs[j] = st.v::<i32>(*a, c0, len);
                }
                let vs = &vs[..s.len()];
                for (i, d) in o[..len].iter_mut().enumerate() {
                    let mut r = at(vs[0], i);
                    for v in &vs[1..] {
                        let q = at(*v, i);
                        if r == NA_INT || q == NA_INT {
                            r = NA_INT;
                            break;
                        }
                        if (max && q > r) || (!max && q < r) {
                            r = q;
                        }
                    }
                    *d = r;
                }
            }),
            K::PMinMaxD(max) => self.with_dst::<f64>(op.d, |st, o| {
                let mut vs = [Vw::S(0f64); 8];
                for (j, a) in s.iter().enumerate() {
                    vs[j] = st.v::<f64>(*a, c0, len);
                    let nan_in = match vs[j] {
                        Vw::S(x) => x.is_nan(),
                        Vw::V(x) => any_of(x, f64::is_nan),
                    };
                    if nan_in {
                        st.bad.set(true);
                    }
                }
                let vs = &vs[..s.len()];
                for (i, d) in o[..len].iter_mut().enumerate() {
                    // the first of equal values is kept
                    let mut r = at(vs[0], i);
                    for v in &vs[1..] {
                        let q = at(*v, i);
                        if (max && q > r) || (!max && q < r) {
                            r = q;
                        }
                    }
                    *d = r;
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
            K::Store => match s[0].ty.bank() {
                0 => self.store::<i32>(s[0], op.d, c0, len),
                1 => self.store::<f64>(s[0], op.d, c0, len),
                _ => self.store::<usize>(s[0], op.d, c0, len),
            },
        }
    }

    fn store<T: Lane>(&mut self, src: Opd, d: usize, c0: usize, len: usize) {
        let mut o = std::mem::take(&mut T::regs_mut(&mut self.outs)[d]);
        match self.v::<T>(src, c0, len) {
            Vw::V(x) => o.extend_from_slice(x),
            Vw::S(x) => o.resize(o.len() + len, x),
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
        match if has_def {
            Some(self.v::<T>(s[2 * nc], c0, len))
        } else {
            None
        } {
            Some(Vw::V(d)) => o.copy_from_slice(d),
            Some(Vw::S(d)) => o.fill(d),
            None => o.fill(na),
        }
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

impl FusedProg {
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
        fn size<T: Default + Clone>(v: &mut Vec<Vec<T>>, k: usize) {
            while v.len() < k {
                v.push(vec![T::default(); CHUNK]);
            }
        }
        size(&mut regs.i, self.nregs[0]);
        size(&mut regs.d, self.nregs[1]);
        size(&mut regs.s, self.nregs[2]);
        fn buffers<T>(k: usize, n: usize) -> Vec<Vec<T>> {
            (0..k).map(|_| Vec::with_capacity(n)).collect()
        }
        let outs = Regs {
            i: buffers(self.nouts[0], n),
            d: buffers(self.nouts[1], n),
            s: buffers(self.nouts[2], n),
        };
        let mut run = Run {
            ins,
            sites,
            regs,
            outs,
            h,
            na_real: self.na_real,
            na_str: self.na_str,
            nan: self.nan,
            ascii: RefCell::new(Vec::new()),
            bad: Cell::new(false),
        };
        for op in &self.pro {
            run.exec(op, 0, 1);
        }
        let mut c0 = 0;
        while c0 < n && !run.bad.get() {
            let len = CHUNK.min(n - c0);
            for op in &self.body {
                run.exec(op, c0, len);
            }
            per_chunk(&run, c0, len);
            c0 += len;
        }
        let Run {
            regs, outs, bad, ..
        } = run;
        scratch.regs = regs;
        if bad.get() {
            return Err(Fallback);
        }
        Ok(outs)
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
        let mut rows: Vec<u32> = Vec::new();
        let mut ni: Vec<i32> = Vec::new();
        let mut nd: Vec<f64> = Vec::new();
        let mut ns: Vec<usize> = Vec::new();
        let ty = spec.new.ty;
        let (na_real, na_str) = (self.na_real, self.na_str);
        #[allow(clippy::too_many_arguments)]
        fn push<T: Lane>(
            run: &Run<'_, '_>,
            spec: CondSpec,
            old: &[T],
            na: T,
            c0: usize,
            len: usize,
            rows: &mut Vec<u32>,
            vals: &mut Vec<T>,
        ) {
            let Vw::V(c) = run.v::<i32>(spec.cond, c0, len) else {
                return;
            };
            let new = run.v::<T>(spec.new, c0, len);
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
        let target = spec.target;
        self.run(ins, sites, h, scratch, n, |run, c0, len| match ty {
            Ty::Dbl => push(
                run,
                spec,
                f64::of(&ins[target]),
                na_real,
                c0,
                len,
                &mut rows,
                &mut nd,
            ),
            Ty::Str => push(
                run,
                spec,
                usize::of(&ins[target]),
                na_str,
                c0,
                len,
                &mut rows,
                &mut ns,
            ),
            _ => push(
                run,
                spec,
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
            let n = [2, 3, 17, 255, 256, 257, 520][rng.index(7) as usize];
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
}
