//! The expression evaluator of the Rust engine: a rule's formula, compiled by R
//! (`R/rust-expr.R`) into a tree of [`Node`]s, evaluated a column at a time with R's and
//! dplyr's semantics. Wherever it cannot reproduce R exactly it returns [`Decline`]
//! (dev/adr/0001).
//!
//! What touches R (the random stream, Rmath, the long-double loops in C, R's `NA_real_`
//! and `NA_character_`) goes through [`Host`], implemented by the bridge crate; tests use
//! a plain implementation.

use crate::calls::{self, Fun};
use crate::sample::NA_INT;
use std::borrow::Cow;

/// Why a step leaves the Rust path (kept for coverage reports).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Decline(pub &'static str);

/// A column, a scalar or an intermediate result, in R's representation: logicals
/// and integers as `i32` with `NA_INT`, doubles with their bits, strings as the
/// address of R's `CHARSXP` (equal address, equal string).
#[derive(Debug, Clone)]
pub enum Vals<'a> {
    Lgl(Cow<'a, [i32]>),
    Int(Cow<'a, [i32]>),
    Dbl(Cow<'a, [f64]>),
    Str(Cow<'a, [usize]>),
}

impl Vals<'_> {
    pub fn len(&self) -> usize {
        match self {
            Vals::Lgl(v) | Vals::Int(v) => v.len(),
            Vals::Dbl(v) => v.len(),
            Vals::Str(v) => v.len(),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    fn rank(&self) -> u8 {
        match self {
            Vals::Lgl(_) => 0,
            Vals::Int(_) => 1,
            Vals::Dbl(_) => 2,
            Vals::Str(_) => 3,
        }
    }

    /// vctrs' "unspecified": a bare logical vector of only `NA`, which takes the
    /// type of whatever it is combined with.
    fn unspecified(&self) -> bool {
        matches!(self, Vals::Lgl(v) if !v.is_empty() && v.iter().all(|&x| x == NA_INT))
    }
}

/// A literal.
#[derive(Debug, Clone, Copy)]
pub enum Konst {
    Lgl(i32),
    Int(i32),
    Dbl(f64),
    Str(usize),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Un {
    Neg,
    Not,
    IsNa,
    IsFinite,
    IsInfinite,
    IsNaN,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Bin {
    Add,
    Sub,
    Mul,
    Div,
    Lt,
    Gt,
    Le,
    Ge,
    Eq,
    Ne,
    And,
    Or,
}

/// Element by element functions computed here with the platform's math library.
/// R's own `sin()`, `cos()`, `tan()`, `exp()`, `log1p()` and `expm1()` may differ in
/// the last bit for some arguments (near zero on macOS).
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Libm {
    Sin,
    Cos,
    Tan,
    Tanh,
    Exp,
    /// `log(x)`
    Ln,
    Log2,
    Log10,
    Log1p,
    Expm1,
    Sqrt,
    Floor,
    Ceiling,
    Trunc,
    Sign,
    Asin,
    Acos,
    Atan,
    Sinh,
    Cosh,
    Asinh,
    Acosh,
    Atanh,
    /// `log(x, base)` with a literal base, finite, positive and not 1
    Log(f64),
}

extern "C" {
    fn asinh(x: f64) -> f64;
    fn acosh(x: f64) -> f64;
    fn atanh(x: f64) -> f64;
}

pub(crate) fn libm_warns(f: Libm, x: &[f64]) -> bool {
    match f {
        Libm::Sin | Libm::Cos | Libm::Tan => any_of(x, f64::is_infinite),
        Libm::Ln | Libm::Log2 | Libm::Log10 | Libm::Log(_) | Libm::Sqrt => any_of(x, |v| v < 0.0),
        Libm::Log1p => any_of(x, |v| v < -1.0),
        Libm::Asin | Libm::Acos | Libm::Atanh => any_of(x, |v| v.abs() > 1.0),
        Libm::Acosh => any_of(x, |v| v < 1.0),
        _ => false,
    }
}

pub(crate) fn libm_into(f: Libm, x: &[f64], out: &mut Vec<f64>) {
    out.clear();
    let map_into = |out: &mut Vec<f64>, g: fn(f64) -> f64| {
        out.extend(x.iter().map(|&v| if v.is_nan() { v } else { g(v) }));
    };
    // `+ 0.0`: R's sin(-0), expm1(-0) and the like are 0, not -0
    match f {
        Libm::Sin => map_into(out, |v| (v + 0.0).sin()),
        Libm::Cos => map_into(out, f64::cos),
        Libm::Tan => map_into(out, |v| (v + 0.0).tan()),
        Libm::Tanh => map_into(out, |v| (v + 0.0).tanh()),
        Libm::Exp => map_into(out, f64::exp),
        Libm::Ln => map_into(out, f64::ln),
        Libm::Log2 | Libm::Log(2.0) => map_into(out, f64::log2),
        Libm::Log10 | Libm::Log(10.0) => map_into(out, f64::log10),
        Libm::Log1p => map_into(out, |v| (v + 0.0).ln_1p()),
        Libm::Expm1 => map_into(out, |v| (v + 0.0).exp_m1()),
        Libm::Sqrt => map_into(out, f64::sqrt),
        Libm::Floor => map_into(out, f64::floor),
        Libm::Ceiling => map_into(out, f64::ceil),
        Libm::Trunc => map_into(out, f64::trunc),
        Libm::Sign => map_into(out, |v| {
            if v > 0.0 {
                1.0
            } else if v < 0.0 {
                -1.0
            } else {
                0.0
            }
        }),
        Libm::Asin => map_into(out, |v| (v + 0.0).asin()),
        Libm::Acos => map_into(out, f64::acos),
        Libm::Atan => map_into(out, |v| (v + 0.0).atan()),
        Libm::Sinh => map_into(out, |v| (v + 0.0).sinh()),
        Libm::Cosh => map_into(out, f64::cosh),
        // the C library's: Rust's own formulas are less accurate
        // SAFETY: pure functions of libm.
        Libm::Asinh => map_into(out, |v| unsafe { asinh(v + 0.0) }),
        // SAFETY: pure functions of libm.
        Libm::Acosh => map_into(out, |v| unsafe { acosh(v) }),
        // SAFETY: pure functions of libm.
        Libm::Atanh => map_into(out, |v| unsafe { atanh(v + 0.0) }),
        Libm::Log(b) => {
            let d = b.ln();
            out.extend(x.iter().map(|&v| if v.is_nan() { v } else { v.ln() / d }));
        }
    }
}

/// Vector functions (one `Node::Vec1` each).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Vec1 {
    /// `rev(x)`
    Rev,
    /// `head(x, n)` / `tail(x, n)`
    Head,
    Tail,
    /// `diff(x, lag, differences)`
    Diff,
    /// `sort(x, decreasing)` (`na.last = NA`) of values without `NA`
    Sort(bool),
    /// `order(x, decreasing, na.last)`: `na.last` 0 `FALSE`, 1 `TRUE`, 2 `NA` (dropped)
    Order(bool, u8),
    /// `prod(x, na.rm =)`
    Prod(bool),
    /// `match(x, table, nomatch =)`
    Match(i32),
    /// `duplicated(x, fromLast =)`
    Duplicated(bool),
    /// `c(x, y, ...)`
    Concat,
    /// `union(x, y)`, `intersect(x, y)`, `setdiff(x, y)`
    Union,
    Intersect,
    Setdiff,
    /// `tabulate(bin)`, `tabulate(bin, nbins)` (`true`)
    Tabulate(bool),
    /// `as.logical(x)` of numbers
    AsLogical,
    /// `rep(x, ...)`: whether `times`, `length.out`, `each` follow `x`, in that order
    Rep(bool, bool, bool),
    /// `numeric(n)` (`false`) / `integer(n)` (`true`)
    Zeros(bool),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Red {
    Sum,
    Mean,
}

impl Vec1 {
    /// Evaluated out of line in `vec1()`.
    fn group2(self) -> bool {
        !matches!(
            self,
            Vec1::Rev
                | Vec1::Head
                | Vec1::Tail
                | Vec1::Diff
                | Vec1::Sort(_)
                | Vec1::Order(..)
                | Vec1::Prod(_)
        )
    }
}

/// One node of a compiled formula.
#[derive(Debug, Clone)]
pub enum Node {
    Const(Konst),
    /// the k-th input (a column, a global or a value from the formula's scope)
    Input(usize),
    /// `n()`: the number of rows evaluated over
    N,
    Unary(Un, Box<Node>),
    Bin(Bin, Box<Node>, Box<Node>),
    /// dplyr's `if_else(condition, true, false)`
    IfElse(Box<Node>, Box<Node>, Box<Node>),
    /// dplyr's `case_when(c1 ~ v1, ..., .default = d)`
    CaseWhen(Vec<(Node, Node)>, Option<Box<Node>>),
    /// base `pmin()` (`false`) / `pmax()` (`true`)
    PMinMax(bool, Vec<Node>),
    Libm(Libm, Box<Node>),
    /// `runif(n())`
    Runif,
    Reduce(Red, Box<Node>),
    /// `sum(x, na.rm = TRUE)`, `mean(x, na.rm = TRUE)`
    ReduceNaRm(Red, Box<Node>),
    /// a literal vector (`c(1, 2)`, `c("a", "b")`), evaluated by R at compile time
    ConstVec(Vals<'static>),
    /// `^`, `%%`, `cumsum()`, `median()`, ... of the arguments ([`calls`])
    Fun(Fun, Vec<Node>),
    /// dplyr's `coalesce(x, y, ...)`
    Coalesce(Vec<Node>),
    /// `x %in% table` (the engine's `in_rowwise()`, base `match()` for an atomic
    /// table)
    In(Box<Node>, Box<Node>),
    /// `sample(x, size, replace, prob)`
    Sample(Box<Node>, Option<Box<Node>>, bool, Option<Box<Node>>),
    /// `runif(n(), a, b)` (`false`) / `rnorm(n(), a, b)` (`true`)
    Rand(bool, Box<Node>, Box<Node>),
    /// `x[i]`, `i` positive whole numbers or `NA`
    Index(Box<Node>, Box<Node>),
    /// base `if (c) t` or `if (c) t else f`: one value of `c`, then only the branch taken
    If(Box<Node>, Box<Node>, Option<Box<Node>>),
    /// `{ s1; s2; ... }`: statements evaluated in order, last value returned
    Block(Vec<Node>),
    /// `x <- rhs`: bind local slot to `rhs` and return its value
    Let(usize, Box<Node>),
    /// `for (x in seq) body`, a statement: the local slot takes each value in turn
    For(usize, Box<Node>, Box<Node>),
    /// `break` (`true`) / `next` in it
    Jump(bool),
    /// read local slot
    Local(usize),
    /// `x[[i]] <- v`: mutate one element of a local vector
    SetLocalElem(usize, Box<Node>, Box<Node>),
    /// `x[i] <- v`: mutate indexed elements of a local vector
    SetLocalIdx(usize, Box<Node>, Box<Node>),
    /// short-circuit `&&` (`true`) / `||` (`false`)
    ShortLogic(bool, Box<Node>, Box<Node>),
    /// `x[[i]]`: extract one element
    Elem(Box<Node>, Box<Node>),
    /// `runif(1, a, b)` (`false`) / `rnorm(1, a, b)` (`true`): one draw whatever
    /// the number of rows
    Draw1(bool, Box<Node>, Box<Node>),
    /// `as.integer(x)` (`true`) / `as.numeric(x)`, `as.double(x)` of numbers
    Cast(bool, Box<Node>),
    /// base `abs(x)` of numbers: logicals and integers as integers
    Abs(Box<Node>),
    /// base `min(...)` (`false`) / `max(...)` (`true`), `na.rm` second (numeric/int/lgl)
    Extreme(bool, bool, Vec<Node>),
    /// base `any(x, na.rm =)` (`true`) / `all(x, na.rm =)` (`false`) on logicals
    AnyAll(bool, bool, Box<Node>),
    /// dplyr `between(x, left, right)`
    Between(Box<Node>, Box<Node>, Box<Node>),
    /// base `seq_len(k)` / `seq_along(x)`
    SeqLen(Box<Node>),
    SeqAlong(Box<Node>),
    /// `length(x)`
    Length(Box<Node>),
    /// base `rank(x, ties.method = "random")` of numbers without `NA`
    RankRandom(Box<Node>),
    /// base lazy `ifelse(test, yes, no)`
    BaseIfElse(Box<Node>, Box<Node>, Box<Node>),
    /// base `sample.int(n, size, replace, prob)`
    SampleInt(Box<Node>, Option<Box<Node>>, bool, Option<Box<Node>>),
    /// `rbinom` (0), `rpois` (1), `rexp` (2), `rlnorm` (3), `rbeta` (4), `rgamma` with
    /// `scale` (5), `rgeom` (6); `one` = scalar draw (1 vs n())
    RDist(u8, bool, Box<Node>, Option<Box<Node>>),
    /// `rev`, `sort`, `match`, `rep`, `pnorm`, ... of the arguments
    Vec1(Vec1, Vec<Node>),
    /// Common subexpression slot: `(slot, is_last_use, inner)`.
    Cse(usize, bool, Box<Node>),
}

/// What the evaluator needs from R.
pub trait Host {
    /// R's `NA_real_`, read at run time.
    fn na_real(&self) -> f64;
    /// R's `NA_character_`.
    fn na_str(&self) -> usize;
    /// Is the string all ASCII? (ASCII strings are never marked with an encoding,
    /// so two ASCII strings at different addresses differ.)
    fn str_ascii(&self, s: usize) -> bool;
    /// What is known of the stacked groups' columns, when there are several groups.
    fn windows(&mut self) -> Option<&mut Option<Box<crate::window::Windows>>> {
        None
    }
    /// `runif(n)` from R's generator.
    fn runif(&mut self, n: usize) -> Result<Vec<f64>, Decline>;
    /// Rmath over `m` rows, operands of length 1 or `m`: 0 `R_pow(x, y)`,
    /// 1 `fround(x, y)`, 2 `fprec(x, y)`, 3 `beta`, 4 `lbeta`, 5 `choose`,
    /// 6 `lchoose`, 7 `gammafn(x)`, 8 `lgammafn(x)`, 9 `digamma(x)`.
    fn math2(&mut self, kind: u8, x: &[f64], y: &[f64], m: usize) -> Result<Vec<f64>, Decline>;
    /// `x %% y`, or `x %/% y` (`div`), of doubles; declines where R warns.
    fn modulus(&self, x: &[f64], y: &[f64], m: usize, div: bool) -> Result<Vec<f64>, Decline>;
    /// `cumsum(x)`, or `cumprod(x)`, accumulated as R does (long double).
    fn cum(&self, product: bool, x: &[f64]) -> Vec<f64>;
    /// The sample covariance of `x` and `y` (equal lengths, at least 2, no `NaN`).
    fn cov(&self, x: &[f64], y: &[f64]) -> f64;
    /// `var(x, na.rm = TRUE)`: at least 2 values are not `NaN`.
    fn cov_narm(&self, x: &[f64]) -> f64;
    /// `sum(x)` and `mean(x)` of doubles, accumulated as R does (long double).
    fn sum(&self, x: &[f64]) -> f64;
    fn mean(&self, x: &[f64]) -> f64;
    /// `mean(x)` of integers without `NA`.
    fn mean_int(&self, x: &[i32]) -> f64;
    /// `prod(x, na.rm =)` of doubles, accumulated as R does (long double).
    fn prod(&self, x: &[f64], na_rm: bool) -> f64;
    /// `n` draws of `Rf_runif(a, b)` (`norm = false`) or `Rf_rnorm(a, b)`.
    fn rand2(&mut self, norm: bool, a: f64, b: f64, n: usize) -> Result<Vec<f64>, Decline>;
    /// `n` index draws `R_unif_index(dn)`, as 1-based values.
    fn unif_index(&mut self, dn: f64, n: usize) -> Result<Vec<i32>, Decline>;
    /// `sample.int(n, size, replace)` from R's generator.
    fn sample_int(&mut self, n: usize, size: usize, replace: bool) -> Result<Vec<i32>, Decline>;
    /// `sample.int(n, size, replace, prob)` from R's generator.
    fn sample_int_prob(
        &mut self,
        n: usize,
        size: usize,
        replace: bool,
        prob: &[f64],
    ) -> Result<Vec<i32>, Decline>;
    /// Rmath variate draws: 0 `rbinom(a, b)`, 1 `rpois(a)`, 2 `rexp(a)`, 3 `rlnorm(a, b)`
    /// (one value each), 4 `rbeta(a, b)`, 5 `rgamma(a, scale = b)`, 6 `rgeom(a)`
    /// (parameters recycled over the `n` draws, as R recycles them).
    fn rdist(&mut self, kind: u8, a: &[f64], b: &[f64], n: usize)
        -> Result<Vals<'static>, Decline>;
    /// R's `NaN` (`R_NaN`), read at run time.
    fn nan(&self) -> f64;
    /// Rmath's distribution function `kind` (`call_dist()` in the bridge lists
    /// them) over `m` rows of `(x, a, b)`, each of length 1 or `m`.
    #[allow(clippy::too_many_arguments)]
    fn dist(
        &mut self,
        kind: u8,
        x: &[f64],
        a: &[f64],
        b: &[f64],
        m: usize,
        lower: bool,
        log: bool,
    ) -> Result<Vec<f64>, Decline>;
}

type R<T> = Result<T, Decline>;

/// Typed slices of values already cast to one type, for the selections below.
macro_rules! typed {
    ($vals:expr, $var:ident) => {
        $vals
            .iter()
            .map(|v| match v {
                Vals::$var(x) => &x[..],
                _ => unreachable!("values are cast to the result type first"),
            })
            .collect::<Vec<_>>()
    };
}

/// The common length of operands of length 1 or `n` (R recycles others too, with or
/// without a warning; the engine never builds them, so they decline).
pub(crate) fn common_len(lens: &[usize]) -> R<usize> {
    let mut n = 1usize;
    for &l in lens {
        if l == 0 {
            return Err(Decline("zero-length operand"));
        }
        if l != 1 {
            if n != 1 && n != l {
                return Err(Decline("operands of different lengths"));
            }
            n = l;
        }
    }
    Ok(n)
}

#[inline]
fn at<T: Copy>(v: &[T], i: usize) -> T {
    if v.len() == 1 {
        v[0]
    } else {
        v[i]
    }
}

/// `f` over operands of length 1 or `n` (checked by the caller), specialised so the
/// loops vectorise.
#[inline(always)]
fn map2<A: Copy, B: Copy, O>(x: &[A], y: &[B], f: impl Fn(A, B) -> O) -> Vec<O> {
    match (x.len(), y.len()) {
        (1, _) => {
            let a = x[0];
            y.iter().map(|&b| f(a, b)).collect()
        }
        (_, 1) => {
            let b = y[0];
            x.iter().map(|&a| f(a, b)).collect()
        }
        _ => x.iter().zip(y).map(|(&a, &b)| f(a, b)).collect(),
    }
}

/// Integers (or logicals) as doubles, R's way: `NA` becomes R's `NA_real_`.
fn int_to_dbl(v: &[i32], na: f64) -> Vec<f64> {
    v.iter()
        .map(|&x| if x == NA_INT { na } else { x as f64 })
        .collect()
}

pub fn as_dbl<'a>(v: Vals<'a>, na: f64) -> R<Cow<'a, [f64]>> {
    match v {
        Vals::Dbl(d) => Ok(d),
        Vals::Int(i) | Vals::Lgl(i) => Ok(Cow::Owned(int_to_dbl(&i, na))),
        Vals::Str(_) => Err(Decline("a string where a number is needed")),
    }
}

/// `v` cast to type rank `to` (0 logical, 1 integer, 2 double, 3 string) as vctrs
/// casts within a common type; an unspecified `NA` vector becomes `NA` of `to`.
pub fn cast<'a>(v: Vals<'a>, to: u8, h: &dyn Host) -> R<Vals<'a>> {
    if v.rank() == to {
        return Ok(v);
    }
    if v.unspecified() {
        let n = v.len();
        return Ok(match to {
            1 => Vals::Int(Cow::Owned(vec![NA_INT; n])),
            2 => Vals::Dbl(Cow::Owned(vec![h.na_real(); n])),
            3 => Vals::Str(Cow::Owned(vec![h.na_str(); n])),
            _ => v,
        });
    }
    match (v, to) {
        (Vals::Lgl(x), 1) => Ok(Vals::Int(x)),
        (Vals::Lgl(x) | Vals::Int(x), 2) => Ok(Vals::Dbl(Cow::Owned(int_to_dbl(&x, h.na_real())))),
        _ => Err(Decline("values of incompatible types")),
    }
}

/// vctrs' common type of `vals` (unspecified values do not count), as a rank.
fn common_type(vals: &[&Vals]) -> R<u8> {
    let mut to: Option<u8> = None;
    for v in vals {
        if v.unspecified() {
            continue;
        }
        let r = v.rank();
        to = Some(match to {
            None => r,
            Some(t) if (t == 3) != (r == 3) => return Err(Decline("strings mixed with numbers")),
            Some(t) => t.max(r),
        });
    }
    Ok(to.unwrap_or(0))
}

/// Evaluate `node` over `n` rows with `inputs`.
pub fn eval<'a>(node: &Node, inputs: &[Vals<'a>], n: usize, h: &mut dyn Host) -> R<Vals<'a>> {
    let mut locals = Vec::new();
    eval_with(node, inputs, n, h, None, &mut locals)
}

/// Evaluate `node` over `n` rows with `inputs`, sharing [`Node::Cse`] slots in `cache`.
pub fn eval_cse<'a>(
    node: &Node,
    inputs: &[Vals<'a>],
    n: usize,
    h: &mut dyn Host,
    cache: &mut [Option<Vals<'a>>],
) -> R<Vals<'a>> {
    let mut locals = Vec::new();
    eval_with(node, inputs, n, h, Some(cache), &mut locals)
}

/// One logical, integer or double value: a rule evaluated for one row by [`eval1`].
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Sc {
    Lgl(i32),
    Int(i32),
    Dbl(f64),
}

impl Sc {
    /// The value as a vector of length one.
    pub fn to_vals(self) -> Vals<'static> {
        match self {
            Sc::Lgl(x) => Vals::Lgl(Cow::Owned(vec![x])),
            Sc::Int(x) => Vals::Int(Cow::Owned(vec![x])),
            Sc::Dbl(x) => Vals::Dbl(Cow::Owned(vec![x])),
        }
    }

    fn rank(self) -> u8 {
        match self {
            Sc::Lgl(_) => 0,
            Sc::Int(_) => 1,
            Sc::Dbl(_) => 2,
        }
    }

    /// [`as_dbl()`] of the value.
    fn dbl(self, na: f64) -> f64 {
        match self {
            Sc::Dbl(x) => x,
            Sc::Int(x) | Sc::Lgl(x) => {
                if x == NA_INT {
                    na
                } else {
                    f64::from(x)
                }
            }
        }
    }

    /// [`cast()`] to rank `to`, the value an unspecified `NA` (logical) becoming
    /// `NA` of `to`; `None` for a cast down.
    fn cast(self, to: u8, na: f64) -> Option<Sc> {
        match (self, to) {
            (s, t) if s.rank() == t => Some(s),
            (Sc::Lgl(x), 1) => Some(Sc::Int(x)),
            (Sc::Lgl(_) | Sc::Int(_), 2) => Some(Sc::Dbl(self.dbl(na))),
            _ => None,
        }
    }
}

/// `node` for one row (an agent of a sequential step) without the heap: `inputs`
/// of length one, `over[k]`, when set, standing for input `k` (a value an
/// earlier rule of the agent wrote). `None` when the node, or a value it meets,
/// is outside what is handled here, and wherever [`eval()`] would decline: the
/// caller then evaluates the rule with [`eval()`], which gives what R gives.
/// Never draws, so giving up costs nothing but the time spent.
pub fn eval1(node: &Node, inputs: &[Vals], over: &[Option<Sc>], na: f64) -> Option<Sc> {
    eval1_by(
        node,
        &|k| match over.get(k) {
            Some(Some(s)) => Some(*s),
            _ => sc_of(inputs.get(k)?),
        },
        na,
    )
}

/// The value of `v` when it has exactly one ([`Sc`]); `None` for strings.
pub fn sc_of(v: &Vals) -> Option<Sc> {
    if v.len() != 1 {
        return None;
    }
    sc_at(v, 0)
}

/// Element `i` of `v` as an [`Sc`]; `None` for strings.
pub fn sc_at(v: &Vals, i: usize) -> Option<Sc> {
    Some(match v {
        Vals::Lgl(x) => Sc::Lgl(*x.get(i)?),
        Vals::Int(x) => Sc::Int(*x.get(i)?),
        Vals::Dbl(x) => Sc::Dbl(*x.get(i)?),
        Vals::Str(_) => return None,
    })
}

/// [`eval1()`] reading input `k` as `input(k)` (`None`: give up), so a caller
/// with the values in its own store need not lay them out as vectors.
pub fn eval1_by<F: Fn(usize) -> Option<Sc>>(node: &Node, input: &F, na: f64) -> Option<Sc> {
    let e = |x: &Node| eval1_by(x, input, na);
    match node {
        Node::Cse(_, _, inner) => e(inner),
        Node::Input(k) => input(*k),
        Node::Const(k) => konst1(*k),
        Node::Unary(op, x) => un1(*op, e(x)?),
        Node::Bin(op, a, b) => bin1(*op, e(a)?, e(b)?, na),
        Node::Extreme(want_max, na_rm, args) => {
            if args.is_empty() || args.len() > 8 {
                return None;
            }
            let mut vals = [Sc::Lgl(0); 8];
            for (slot, a) in vals.iter_mut().zip(args) {
                *slot = e(a)?;
            }
            ext1(*want_max, *na_rm, &vals[..args.len()], na)
        }
        Node::If(c, t, f) => {
            if if1(e(c)?)? {
                e(t)
            } else {
                e(f.as_deref()?)
            }
        }
        Node::IfElse(c, t, f) => ifelse1(e(c)?, e(t)?, e(f)?, na),
        _ => None,
    }
}

/// `node` when it is one number made of single numbers, without the heap: locals,
/// `n()`, `x[[i]]`, arithmetic, comparisons and `&&`/`||`. It neither draws nor
/// writes, so on `None` (anything else, and wherever [`eval()`] would decline) the
/// caller evaluates `node` from the start.
fn scalar(node: &Node, inputs: &[Vals], n: usize, locals: &[Option<Vals>], na: f64) -> Option<Sc> {
    let e = |x: &Node| scalar(x, inputs, n, locals, na);
    match node {
        Node::Const(k) => konst1(*k),
        Node::N => i32::try_from(n).ok().map(Sc::Int),
        Node::Input(_) | Node::Local(_) => sc_of(leaf(node, inputs, locals)?),
        Node::Elem(x, i) | Node::Index(x, i) => {
            let x = leaf(x, inputs, locals)?;
            sc_at(x, elem_index(e(i), x.len()).ok()?)
        }
        Node::Extreme(max, na_rm, args) if !args.is_empty() && args.len() <= 8 => {
            let mut vals = [Sc::Lgl(0); 8];
            for (slot, a) in vals.iter_mut().zip(args) {
                *slot = e(a)?;
            }
            ext1(*max, *na_rm, &vals[..args.len()], na)
        }
        Node::Unary(op, x) => un1(*op, e(x)?),
        Node::Bin(op, a, b) => bin1(*op, e(a)?, e(b)?, na),
        Node::ShortLogic(is_and, a, b) => {
            let tri = |s: Sc| if1(s).map_or(NA_INT, i32::from);
            let a = tri(e(a)?);
            // decided by the left side: the right one is not evaluated
            if a == i32::from(!*is_and) {
                return Some(Sc::Lgl(a));
            }
            let op = if *is_and { Bin::And } else { Bin::Or };
            bin1(op, Sc::Lgl(a), Sc::Lgl(tri(e(b)?)), na)
        }
        _ => None,
    }
}

/// The vector an input or a local stands for, where it is.
fn leaf<'b, 'a>(
    node: &Node,
    inputs: &'b [Vals<'a>],
    locals: &'b [Option<Vals<'a>>],
) -> Option<&'b Vals<'a>> {
    match node {
        Node::Input(k) => inputs.get(*k),
        Node::Local(k) => locals.get(*k)?.as_ref(),
        _ => None,
    }
}

fn konst1(k: Konst) -> Option<Sc> {
    match k {
        Konst::Lgl(x) => Some(Sc::Lgl(x)),
        Konst::Int(x) => Some(Sc::Int(x)),
        Konst::Dbl(x) => Some(Sc::Dbl(x)),
        Konst::Str(_) => None,
    }
}

/// [`unary()`] of one value (`-`, `!`, `is.na()`).
fn un1(op: Un, x: Sc) -> Option<Sc> {
    match (op, x) {
        (Un::Neg, Sc::Dbl(v)) => Some(Sc::Dbl(-v)),
        (Un::Neg, Sc::Int(v) | Sc::Lgl(v)) => Some(Sc::Int(if v == NA_INT { NA_INT } else { -v })),
        (Un::Not, Sc::Lgl(v)) => Some(Sc::Lgl(if v == NA_INT { NA_INT } else { (v == 0) as i32 })),
        (Un::IsNa, Sc::Dbl(v)) => Some(Sc::Lgl(v.is_nan() as i32)),
        (Un::IsNa, Sc::Int(v) | Sc::Lgl(v)) => Some(Sc::Lgl((v == NA_INT) as i32)),
        _ => None,
    }
}

/// `min()` / `max()` of one value per argument, as [`Node::Extreme`] computes it.
fn ext1(want_max: bool, na_rm: bool, vals: &[Sc], na: f64) -> Option<Sc> {
    if vals.is_empty() || vals.len() > 8 {
        return None;
    }
    if vals.iter().any(|v| matches!(v, Sc::Dbl(_))) {
        let mut buf = [0.0f64; 8];
        for (b, v) in buf.iter_mut().zip(vals) {
            *b = v.dbl(na);
        }
        let buf = &buf[..vals.len()];
        if !buf.iter().any(|v| v.is_nan()) {
            // `extreme_f64()` without a NaN: the first of the extreme values, the
            // first zero when that is a zero (-0 and 0 are equal)
            let mut best = buf[0];
            for &v in &buf[1..] {
                if (want_max && v > best) || (!want_max && v < best) {
                    best = v;
                }
            }
            if best == 0.0 {
                best = buf.iter().copied().find(|&v| v == 0.0).unwrap_or(best);
            }
            return Some(Sc::Dbl(best));
        }
        let na_low = na.to_bits() & 0xFFFF_FFFF;
        crate::reduce::extreme_f64(buf, want_max, na_rm, |v| {
            v.is_nan() && (v.to_bits() & 0xFFFF_FFFF) == na_low
        })
        .map(Sc::Dbl)
    } else {
        let mut buf = [0i32; 8];
        for (b, v) in buf.iter_mut().zip(vals) {
            let (Sc::Int(x) | Sc::Lgl(x)) = *v else {
                return None;
            };
            *b = x;
        }
        crate::reduce::extreme_int(&buf[..vals.len()], want_max, na_rm).map(Sc::Int)
    }
}

/// `if_cond()`: one value, not `NA`.
fn if1(c: Sc) -> Option<bool> {
    match c {
        Sc::Lgl(x) | Sc::Int(x) if x != NA_INT => Some(x != 0),
        Sc::Dbl(x) if !x.is_nan() => Some(x != 0.0),
        _ => None,
    }
}

/// [`if_else()`] of one value each.
fn ifelse1(c: Sc, t: Sc, f: Sc, na: f64) -> Option<Sc> {
    let Sc::Lgl(c) = c else { return None };
    // `common_type()`: an `NA` logical is unspecified and takes the other's type
    let unspec = |s: Sc| s == Sc::Lgl(NA_INT);
    let to = [t, f]
        .iter()
        .filter(|s| !unspec(**s))
        .map(|s| s.rank())
        .max()
        .unwrap_or(0);
    let (t, f) = (t.cast(to, na)?, f.cast(to, na)?);
    // `pick2()`
    Some(if c == NA_INT {
        match to {
            0 => Sc::Lgl(NA_INT),
            1 => Sc::Int(NA_INT),
            _ => Sc::Dbl(na),
        }
    } else if c == 0 {
        f
    } else {
        t
    })
}

/// [`binary()`] of one value each.
fn bin1(op: Bin, a: Sc, b: Sc, na: f64) -> Option<Sc> {
    let ints = |s: Sc| match s {
        Sc::Int(x) | Sc::Lgl(x) => Some(x),
        Sc::Dbl(_) => None,
    };
    match op {
        Bin::And | Bin::Or => {
            let (Sc::Lgl(p), Sc::Lgl(q)) = (a, b) else {
                return None;
            };
            Some(Sc::Lgl(if op == Bin::And {
                if p == 0 || q == 0 {
                    0
                } else if p == NA_INT || q == NA_INT {
                    NA_INT
                } else {
                    1
                }
            } else if p == 1 || q == 1 {
                1
            } else if p == NA_INT || q == NA_INT {
                NA_INT
            } else {
                0
            }))
        }
        Bin::Eq | Bin::Ne | Bin::Lt | Bin::Gt | Bin::Le | Bin::Ge => {
            // `cmp_vec()`, on integers when both are, else on doubles
            let r = match (ints(a), ints(b)) {
                (Some(p), Some(q)) => {
                    if p == NA_INT || q == NA_INT {
                        return Some(Sc::Lgl(NA_INT));
                    }
                    cmp1(op, p, q)
                }
                _ => {
                    let (p, q) = (a.dbl(na), b.dbl(na));
                    if p.is_nan() || q.is_nan() {
                        return Some(Sc::Lgl(NA_INT));
                    }
                    cmp1(op, p, q)
                }
            };
            Some(Sc::Lgl(r as i32))
        }
        Bin::Add | Bin::Sub | Bin::Mul | Bin::Div => match (ints(a), ints(b)) {
            (Some(p), Some(q)) if op == Bin::Div => Some(Sc::Dbl(if p == NA_INT || q == NA_INT {
                na
            } else {
                p as f64 / q as f64
            })),
            (Some(p), Some(q)) => {
                if p == NA_INT || q == NA_INT {
                    return Some(Sc::Int(NA_INT));
                }
                let r = match op {
                    Bin::Add => p as i64 + q as i64,
                    Bin::Sub => p as i64 - q as i64,
                    _ => p as i64 * q as i64,
                };
                // an overflow warns in R: [`eval()`] declines it
                match i32::try_from(r) {
                    Ok(r) if r != NA_INT => Some(Sc::Int(r)),
                    _ => None,
                }
            }
            _ => {
                let (p, q) = (a.dbl(na), b.dbl(na));
                Some(Sc::Dbl(match op {
                    Bin::Add => p + q,
                    Bin::Sub => p - q,
                    Bin::Mul => p * q,
                    _ => p / q,
                }))
            }
        },
    }
}

fn cmp1<T: PartialOrd>(op: Bin, p: T, q: T) -> bool {
    match op {
        Bin::Lt => p < q,
        Bin::Gt => p > q,
        Bin::Le => p <= q,
        Bin::Ge => p >= q,
        Bin::Eq => p == q,
        _ => p != q,
    }
}

fn eval_with<'a>(
    node: &Node,
    inputs: &[Vals<'a>],
    n: usize,
    h: &mut dyn Host,
    mut cse: Option<&mut [Option<Vals<'a>>]>,
    locals: &mut Vec<Option<Vals<'a>>>,
) -> R<Vals<'a>> {
    if let Node::Reduce(..) | Node::ReduceNaRm(..) | Node::Extreme(..) | Node::AnyAll(..) = node {
        if let Some(w) = h.windows().and_then(Option::take) {
            let v = w
                .narrow(node, inputs)
                .map(|(sub, m)| eval_with(node, &sub, m, h, None, &mut Vec::new()).map(owned));
            *h.windows().expect("taken from it") = Some(w);
            if let Some(v) = v {
                return v;
            }
        }
    }
    match node {
        Node::Cse(slot, last, inner) => {
            if let Some(c) = cse {
                if let Some(hit) = if *last {
                    c[*slot].take()
                } else {
                    c[*slot].clone()
                } {
                    return Ok(hit);
                }
                let v = eval_with(inner, inputs, n, h, Some(c), locals)?;
                if !*last {
                    c[*slot] = Some(v.clone());
                }
                Ok(v)
            } else {
                eval_with(inner, inputs, n, h, None, locals)
            }
        }
        Node::Const(k) => Ok(match *k {
            Konst::Lgl(x) => Vals::Lgl(Cow::Owned(vec![x])),
            Konst::Int(x) => Vals::Int(Cow::Owned(vec![x])),
            Konst::Dbl(x) => Vals::Dbl(Cow::Owned(vec![x])),
            Konst::Str(x) => Vals::Str(Cow::Owned(vec![x])),
        }),
        Node::Input(k) => inputs.get(*k).cloned().ok_or(Decline("input out of range")),
        Node::N => {
            let n = i32::try_from(n).map_err(|_| Decline("n() too large"))?;
            Ok(Vals::Int(Cow::Owned(vec![n])))
        }
        Node::Unary(op, x) => {
            if let Some(v) = scalar(node, inputs, n, locals, h.na_real()) {
                return Ok(v.to_vals());
            }
            unary(*op, eval_with(x, inputs, n, h, cse, locals)?, h)
        }
        Node::Bin(op, a, b) => {
            if let Some(v) = scalar(node, inputs, n, locals, h.na_real()) {
                return Ok(v.to_vals());
            }
            // R evaluates both sides, left first (also for `&` and `|`)
            let a = eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?;
            let b = eval_with(b, inputs, n, h, cse, locals)?;
            binary(*op, a, b, h)
        }
        Node::IfElse(c, t, f) => {
            let c = eval_with(c, inputs, n, h, cse.as_deref_mut(), locals)?;
            let t = eval_with(t, inputs, n, h, cse.as_deref_mut(), locals)?;
            let f = eval_with(f, inputs, n, h, cse, locals)?;
            if_else(c, t, f, h)
        }
        Node::CaseWhen(pairs, default) => {
            // dplyr evaluates each formula's left side, then its right side, in
            // written order, and `.default` last
            let mut conds = Vec::with_capacity(pairs.len());
            let mut vals = Vec::with_capacity(pairs.len());
            for (c, v) in pairs {
                conds.push(eval_with(c, inputs, n, h, cse.as_deref_mut(), locals)?);
                vals.push(eval_with(v, inputs, n, h, cse.as_deref_mut(), locals)?);
            }
            let def = match default {
                Some(d) => Some(eval_with(d, inputs, n, h, cse, locals)?),
                None => None,
            };
            case_when(conds, vals, def, h)
        }
        Node::PMinMax(max, args) => {
            let mut vals = Vec::with_capacity(args.len());
            for a in args {
                vals.push(eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?);
            }
            pminmax(*max, vals, h)
        }
        Node::Libm(f, x) => {
            let x = as_dbl(eval_with(x, inputs, n, h, cse, locals)?, h.na_real())?;
            if libm_warns(*f, &x) {
                return Err(Decline("a math function where R warns"));
            }
            let mut out = Vec::with_capacity(x.len());
            libm_into(*f, &x, &mut out);
            Ok(Vals::Dbl(Cow::Owned(out)))
        }
        Node::Runif => Ok(Vals::Dbl(Cow::Owned(h.runif(n)?))),
        Node::Reduce(r, x) => reduce(*r, eval_with(x, inputs, n, h, cse, locals)?, h),
        Node::ReduceNaRm(r, x) => reduce_na_rm(*r, eval_with(x, inputs, n, h, cse, locals)?, h),
        Node::ConstVec(v) => Ok(v.clone()),
        Node::Fun(f, args) => {
            let mut vals = Vec::with_capacity(args.len());
            for a in args {
                vals.push(eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?);
            }
            calls::call(*f, vals, h)
        }
        Node::Coalesce(args) => {
            let mut vals = Vec::with_capacity(args.len());
            for a in args {
                vals.push(eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?);
            }
            coalesce(vals, h)
        }
        Node::In(x, t) => {
            let x = eval_with(x, inputs, n, h, cse.as_deref_mut(), locals)?;
            let t = eval_with(t, inputs, n, h, cse, locals)?;
            is_in(&x, &t, h)
        }
        Node::Sample(x, size, replace, prob) => {
            let x = eval_with(x, inputs, n, h, cse.as_deref_mut(), locals)?;
            let sz = match size {
                Some(s) => Some(whole(
                    &eval_with(s, inputs, n, h, cse.as_deref_mut(), locals)?,
                    0.0,
                )?),
                None => None,
            };
            let pr = match prob {
                Some(p) => Some(prob_vec(&eval_with(p, inputs, n, h, cse, locals)?)?),
                None => None,
            };
            sample(x, sz, *replace, pr.as_deref(), h)
        }
        Node::Rand(norm, a, b) => {
            let a = eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?;
            let b = eval_with(b, inputs, n, h, cse, locals)?;
            if n > 0 && (a.len() != 1 || b.len() != 1) {
                let (a, b) = (as_dbl(a, h.na_real())?, as_dbl(b, h.na_real())?);
                return h.rdist(7 + u8::from(*norm), &a, &b, n);
            }
            let (a, b) = (scalar_dbl(a, h)?, scalar_dbl(b, h)?);
            let v = h.rand2(*norm, a, b, n)?;
            if v.iter().any(|x| x.is_nan()) {
                return Err(Decline("runif()/rnorm() made NaN (R warns)"));
            }
            Ok(Vals::Dbl(Cow::Owned(v)))
        }
        Node::Index(x, i) => {
            let x = eval_with(x, inputs, n, h, cse.as_deref_mut(), locals)?;
            let i = eval_with(i, inputs, n, h, cse, locals)?;
            index(x, &i, h)
        }
        Node::If(..)
        | Node::Block(..)
        | Node::Let(..)
        | Node::For(..)
        | Node::Jump(..)
        | Node::Local(..)
        | Node::SetLocalElem(..)
        | Node::SetLocalIdx(..)
        | Node::ShortLogic(..)
        | Node::Elem(..)
        | Node::Draw1(..)
        | Node::Cast(..)
        | Node::Abs(..)
        | Node::Extreme(..)
        | Node::AnyAll(..)
        | Node::Between(..)
        | Node::SeqLen(..)
        | Node::SeqAlong(..)
        | Node::Length(..)
        | Node::RankRandom(..)
        | Node::BaseIfElse(..)
        | Node::SampleInt(..)
        | Node::RDist(..)
        | Node::Vec1(..) => eval_fr8(node, inputs, n, h, cse, locals),
    }
}

/// How `break` and `next` leave a loop's body (outside one, a formula R refuses).
const BREAK: Decline = Decline("`break` outside a loop");
const NEXT: Decline = Decline("`next` outside a loop");

/// Binds a local to one number, in its place when it holds one of the same type.
fn bind1(locals: &mut Vec<Option<Vals>>, slot: usize, x: Sc) {
    if locals.len() <= slot {
        locals.resize(slot + 1, None);
    }
    match (&mut locals[slot], x) {
        (Some(Vals::Dbl(Cow::Owned(v))), Sc::Dbl(x)) if v.len() == 1 => v[0] = x,
        (Some(Vals::Int(Cow::Owned(v))), Sc::Int(x)) if v.len() == 1 => v[0] = x,
        (l, x) => *l = Some(x.to_vals()),
    }
}

/// `x[i] <- v` / `x[[i]] <- v` of one number of `x`'s own type, in place.
fn put1(
    node: &Node,
    inputs: &[Vals],
    n: usize,
    locals: &mut [Option<Vals>],
    na: f64,
) -> Option<()> {
    let (Node::SetLocalElem(slot, i, v) | Node::SetLocalIdx(slot, i, v)) = node else {
        return None;
    };
    let (i, v) = (
        scalar(i, inputs, n, locals, na),
        scalar(v, inputs, n, locals, na)?,
    );
    let x = locals.get_mut(*slot)?.as_mut()?;
    let k = elem_index(i, x.len()).ok()?;
    match (x, v) {
        (Vals::Dbl(x), Sc::Dbl(v)) => x.to_mut()[k] = v,
        (Vals::Int(x), Sc::Int(v)) | (Vals::Lgl(x), Sc::Lgl(v)) => x.to_mut()[k] = v,
        _ => return None,
    }
    Some(())
}

/// Evaluate `node` for its side effects in non-final statement position inside a
/// [`Node::Block`]: 1-arm `if (c) t` succeeds cleanly when `c` is false, and
/// `Let`/`SetLocal*` avoid cloning the discarded return value.
fn eval_stmt<'a>(
    node: &Node,
    inputs: &[Vals<'a>],
    n: usize,
    h: &mut dyn Host,
    mut cse: Option<&mut [Option<Vals<'a>>]>,
    locals: &mut Vec<Option<Vals<'a>>>,
) -> R<()> {
    match node {
        Node::Block(stmts) => {
            if stmts.is_empty() {
                return Err(Decline("empty block"));
            }
            for s in stmts {
                eval_stmt(s, inputs, n, h, cse.as_deref_mut(), locals)?;
            }
            Ok(())
        }
        Node::Let(slot, rhs) => {
            if let Some(x) = scalar(rhs, inputs, n, locals, h.na_real()) {
                bind1(locals, *slot, x);
                return Ok(());
            }
            let v = eval_with(rhs, inputs, n, h, cse, locals)?;
            if locals.len() <= *slot {
                locals.resize(*slot + 1, None);
            }
            locals[*slot] = Some(v);
            Ok(())
        }
        Node::For(slot, seq, body) => {
            let seq = eval_with(seq, inputs, n, h, cse.as_deref_mut(), locals)?;
            if locals.len() <= *slot {
                locals.resize(*slot + 1, None);
            }
            for i in 0..seq.len() {
                match sc_at(&seq, i) {
                    Some(x) => bind1(locals, *slot, x),
                    None => locals[*slot] = Some(take(&seq, &[i])),
                }
                match eval_stmt(body, inputs, n, h, cse.as_deref_mut(), locals) {
                    Err(BREAK) => break,
                    Ok(()) | Err(NEXT) => {}
                    e => return e,
                }
            }
            Ok(())
        }
        Node::Jump(out) => Err(if *out { BREAK } else { NEXT }),
        Node::If(c, t, f) => {
            let c = match scalar(c, inputs, n, locals, h.na_real()).and_then(if1) {
                Some(c) => c,
                None => if_cond(&eval_with(c, inputs, n, h, cse.as_deref_mut(), locals)?)?,
            };
            if c {
                eval_stmt(t, inputs, n, h, cse, locals)
            } else if let Some(e) = f {
                eval_stmt(e, inputs, n, h, cse, locals)
            } else {
                Ok(())
            }
        }
        Node::SetLocalElem(..) | Node::SetLocalIdx(..)
            if put1(node, inputs, n, locals, h.na_real()).is_some() =>
        {
            Ok(())
        }
        Node::SetLocalElem(slot, i, v) => {
            let iv = eval_with(i, inputs, n, h, cse.as_deref_mut(), locals)?;
            let vv = eval_with(v, inputs, n, h, cse, locals)?;
            set_local_elem(locals, *slot, &iv, vv, h)
        }
        Node::SetLocalIdx(slot, i, v) => {
            let iv = eval_with(i, inputs, n, h, cse.as_deref_mut(), locals)?;
            let vv = eval_with(v, inputs, n, h, cse, locals)?;
            set_local_idx(locals, *slot, &iv, vv, h)
        }
        _ => {
            eval_with(node, inputs, n, h, cse, locals)?;
            Ok(())
        }
    }
}

/// `If`, `Draw1`, `Cast`, `Abs`, blocks and locals, out of line: `eval()` is the hot
/// recursion of every compiled rule, and these keep out of its frame and inlining.
#[inline(never)]
fn eval_fr8<'a>(
    node: &Node,
    inputs: &[Vals<'a>],
    n: usize,
    h: &mut dyn Host,
    mut cse: Option<&mut [Option<Vals<'a>>]>,
    locals: &mut Vec<Option<Vals<'a>>>,
) -> R<Vals<'a>> {
    match node {
        Node::If(c, t, f) => {
            let c = match scalar(c, inputs, n, locals, h.na_real()).and_then(if1) {
                Some(c) => c,
                None => if_cond(&eval_with(c, inputs, n, h, cse.as_deref_mut(), locals)?)?,
            };
            if c {
                eval_with(t, inputs, n, h, cse, locals)
            } else if let Some(e) = f {
                eval_with(e, inputs, n, h, cse, locals)
            } else {
                Err(Decline("if without else returned NULL"))
            }
        }
        Node::Block(stmts) => {
            let Some((last, init)) = stmts.split_last() else {
                return Err(Decline("empty block"));
            };
            for s in init {
                eval_stmt(s, inputs, n, h, cse.as_deref_mut(), locals)?;
            }
            eval_with(last, inputs, n, h, cse, locals)
        }
        Node::Let(slot, rhs) => {
            let v = eval_with(rhs, inputs, n, h, cse, locals)?;
            if locals.len() <= *slot {
                locals.resize(*slot + 1, None);
            }
            locals[*slot] = Some(v.clone());
            Ok(v)
        }
        Node::Local(slot) => locals
            .get(*slot)
            .and_then(|o| o.as_ref())
            .cloned()
            .ok_or(Decline("unbound local")),
        Node::SetLocalElem(slot, i, v) => {
            let iv = eval_with(i, inputs, n, h, cse.as_deref_mut(), locals)?;
            let vv = eval_with(v, inputs, n, h, cse, locals)?;
            let ret = vv.clone();
            set_local_elem(locals, *slot, &iv, vv, h)?;
            Ok(ret)
        }
        Node::SetLocalIdx(slot, i, v) => {
            let iv = eval_with(i, inputs, n, h, cse.as_deref_mut(), locals)?;
            let vv = eval_with(v, inputs, n, h, cse, locals)?;
            let ret = vv.clone();
            set_local_idx(locals, *slot, &iv, vv, h)?;
            Ok(ret)
        }
        Node::ShortLogic(is_and, a, b) => {
            if let Some(v) = scalar(node, inputs, n, locals, h.na_real()) {
                return Ok(v.to_vals());
            }
            let av = scalar_tri(&eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?)?;
            if *is_and && av == Some(false) {
                return Ok(Vals::Lgl(Cow::Owned(vec![0])));
            }
            if !*is_and && av == Some(true) {
                return Ok(Vals::Lgl(Cow::Owned(vec![1])));
            }
            let bv = scalar_tri(&eval_with(b, inputs, n, h, cse, locals)?)?;
            let out = if *is_and {
                if bv == Some(false) {
                    0
                } else if av == Some(true) && bv == Some(true) {
                    1
                } else {
                    NA_INT
                }
            } else if bv == Some(true) {
                1
            } else if av == Some(false) && bv == Some(false) {
                0
            } else {
                NA_INT
            };
            Ok(Vals::Lgl(Cow::Owned(vec![out])))
        }
        Node::Elem(x, i) => {
            if let Some(xv) = leaf(x, inputs, locals) {
                if let Some(iv) = scalar(i, inputs, n, locals, h.na_real()) {
                    return elem(xv, Some(iv));
                }
            }
            let xv = eval_with(x, inputs, n, h, cse.as_deref_mut(), locals)?;
            let iv = eval_with(i, inputs, n, h, cse, locals)?;
            elem(&xv, sc_of(&iv))
        }
        Node::Draw1(norm, a, b) => {
            let a = scalar_dbl(eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?, h)?;
            let b = scalar_dbl(eval_with(b, inputs, n, h, cse, locals)?, h)?;
            let v = h.rand2(*norm, a, b, 1)?;
            if v.iter().any(|x| x.is_nan()) {
                return Err(Decline("runif()/rnorm() made NaN (R warns)"));
            }
            Ok(Vals::Dbl(Cow::Owned(v)))
        }
        Node::Cast(to_int, x) => cast_num(*to_int, eval_with(x, inputs, n, h, cse, locals)?, h),
        Node::Abs(x) => Ok(match eval_with(x, inputs, n, h, cse, locals)? {
            // NA_integer_ is i32::MIN, so no integer overflows
            Vals::Int(v) | Vals::Lgl(v) => Vals::Int(Cow::Owned(
                v.iter()
                    .map(|&e| if e == NA_INT { e } else { e.abs() })
                    .collect(),
            )),
            Vals::Dbl(v) => Vals::Dbl(Cow::Owned(v.iter().map(|e| e.abs()).collect())),
            Vals::Str(_) => return Err(Decline("abs() of strings")),
        }),
        Node::Extreme(want_max, na_rm, args) => {
            let mut vals = Vec::with_capacity(args.len());
            let mut is_dbl = false;
            for a in args {
                let v = eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?;
                match &v {
                    Vals::Str(_) => return Err(Decline("min()/max() of strings")),
                    Vals::Dbl(_) => is_dbl = true,
                    Vals::Int(_) | Vals::Lgl(_) => {}
                }
                vals.push(v);
            }
            if is_dbl {
                let na = h.na_real();
                let na_low = na.to_bits() & 0xFFFF_FFFF;
                let mut buf = Vec::new();
                // one double vector is read in place
                let one = match vals.as_slice() {
                    [Vals::Dbl(x)] => Some(&x[..]),
                    _ => None,
                };
                if one.is_none() {
                    for v in &vals {
                        match v {
                            Vals::Dbl(x) => buf.extend_from_slice(x),
                            Vals::Int(x) | Vals::Lgl(x) => {
                                buf.extend(x.iter().map(|&e| {
                                    if e == NA_INT {
                                        na
                                    } else {
                                        f64::from(e)
                                    }
                                }));
                            }
                            Vals::Str(_) => unreachable!(),
                        }
                    }
                }
                let Some(out) =
                    crate::reduce::extreme_f64(one.unwrap_or(&buf), *want_max, *na_rm, |v| {
                        v.is_nan() && (v.to_bits() & 0xFFFF_FFFF) == na_low
                    })
                else {
                    return Err(Decline("min()/max() of empty inputs (R warns)"));
                };
                Ok(Vals::Dbl(Cow::Owned(vec![out])))
            } else {
                let mut buf = Vec::new();
                let one = match vals.as_slice() {
                    [Vals::Int(x) | Vals::Lgl(x)] => Some(&x[..]),
                    _ => None,
                };
                if one.is_none() {
                    for v in &vals {
                        match v {
                            Vals::Int(x) | Vals::Lgl(x) => buf.extend_from_slice(x),
                            _ => unreachable!(),
                        }
                    }
                }
                let Some(out) = crate::reduce::extreme_int(one.unwrap_or(&buf), *want_max, *na_rm)
                else {
                    return Err(Decline("min()/max() of empty inputs (R warns)"));
                };
                Ok(Vals::Int(Cow::Owned(vec![out])))
            }
        }
        Node::AnyAll(want_any, na_rm, x) => {
            let Vals::Lgl(v) = eval_with(x, inputs, n, h, cse, locals)? else {
                return Err(Decline("any()/all() of non-logical (R warns)"));
            };
            Ok(Vals::Lgl(Cow::Owned(vec![crate::reduce::any_all(
                &v, *want_any, *na_rm,
            )])))
        }
        Node::Between(x, lo, hi) => {
            let x = eval_with(x, inputs, n, h, cse.as_deref_mut(), locals)?;
            let lo = eval_with(lo, inputs, n, h, cse.as_deref_mut(), locals)?;
            let hi = eval_with(hi, inputs, n, h, cse, locals)?;
            if x.rank() == 3 || lo.rank() == 3 || hi.rank() == 3 {
                return Err(Decline("between() of strings"));
            }
            let m = common_len(&[x.len(), lo.len(), hi.len()])?;
            let ge = compare(Bin::Ge, x.clone(), lo, m, h)?;
            let le = compare(Bin::Le, x, hi, m, h)?;
            binary(Bin::And, ge, le, h)
        }
        Node::SeqLen(k) => {
            let k = whole(&eval_with(k, inputs, n, h, cse, locals)?, 0.0)?;
            let mut v = try_vec(k)?;
            v.extend(1..=k as i32);
            Ok(Vals::Int(Cow::Owned(v)))
        }
        Node::RankRandom(x) => {
            let x = eval_with(x, inputs, n, h, cse, locals)?;
            rank_random(x, h)
        }
        Node::Length(x) => {
            let len = eval_with(x, inputs, n, h, cse, locals)?.len();
            let len = i32::try_from(len).map_err(|_| Decline("length() of a long vector"))?;
            Ok(Vals::Int(Cow::Owned(vec![len])))
        }
        Node::SeqAlong(x) => {
            let len = eval_with(x, inputs, n, h, cse, locals)?.len();
            if len > i32::MAX as usize {
                return Err(Decline("seq_along() length overflows i32"));
            }
            Ok(Vals::Int(Cow::Owned((1..=len as i32).collect())))
        }
        Node::BaseIfElse(test, yes, no) => {
            let Vals::Lgl(cv) = eval_with(test, inputs, n, h, cse.as_deref_mut(), locals)? else {
                return Err(Decline("ifelse() test is not logical"));
            };
            let m = cv.len();
            if m == 0 {
                return Ok(Vals::Lgl(Cow::Owned(Vec::new())));
            }
            let has_t = cv.contains(&1);
            let has_f = cv.contains(&0);
            let tv = if has_t {
                Some(eval_with(yes, inputs, n, h, cse.as_deref_mut(), locals)?)
            } else {
                None
            };
            let fv = if has_f {
                Some(eval_with(no, inputs, n, h, cse, locals)?)
            } else {
                None
            };
            for v in tv.iter().chain(fv.iter()) {
                if v.len() != 1 && v.len() != m {
                    return Err(Decline("ifelse() branch of non-matching length"));
                }
            }
            match (tv, fv) {
                (None, None) => Ok(Vals::Lgl(Cow::Owned(vec![NA_INT; m]))),
                (Some(t), None) => Ok(match t {
                    Vals::Lgl(v) => Vals::Lgl(Cow::Owned(pick2(&cv, &v, &[], NA_INT))),
                    Vals::Int(v) => Vals::Int(Cow::Owned(pick2(&cv, &v, &[], NA_INT))),
                    Vals::Dbl(v) => Vals::Dbl(Cow::Owned(pick2(&cv, &v, &[], h.na_real()))),
                    Vals::Str(v) => Vals::Str(Cow::Owned(pick2(&cv, &v, &[], h.na_str()))),
                }),
                (None, Some(f)) => Ok(match f {
                    Vals::Lgl(v) => Vals::Lgl(Cow::Owned(pick2(&cv, &[], &v, NA_INT))),
                    Vals::Int(v) => Vals::Int(Cow::Owned(pick2(&cv, &[], &v, NA_INT))),
                    Vals::Dbl(v) => Vals::Dbl(Cow::Owned(pick2(&cv, &[], &v, h.na_real()))),
                    Vals::Str(v) => Vals::Str(Cow::Owned(pick2(&cv, &[], &v, h.na_str()))),
                }),
                (Some(t), Some(f)) => {
                    let to = common_type(&[&t, &f])?;
                    let tf = [cast(t, to, h)?, cast(f, to, h)?];
                    Ok(match to {
                        0 => {
                            let v = typed!(tf, Lgl);
                            Vals::Lgl(Cow::Owned(pick2(&cv, v[0], v[1], NA_INT)))
                        }
                        1 => {
                            let v = typed!(tf, Int);
                            Vals::Int(Cow::Owned(pick2(&cv, v[0], v[1], NA_INT)))
                        }
                        2 => {
                            let v = typed!(tf, Dbl);
                            Vals::Dbl(Cow::Owned(pick2(&cv, v[0], v[1], h.na_real())))
                        }
                        _ => {
                            let v = typed!(tf, Str);
                            Vals::Str(Cow::Owned(pick2(&cv, v[0], v[1], h.na_str())))
                        }
                    })
                }
            }
        }
        Node::SampleInt(nv, size, replace, prob) => {
            let nv = whole(
                &eval_with(nv, inputs, n, h, cse.as_deref_mut(), locals)?,
                0.0,
            )?;
            let sz = match size {
                Some(s) => whole(
                    &eval_with(s, inputs, n, h, cse.as_deref_mut(), locals)?,
                    0.0,
                )?,
                None => nv,
            };
            if let Some(p) = prob {
                let pr = prob_vec(&eval_with(p, inputs, n, h, cse, locals)?)?;
                return Ok(Vals::Int(Cow::Owned(
                    h.sample_int_prob(nv, sz, *replace, &pr)?,
                )));
            }
            if !*replace && sz > nv {
                return Err(Decline("sample.int() size > n without replace"));
            }
            Ok(Vals::Int(Cow::Owned(h.sample_int(nv, sz, *replace)?)))
        }
        Node::RDist(kind, one, a, b) => {
            let k = if *one { 1 } else { n };
            if *kind < 4 {
                let a = scalar_dbl(eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?, h)?;
                let b = match b {
                    Some(bn) => scalar_dbl(eval_with(bn, inputs, n, h, cse, locals)?, h)?,
                    None => 0.0,
                };
                return h.rdist(*kind, &[a], &[b], k);
            }
            let a = as_dbl(
                eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?,
                h.na_real(),
            )?;
            let b = match b {
                Some(bn) => as_dbl(eval_with(bn, inputs, n, h, cse, locals)?, h.na_real())?,
                None => Cow::Owned(vec![0.0]),
            };
            h.rdist(*kind, &a, &b, k)
        }
        Node::Vec1(op, args) => {
            let mut vals = Vec::with_capacity(args.len());
            for a in args {
                vals.push(eval_with(a, inputs, n, h, cse.as_deref_mut(), locals)?);
            }
            vec1(*op, vals, h)
        }
        _ => Err(Decline("not an FR8 node")),
    }
}

/// Whether `node` contains blocks, locals, mutations, or short-circuiting logic
/// (for which CSE is skipped so it never hoists across mutations or lazy evaluation).
/// The reduction `of` of the one argument `x`.
pub fn reduce_one(of: &Node, x: Vals<'_>, h: &mut dyn Host) -> R<Vals<'static>> {
    let m = x.len();
    eval(of, &[x], m, h).map(owned)
}

/// `x[c]` with a condition per element.
pub fn index_lgl<'a>(x: Vals<'a>, c: &[i32], h: &dyn Host) -> Vals<'a> {
    match x {
        Vals::Dbl(v) => Vals::Dbl(Cow::Owned(keep_where(&v, c, h.na_real()))),
        Vals::Int(v) => Vals::Int(Cow::Owned(keep_where(&v, c, NA_INT))),
        Vals::Lgl(v) => Vals::Lgl(Cow::Owned(keep_where(&v, c, NA_INT))),
        Vals::Str(v) => Vals::Str(Cow::Owned(keep_where(&v, c, h.na_str()))),
    }
}

/// `v` holding its own elements.
pub fn owned(v: Vals<'_>) -> Vals<'static> {
    match v {
        Vals::Lgl(x) => Vals::Lgl(Cow::Owned(x.into_owned())),
        Vals::Int(x) => Vals::Int(Cow::Owned(x.into_owned())),
        Vals::Dbl(x) => Vals::Dbl(Cow::Owned(x.into_owned())),
        Vals::Str(x) => Vals::Str(Cow::Owned(x.into_owned())),
    }
}

impl Node {
    /// `f` of each direct child, in evaluation order.
    pub fn each_child(&self, f: &mut dyn FnMut(&Node)) {
        match self {
            Node::Const(_)
            | Node::Input(_)
            | Node::N
            | Node::ConstVec(_)
            | Node::Runif
            | Node::Jump(_)
            | Node::Local(_) => {}
            Node::Unary(_, a)
            | Node::Libm(_, a)
            | Node::Reduce(_, a)
            | Node::ReduceNaRm(_, a)
            | Node::Cast(_, a)
            | Node::Abs(a)
            | Node::AnyAll(_, _, a)
            | Node::SeqLen(a)
            | Node::SeqAlong(a)
            | Node::Length(a)
            | Node::RankRandom(a)
            | Node::Let(_, a)
            | Node::Cse(_, _, a) => f(a),
            Node::Bin(_, a, b)
            | Node::In(a, b)
            | Node::Index(a, b)
            | Node::Elem(a, b)
            | Node::Rand(_, a, b)
            | Node::SetLocalElem(_, a, b)
            | Node::SetLocalIdx(_, a, b)
            | Node::For(_, a, b)
            | Node::ShortLogic(_, a, b)
            | Node::Draw1(_, a, b) => {
                f(a);
                f(b)
            }
            Node::IfElse(a, b, c) | Node::Between(a, b, c) | Node::BaseIfElse(a, b, c) => {
                f(a);
                f(b);
                f(c)
            }
            Node::If(a, b, c) => {
                f(a);
                f(b);
                c.iter().for_each(|c| f(c))
            }
            Node::CaseWhen(pairs, def) => {
                for (c, v) in pairs {
                    f(c);
                    f(v)
                }
                def.iter().for_each(|d| f(d))
            }
            Node::PMinMax(_, a)
            | Node::Fun(_, a)
            | Node::Coalesce(a)
            | Node::Block(a)
            | Node::Extreme(_, _, a)
            | Node::Vec1(_, a) => a.iter().for_each(f),
            Node::Sample(x, sz, _, prob) | Node::SampleInt(x, sz, _, prob) => {
                f(x);
                sz.iter().chain(prob).for_each(|s| f(s))
            }
            Node::RDist(_, _, a, b) => {
                f(a);
                b.iter().for_each(|b| f(b))
            }
        }
    }
}

fn has_imperative(node: &Node) -> bool {
    match node {
        Node::Block(..)
        | Node::Let(..)
        | Node::For(..)
        | Node::Jump(..)
        | Node::Local(..)
        | Node::SetLocalElem(..)
        | Node::SetLocalIdx(..)
        | Node::ShortLogic(..) => true,
        Node::Const(_) | Node::Input(_) | Node::N | Node::ConstVec(_) | Node::Runif => false,
        Node::Unary(_, a)
        | Node::Libm(_, a)
        | Node::Reduce(_, a)
        | Node::ReduceNaRm(_, a)
        | Node::Cast(_, a)
        | Node::Abs(a)
        | Node::AnyAll(_, _, a)
        | Node::SeqLen(a)
        | Node::SeqAlong(a)
        | Node::Length(a)
        | Node::RankRandom(a)
        | Node::Cse(_, _, a) => has_imperative(a),
        Node::Bin(_, a, b)
        | Node::In(a, b)
        | Node::Index(a, b)
        | Node::Elem(a, b)
        | Node::Rand(_, a, b)
        | Node::Draw1(_, a, b) => has_imperative(a) || has_imperative(b),
        Node::IfElse(a, b, c) | Node::Between(a, b, c) | Node::BaseIfElse(a, b, c) => {
            has_imperative(a) || has_imperative(b) || has_imperative(c)
        }
        Node::If(a, b, c) => {
            has_imperative(a) || has_imperative(b) || c.as_deref().is_some_and(has_imperative)
        }
        Node::CaseWhen(pairs, def) => {
            pairs
                .iter()
                .any(|(c, v)| has_imperative(c) || has_imperative(v))
                || def.as_deref().is_some_and(has_imperative)
        }
        Node::PMinMax(_, a)
        | Node::Fun(_, a)
        | Node::Coalesce(a)
        | Node::Extreme(_, _, a)
        | Node::Vec1(_, a) => a.iter().any(has_imperative),
        Node::Sample(x, sz, _, prob) | Node::SampleInt(x, sz, _, prob) => {
            has_imperative(x)
                || sz.as_deref().is_some_and(has_imperative)
                || prob.as_deref().is_some_and(has_imperative)
        }
        Node::RDist(_, _, a, b) => has_imperative(a) || b.as_deref().is_some_and(has_imperative),
    }
}

/// Deduplicate identical pure compound subexpressions across `rules` (respecting
/// `writes` invalidation) by wrapping repeated nodes in [`Node::Cse`]. Returns
/// the number of CSE cache slots required.
pub fn compile_cse(rules: &mut [Node], writes: &[Option<usize>]) -> usize {
    if rules.iter().any(has_imperative) {
        return 0;
    }
    use std::collections::HashMap;
    #[derive(PartialEq, Eq, Hash)]
    enum CseConst {
        Lgl(i32),
        Int(i32),
        Dbl(u64),
        Str(usize),
    }
    #[derive(PartialEq, Eq, Hash)]
    enum CseVals {
        Lgl(Vec<i32>),
        Int(Vec<i32>),
        Dbl(Vec<u64>),
        Str(Vec<usize>),
    }
    #[derive(PartialEq, Eq, Hash)]
    enum CseKey {
        Const(CseConst),
        Input(usize, u32),
        N,
        Unary(Un, usize),
        Bin(Bin, usize, usize),
        IfElse(usize, usize, usize),
        CaseWhen(Vec<(usize, usize)>, Option<usize>),
        PMinMax(bool, Vec<usize>),
        Libm(u8, u64, usize),
        Reduce(Red, usize),
        ReduceNaRm(Red, usize),
        ConstVec(CseVals),
        Fun(Fun, Vec<usize>),
        Coalesce(Vec<usize>),
        In(usize, usize),
        Index(usize, usize),
        Elem(usize, usize),
        If(usize, usize, Option<usize>),
        Cast(bool, usize),
        Abs(usize),
        Extreme(bool, bool, Vec<usize>),
        AnyAll(bool, bool, usize),
        Between(usize, usize, usize),
        SeqLen(usize),
        SeqAlong(usize),
        Length(usize),
        BaseIfElse(usize, usize, usize),
        Vec1(Vec1, Vec<usize>),
    }
    fn libm_key(f: Libm) -> (u8, u64) {
        match f {
            Libm::Sin => (0, 0),
            Libm::Cos => (1, 0),
            Libm::Tan => (2, 0),
            Libm::Tanh => (3, 0),
            Libm::Exp => (4, 0),
            Libm::Ln => (5, 0),
            Libm::Log2 => (6, 0),
            Libm::Log10 => (7, 0),
            Libm::Log1p => (8, 0),
            Libm::Expm1 => (9, 0),
            Libm::Sqrt => (10, 0),
            Libm::Floor => (11, 0),
            Libm::Ceiling => (12, 0),
            Libm::Trunc => (13, 0),
            Libm::Sign => (14, 0),
            Libm::Asin => (15, 0),
            Libm::Acos => (16, 0),
            Libm::Atan => (17, 0),
            Libm::Sinh => (18, 0),
            Libm::Cosh => (19, 0),
            Libm::Asinh => (20, 0),
            Libm::Acosh => (21, 0),
            Libm::Atanh => (22, 0),
            Libm::Log(b) => (23, b.to_bits()),
        }
    }
    struct Pass1 {
        map: HashMap<CseKey, usize>,
        occ: Vec<(bool, usize)>,
        order: Vec<(Option<usize>, usize)>,
    }
    impl Pass1 {
        fn intern(&mut self, key: CseKey, cacheable: bool) -> usize {
            if let Some(&id) = self.map.get(&key) {
                self.occ[id].1 += 1;
                id
            } else {
                let id = self.occ.len();
                self.occ.push((cacheable, 1));
                self.map.insert(key, id);
                id
            }
        }
        fn walk(&mut self, node: &Node, vers: &[u32]) -> Option<usize> {
            if let Node::Cse(_, _, inner) = node {
                return self.walk(inner, vers);
            }
            let pos = self.order.len();
            self.order.push((None, 1));
            let id = match node {
                Node::Cse(_, _, _) => unreachable!(),
                Node::Const(k) => {
                    let c = match *k {
                        Konst::Lgl(x) => CseConst::Lgl(x),
                        Konst::Int(x) => CseConst::Int(x),
                        Konst::Dbl(x) => CseConst::Dbl(x.to_bits()),
                        Konst::Str(x) => CseConst::Str(x),
                    };
                    Some(self.intern(CseKey::Const(c), false))
                }
                Node::Input(k) => {
                    let v = vers.get(*k).copied().unwrap_or(0);
                    Some(self.intern(CseKey::Input(*k, v), false))
                }
                Node::N => Some(self.intern(CseKey::N, false)),
                Node::ConstVec(v) => {
                    let cv = match v {
                        Vals::Lgl(x) => CseVals::Lgl(x.to_vec()),
                        Vals::Int(x) => CseVals::Int(x.to_vec()),
                        Vals::Dbl(x) => CseVals::Dbl(x.iter().map(|d| d.to_bits()).collect()),
                        Vals::Str(x) => CseVals::Str(x.to_vec()),
                    };
                    Some(self.intern(CseKey::ConstVec(cv), false))
                }
                Node::Unary(op, a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::Unary(*op, ia), true)),
                Node::Bin(op, a, b) => {
                    let ia = self.walk(a, vers);
                    let ib = self.walk(b, vers);
                    match (ia, ib) {
                        (Some(ia), Some(ib)) => Some(self.intern(CseKey::Bin(*op, ia, ib), true)),
                        _ => None,
                    }
                }
                Node::IfElse(c, t, f) => {
                    let ic = self.walk(c, vers);
                    let it = self.walk(t, vers);
                    let ie = self.walk(f, vers);
                    match (ic, it, ie) {
                        (Some(ic), Some(it), Some(ie)) => {
                            Some(self.intern(CseKey::IfElse(ic, it, ie), true))
                        }
                        _ => None,
                    }
                }
                Node::CaseWhen(pairs, def) => {
                    let mut p_ids = Vec::with_capacity(pairs.len());
                    let mut pure = true;
                    for (c, v) in pairs {
                        match (self.walk(c, vers), self.walk(v, vers)) {
                            (Some(ic), Some(iv)) => p_ids.push((ic, iv)),
                            _ => pure = false,
                        }
                    }
                    let d_id = match def {
                        Some(d) => match self.walk(d, vers) {
                            Some(id) => Some(id),
                            None => {
                                pure = false;
                                None
                            }
                        },
                        None => None,
                    };
                    pure.then(|| self.intern(CseKey::CaseWhen(p_ids, d_id), true))
                }
                Node::PMinMax(m, args) => self
                    .walk_many(args, vers)
                    .map(|ids| self.intern(CseKey::PMinMax(*m, ids), true)),
                Node::Libm(f, a) => {
                    let (tag, bits) = libm_key(*f);
                    self.walk(a, vers)
                        .map(|ia| self.intern(CseKey::Libm(tag, bits, ia), true))
                }
                Node::Reduce(r, a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::Reduce(*r, ia), true)),
                Node::ReduceNaRm(r, a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::ReduceNaRm(*r, ia), true)),
                Node::Fun(f, args) => self
                    .walk_many(args, vers)
                    .map(|ids| self.intern(CseKey::Fun(*f, ids), true)),
                Node::Coalesce(args) => self
                    .walk_many(args, vers)
                    .map(|ids| self.intern(CseKey::Coalesce(ids), true)),
                Node::In(a, b) => {
                    let ia = self.walk(a, vers);
                    let ib = self.walk(b, vers);
                    match (ia, ib) {
                        (Some(ia), Some(ib)) => Some(self.intern(CseKey::In(ia, ib), true)),
                        _ => None,
                    }
                }
                Node::Index(a, b) => {
                    let ia = self.walk(a, vers);
                    let ib = self.walk(b, vers);
                    match (ia, ib) {
                        (Some(ia), Some(ib)) => Some(self.intern(CseKey::Index(ia, ib), true)),
                        _ => None,
                    }
                }
                Node::Elem(a, b) => {
                    let ia = self.walk(a, vers);
                    let ib = self.walk(b, vers);
                    match (ia, ib) {
                        (Some(ia), Some(ib)) => Some(self.intern(CseKey::Elem(ia, ib), true)),
                        _ => None,
                    }
                }
                Node::If(c, t, f) => {
                    let ic = self.walk(c, vers);
                    let it = self.walk(t, vers);
                    let (ie, f_ok) = match f {
                        Some(e) => match self.walk(e, vers) {
                            Some(id) => (Some(id), true),
                            None => (None, false),
                        },
                        None => (None, true),
                    };
                    match (ic, it, f_ok) {
                        (Some(ic), Some(it), true) => {
                            Some(self.intern(CseKey::If(ic, it, ie), true))
                        }
                        _ => None,
                    }
                }
                Node::Block(..)
                | Node::Let(..)
                | Node::For(..)
                | Node::Jump(..)
                | Node::Local(..)
                | Node::SetLocalElem(..)
                | Node::SetLocalIdx(..)
                | Node::ShortLogic(..) => unreachable!("compile_cse skipped imperative rules"),
                Node::Cast(to_int, a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::Cast(*to_int, ia), true)),
                Node::Abs(a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::Abs(ia), true)),
                Node::Extreme(m, nr, args) => self
                    .walk_many(args, vers)
                    .map(|ids| self.intern(CseKey::Extreme(*m, *nr, ids), true)),
                Node::AnyAll(wa, nr, a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::AnyAll(*wa, *nr, ia), true)),
                Node::Between(x, lo, hi) => {
                    let ix = self.walk(x, vers);
                    let ilo = self.walk(lo, vers);
                    let ihi = self.walk(hi, vers);
                    match (ix, ilo, ihi) {
                        (Some(ix), Some(ilo), Some(ihi)) => {
                            Some(self.intern(CseKey::Between(ix, ilo, ihi), true))
                        }
                        _ => None,
                    }
                }
                Node::SeqLen(a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::SeqLen(ia), true)),
                Node::SeqAlong(a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::SeqAlong(ia), true)),
                Node::Length(a) => self
                    .walk(a, vers)
                    .map(|ia| self.intern(CseKey::Length(ia), true)),
                Node::BaseIfElse(c, t, f) => {
                    let ic = self.walk(c, vers);
                    let it = self.walk(t, vers);
                    let ie = self.walk(f, vers);
                    match (ic, it, ie) {
                        (Some(ic), Some(it), Some(ie)) => {
                            Some(self.intern(CseKey::BaseIfElse(ic, it, ie), true))
                        }
                        _ => None,
                    }
                }
                Node::Vec1(op, args) => self
                    .walk_many(args, vers)
                    .map(|ids| self.intern(CseKey::Vec1(*op, ids), true)),
                Node::Runif | Node::RankRandom(_) => {
                    if let Node::RankRandom(a) = node {
                        self.walk(a, vers);
                    }
                    None
                }
                Node::Rand(_, a, b) | Node::Draw1(_, a, b) => {
                    self.walk(a, vers);
                    self.walk(b, vers);
                    None
                }
                Node::Sample(x, sz, _, prob) | Node::SampleInt(x, sz, _, prob) => {
                    self.walk(x, vers);
                    if let Some(s) = sz {
                        self.walk(s, vers);
                    }
                    if let Some(p) = prob {
                        self.walk(p, vers);
                    }
                    None
                }
                Node::RDist(_, _, a, b) => {
                    self.walk(a, vers);
                    if let Some(bn) = b {
                        self.walk(bn, vers);
                    }
                    None
                }
            };
            let span = self.order.len() - pos;
            self.order[pos] = (id, span);
            id
        }
        fn walk_many(&mut self, args: &[Node], vers: &[u32]) -> Option<Vec<usize>> {
            let mut ids = Vec::with_capacity(args.len());
            let mut pure = true;
            for a in args {
                match self.walk(a, vers) {
                    Some(id) => ids.push(id),
                    None => pure = false,
                }
            }
            pure.then_some(ids)
        }
    }
    let mut pass1 = Pass1 {
        map: HashMap::new(),
        occ: Vec::new(),
        order: Vec::new(),
    };
    let mut vers: Vec<u32> = Vec::new();
    for (r, rule) in rules.iter().enumerate() {
        pass1.walk(rule, &vers);
        if let Some(Some(w)) = writes.get(r) {
            if *w >= vers.len() {
                vers.resize(*w + 1, 0);
            }
            vers[*w] += 1;
        }
    }
    let mut eff_occ = vec![0usize; pass1.occ.len()];
    let mut expanded = vec![false; pass1.occ.len()];
    let mut idx = 0usize;
    while idx < pass1.order.len() {
        let (id, span) = pass1.order[idx];
        if let Some(id) = id {
            eff_occ[id] += 1;
            if pass1.occ[id].0 && pass1.occ[id].1 >= 2 {
                if expanded[id] {
                    idx += span;
                    continue;
                }
                expanded[id] = true;
            }
        }
        idx += 1;
    }
    let mut n_slots = 0usize;
    let slot_of: Vec<Option<usize>> = pass1
        .occ
        .iter()
        .zip(&eff_occ)
        .map(|(&(cacheable, _), &ecnt)| {
            if cacheable && ecnt >= 2 {
                let s = n_slots;
                n_slots += 1;
                Some(s)
            } else {
                None
            }
        })
        .collect();
    if n_slots == 0 {
        return 0;
    }
    fn rewrite(
        node: &mut Node,
        order: &[(Option<usize>, usize)],
        cursor: &mut usize,
        slot_of: &[Option<usize>],
        occ: &[(bool, usize)],
        seen: &mut [usize],
    ) {
        if let Node::Cse(_, _, inner) = node {
            rewrite(inner, order, cursor, slot_of, occ, seen);
            return;
        }
        let id = order[*cursor].0;
        *cursor += 1;
        match node {
            Node::Const(_) | Node::Input(_) | Node::N | Node::ConstVec(_) | Node::Runif => {}
            Node::Unary(_, a)
            | Node::Libm(_, a)
            | Node::Reduce(_, a)
            | Node::ReduceNaRm(_, a)
            | Node::Cast(_, a)
            | Node::Abs(a)
            | Node::AnyAll(_, _, a)
            | Node::SeqLen(a)
            | Node::SeqAlong(a)
            | Node::Length(a)
            | Node::RankRandom(a) => rewrite(a, order, cursor, slot_of, occ, seen),
            Node::Bin(_, a, b)
            | Node::In(a, b)
            | Node::Index(a, b)
            | Node::Elem(a, b)
            | Node::Rand(_, a, b)
            | Node::Draw1(_, a, b) => {
                rewrite(a, order, cursor, slot_of, occ, seen);
                rewrite(b, order, cursor, slot_of, occ, seen);
            }
            Node::IfElse(a, b, c) | Node::Between(a, b, c) | Node::BaseIfElse(a, b, c) => {
                rewrite(a, order, cursor, slot_of, occ, seen);
                rewrite(b, order, cursor, slot_of, occ, seen);
                rewrite(c, order, cursor, slot_of, occ, seen);
            }
            Node::If(a, b, c) => {
                rewrite(a, order, cursor, slot_of, occ, seen);
                rewrite(b, order, cursor, slot_of, occ, seen);
                if let Some(e) = c {
                    rewrite(e, order, cursor, slot_of, occ, seen);
                }
            }
            Node::Block(..)
            | Node::Let(..)
            | Node::For(..)
            | Node::Jump(..)
            | Node::Local(..)
            | Node::SetLocalElem(..)
            | Node::SetLocalIdx(..)
            | Node::ShortLogic(..) => unreachable!("compile_cse skipped imperative rules"),
            Node::CaseWhen(pairs, def) => {
                for (c, v) in pairs {
                    rewrite(c, order, cursor, slot_of, occ, seen);
                    rewrite(v, order, cursor, slot_of, occ, seen);
                }
                if let Some(d) = def {
                    rewrite(d, order, cursor, slot_of, occ, seen);
                }
            }
            Node::PMinMax(_, args)
            | Node::Fun(_, args)
            | Node::Coalesce(args)
            | Node::Extreme(_, _, args)
            | Node::Vec1(_, args) => {
                for a in args {
                    rewrite(a, order, cursor, slot_of, occ, seen);
                }
            }
            Node::Sample(x, sz, _, prob) | Node::SampleInt(x, sz, _, prob) => {
                rewrite(x, order, cursor, slot_of, occ, seen);
                if let Some(s) = sz {
                    rewrite(s, order, cursor, slot_of, occ, seen);
                }
                if let Some(p) = prob {
                    rewrite(p, order, cursor, slot_of, occ, seen);
                }
            }
            Node::RDist(_, _, a, b) => {
                rewrite(a, order, cursor, slot_of, occ, seen);
                if let Some(bn) = b {
                    rewrite(bn, order, cursor, slot_of, occ, seen);
                }
            }
            Node::Cse(_, _, _) => unreachable!(),
        }
        if let Some(id) = id {
            if let Some(slot) = slot_of[id] {
                seen[slot] += 1;
                let last = seen[slot] == occ[id].1;
                let old = std::mem::replace(node, Node::N);
                *node = Node::Cse(slot, last, Box::new(old));
            }
        }
    }
    let mut cursor = 0usize;
    let mut seen = vec![0usize; n_slots];
    for rule in rules.iter_mut() {
        rewrite(
            rule,
            &pass1.order,
            &mut cursor,
            &slot_of,
            &pass1.occ,
            &mut seen,
        );
    }
    n_slots
}

/// The `Vec1` functions that are not `group2()`, over evaluated arguments: `x` first, then `n` / `lag, differences`.
fn vec1<'a>(op: Vec1, mut vals: Vec<Vals<'a>>, h: &dyn Host) -> R<Vals<'a>> {
    if op.group2() {
        return vec2(op, vals, h);
    }
    let x = vals.remove(0);
    let len = x.len();
    match op {
        Vec1::Rev => Ok(pick_rows(&x, (0..len).rev())),
        Vec1::Head | Vec1::Tail => {
            // R: a negative n drops that many from the other end
            let k = scalar_int(&vals[0])?;
            let len_i = len as i64;
            let m = if k < 0 {
                (len_i + k).max(0)
            } else {
                k.min(len_i)
            } as usize;
            let from = if op == Vec1::Head { 0 } else { len - m };
            Ok(pick_rows(&x, from..from + m))
        }
        Vec1::Diff => {
            // (also for vectors too short to subtract, which would pass as empty)
            if matches!(x, Vals::Str(_)) {
                return Err(Decline("diff() of strings (R errs)"));
            }
            let (lag, d) = (scalar_int(&vals[0])?, scalar_int(&vals[1])?);
            if lag < 1 || d < 1 {
                return Err(Decline("diff() lag or differences < 1 (R errs)"));
            }
            let (lag, d) = (lag as usize, d as usize);
            if lag.saturating_mul(d) >= len {
                return Ok(pick_rows(&x, 0..0)); // R's `x[0L]`
            }
            let mut r = x;
            for _ in 0..d {
                let m = r.len();
                let a = pick_rows(&r, lag..m);
                let b = pick_rows(&r, 0..m - lag);
                r = binary(Bin::Sub, a, b, h)?;
            }
            Ok(r)
        }
        Vec1::Sort(dec) => {
            // R hands back an input it knows is sorted as it is, its NAs kept even
            // for `na.last = NA`, a mark the evaluator cannot see: NAs left to R
            let na = match &x {
                Vals::Dbl(v) => v.iter().any(|e| e.is_nan()),
                Vals::Int(v) | Vals::Lgl(v) => v.contains(&NA_INT),
                Vals::Str(_) => false,
            };
            if na {
                return Err(Decline("sort() of missing values"));
            }
            let o = order_rows(&x, dec, 1)?;
            Ok(pick_rows(&x, o.into_iter()))
        }
        Vec1::Order(dec, na) => {
            let o = order_rows(&x, dec, na)?;
            Ok(Vals::Int(Cow::Owned(
                o.into_iter().map(|i| i as i32 + 1).collect(),
            )))
        }
        Vec1::Prod(na_rm) => {
            let v = as_dbl(x, h.na_real())?;
            Ok(Vals::Dbl(Cow::Owned(vec![h.prod(&v, na_rm)])))
        }
        _ => unreachable!("group 2 is vec2()'s"),
    }
}

/// The `group2()` functions over evaluated arguments, `x` first.
#[inline(never)]
pub(crate) fn vec2<'a>(op: Vec1, mut vals: Vec<Vals<'a>>, h: &dyn Host) -> R<Vals<'a>> {
    if op == Vec1::Concat {
        let mut it = vals.into_iter();
        let mut out = it.next().ok_or(Decline("c() of nothing"))?;
        for v in it {
            let to = subassign_rank(&out, &v)?;
            out = cast(out, to, h)?;
            match (&mut out, cast(v, to, h)?) {
                (Vals::Lgl(o), Vals::Lgl(v)) | (Vals::Int(o), Vals::Int(v)) => {
                    o.to_mut().extend_from_slice(&v)
                }
                (Vals::Dbl(o), Vals::Dbl(v)) => o.to_mut().extend_from_slice(&v),
                (Vals::Str(o), Vals::Str(v)) => o.to_mut().extend_from_slice(&v),
                _ => unreachable!("cast to common rank"),
            }
        }
        return Ok(out);
    }
    let x = vals.remove(0);
    let na = h.na_real();
    let na_low = na.to_bits() & 0xFFFF_FFFF;
    match op {
        Vec1::Match(nomatch) => {
            let t = vals.remove(0);
            let dbl = num_rank(&x, &t)? == 2;
            let tk = num_keys(&t, dbl, na_low)?;
            let mut first = FirstAt::new(tk.len())?;
            for (i, &k) in tk.iter().enumerate() {
                first.insert(k, i as u32);
            }
            let xk = num_keys(&x, dbl, na_low)?;
            Ok(Vals::Int(Cow::Owned(
                xk.iter()
                    .map(|&k| first.get(k).map_or(nomatch, |i| i as i32 + 1))
                    .collect(),
            )))
        }
        Vec1::Duplicated(from_last) => {
            let k = num_keys(&x, num_rank(&x, &x)? == 2, na_low)?;
            let mut first = FirstAt::new(k.len())?;
            let mut out = vec![0; k.len()];
            let mut see = |i: usize| out[i] = (first.insert(k[i], i as u32) != i as u32) as i32;
            if from_last {
                (0..k.len()).rev().for_each(&mut see);
            } else {
                (0..k.len()).for_each(&mut see);
            }
            Ok(Vals::Lgl(Cow::Owned(out)))
        }
        Vec1::Union | Vec1::Intersect | Vec1::Setdiff => set_op(op, x, vals.remove(0), h),
        Vec1::Tabulate(has_nbins) => {
            // as.integer(bin) (R errs on logicals, warns out of range), then the counts
            // of 1..nbins, nbins by default the largest bin (at least 1)
            let bins: Cow<[i32]> = match x {
                Vals::Int(v) => v,
                Vals::Dbl(v) => Cow::Owned(dbl_to_int(&v)?),
                _ => return Err(Decline("tabulate() of other than numbers")),
            };
            let nbins = if has_nbins {
                let t = match &vals[0] {
                    Vals::Int(v) if v.len() == 1 && v[0] != NA_INT => f64::from(v[0]),
                    Vals::Dbl(v) if v.len() == 1 && v[0] <= i32::MAX as f64 => v[0].trunc(),
                    _ => return Err(Decline("tabulate() nbins that is not one number")),
                };
                if t < 0.0 {
                    return Err(Decline("tabulate() nbins that is negative or NA (R errs)"));
                }
                t as usize
            } else {
                bins.iter().fold(1, |m, &b| m.max(b)) as usize
            };
            let mut out = filled(0i32, nbins)?;
            for &b in bins.iter() {
                if b >= 1 && b as usize <= nbins {
                    out[b as usize - 1] += 1;
                }
            }
            Ok(Vals::Int(Cow::Owned(out)))
        }
        Vec1::AsLogical => Ok(Vals::Lgl(match x {
            Vals::Lgl(v) => v,
            Vals::Int(v) => Cow::Owned(
                v.iter()
                    .map(|&e| if e == NA_INT { e } else { (e != 0) as i32 })
                    .collect(),
            ),
            Vals::Dbl(v) => Cow::Owned(
                v.iter()
                    .map(|&e| {
                        if e.is_nan() {
                            NA_INT
                        } else {
                            (e != 0.0) as i32
                        }
                    })
                    .collect(),
            ),
            Vals::Str(_) => return Err(Decline("as.logical() of strings")),
        })),
        Vec1::Rep(times, len_out, each) => rep(x, times, len_out, each, vals, h),
        Vec1::Zeros(int) => {
            let k = whole(&x, 0.0)?;
            Ok(if int {
                Vals::Int(Cow::Owned(filled(0, k)?))
            } else {
                Vals::Dbl(Cow::Owned(filled(0.0, k)?))
            })
        }
        _ => unreachable!("group 1 is vec1()'s"),
    }
}

/// The type `match()` compares `x` and `y` in: 1 integer (logicals too), 2 double.
fn num_rank(x: &Vals, y: &Vals) -> R<u8> {
    if matches!(x, Vals::Str(_)) || matches!(y, Vals::Str(_)) {
        return Err(Decline("match()/duplicated()/set operations of strings"));
    }
    Ok(x.rank().max(y.rank()).max(1))
}

/// Each value of `v` as a key equal for the values R's `match()` finds equal: in
/// doubles (`dbl`) `-0` is `0`, every `NA` one key and every other `NaN` another.
fn num_keys(v: &Vals, dbl: bool, na_low: u64) -> R<Vec<u64>> {
    const KEY_NA: u64 = 0x7ff0_0000_0000_07a2;
    const KEY_NAN: u64 = 0x7ff8_0000_0000_0000;
    let key = |e: f64| {
        if e.is_nan() {
            if e.to_bits() & 0xFFFF_FFFF == na_low {
                KEY_NA
            } else {
                KEY_NAN
            }
        } else if e == 0.0 {
            0
        } else {
            e.to_bits()
        }
    };
    Ok(match v {
        Vals::Dbl(x) => x.iter().map(|&e| key(e)).collect(),
        Vals::Int(x) | Vals::Lgl(x) if dbl => x
            .iter()
            .map(|&e| {
                if e == NA_INT {
                    KEY_NA
                } else {
                    key(f64::from(e))
                }
            })
            .collect(),
        Vals::Int(x) | Vals::Lgl(x) => x.iter().map(|&e| u64::from(e as u32)).collect(),
        Vals::Str(_) => return Err(Decline("match() of strings")),
    })
}

/// The first position kept for each key: open addressing, linear probing.
struct FirstAt {
    shift: u32,
    slots: Vec<(u64, u32)>,
}

impl FirstAt {
    const EMPTY: u32 = u32::MAX;

    fn new(n: usize) -> R<Self> {
        if n >= (u32::MAX / 2) as usize {
            return Err(Decline("match() of a long vector"));
        }
        let cap = (2 * n).next_power_of_two().max(16);
        Ok(FirstAt {
            shift: 64 - cap.trailing_zeros(),
            slots: vec![(0, Self::EMPTY); cap],
        })
    }

    #[inline]
    fn slot(&self, k: u64) -> usize {
        (k.wrapping_mul(0x9e37_79b9_7f4a_7c15) >> self.shift) as usize
    }

    /// The position kept for `k`, keeping `i` if it had none.
    #[inline]
    fn insert(&mut self, k: u64, i: u32) -> u32 {
        let mask = self.slots.len() - 1;
        let mut s = self.slot(k);
        loop {
            let (key, at) = self.slots[s];
            if at == Self::EMPTY {
                self.slots[s] = (k, i);
                return i;
            }
            if key == k {
                return at;
            }
            s = (s + 1) & mask;
        }
    }

    #[inline]
    fn get(&self, k: u64) -> Option<u32> {
        let mask = self.slots.len() - 1;
        let mut s = self.slot(k);
        loop {
            let (key, at) = self.slots[s];
            if at == Self::EMPTY {
                return None;
            }
            if key == k {
                return Some(at);
            }
            s = (s + 1) & mask;
        }
    }
}

/// `union()`, `intersect()`, `setdiff()` (R 4.x): the unique values of `x` (and
/// of `y` for a union) kept or dropped by whether `y` (`x`) has them, in the
/// common type (`x`'s for `setdiff()`).
fn set_op<'a>(op: Vec1, x: Vals<'a>, y: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    let na_low = h.na_real().to_bits() & 0xFFFF_FFFF;
    let to = num_rank(&x, &y)?;
    let to = if x.rank() == 0 && y.rank() == 0 {
        0
    } else {
        to
    };
    let (xk, yk) = (
        num_keys(&x, to == 2, na_low)?,
        num_keys(&y, to == 2, na_low)?,
    );
    let mut sx = FirstAt::new(xk.len())?;
    let ux = (0..xk.len()).filter(|&i| sx.insert(xk[i], i as u32) == i as u32);
    let ux: Vec<usize> = ux.collect();
    let mut sy = FirstAt::new(yk.len())?;
    for (i, &k) in yk.iter().enumerate() {
        sy.insert(k, i as u32);
    }
    Ok(match op {
        Vec1::Union => {
            let uy = (0..yk.len())
                .filter(|&i| sy.get(yk[i]) == Some(i as u32) && sx.get(yk[i]).is_none());
            let (a, b) = (cast(x, to, h)?, cast(y, to, h)?);
            let (a, b) = (pick_rows(&a, ux.into_iter()), pick_rows(&b, uy));
            match (a, b) {
                (Vals::Lgl(mut a), Vals::Lgl(b)) => {
                    a.to_mut().extend_from_slice(&b);
                    Vals::Lgl(a)
                }
                (Vals::Int(mut a), Vals::Int(b)) => {
                    a.to_mut().extend_from_slice(&b);
                    Vals::Int(a)
                }
                (Vals::Dbl(mut a), Vals::Dbl(b)) => {
                    a.to_mut().extend_from_slice(&b);
                    Vals::Dbl(a)
                }
                _ => unreachable!("cast to one type"),
            }
        }
        Vec1::Intersect => {
            let keep = ux.into_iter().filter(|&i| sy.get(xk[i]).is_some());
            cast(pick_rows(&x, keep), to, h)?
        }
        _ => pick_rows(&x, ux.into_iter().filter(|&i| sy.get(xk[i]).is_none())),
    })
}

/// `as.integer()` of doubles (`NaN` to `NA`); out of range, where R warns, declines.
fn dbl_to_int(v: &[f64]) -> R<Vec<i32>> {
    v.iter()
        .map(|&d| {
            if d.is_nan() {
                return Ok(NA_INT);
            }
            let t = d.trunc();
            if !(-2147483647.0..=2147483647.0).contains(&t) {
                return Err(Decline("as.integer() out of range (R warns)"));
            }
            Ok(t as i32)
        })
        .collect()
}

/// Counts for `rep()`: whole numbers `>= 0`, not `NA` (R errs, or truncates
/// fractions and reads logicals: left to it).
fn counts(v: &Vals) -> R<Vec<u64>> {
    let bad = || Decline("a rep() count that is not a whole number >= 0");
    match v {
        Vals::Int(x) => x
            .iter()
            .map(|&e| if e < 0 { Err(bad()) } else { Ok(e as u64) })
            .collect(),
        Vals::Dbl(x) => x
            .iter()
            .map(|&e| {
                if e >= 0.0 && e.fract() == 0.0 && e <= 4.5e15 {
                    Ok(e as u64)
                } else {
                    Err(bad())
                }
            })
            .collect(),
        _ => Err(bad()),
    }
}

/// `x`'s values each `e` times, over and over, `m` of them: without `each`,
/// copied in doubling blocks (R's own `rep()` is a copy loop as fast).
fn rep_rows<'a>(x: &Vals, e: u128, m: u128) -> R<Vals<'a>> {
    fn tile<T: Copy>(v: &[T], m: usize) -> R<Vec<T>> {
        let mut o = try_vec(m)?;
        o.extend_from_slice(&v[..v.len().min(m)]);
        while o.len() < m && !o.is_empty() {
            let k = o.len().min(m - o.len());
            o.extend_from_within(..k);
        }
        Ok(o)
    }
    if e != 1 {
        return pick_rows_in(x, cycle_rows(x.len(), e, m), m as usize);
    }
    let m = m as usize;
    Ok(match x {
        Vals::Lgl(v) => Vals::Lgl(Cow::Owned(tile(v, m)?)),
        Vals::Int(v) => Vals::Int(Cow::Owned(tile(v, m)?)),
        Vals::Dbl(v) => Vals::Dbl(Cow::Owned(tile(v, m)?)),
        Vals::Str(v) => Vals::Str(Cow::Owned(tile(v, m)?)),
    })
}

/// `x.iter().any()` read to the end, which the compiler turns into vector code:
/// for checks that almost never find anything.
pub fn any_of(x: &[f64], is: impl Fn(f64) -> bool) -> bool {
    x.iter().fold(false, |found, &v| found | is(v))
}

/// Room for `m` values, or a decline where the allocation fails (R raises its
/// error; Rust would abort the session): for lengths user values decide.
pub(crate) fn try_vec<T>(m: usize) -> R<Vec<T>> {
    let mut v = Vec::new();
    v.try_reserve_exact(m)
        .map_err(|_| Decline("a vector too long to allocate (R errs)"))?;
    Ok(v)
}

/// `m` copies of `x`, allocated as [`try_vec()`] does.
fn filled<T: Clone>(x: T, m: usize) -> R<Vec<T>> {
    let mut v = try_vec(m)?;
    v.resize(m, x);
    Ok(v)
}

/// [`pick_rows()`] for `m` rows, allocated as [`try_vec()`] does.
fn pick_rows_in<'a>(x: &Vals, rows: impl Iterator<Item = usize>, m: usize) -> R<Vals<'a>> {
    fn take<T: Copy>(v: &[T], rows: impl Iterator<Item = usize>, m: usize) -> R<Vec<T>> {
        let mut o = try_vec(m)?;
        o.extend(rows.map(|i| v[i]));
        Ok(o)
    }
    Ok(match x {
        Vals::Lgl(v) => Vals::Lgl(Cow::Owned(take(v, rows, m)?)),
        Vals::Int(v) => Vals::Int(Cow::Owned(take(v, rows, m)?)),
        Vals::Dbl(v) => Vals::Dbl(Cow::Owned(take(v, rows, m)?)),
        Vals::Str(v) => Vals::Str(Cow::Owned(take(v, rows, m)?)),
    })
}

/// The first `m` of `0..len`, each `e` times, over and over (counted, not divided:
/// a `u128` division per row is slower than R's `rep()`).
fn cycle_rows(len: usize, e: u128, m: u128) -> impl Iterator<Item = usize> {
    let (mut j, mut c) = (0usize, 0u128);
    (0..m as usize).map(move |_| {
        let r = j;
        c += 1;
        if c == e {
            c = 0;
            j += 1;
            if j == len {
                j = 0;
            }
        }
        r
    })
}

/// `rep(x, times, length.out, each)` with the arguments given (in that order in
/// `args`): each value `each` times, then the whole `length.out` long (`NA`
/// past an empty one; an `NA`/`NaN` `length.out` is none), else `times` over (one
/// count, or one per value).
fn rep<'a>(
    x: Vals<'a>,
    times: bool,
    len_out: bool,
    each: bool,
    mut args: Vec<Vals<'a>>,
    h: &dyn Host,
) -> R<Vals<'a>> {
    const MAX: u128 = i32::MAX as u128;
    let t = if times { Some(args.remove(0)) } else { None };
    let lo = if len_out { Some(args.remove(0)) } else { None };
    let e = if each {
        match &counts(&args.remove(0))?[..] {
            [k] => *k as u128,
            _ => return Err(Decline("rep() each of other than one value (R warns)")),
        }
    } else {
        1
    };
    let lo = match lo {
        Some(Vals::Lgl(v)) if v.len() == 1 && v[0] == NA_INT => None,
        Some(Vals::Int(v)) if v.len() == 1 && v[0] == NA_INT => None,
        Some(Vals::Dbl(v)) if v.len() == 1 && v[0].is_nan() => None,
        Some(v) => match &counts(&v)?[..] {
            [k] => Some(*k as u128),
            _ => {
                return Err(Decline(
                    "rep() length.out of other than one value (R warns)",
                ))
            }
        },
        None => None,
    };
    let len = x.len() as u128;
    let base = len * e; // the values each repeated
    if let Some(m) = lo {
        if m > MAX {
            return Err(Decline("rep() of a long vector"));
        }
        if base == 0 && len > 0 && m > 0 {
            return Err(Decline("rep() each = 0 with length.out (R errs)"));
        }
        if base == 0 {
            let k = Konst::Lgl(NA_INT);
            let na = match x {
                Vals::Lgl(_) => k,
                Vals::Int(_) => Konst::Int(NA_INT),
                Vals::Dbl(_) => Konst::Dbl(h.na_real()),
                Vals::Str(_) => Konst::Str(h.na_str()),
            };
            return Ok(match na {
                Konst::Lgl(v) => Vals::Lgl(Cow::Owned(filled(v, m as usize)?)),
                Konst::Int(v) => Vals::Int(Cow::Owned(filled(v, m as usize)?)),
                Konst::Dbl(v) => Vals::Dbl(Cow::Owned(filled(v, m as usize)?)),
                Konst::Str(v) => Vals::Str(Cow::Owned(filled(v, m as usize)?)),
            });
        }
        return rep_rows(&x, e, m);
    }
    let t = match t {
        Some(t) => counts(&t)?,
        None => vec![1],
    };
    if t.len() == 1 && base != 1 {
        let m = base * t[0] as u128;
        if m > MAX {
            return Err(Decline("rep() of a long vector"));
        }
        return rep_rows(&x, e, m);
    }
    if t.len() as u128 != base {
        return Err(Decline("rep() times of the wrong length (R errs)"));
    }
    if t.iter().map(|&k| k as u128).sum::<u128>() > MAX {
        return Err(Decline("rep() of a long vector"));
    }
    let e = e as usize; // (`len * e` is `t`'s length)
    let rows = (0..x.len()).flat_map(|j| {
        let t = &t;
        (0..e).flat_map(move |c| std::iter::repeat(j).take(t[j * e + c] as usize))
    });
    let m = t.iter().map(|&k| k as usize).sum();
    pick_rows_in(&x, rows, m)
}

/// `x[rows]` as a new vector of `x`'s type.
pub(crate) fn pick_rows<'a>(x: &Vals, rows: impl Iterator<Item = usize>) -> Vals<'a> {
    match x {
        Vals::Lgl(v) => Vals::Lgl(Cow::Owned(rows.map(|i| v[i]).collect())),
        Vals::Int(v) => Vals::Int(Cow::Owned(rows.map(|i| v[i]).collect())),
        Vals::Dbl(v) => Vals::Dbl(Cow::Owned(rows.map(|i| v[i]).collect())),
        Vals::Str(v) => Vals::Str(Cow::Owned(rows.map(|i| v[i]).collect())),
    }
}

/// One whole number (not `NA`); anything else declines (R errs, or truncates
/// fractions in ways left to it).
fn scalar_int(v: &Vals) -> R<i64> {
    let x = match v {
        Vals::Int(x) if x.len() == 1 && x[0] != NA_INT => f64::from(x[0]),
        Vals::Dbl(x) if x.len() == 1 => x[0],
        _ => return Err(Decline("an argument that is not one whole number")),
    };
    if !(x.is_finite() && x.fract() == 0.0 && x.abs() <= 4.5e15) {
        return Err(Decline("an argument that is not one whole number"));
    }
    Ok(x as i64)
}

/// The rows of `x` in `order(x, decreasing =, na.last =)` order (0-based). R's
/// one-key order is stable: ties (`-0` and `0`, and every `NA`/`NaN`) keep their
/// places, also when decreasing; `na.last` puts the missing values last (1),
/// first (0) or drops them (2).
pub(crate) fn order_rows(x: &Vals, dec: bool, na: u8) -> R<Vec<usize>> {
    let mut keys: Vec<(u64, u32)> = Vec::with_capacity(x.len());
    let mut nas: Vec<usize> = Vec::new();
    if x.len() > u32::MAX as usize {
        return Err(Decline("order() of a long vector"));
    }
    let flip = if dec { u64::MAX } else { 0 };
    match x {
        Vals::Dbl(v) => {
            for (i, &e) in v.iter().enumerate() {
                if e.is_nan() {
                    nas.push(i);
                    continue;
                }
                // monotone in the value, -0 as 0
                let b = (if e == 0.0 { 0.0 } else { e }).to_bits();
                let k = if b >> 63 == 1 { !b } else { b | 1 << 63 };
                keys.push((k ^ flip, i as u32));
            }
        }
        Vals::Int(v) | Vals::Lgl(v) => {
            for (i, &e) in v.iter().enumerate() {
                if e == NA_INT {
                    nas.push(i);
                    continue;
                }
                keys.push((u64::from((e as u32) ^ 0x8000_0000) ^ flip, i as u32));
            }
        }
        Vals::Str(_) => return Err(Decline("sort()/order() of strings (locale collation)")),
    }
    // already in order (R's own sorted input, say): the stable order is the identity
    let sorted = if keys.windows(2).all(|w| w[0].0 <= w[1].0) {
        keys
    } else {
        radix_sort(keys)
    };
    let rows = sorted.into_iter().map(|(_, i)| i as usize);
    Ok(match na {
        0 => nas.iter().copied().chain(rows).collect(),
        1 => rows.chain(nas.iter().copied()).collect(),
        _ => rows.collect(),
    })
}

/// A stable sort by key: least significant digit first, 11 bits a pass (digits
/// every key shares skipped); short vectors by the standard library's stable sort.
fn radix_sort(mut src: Vec<(u64, u32)>) -> Vec<(u64, u32)> {
    let n = src.len();
    if n < 256 {
        src.sort_by_key(|p| p.0);
        return src;
    }
    let mut dst = vec![(0u64, 0u32); n];
    for shift in (0..64).step_by(11) {
        let mut count = [0usize; 2048];
        for p in &src {
            count[((p.0 >> shift) & 2047) as usize] += 1;
        }
        if count.contains(&n) {
            continue;
        }
        let mut at = 0;
        for c in count.iter_mut() {
            let k = *c;
            *c = at;
            at += k;
        }
        for p in &src {
            let d = ((p.0 >> shift) & 2047) as usize;
            dst[count[d]] = *p;
            count[d] += 1;
        }
        std::mem::swap(&mut src, &mut dst);
    }
    src
}

/// The condition of base `if`: one logical or number, not `NA` (R errs on
/// anything else, or reads strings such as `"TRUE"`: both left to R).
fn if_cond(c: &Vals) -> R<bool> {
    let bad = Err(Decline("an if() condition that is not one TRUE or FALSE"));
    if c.len() != 1 {
        return bad;
    }
    match c {
        Vals::Lgl(x) | Vals::Int(x) if x[0] != NA_INT => Ok(x[0] != 0),
        Vals::Dbl(x) if !x[0].is_nan() => Ok(x[0] != 0.0),
        _ => bad,
    }
}

/// Scalar operand for `&&`/`||`: length-1 logical/int/double -> `Option<bool>` (`None` = `NA`).
fn scalar_tri(v: &Vals) -> R<Option<bool>> {
    if v.len() != 1 {
        return Err(Decline("`&&`/`||` operand of length != 1"));
    }
    match v {
        Vals::Lgl(x) | Vals::Int(x) => Ok(if x[0] == NA_INT {
            None
        } else {
            Some(x[0] != 0)
        }),
        Vals::Dbl(x) => Ok(if x[0].is_nan() {
            None
        } else {
            Some(x[0] != 0.0)
        }),
        Vals::Str(_) => Err(Decline("`&&`/`||` of string")),
    }
}

/// 0-based index for `x[[i]]` / `x[[i]] <- v`: length-1 positive whole number in `1..=len`.
fn elem_index(i: Option<Sc>, len: usize) -> R<usize> {
    let idx = match i {
        Some(Sc::Int(v)) if v >= 1 => v as usize,
        Some(Sc::Dbl(v)) if v >= 1.0 && v.fract() == 0.0 && v <= len as f64 => v as usize,
        _ => {
            return Err(Decline(
                "`[[` index must be a single valid positive whole number",
            ))
        }
    };
    if idx > len {
        return Err(Decline("`[[` subscript out of bounds"));
    }
    Ok(idx - 1)
}

/// `x[[i]]`: extract single element as a length-1 vector.
fn elem<'a>(x: &Vals<'a>, i: Option<Sc>) -> R<Vals<'a>> {
    fn one<'a, T: Copy>(v: &Cow<'a, [T]>, k: usize) -> Cow<'a, [T]> {
        match v {
            Cow::Borrowed(s) => Cow::Borrowed(&s[k..k + 1]),
            Cow::Owned(s) => Cow::Owned(vec![s[k]]),
        }
    }
    let k = elem_index(i, x.len())?;
    Ok(match x {
        Vals::Lgl(v) => Vals::Lgl(one(v, k)),
        Vals::Int(v) => Vals::Int(one(v, k)),
        Vals::Dbl(v) => Vals::Dbl(one(v, k)),
        Vals::Str(v) => Vals::Str(one(v, k)),
    })
}

fn subassign_rank(cur: &Vals, v: &Vals) -> R<u8> {
    if (cur.rank() == 3) != (v.rank() == 3) {
        return Err(Decline("subassignment mixing strings with non-strings"));
    }
    Ok(cur.rank().max(v.rank()))
}

fn set_local_elem<'a>(
    locals: &mut [Option<Vals<'a>>],
    slot: usize,
    i: &Vals,
    v: Vals<'a>,
    h: &dyn Host,
) -> R<()> {
    if v.len() != 1 {
        return Err(Decline("`[[<-` replacement of length != 1"));
    }
    let cur = locals
        .get_mut(slot)
        .and_then(|o| o.take())
        .ok_or(Decline("unbound local"))?;
    let idx = elem_index(sc_of(i), cur.len())?;
    let to = subassign_rank(&cur, &v)?;
    let mut cur = cast(cur, to, h)?;
    let v = cast(v, to, h)?;
    match (&mut cur, &v) {
        (Vals::Lgl(dst), Vals::Lgl(src)) => dst.to_mut()[idx] = src[0],
        (Vals::Int(dst), Vals::Int(src)) => dst.to_mut()[idx] = src[0],
        (Vals::Dbl(dst), Vals::Dbl(src)) => dst.to_mut()[idx] = src[0],
        (Vals::Str(dst), Vals::Str(src)) => dst.to_mut()[idx] = src[0],
        _ => unreachable!("cast to common rank"),
    }
    locals[slot] = Some(cur);
    Ok(())
}

fn set_local_idx<'a>(
    locals: &mut [Option<Vals<'a>>],
    slot: usize,
    i: &Vals,
    v: Vals<'a>,
    h: &dyn Host,
) -> R<()> {
    let cur = locals
        .get_mut(slot)
        .and_then(|o| o.take())
        .ok_or(Decline("unbound local"))?;
    let len = cur.len();
    enum Sel<'b> {
        Mask(&'b [i32], usize),
        Pos(Vec<usize>),
    }
    let sel = match i {
        Vals::Lgl(c) => {
            if c.len() != len {
                return Err(Decline("`[<-` logical index length mismatch"));
            }
            if c.contains(&NA_INT) {
                return Err(Decline("`[<-` logical index contains NA"));
            }
            let n_sel = c.iter().filter(|&&b| b != 0).count();
            Sel::Mask(c, n_sel)
        }
        Vals::Int(ix) => {
            let mut pos = Vec::with_capacity(ix.len());
            for &k in ix.iter() {
                if k == NA_INT || k < 1 || (k as usize) > len {
                    return Err(Decline("`[<-` index out of bounds or non-positive"));
                }
                pos.push(k as usize - 1);
            }
            Sel::Pos(pos)
        }
        Vals::Dbl(ix) => {
            let mut pos = Vec::with_capacity(ix.len());
            for &k in ix.iter() {
                if !(k.is_finite() && k >= 1.0 && k.fract() == 0.0 && k <= len as f64) {
                    return Err(Decline(
                        "`[<-` index out of bounds or not a positive whole number",
                    ));
                }
                pos.push(k as usize - 1);
            }
            Sel::Pos(pos)
        }
        Vals::Str(_) => return Err(Decline("`[<-` of character index")),
    };
    let n_sel = match &sel {
        Sel::Mask(_, n) => *n,
        Sel::Pos(p) => p.len(),
    };
    if v.len() != 1 && v.len() != n_sel {
        return Err(Decline("`[<-` replacement length mismatch"));
    }
    let to = subassign_rank(&cur, &v)?;
    let mut cur = cast(cur, to, h)?;
    let v = cast(v, to, h)?;
    fn write<T: Copy>(dst: &mut [T], src: &[T], sel: &Sel<'_>) {
        match sel {
            Sel::Mask(c, _) => {
                let mut j = 0usize;
                for (k, &flag) in c.iter().enumerate() {
                    if flag != 0 {
                        dst[k] = at(src, j);
                        j += 1;
                    }
                }
            }
            Sel::Pos(pos) => {
                for (j, &k) in pos.iter().enumerate() {
                    dst[k] = at(src, j);
                }
            }
        }
    }
    match (&mut cur, &v) {
        (Vals::Lgl(dst), Vals::Lgl(src)) => write(dst.to_mut(), src, &sel),
        (Vals::Int(dst), Vals::Int(src)) => write(dst.to_mut(), src, &sel),
        (Vals::Dbl(dst), Vals::Dbl(src)) => write(dst.to_mut(), src, &sel),
        (Vals::Str(dst), Vals::Str(src)) => write(dst.to_mut(), src, &sel),
        _ => unreachable!("cast to common rank"),
    }
    locals[slot] = Some(cur);
    Ok(())
}

/// `as.integer(x)` / `as.numeric(x)` of logicals, integers or doubles, as R
/// coerces them (`NaN` and `NA` become `NA`; a double outside the integer range,
/// where R warns, declines); strings decline.
fn cast_num<'a>(to_int: bool, x: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    match (to_int, x) {
        (false, Vals::Dbl(v)) => Ok(Vals::Dbl(v)),
        (false, Vals::Int(v) | Vals::Lgl(v)) => {
            Ok(Vals::Dbl(Cow::Owned(int_to_dbl(&v, h.na_real()))))
        }
        (true, Vals::Int(v) | Vals::Lgl(v)) => Ok(Vals::Int(v)),
        (true, Vals::Dbl(v)) => {
            let mut out = Vec::with_capacity(v.len());
            for &d in v.iter() {
                if d.is_nan() {
                    out.push(NA_INT);
                    continue;
                }
                let t = d.trunc();
                if !(-2147483647.0..=2147483647.0).contains(&t) {
                    return Err(Decline("as.integer() out of range (R warns)"));
                }
                out.push(t as i32);
            }
            Ok(Vals::Int(Cow::Owned(out)))
        }
        (_, Vals::Str(_)) => Err(Decline("as.integer()/as.numeric() of strings")),
    }
}

/// The engine's `assign_rule()` for some rows: `value` (length 1 or `rows.len()`)
/// written into the rows `rows` of column `old`, both cast to their vctrs common
/// type first (`vec_cast_common()`); a new column (`old` `None`) is `NA` of the
/// value's type elsewhere (`vec_init()`).
pub fn assign_rows(
    old: Option<Vals>,
    value: Vals,
    rows: &[bool],
    h: &dyn Host,
) -> R<Vals<'static>> {
    let n = rows.len();
    if value.len() != 1 && value.len() != n {
        return Err(Decline("a value of the wrong length"));
    }
    let old = match old {
        Some(o) if o.len() == n => o,
        Some(_) => return Err(Decline("a column of the wrong length")),
        None => {
            // vec_init(value, n): NA of the value's own type
            let k = match value {
                Vals::Lgl(_) => Konst::Lgl(NA_INT),
                Vals::Int(_) => Konst::Int(NA_INT),
                Vals::Dbl(_) => Konst::Dbl(h.na_real()),
                Vals::Str(_) => Konst::Str(h.na_str()),
            };
            match k {
                Konst::Lgl(x) => Vals::Lgl(Cow::Owned(vec![x; n])),
                Konst::Int(x) => Vals::Int(Cow::Owned(vec![x; n])),
                Konst::Dbl(x) => Vals::Dbl(Cow::Owned(vec![x; n])),
                Konst::Str(x) => Vals::Str(Cow::Owned(vec![x; n])),
            }
        }
    };
    let to = common_type(&[&old, &value])?;
    let old = cast(old, to, h)?;
    let value = cast(value, to, h)?;
    fn put<T: Copy>(o: &[T], v: &[T], rows: &[bool]) -> Vec<T> {
        o.iter()
            .enumerate()
            .map(|(i, &x)| if rows[i] { at(v, i) } else { x })
            .collect()
    }
    Ok(match (&old, &value) {
        (Vals::Lgl(o), Vals::Lgl(v)) => Vals::Lgl(Cow::Owned(put(o, v, rows))),
        (Vals::Int(o), Vals::Int(v)) => Vals::Int(Cow::Owned(put(o, v, rows))),
        (Vals::Dbl(o), Vals::Dbl(v)) => Vals::Dbl(Cow::Owned(put(o, v, rows))),
        (Vals::Str(o), Vals::Str(v)) => Vals::Str(Cow::Owned(put(o, v, rows))),
        _ => return Err(Decline("values of incompatible types")),
    })
}

/// The rows of each value of a `.by` key, in the order `group_by()` and
/// `vec_order()` visit them: ascending, `NA` last (logicals `FALSE`, `TRUE`,
/// `NA`), each group's rows in row order; `-0` and `0` one value. `None` for a
/// key the engine does not group natively (strings, a double `NaN`/`NA`).
pub fn group_rows(key: &Vals) -> Option<Vec<Vec<usize>>> {
    use std::collections::HashMap;
    match key {
        Vals::Int(v) | Vals::Lgl(v) => {
            let mut at: HashMap<i32, usize> = HashMap::new();
            let mut out: Vec<(i32, Vec<usize>)> = Vec::new();
            for (i, &x) in v.iter().enumerate() {
                let g = *at.entry(x).or_insert_with(|| {
                    out.push((x, Vec::new()));
                    out.len() - 1
                });
                out[g].1.push(i);
            }
            out.sort_by_key(|(x, _)| (*x == NA_INT, *x));
            Some(out.into_iter().map(|(_, r)| r).collect())
        }
        Vals::Dbl(v) => {
            if v.iter().any(|x| x.is_nan()) {
                return None;
            }
            let mut at: HashMap<u64, usize> = HashMap::new();
            let mut out: Vec<(f64, Vec<usize>)> = Vec::new();
            for (i, &x) in v.iter().enumerate() {
                let bits = if x == 0.0 { 0 } else { x.to_bits() };
                let g = *at.entry(bits).or_insert_with(|| {
                    out.push((x, Vec::new()));
                    out.len() - 1
                });
                out[g].1.push(i);
            }
            out.sort_by(|a, b| a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal));
            Some(out.into_iter().map(|(_, r)| r).collect())
        }
        Vals::Str(_) => None,
    }
}

/// Is every row its own group, in row order: an integer or logical key that is
/// strictly increasing with no `NA` (then [`group_csr`] is the identity)?
pub fn singletons(key: &Vals) -> bool {
    match key {
        Vals::Int(v) | Vals::Lgl(v) => {
            // strictly increasing from a non-NA first value leaves no room for an NA;
            // no early exit, so the loop vectorises
            !v.is_empty() && v[0] != NA_INT && v.windows(2).fold(true, |ok, w| ok & (w[0] < w[1]))
        }
        _ => false,
    }
}

/// [`group_rows`] flattened: the rows listed group after group, and the group
/// sizes; the same groups in the same order, `None` in the same cases. Integer
/// and logical keys of bounded span use a counting sort (no hashing, no sort, no
/// allocation per group); anything else is built from `group_rows`.
pub fn group_csr(key: &Vals) -> Option<(Vec<usize>, Vec<usize>)> {
    // whole numbers held as doubles (an id column after a join) group as integers do
    if let Vals::Dbl(v) = key {
        let whole = |x: f64| f64::from(x as i32) == x && x as i32 != NA_INT;
        if v.iter().all(|&x| whole(x)) {
            return group_csr(&Vals::Int(v.iter().map(|&x| x as i32).collect()));
        }
    }
    if let Vals::Int(v) | Vals::Lgl(v) = key {
        // already sorted, no NA: the counting sort would return the identity
        if !v.is_empty() && v[0] != NA_INT && v.windows(2).all(|w| w[1] != NA_INT && w[0] <= w[1]) {
            let mut sizes = Vec::new();
            let mut run = 1;
            for w in v.windows(2) {
                if w[0] == w[1] {
                    run += 1;
                } else {
                    sizes.push(run);
                    run = 1;
                }
            }
            sizes.push(run);
            return Some(((0..v.len()).collect(), sizes));
        }
        let (mut min, mut max) = (i32::MAX, i32::MIN);
        for &x in v.iter() {
            if x != NA_INT {
                min = min.min(x);
                max = max.max(x);
            }
        }
        // no non-NA value: one NA group (or none), the same counting sort over span 0
        let span = if min > max {
            0
        } else {
            (i64::from(max) - i64::from(min) + 1) as usize
        };
        if span <= 4 * v.len() + 256 {
            // counts per key, NA last in slot `span`
            let slot = |x: i32| {
                if x == NA_INT {
                    span
                } else {
                    (i64::from(x) - i64::from(min)) as usize
                }
            };
            let mut start = vec![0usize; span + 2];
            for &x in v.iter() {
                start[slot(x) + 1] += 1;
            }
            let sizes: Vec<usize> = start[1..].iter().copied().filter(|&c| c > 0).collect();
            for k in 0..=span {
                start[k + 1] += start[k];
            }
            let mut rows = vec![0usize; v.len()];
            for (i, &x) in v.iter().enumerate() {
                let k = slot(x);
                rows[start[k]] = i;
                start[k] += 1;
            }
            return Some((rows, sizes));
        }
    }
    let g = group_rows(key)?;
    let sizes = g.iter().map(Vec::len).collect();
    Some((g.into_iter().flatten().collect(), sizes))
}

/// `v`'s elements at `rows`.
pub fn take<'a>(v: &Vals, rows: &[usize]) -> Vals<'a> {
    take_at(v, rows.iter().copied())
}

/// [`take()`] of rows worked out as they are read.
pub fn take_at<'a>(v: &Vals, rows: impl Iterator<Item = usize>) -> Vals<'a> {
    match v {
        Vals::Lgl(x) => Vals::Lgl(Cow::Owned(rows.map(|i| at(x, i)).collect())),
        Vals::Int(x) => Vals::Int(Cow::Owned(rows.map(|i| at(x, i)).collect())),
        Vals::Dbl(x) => Vals::Dbl(Cow::Owned(rows.map(|i| at(x, i)).collect())),
        Vals::Str(x) => Vals::Str(Cow::Owned(rows.map(|i| at(x, i)).collect())),
    }
}

/// `v`, or its elements `rows`, without copying them.
pub fn lend<'a>(v: &'a Vals, rows: Option<std::ops::Range<usize>>) -> Vals<'a> {
    let r = rows.unwrap_or(0..v.len());
    match v {
        Vals::Lgl(x) => Vals::Lgl(Cow::Borrowed(&x[r])),
        Vals::Int(x) => Vals::Int(Cow::Borrowed(&x[r])),
        Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[r])),
        Vals::Str(x) => Vals::Str(Cow::Borrowed(&x[r])),
    }
}

/// Per-group values (each of length 1 or its group's size) put back at their
/// rows of an `n`-row result, in vctrs' common type of all of them
/// (`list_unchop(indices =)`). `order` and `sizes`: the groups, as [`group_csr`]
/// gives them.
pub fn unchop(
    parts: Vec<Vals>,
    order: &[usize],
    sizes: &[usize],
    n: usize,
    h: &dyn Host,
) -> R<Vals<'static>> {
    let to = common_type(&parts.iter().collect::<Vec<_>>())?;
    let mut cast_parts = Vec::with_capacity(parts.len());
    for p in parts {
        cast_parts.push(cast(p, to, h)?);
    }
    let fill_rows = |f: &mut dyn FnMut(usize, usize, usize)| {
        let mut start = 0;
        for (g, &ng) in sizes.iter().enumerate() {
            for (j, &i) in order[start..start + ng].iter().enumerate() {
                f(g, j, i);
            }
            start += ng;
        }
    };
    macro_rules! fill {
        ($ty:ident, $init:expr) => {{
            let parts = typed!(cast_parts, $ty);
            let mut out = vec![$init; n];
            fill_rows(&mut |g, j, i| out[i] = at(parts[g], j));
            Vals::$ty(Cow::Owned(out))
        }};
    }
    Ok(match to {
        0 => fill!(Lgl, NA_INT),
        1 => fill!(Int, NA_INT),
        2 => fill!(Dbl, h.na_real()),
        _ => fill!(Str, h.na_str()),
    })
}

/// `value[!keep] <- old[!keep]` (base R's `[<-`: the higher of the two types;
/// strings with numbers decline); `old` `None` writes `NA`.
pub fn keep_old<'a>(
    value: Vals<'a>,
    old: Option<&Vals>,
    keep: &[bool],
    h: &dyn Host,
) -> R<Vals<'a>> {
    let to = match old {
        Some(o) => {
            if (o.rank() == 3) != (value.rank() == 3) {
                return Err(Decline("strings replaced by numbers"));
            }
            o.rank().max(value.rank())
        }
        None => value.rank(),
    };
    let v = cast(value, to, h)?;
    let o = match old {
        Some(o) => Some(cast(o.clone(), to, h)?),
        None => None,
    };
    fn put<T: Copy>(v: &[T], o: Option<&[T]>, keep: &[bool], na: T) -> Vec<T> {
        (0..keep.len())
            .map(|i| {
                if keep[i] {
                    at(v, i)
                } else {
                    o.map_or(na, |o| at(o, i))
                }
            })
            .collect()
    }
    Ok(match (&v, &o) {
        (Vals::Lgl(x), Some(Vals::Lgl(y))) => Vals::Lgl(Cow::Owned(put(x, Some(y), keep, NA_INT))),
        (Vals::Lgl(x), None) => Vals::Lgl(Cow::Owned(put(x, None, keep, NA_INT))),
        (Vals::Int(x), Some(Vals::Int(y))) => Vals::Int(Cow::Owned(put(x, Some(y), keep, NA_INT))),
        (Vals::Int(x), None) => Vals::Int(Cow::Owned(put(x, None, keep, NA_INT))),
        (Vals::Dbl(x), Some(Vals::Dbl(y))) => {
            Vals::Dbl(Cow::Owned(put(x, Some(y), keep, h.na_real())))
        }
        (Vals::Dbl(x), None) => Vals::Dbl(Cow::Owned(put(x, None, keep, h.na_real()))),
        (Vals::Str(x), Some(Vals::Str(y))) => {
            Vals::Str(Cow::Owned(put(x, Some(y), keep, h.na_str())))
        }
        (Vals::Str(x), None) => Vals::Str(Cow::Owned(put(x, None, keep, h.na_str()))),
        _ => return Err(Decline("values of incompatible types")),
    })
}

/// A length-1 number as a double.
fn scalar_dbl(v: Vals, h: &dyn Host) -> R<f64> {
    if v.len() != 1 {
        return Err(Decline("a parameter that is not one value"));
    }
    Ok(as_dbl(v, h.na_real())?[0])
}

/// A length-1 whole number `>= lo` (not `NA`) as a `usize`.
fn whole(v: &Vals, lo: f64) -> R<usize> {
    let x = match v {
        Vals::Int(x) if x.len() == 1 && x[0] != NA_INT => f64::from(x[0]),
        Vals::Dbl(x) if x.len() == 1 => x[0],
        _ => return Err(Decline("a size that is not one whole number")),
    };
    if !(x.is_finite() && x >= lo && x.fract() == 0.0 && x <= i32::MAX as f64) {
        return Err(Decline("a size that is not one whole number"));
    }
    Ok(x as usize)
}

fn reduce_na_rm<'a>(r: Red, x: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    Ok(match x {
        Vals::Dbl(v) => {
            let kept: Cow<[f64]> = if v.iter().fold(false, |any, x| any | x.is_nan()) {
                v.iter().copied().filter(|x| !x.is_nan()).collect()
            } else {
                v
            };
            Vals::Dbl(Cow::Owned(vec![match r {
                Red::Sum => h.sum(&kept),
                Red::Mean => h.mean(&kept),
            }]))
        }
        Vals::Int(v) | Vals::Lgl(v) => match r {
            Red::Sum => match crate::reduce::sum_int(&v, true) {
                Some(s) => Vals::Int(Cow::Owned(vec![s])),
                None => return Err(Decline("integer sum overflows")),
            },
            Red::Mean => {
                let kept: Vec<i32> = v.iter().copied().filter(|&x| x != NA_INT).collect();
                Vals::Dbl(Cow::Owned(vec![h.mean_int(&kept)]))
            }
        },
        Vals::Str(_) => return Err(Decline("sum()/mean() of strings")),
    })
}

/// Is element `i` of `v` missing as vctrs sees it (`NA`, and `NaN` for doubles)?
fn missing(v: &Vals, i: usize, na_str: usize) -> bool {
    match v {
        Vals::Dbl(x) => at(x, i).is_nan(),
        Vals::Int(x) | Vals::Lgl(x) => at(x, i) == NA_INT,
        Vals::Str(x) => at(x, i) == na_str,
    }
}

/// dplyr's `coalesce()`: the common type and size of the arguments, each
/// missing element filled from the next argument.
fn coalesce<'a>(vals: Vec<Vals<'a>>, h: &dyn Host) -> R<Vals<'a>> {
    if vals.is_empty() || vals.iter().any(Vals::is_empty) {
        return Err(Decline("coalesce() of nothing"));
    }
    let n = size_common(&vals.iter().map(Vals::len).collect::<Vec<_>>())?;
    let to = common_type(&vals.iter().collect::<Vec<_>>())?;
    let mut cast_vals = Vec::with_capacity(vals.len());
    for v in vals {
        cast_vals.push(cast(v, to, h)?);
    }
    let na_str = h.na_str();
    // the row's value: the first argument not missing there, else the last's
    let pick_row = |i: usize| {
        cast_vals
            .iter()
            .position(|v| !missing(v, i, na_str))
            .unwrap_or(cast_vals.len() - 1)
    };
    let rows: Vec<usize> = (0..n).map(pick_row).collect();
    Ok(match to {
        0 => {
            let v = typed!(cast_vals, Lgl);
            Vals::Lgl(Cow::Owned((0..n).map(|i| at(v[rows[i]], i)).collect()))
        }
        1 => {
            let v = typed!(cast_vals, Int);
            Vals::Int(Cow::Owned((0..n).map(|i| at(v[rows[i]], i)).collect()))
        }
        2 => {
            let v = typed!(cast_vals, Dbl);
            Vals::Dbl(Cow::Owned((0..n).map(|i| at(v[rows[i]], i)).collect()))
        }
        _ => {
            let v = typed!(cast_vals, Str);
            Vals::Str(Cow::Owned((0..n).map(|i| at(v[rows[i]], i)).collect()))
        }
    })
}

/// `match(x, table, nomatch = 0) > 0` for atomic `x` and `table`.
fn is_in<'a>(x: &Vals, t: &Vals, h: &dyn Host) -> R<Vals<'a>> {
    let out: Vec<i32> = match (x, t) {
        (Vals::Str(x), Vals::Str(t)) => {
            let ascii = |s: &usize| *s == h.na_str() || h.str_ascii(*s);
            if !x.iter().all(ascii) || !t.iter().all(ascii) {
                return Err(Decline("%in% of non-ASCII strings"));
            }
            x.iter().map(|s| t.contains(s) as i32).collect()
        }
        (Vals::Str(_), _) | (_, Vals::Str(_)) => {
            return Err(Decline("%in% of strings and numbers"));
        }
        (Vals::Int(x) | Vals::Lgl(x), Vals::Int(t) | Vals::Lgl(t)) => {
            x.iter().map(|v| t.contains(v) as i32).collect()
        }
        _ => {
            let na = h.na_real();
            let x = as_dbl(x.clone(), na)?;
            let t = as_dbl(t.clone(), na)?;
            // R tells NA from NaN in match(): left to R
            if x.iter().chain(t.iter()).any(|v| v.is_nan()) {
                return Err(Decline("%in% meets NA or NaN doubles"));
            }
            x.iter().map(|v| t.contains(v) as i32).collect()
        }
    };
    Ok(Vals::Lgl(Cow::Owned(out)))
}

/// Coerce a `prob` vector (double, integer, or logical) to `Vec<f64>` (`NA_INT` -> `NaN`).
fn prob_vec(v: &Vals) -> R<Vec<f64>> {
    match v {
        Vals::Dbl(x) => Ok(x.to_vec()),
        Vals::Int(x) | Vals::Lgl(x) => Ok(x
            .iter()
            .map(|&k| if k == NA_INT { f64::NAN } else { f64::from(k) })
            .collect()),
        Vals::Str(_) => Err(Decline("sample() prob of strings")),
    }
}

/// `sample(x, size, replace, prob)`: `sample.int(x, ...)` for one whole number
/// `x >= 1`, else `x[sample.int(length(x), ...)]`.
fn sample<'a>(
    x: Vals<'a>,
    size: Option<usize>,
    replace: bool,
    prob: Option<&[f64]>,
    h: &mut dyn Host,
) -> R<Vals<'a>> {
    let one_num = x.len() == 1 && matches!(x, Vals::Int(_) | Vals::Dbl(_));
    if one_num {
        let v = match &x {
            Vals::Int(v) if v[0] != NA_INT => Some(f64::from(v[0])),
            Vals::Dbl(v) => Some(v[0]),
            _ => None,
        };
        if let Some(v) = v.filter(|v| v.is_finite() && *v >= 1.0) {
            if v.fract() != 0.0 || v > i32::MAX as f64 {
                return Err(Decline("sample() of a number that is not whole"));
            }
            let nv = v as usize;
            let sz = size.unwrap_or(nv);
            let idx = match prob {
                Some(p) => h.sample_int_prob(nv, sz, replace, p)?,
                None if replace => h.unif_index(v, sz)?,
                None => h.sample_int(nv, sz, false)?,
            };
            return Ok(Vals::Int(Cow::Owned(idx)));
        }
    }
    if x.is_empty() || x.len() > i32::MAX as usize {
        return Err(Decline("sample() of an empty vector"));
    }
    let m = x.len();
    let sz = size.unwrap_or(m);
    let idx = match prob {
        Some(p) => h.sample_int_prob(m, sz, replace, p)?,
        None if replace => h.unif_index(m as f64, sz)?,
        None => h.sample_int(m, sz, false)?,
    };
    let ix = Vals::Int(Cow::Owned(idx));
    index(x, &ix, h)
}

/// The elements of `v` where `c` is `TRUE`, and `na` where it is `NA`.
fn keep_where<T: Copy>(v: &[T], c: &[i32], na: T) -> Vec<T> {
    let mut out = Vec::with_capacity(c.iter().filter(|&&k| k != 0).count());
    out.extend(
        v.iter()
            .zip(c)
            .filter(|&(_, &k)| k != 0)
            .map(|(&x, &k)| if k == NA_INT { na } else { x }),
    );
    out
}

/// R's `sort.list(order(x, runif(length(x))))`: ties broken by one draw each.
fn rank_random<'a>(x: Vals<'a>, h: &mut dyn Host) -> R<Vals<'a>> {
    let key: Vec<f64> = match &x {
        Vals::Dbl(v) if !v.iter().any(|x| x.is_nan()) => v.to_vec(),
        Vals::Int(v) | Vals::Lgl(v) if !v.contains(&NA_INT) => {
            v.iter().map(|&x| f64::from(x)).collect()
        }
        _ => return Err(Decline("rank() of strings or missing values")),
    };
    let u = h.runif(key.len())?;
    let mut order: Vec<usize> = (0..key.len()).collect();
    // `partial_cmp`, so that -0 and 0 tie as they do in R
    order.sort_by(|&a, &b| {
        let by_key = key[a].partial_cmp(&key[b]);
        by_key
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| u[a].total_cmp(&u[b]))
    });
    let mut rank = vec![0; key.len()];
    for (r, &i) in order.iter().enumerate() {
        rank[i] = r as i32 + 1;
    }
    Ok(Vals::Int(Cow::Owned(rank)))
}

/// `x[i]` for positive whole indices (`NA` or past the end gives `NA`) or a
/// logical `i`, recycled over `x` (`NA`, or `TRUE` past the end, gives `NA`).
fn index<'a>(x: Vals<'a>, i: &Vals, h: &dyn Host) -> R<Vals<'a>> {
    let m = x.len();
    // `x[cond]`, one condition per element: kept without a list of positions
    if let Vals::Lgl(c) = i {
        if c.len() == m {
            return Ok(index_lgl(x, c, h));
        }
    }
    // one pass over the positions (checked first), no list of them in between
    Ok(match i {
        Vals::Int(v) => {
            if v.iter().any(|&k| k != NA_INT && k < 1) {
                return Err(Decline("an index that is not positive"));
            }
            gather(&x, v, h, |k| match k {
                NA_INT => usize::MAX,
                k => k as usize - 1,
            })
        }
        Vals::Dbl(v) => {
            if !v.iter().all(|&k| k.is_finite() && k >= 1.0) {
                return Err(Decline("an index that is not a positive number"));
            }
            // (`as` saturates: a huge index stays past the end)
            gather(&x, v, h, |k| k.trunc() as usize - 1)
        }
        Vals::Lgl(v) => {
            let len = if v.is_empty() { 0 } else { m.max(v.len()) };
            let pos: Vec<usize> = (0..len)
                .filter_map(|j| match v[j % v.len()] {
                    0 => None,
                    NA_INT => Some(usize::MAX),
                    _ => Some(j),
                })
                .collect();
            gather(&x, &pos, h, |j| j)
        }
        _ => return Err(Decline("an index that is not a number")),
    })
}

/// `x[at(k)]` for each `k`: `NA` where the position is past the end.
fn gather<'a, K: Copy>(x: &Vals, k: &[K], h: &dyn Host, at: impl Fn(K) -> usize) -> Vals<'a> {
    fn take<T: Copy, K: Copy>(v: &[T], k: &[K], at: impl Fn(K) -> usize, na: T) -> Vec<T> {
        k.iter()
            .map(|&k| v.get(at(k)).copied().unwrap_or(na))
            .collect()
    }
    match x {
        Vals::Dbl(v) => Vals::Dbl(Cow::Owned(take(v, k, at, h.na_real()))),
        Vals::Int(v) => Vals::Int(Cow::Owned(take(v, k, at, NA_INT))),
        Vals::Lgl(v) => Vals::Lgl(Cow::Owned(take(v, k, at, NA_INT))),
        Vals::Str(v) => Vals::Str(Cow::Owned(take(v, k, at, h.na_str()))),
    }
}

fn unary<'a>(op: Un, x: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    Ok(match (op, x) {
        (Un::Neg, Vals::Dbl(v)) => Vals::Dbl(Cow::Owned(v.iter().map(|&x| -x).collect())),
        (Un::Neg, Vals::Int(v) | Vals::Lgl(v)) => Vals::Int(Cow::Owned(
            v.iter()
                .map(|&x| if x == NA_INT { NA_INT } else { -x })
                .collect(),
        )),
        (Un::Not, Vals::Lgl(v)) => Vals::Lgl(Cow::Owned(
            v.iter()
                .map(|&x| if x == NA_INT { NA_INT } else { (x == 0) as i32 })
                .collect(),
        )),
        (Un::IsNa, v) => {
            let out: Vec<i32> = match &v {
                Vals::Dbl(d) => d.iter().map(|x| x.is_nan() as i32).collect(),
                Vals::Int(i) | Vals::Lgl(i) => i.iter().map(|&x| (x == NA_INT) as i32).collect(),
                Vals::Str(s) => {
                    let na = h.na_str();
                    s.iter().map(|&x| (x == na) as i32).collect()
                }
            };
            Vals::Lgl(Cow::Owned(out))
        }
        (Un::IsFinite, v) => {
            let out: Vec<i32> = match &v {
                Vals::Dbl(d) => d.iter().map(|x| x.is_finite() as i32).collect(),
                Vals::Int(i) | Vals::Lgl(i) => i.iter().map(|&x| (x != NA_INT) as i32).collect(),
                Vals::Str(s) => vec![0; s.len()],
            };
            Vals::Lgl(Cow::Owned(out))
        }
        (Un::IsInfinite, v) => {
            let out: Vec<i32> = match &v {
                Vals::Dbl(d) => d.iter().map(|x| x.is_infinite() as i32).collect(),
                Vals::Int(i) | Vals::Lgl(i) => vec![0; i.len()],
                Vals::Str(s) => vec![0; s.len()],
            };
            Vals::Lgl(Cow::Owned(out))
        }
        (Un::IsNaN, v) => {
            let out: Vec<i32> = match &v {
                Vals::Dbl(d) => {
                    let na_low = h.na_real().to_bits() & 0xFFFF_FFFF;
                    d.iter()
                        .map(|x| (x.is_nan() && (x.to_bits() & 0xFFFF_FFFF) != na_low) as i32)
                        .collect()
                }
                Vals::Int(i) | Vals::Lgl(i) => vec![0; i.len()],
                Vals::Str(s) => vec![0; s.len()],
            };
            Vals::Lgl(Cow::Owned(out))
        }
        _ => return Err(Decline("unary operator on an unsupported type")),
    })
}

fn binary<'a>(op: Bin, a: Vals<'a>, b: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    // an empty operand (an emptied population) gives an empty result, as in R
    let n = if a.is_empty() || b.is_empty() {
        0
    } else {
        common_len(&[a.len(), b.len()])?
    };
    match op {
        Bin::And | Bin::Or => {
            let (Vals::Lgl(x), Vals::Lgl(y)) = (&a, &b) else {
                return Err(Decline("`&`/`|` of non-logical values"));
            };
            let out = if op == Bin::And {
                map2(x, y, |p, q| {
                    if p == 0 || q == 0 {
                        0
                    } else if p == NA_INT || q == NA_INT {
                        NA_INT
                    } else {
                        1
                    }
                })
            } else {
                map2(x, y, |p, q| {
                    if p == 1 || q == 1 {
                        1
                    } else if p == NA_INT || q == NA_INT {
                        NA_INT
                    } else {
                        0
                    }
                })
            };
            Ok(Vals::Lgl(Cow::Owned(out)))
        }
        Bin::Eq | Bin::Ne | Bin::Lt | Bin::Gt | Bin::Le | Bin::Ge => compare(op, a, b, n, h),
        Bin::Add | Bin::Sub | Bin::Mul if a.rank() <= 1 && b.rank() <= 1 => {
            let (Vals::Lgl(x) | Vals::Int(x), Vals::Lgl(y) | Vals::Int(y)) = (&a, &b) else {
                unreachable!()
            };
            let mut out = Vec::with_capacity(n);
            for i in 0..n {
                let (p, q) = (at(x, i), at(y, i));
                if p == NA_INT || q == NA_INT {
                    out.push(NA_INT);
                    continue;
                }
                let r = match op {
                    Bin::Add => p as i64 + q as i64,
                    Bin::Sub => p as i64 - q as i64,
                    _ => p as i64 * q as i64,
                };
                match i32::try_from(r) {
                    Ok(r) if r != NA_INT => out.push(r),
                    _ => return Err(Decline("integer overflow warns")),
                }
            }
            Ok(Vals::Int(Cow::Owned(out)))
        }
        Bin::Div if a.rank() <= 1 && b.rank() <= 1 => {
            // integer / integer: R gives its NA_real_ itself for an NA operand
            // (differential test), not the NaN the hardware makes of it
            let (Vals::Lgl(x) | Vals::Int(x), Vals::Lgl(y) | Vals::Int(y)) = (&a, &b) else {
                unreachable!()
            };
            let na = h.na_real();
            Ok(Vals::Dbl(Cow::Owned(
                (0..n)
                    .map(|i| {
                        let (p, q) = (at(x, i), at(y, i));
                        if p == NA_INT || q == NA_INT {
                            na
                        } else {
                            p as f64 / q as f64
                        }
                    })
                    .collect(),
            )))
        }
        Bin::Add | Bin::Sub | Bin::Mul | Bin::Div => {
            let na = h.na_real();
            let x = as_dbl(a, na)?;
            let y = as_dbl(b, na)?;
            let out = match op {
                Bin::Add => map2(&x, &y, |p, q| p + q),
                Bin::Sub => map2(&x, &y, |p, q| p - q),
                Bin::Mul => map2(&x, &y, |p, q| p * q),
                _ => map2(&x, &y, |p, q| p / q),
            };
            Ok(Vals::Dbl(Cow::Owned(out)))
        }
    }
}

fn compare<'a>(op: Bin, a: Vals<'a>, b: Vals<'a>, n: usize, h: &dyn Host) -> R<Vals<'a>> {
    if let Some(out) = compare_one(op, &a, &b, h) {
        return Ok(Vals::Lgl(Cow::Owned(out)));
    }
    let out: Vec<i32> = match (&a, &b) {
        (Vals::Str(x), Vals::Str(y)) => {
            if !matches!(op, Bin::Eq | Bin::Ne) {
                return Err(Decline("string ordering depends on the locale"));
            }
            let na = h.na_str();
            let mut out = Vec::with_capacity(n);
            // a column repeats a few strings: each is checked for ASCII once
            let mut seen: Vec<(usize, bool)> = Vec::new();
            let mut ascii = |s: usize| match seen.iter().find(|e| e.0 == s) {
                Some(e) => e.1,
                None => {
                    let a = h.str_ascii(s);
                    seen.push((s, a));
                    a
                }
            };
            for i in 0..n {
                let (p, q) = (at(x, i), at(y, i));
                let v = if p == na || q == na {
                    NA_INT
                } else if p == q {
                    (op == Bin::Eq) as i32
                } else if ascii(p) && ascii(q) {
                    (op == Bin::Ne) as i32
                } else {
                    return Err(Decline("comparison of non-ASCII strings"));
                };
                out.push(v);
            }
            out
        }
        (Vals::Str(_), _) | (_, Vals::Str(_)) => {
            return Err(Decline("string compared with a number"));
        }
        (Vals::Int(x) | Vals::Lgl(x), Vals::Int(y) | Vals::Lgl(y)) => {
            cmp_vec(op, x, y, |v: i32| v == NA_INT)
        }
        _ => {
            let na = h.na_real();
            let x = as_dbl(a, na)?;
            let y = as_dbl(b, na)?;
            cmp_vec(op, &x, &y, |v: f64| v.is_nan())
        }
    };
    Ok(Vals::Lgl(Cow::Owned(out)))
}

/// `==`/`!=` against one ASCII string (`.group == "firm"`), a pointer test per
/// element: R keeps one CHARSXP per ASCII string, and no other string equals it.
fn compare_one(op: Bin, a: &Vals, b: &Vals, h: &dyn Host) -> Option<Vec<i32>> {
    let (Vals::Str(x), Vals::Str(y)) = (a, b) else {
        return None;
    };
    let (many, s) = match (x.len(), y.len()) {
        (_, 1) => (x, y[0]),
        (1, _) => (y, x[0]),
        _ => return None,
    };
    let na = h.na_str();
    if !matches!(op, Bin::Eq | Bin::Ne) || s == na || !h.str_ascii(s) {
        return None;
    }
    let eq = op == Bin::Eq;
    Some(
        many.iter()
            .map(|&p| {
                if p == na {
                    NA_INT
                } else {
                    i32::from((p == s) == eq)
                }
            })
            .collect(),
    )
}

/// A comparison over operands of length 1 or `n`: `NA` where either is missing.
fn cmp_vec<T: PartialOrd + Copy>(op: Bin, x: &[T], y: &[T], na: impl Fn(T) -> bool) -> Vec<i32> {
    let g = |p: T, q: T, r: bool| if na(p) || na(q) { NA_INT } else { r as i32 };
    match op {
        Bin::Lt => map2(x, y, |p, q| g(p, q, p < q)),
        Bin::Gt => map2(x, y, |p, q| g(p, q, p > q)),
        Bin::Le => map2(x, y, |p, q| g(p, q, p <= q)),
        Bin::Ge => map2(x, y, |p, q| g(p, q, p >= q)),
        Bin::Eq => map2(x, y, |p, q| g(p, q, p == q)),
        _ => map2(x, y, |p, q| g(p, q, p != q)),
    }
}

/// `case_when()`'s pick per row: the first value whose condition is `TRUE`, else
/// the default, else `na`.
fn pick<T: Copy>(n: usize, conds: &[&[i32]], vals: &[&[T]], def: Option<&[T]>, na: T) -> Vec<T> {
    // column by column, the last condition first, so the first `TRUE` one wins as
    // it does row by row; each pass is a branch-free select (`NA` is no match)
    let mut out: Vec<T> = match def {
        Some(d) if d.len() == n => d.to_vec(),
        Some(d) => vec![d[0]; n],
        None => vec![na; n],
    };
    for (c, v) in conds.iter().zip(vals).rev() {
        if c.len() != n {
            if c[0] == 1 {
                for (i, o) in out.iter_mut().enumerate() {
                    *o = at(v, i);
                }
            }
        } else if v.len() != n {
            let x = v[0];
            for (o, &ci) in out.iter_mut().zip(c.iter()) {
                *o = if ci == 1 { x } else { *o };
            }
        } else {
            for ((o, &ci), &vi) in out.iter_mut().zip(c.iter()).zip(v.iter()) {
                *o = if ci == 1 { vi } else { *o };
            }
        }
    }
    out
}

/// `if_else()`'s pick per row.
fn pick2<T: Copy>(c: &[i32], t: &[T], f: &[T], na: T) -> Vec<T> {
    // a select per row, no recycling test in the loop (conditions are often random)
    let sel = |ci: i32, tv: T, fv: T| {
        let v = if ci == 0 { fv } else { tv };
        if ci == NA_INT {
            na
        } else {
            v
        }
    };
    let n = c.len();
    // the lazy callers pass an empty slice for a branch no row takes
    let (t0, f0) = (
        t.first().copied().unwrap_or(na),
        f.first().copied().unwrap_or(na),
    );
    match (t.len() == n, f.len() == n) {
        (true, true) => c
            .iter()
            .zip(t)
            .zip(f)
            .map(|((&ci, &tv), &fv)| sel(ci, tv, fv))
            .collect(),
        (true, false) => {
            let fv = f0;
            c.iter().zip(t).map(|(&ci, &tv)| sel(ci, tv, fv)).collect()
        }
        (false, true) => {
            let tv = t0;
            c.iter().zip(f).map(|(&ci, &fv)| sel(ci, tv, fv)).collect()
        }
        (false, false) => {
            let (tv, fv) = (t0, f0);
            c.iter().map(|&ci| sel(ci, tv, fv)).collect()
        }
    }
}

fn if_else<'a>(c: Vals<'a>, t: Vals<'a>, f: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    let Vals::Lgl(cv) = &c else {
        return Err(Decline("if_else() condition is not logical"));
    };
    let n = cv.len();
    if [t.len(), f.len()].iter().any(|&l| l != 1 && l != n) {
        return Err(Decline("if_else() branch of the wrong size"));
    }
    let to = common_type(&[&t, &f])?;
    let tf = [cast(t, to, h)?, cast(f, to, h)?];
    Ok(match to {
        0 => {
            let v = typed!(tf, Lgl);
            Vals::Lgl(Cow::Owned(pick2(cv, v[0], v[1], NA_INT)))
        }
        1 => {
            let v = typed!(tf, Int);
            Vals::Int(Cow::Owned(pick2(cv, v[0], v[1], NA_INT)))
        }
        2 => {
            let v = typed!(tf, Dbl);
            Vals::Dbl(Cow::Owned(pick2(cv, v[0], v[1], h.na_real())))
        }
        _ => {
            let v = typed!(tf, Str);
            Vals::Str(Cow::Owned(pick2(cv, v[0], v[1], h.na_str())))
        }
    })
}

/// The common size of `lens` as `vec_size_common()` finds it (1 if all are 1).
fn size_common(lens: &[usize]) -> R<usize> {
    let mut s = 1usize;
    for &l in lens {
        if l != 1 {
            if s != 1 && s != l {
                return Err(Decline("case_when() inputs of different sizes"));
            }
            s = l;
        }
    }
    Ok(s)
}

fn case_when<'a>(
    conds: Vec<Vals<'a>>,
    vals: Vec<Vals<'a>>,
    def: Option<Vals<'a>>,
    h: &dyn Host,
) -> R<Vals<'a>> {
    if conds.iter().chain(vals.iter()).any(|v| v.is_empty()) {
        return Err(Decline("zero-length case_when() input"));
    }
    // dplyr 1.2's case_when_size_common(): conditions and values sized apart
    let sc = size_common(&conds.iter().map(Vals::len).collect::<Vec<_>>())?;
    let sv = size_common(&vals.iter().map(Vals::len).collect::<Vec<_>>())?;
    let n = match (sc, sv) {
        (1, 1) => 1,
        (1, _) => return Err(Decline("case_when() scalar condition, vector value warns")),
        (c, 1) => c,
        (c, v) if c == v => c,
        _ => return Err(Decline("case_when() sizes differ")),
    };
    if let Some(d) = &def {
        if d.len() != 1 && d.len() != n {
            return Err(Decline("case_when() .default of the wrong size"));
        }
    }
    let mut cs = Vec::with_capacity(conds.len());
    for c in &conds {
        match c {
            Vals::Lgl(v) => cs.push(v),
            _ => return Err(Decline("case_when() condition is not logical")),
        }
    }
    let mut all: Vec<&Vals> = vals.iter().collect();
    if let Some(d) = &def {
        all.push(d);
    }
    let to = common_type(&all)?;
    let mut vs = Vec::with_capacity(vals.len());
    for v in vals {
        vs.push(cast(v, to, h)?);
    }
    let def = match def {
        Some(d) => Some(cast(d, to, h)?),
        None => None,
    };
    // an NA condition is no match
    let cs: Vec<&[i32]> = cs.iter().map(|c| &c[..]).collect();
    let def: Vec<Vals> = def.into_iter().collect();
    Ok(match to {
        0 => Vals::Lgl(Cow::Owned(pick(
            n,
            &cs,
            &typed!(vs, Lgl),
            typed!(def, Lgl).first().copied(),
            NA_INT,
        ))),
        1 => Vals::Int(Cow::Owned(pick(
            n,
            &cs,
            &typed!(vs, Int),
            typed!(def, Int).first().copied(),
            NA_INT,
        ))),
        2 => Vals::Dbl(Cow::Owned(pick(
            n,
            &cs,
            &typed!(vs, Dbl),
            typed!(def, Dbl).first().copied(),
            h.na_real(),
        ))),
        _ => Vals::Str(Cow::Owned(pick(
            n,
            &cs,
            &typed!(vs, Str),
            typed!(def, Str).first().copied(),
            h.na_str(),
        ))),
    })
}

fn pminmax<'a>(max: bool, vals: Vec<Vals<'a>>, h: &dyn Host) -> R<Vals<'a>> {
    if vals.len() < 2 {
        return Err(Decline("pmin()/pmax() with one argument"));
    }
    let n = common_len(&vals.iter().map(Vals::len).collect::<Vec<_>>())?;
    let to = vals.iter().map(Vals::rank).max().unwrap_or(0);
    if to == 3 {
        return Err(Decline("pmin()/pmax() of strings"));
    }
    if to <= 1 {
        let ints: Vec<&[i32]> = vals
            .iter()
            .map(|v| match v {
                Vals::Lgl(x) | Vals::Int(x) => &x[..],
                _ => unreachable!(),
            })
            .collect();
        let out = (0..n)
            .map(|i| {
                let mut r = at(ints[0], i);
                for x in &ints[1..] {
                    let q = at(x, i);
                    if r == NA_INT || q == NA_INT {
                        return NA_INT;
                    }
                    if (max && q > r) || (!max && q < r) {
                        r = q;
                    }
                }
                r
            })
            .collect();
        return Ok(Vals::Int(Cow::Owned(out)));
    }
    let na = h.na_real();
    let mut ds = Vec::with_capacity(vals.len());
    for v in vals {
        ds.push(as_dbl(v, na)?);
    }
    let out = (0..n)
        .map(|i| {
            let mut r = at(&ds[0], i);
            for d in &ds[1..] {
                let q = at(d, i);
                if pminmax_takes(max, r, q) {
                    r = q;
                }
            }
            r
        })
        .collect();
    Ok(Vals::Dbl(Cow::Owned(out)))
}

/// Does `pmax()` / `pmin()` move on from `r` to the next argument's `q`? The first
/// of equal values is kept (pmin(0, -0) is 0, pmin(-0, 0) is -0) and the last
/// missing one (pmax(NA, NaN) is NaN, pmax(NaN, NA) is NA).
#[inline(always)]
pub(crate) fn pminmax_takes(max: bool, r: f64, q: f64) -> bool {
    q.is_nan() || (max && q > r) || (!max && q < r)
}

/// Reusable buffer arena for [`FastDblProg`], eliminating per-chunk allocations.
#[derive(Default)]
pub struct FastScratch {
    dbl: Vec<Vec<f64>>,
    lgl: Vec<Vec<i32>>,
}

impl FastScratch {
    fn ensure(&mut self, n_dbl: usize, n_lgl: usize) {
        if self.dbl.len() < n_dbl {
            self.dbl.resize_with(n_dbl, Vec::new);
        }
        if self.lgl.len() < n_lgl {
            self.lgl.resize_with(n_lgl, Vec::new);
        }
    }
}

#[derive(Clone, Copy)]
enum DblSrc {
    Input(usize),
    Reg(usize),
    Const(f64),
    LglReg(usize),
    ConstLgl(i32),
}

impl PartialEq for DblSrc {
    fn eq(&self, other: &Self) -> bool {
        match (*self, *other) {
            (DblSrc::Input(a), DblSrc::Input(b)) => a == b,
            (DblSrc::Reg(a), DblSrc::Reg(b)) => a == b,
            (DblSrc::Const(a), DblSrc::Const(b)) => a.to_bits() == b.to_bits(),
            (DblSrc::LglReg(a), DblSrc::LglReg(b)) => a == b,
            (DblSrc::ConstLgl(a), DblSrc::ConstLgl(b)) => a == b,
            _ => false,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum LglSrc {
    Reg(usize),
    Const(i32),
}

#[derive(Clone, Copy)]
enum FastVal {
    Dbl(DblSrc),
    Lgl(LglSrc),
    IntConst(i32),
}

enum FastOp {
    BinDbl(Bin, DblSrc, DblSrc, usize),
    CmpDbl(Bin, DblSrc, DblSrc, usize),
    BinLgl(bool, LglSrc, LglSrc, usize),
    NegDbl(DblSrc, usize),
    NotLgl(LglSrc, usize),
    Round0(DblSrc, usize),
    LibmOp(Libm, DblSrc, usize),
    AbsDbl(DblSrc, usize),
    Pow2(DblSrc, usize),
    PMinMaxDbl(bool, Vec<DblSrc>, usize),
}

/// Output slot produced by [`FastDblProg::eval`].
#[derive(Clone, Copy)]
pub enum FastOut {
    InputDbl(usize),
    RegDbl(usize),
    ConstDbl(f64),
    RegLgl(usize),
    ConstLgl(i32),
}

impl FastOut {
    /// Borrow the evaluated output slice (zero copy for inputs and registers).
    pub fn as_vals<'a>(&self, ins: &'a [Vals<'a>], scratch: &'a FastScratch) -> Vals<'a> {
        match *self {
            FastOut::InputDbl(k) => match &ins[k] {
                Vals::Dbl(x) => Vals::Dbl(Cow::Borrowed(&x[..])),
                _ => unreachable!("FastDblProg::can_run checked input types"),
            },
            FastOut::RegDbl(r) => Vals::Dbl(Cow::Borrowed(&scratch.dbl[r])),
            FastOut::ConstDbl(v) => Vals::Dbl(Cow::Owned(vec![v])),
            FastOut::RegLgl(r) => Vals::Lgl(Cow::Borrowed(&scratch.lgl[r])),
            FastOut::ConstLgl(v) => Vals::Lgl(Cow::Owned(vec![v])),
        }
    }
}

/// Pre-compiled flat evaluator for pure numeric elementwise rules over `Dbl`
/// inputs, preserving CSE sharing without per-node heap allocations.
pub struct FastDblProg {
    used_inputs: Vec<usize>,
    n_dbl_regs: usize,
    n_lgl_regs: usize,
    ops: Vec<FastOp>,
    outputs: Vec<FastOut>,
}

struct FastCompile {
    used_inputs: Vec<usize>,
    n_dbl_regs: usize,
    n_lgl_regs: usize,
    ops: Vec<FastOp>,
    cse: Vec<Option<FastVal>>,
}

impl FastCompile {
    fn alloc_dbl(&mut self) -> usize {
        let r = self.n_dbl_regs;
        self.n_dbl_regs += 1;
        r
    }

    fn alloc_lgl(&mut self) -> usize {
        let r = self.n_lgl_regs;
        self.n_lgl_regs += 1;
        r
    }

    fn emit_dbl(
        &mut self,
        make: impl FnOnce(usize) -> FastOp,
        hit: impl Fn(&FastOp) -> Option<usize>,
    ) -> FastVal {
        if let Some(r) = self.ops.iter().find_map(hit) {
            return FastVal::Dbl(DblSrc::Reg(r));
        }
        let r = self.alloc_dbl();
        self.ops.push(make(r));
        FastVal::Dbl(DblSrc::Reg(r))
    }

    fn emit_lgl(
        &mut self,
        make: impl FnOnce(usize) -> FastOp,
        hit: impl Fn(&FastOp) -> Option<usize>,
    ) -> FastVal {
        if let Some(r) = self.ops.iter().find_map(hit) {
            return FastVal::Lgl(LglSrc::Reg(r));
        }
        let r = self.alloc_lgl();
        self.ops.push(make(r));
        FastVal::Lgl(LglSrc::Reg(r))
    }

    fn as_dbl_src(v: FastVal) -> Option<DblSrc> {
        match v {
            FastVal::Dbl(s) => Some(s),
            FastVal::Lgl(LglSrc::Reg(r)) => Some(DblSrc::LglReg(r)),
            FastVal::Lgl(LglSrc::Const(c)) => Some(DblSrc::ConstLgl(c)),
            FastVal::IntConst(k) => Some(if k == NA_INT {
                DblSrc::ConstLgl(NA_INT)
            } else {
                DblSrc::Const(f64::from(k))
            }),
        }
    }

    fn compile_node(&mut self, node: &Node) -> Option<FastVal> {
        match node {
            Node::Cse(slot, _, inner) => {
                if *slot < self.cse.len() {
                    if let Some(hit) = self.cse[*slot] {
                        return Some(hit);
                    }
                } else {
                    self.cse.resize(*slot + 1, None);
                }
                let val = self.compile_node(inner)?;
                self.cse[*slot] = Some(val);
                Some(val)
            }
            Node::Input(k) => {
                if !self.used_inputs.contains(k) {
                    self.used_inputs.push(*k);
                }
                Some(FastVal::Dbl(DblSrc::Input(*k)))
            }
            Node::Const(Konst::Dbl(v)) => Some(FastVal::Dbl(DblSrc::Const(*v))),
            Node::Const(Konst::Lgl(v)) => Some(FastVal::Lgl(LglSrc::Const(*v))),
            Node::Const(Konst::Int(v)) => Some(FastVal::IntConst(*v)),
            Node::Unary(Un::Neg, x) => match self.compile_node(x)? {
                FastVal::Dbl(s) => Some(self.emit_dbl(
                    |r| FastOp::NegDbl(s, r),
                    |o| match o {
                        FastOp::NegDbl(a, r) if *a == s => Some(*r),
                        _ => None,
                    },
                )),
                FastVal::IntConst(k) => {
                    Some(FastVal::IntConst(if k == NA_INT { NA_INT } else { -k }))
                }
                FastVal::Lgl(_) => None,
            },
            Node::Unary(Un::Not, x) => match self.compile_node(x)? {
                FastVal::Lgl(s) => Some(self.emit_lgl(
                    |r| FastOp::NotLgl(s, r),
                    |o| match o {
                        FastOp::NotLgl(a, r) if *a == s => Some(*r),
                        _ => None,
                    },
                )),
                _ => None,
            },
            Node::Bin(op, a, b) => {
                let va = self.compile_node(a)?;
                let vb = self.compile_node(b)?;
                match op {
                    Bin::Add | Bin::Sub | Bin::Mul | Bin::Div => {
                        if !matches!(va, FastVal::Dbl(_)) && !matches!(vb, FastVal::Dbl(_)) {
                            return None;
                        }
                        let (sa, sb) = (Self::as_dbl_src(va)?, Self::as_dbl_src(vb)?);
                        let bop = *op;
                        Some(self.emit_dbl(
                            |r| FastOp::BinDbl(bop, sa, sb, r),
                            |o| match o {
                                FastOp::BinDbl(p, x, y, r) if *p == bop && *x == sa && *y == sb => {
                                    Some(*r)
                                }
                                _ => None,
                            },
                        ))
                    }
                    Bin::Lt | Bin::Le | Bin::Gt | Bin::Ge | Bin::Eq | Bin::Ne => {
                        if !matches!(va, FastVal::Dbl(_)) && !matches!(vb, FastVal::Dbl(_)) {
                            return None;
                        }
                        let (sa, sb) = (Self::as_dbl_src(va)?, Self::as_dbl_src(vb)?);
                        let bop = *op;
                        Some(self.emit_lgl(
                            |r| FastOp::CmpDbl(bop, sa, sb, r),
                            |o| match o {
                                FastOp::CmpDbl(p, x, y, r) if *p == bop && *x == sa && *y == sb => {
                                    Some(*r)
                                }
                                _ => None,
                            },
                        ))
                    }
                    Bin::And | Bin::Or => match (va, vb) {
                        (FastVal::Lgl(sa), FastVal::Lgl(sb)) => {
                            let is_or = *op == Bin::Or;
                            Some(self.emit_lgl(
                                |r| FastOp::BinLgl(is_or, sa, sb, r),
                                |o| match o {
                                    FastOp::BinLgl(p, x, y, r)
                                        if *p == is_or && *x == sa && *y == sb =>
                                    {
                                        Some(*r)
                                    }
                                    _ => None,
                                },
                            ))
                        }
                        _ => None,
                    },
                }
            }
            Node::Fun(Fun::Round(false), args) if args.len() == 2 => {
                let is_zero = matches!(
                    &args[1],
                    Node::Const(Konst::Dbl(d)) if *d == 0.0
                ) || matches!(&args[1], Node::Const(Konst::Int(0)));
                if !is_zero {
                    return None;
                }
                let src = Self::as_dbl_src(self.compile_node(&args[0])?)?;
                Some(self.emit_dbl(
                    |r| FastOp::Round0(src, r),
                    |o| match o {
                        FastOp::Round0(a, r) if *a == src => Some(*r),
                        _ => None,
                    },
                ))
            }
            Node::Fun(Fun::Pow, args) if args.len() == 2 => {
                let is_two = matches!(
                    &args[1],
                    Node::Const(Konst::Dbl(d)) if *d == 2.0
                ) || matches!(&args[1], Node::Const(Konst::Int(2)));
                if !is_two {
                    return None;
                }
                let FastVal::Dbl(src) = self.compile_node(&args[0])? else {
                    return None;
                };
                Some(self.emit_dbl(
                    |r| FastOp::Pow2(src, r),
                    |o| match o {
                        FastOp::Pow2(a, r) if *a == src => Some(*r),
                        _ => None,
                    },
                ))
            }
            Node::Libm(f, x) => {
                let src = Self::as_dbl_src(self.compile_node(x)?)?;
                let lf = *f;
                Some(self.emit_dbl(
                    |r| FastOp::LibmOp(lf, src, r),
                    |o| match o {
                        FastOp::LibmOp(p, a, r) if *p == lf && *a == src => Some(*r),
                        _ => None,
                    },
                ))
            }
            Node::Abs(x) => match self.compile_node(x)? {
                FastVal::Dbl(src) => Some(self.emit_dbl(
                    |r| FastOp::AbsDbl(src, r),
                    |o| match o {
                        FastOp::AbsDbl(a, r) if *a == src => Some(*r),
                        _ => None,
                    },
                )),
                _ => None,
            },
            Node::PMinMax(is_max, args) if args.len() >= 2 => {
                let mut vals = Vec::with_capacity(args.len());
                for a in args {
                    vals.push(self.compile_node(a)?);
                }
                if !vals.iter().any(|v| matches!(v, FastVal::Dbl(_))) {
                    return None;
                }
                let srcs = vals
                    .into_iter()
                    .map(Self::as_dbl_src)
                    .collect::<Option<Vec<_>>>()?;
                let r = self.alloc_dbl();
                self.ops.push(FastOp::PMinMaxDbl(*is_max, srcs, r));
                Some(FastVal::Dbl(DblSrc::Reg(r)))
            }
            _ => None,
        }
    }
}

enum DblSlice<'a> {
    F64(&'a [f64]),
    Lgl(&'a [i32]),
}

impl<'a> DblSlice<'a> {
    #[inline(always)]
    fn len(&self) -> usize {
        match self {
            DblSlice::F64(s) => s.len(),
            DblSlice::Lgl(s) => s.len(),
        }
    }
}

#[inline(always)]
fn resolve_dbl<'a>(
    src: DblSrc,
    ins: &'a [Vals<'a>],
    scratch: &'a FastScratch,
    s_f64: &'a mut [f64; 1],
    s_lgl: &'a mut [i32; 1],
) -> DblSlice<'a> {
    match src {
        DblSrc::Input(k) => match &ins[k] {
            Vals::Dbl(x) => DblSlice::F64(&x[..]),
            _ => unreachable!("can_run checked input types"),
        },
        DblSrc::Reg(r) => DblSlice::F64(&scratch.dbl[r]),
        DblSrc::Const(v) => {
            s_f64[0] = v;
            DblSlice::F64(&s_f64[..])
        }
        DblSrc::LglReg(r) => DblSlice::Lgl(&scratch.lgl[r]),
        DblSrc::ConstLgl(c) => {
            s_lgl[0] = c;
            DblSlice::Lgl(&s_lgl[..])
        }
    }
}

#[inline(always)]
fn resolve_lgl<'a>(src: LglSrc, scratch: &'a FastScratch, s_lgl: &'a mut [i32; 1]) -> &'a [i32] {
    match src {
        LglSrc::Reg(r) => &scratch.lgl[r],
        LglSrc::Const(c) => {
            s_lgl[0] = c;
            &s_lgl[..]
        }
    }
}

#[inline(always)]
fn lgl_to_f64(c: i32, na_real: f64) -> f64 {
    if c == NA_INT {
        na_real
    } else {
        c as f64
    }
}

#[inline(always)]
fn bin_f64_into(op: Bin, a: &[f64], b: &[f64], out: &mut Vec<f64>) {
    out.clear();
    match (a.len(), b.len()) {
        (1, _) => {
            let x = a[0];
            match op {
                Bin::Add => out.extend(b.iter().map(|&y| x + y)),
                Bin::Sub => out.extend(b.iter().map(|&y| x - y)),
                Bin::Mul => out.extend(b.iter().map(|&y| x * y)),
                _ => out.extend(b.iter().map(|&y| x / y)),
            }
        }
        (_, 1) => {
            let y = b[0];
            match op {
                Bin::Add => out.extend(a.iter().map(|&x| x + y)),
                Bin::Sub => out.extend(a.iter().map(|&x| x - y)),
                Bin::Mul => out.extend(a.iter().map(|&x| x * y)),
                _ => out.extend(a.iter().map(|&x| x / y)),
            }
        }
        _ => match op {
            Bin::Add => out.extend(a.iter().zip(b).map(|(&x, &y)| x + y)),
            Bin::Sub => out.extend(a.iter().zip(b).map(|(&x, &y)| x - y)),
            Bin::Mul => out.extend(a.iter().zip(b).map(|(&x, &y)| x * y)),
            _ => out.extend(a.iter().zip(b).map(|(&x, &y)| x / y)),
        },
    }
}

#[inline(always)]
fn cmp_f64_into(op: Bin, a: &[f64], b: &[f64], out: &mut Vec<i32>) {
    out.clear();
    let cmp = |p: f64, q: f64| -> i32 {
        if p.is_nan() || q.is_nan() {
            NA_INT
        } else {
            let ok = match op {
                Bin::Lt => p < q,
                Bin::Le => p <= q,
                Bin::Gt => p > q,
                Bin::Ge => p >= q,
                Bin::Eq => p == q,
                _ => p != q,
            };
            ok as i32
        }
    };
    match (a.len(), b.len()) {
        (1, _) => {
            let x = a[0];
            out.extend(b.iter().map(|&y| cmp(x, y)));
        }
        (_, 1) => {
            let y = b[0];
            out.extend(a.iter().map(|&x| cmp(x, y)));
        }
        _ => out.extend(a.iter().zip(b).map(|(&x, &y)| cmp(x, y))),
    }
}

impl FastDblProg {
    /// Compile `rules` into a zero-alloc numeric program when every rule is a
    /// supported pure elementwise expression.
    pub fn compile(rules: &[Node], cse_slots: usize) -> Option<Self> {
        let mut ctx = FastCompile {
            used_inputs: Vec::new(),
            n_dbl_regs: 0,
            n_lgl_regs: 0,
            ops: Vec::new(),
            cse: vec![None; cse_slots],
        };
        let mut outputs = Vec::with_capacity(rules.len());
        for rule in rules {
            let out = match ctx.compile_node(rule)? {
                FastVal::Dbl(DblSrc::Input(k)) => FastOut::InputDbl(k),
                FastVal::Dbl(DblSrc::Reg(r)) => FastOut::RegDbl(r),
                FastVal::Dbl(DblSrc::Const(v)) => FastOut::ConstDbl(v),
                FastVal::Lgl(LglSrc::Reg(r)) => FastOut::RegLgl(r),
                FastVal::Lgl(LglSrc::Const(v)) => FastOut::ConstLgl(v),
                FastVal::Dbl(DblSrc::LglReg(_) | DblSrc::ConstLgl(_)) | FastVal::IntConst(_) => {
                    return None
                }
            };
            outputs.push(out);
        }
        Some(Self {
            used_inputs: ctx.used_inputs,
            n_dbl_regs: ctx.n_dbl_regs,
            n_lgl_regs: ctx.n_lgl_regs,
            ops: ctx.ops,
            outputs,
        })
    }

    pub fn can_run(&self, ins: &[Vals<'_>], n: usize) -> bool {
        n > 0
            && self
                .used_inputs
                .iter()
                .all(|&k| matches!(ins.get(k), Some(Vals::Dbl(v)) if v.len() == n || v.len() == 1))
    }

    pub fn outputs(&self) -> &[FastOut] {
        &self.outputs
    }

    pub fn eval<'a>(
        &self,
        ins: &[Vals<'a>],
        na_real: f64,
        nan: f64,
        scratch: &mut FastScratch,
    ) -> R<()> {
        scratch.ensure(self.n_dbl_regs, self.n_lgl_regs);
        let na_low = na_real.to_bits() & 0xFFFF_FFFF;
        for op in &self.ops {
            match op {
                FastOp::BinDbl(bop, sa, sb, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    {
                        let (mut a0, mut a1, mut b0, mut b1) = ([0.0], [0], [0.0], [0]);
                        let a = resolve_dbl(*sa, ins, scratch, &mut a0, &mut a1);
                        let b = resolve_dbl(*sb, ins, scratch, &mut b0, &mut b1);
                        match (a, b) {
                            (DblSlice::F64(x), DblSlice::F64(y)) => {
                                bin_f64_into(*bop, x, y, &mut out)
                            }
                            (DblSlice::Lgl(x), DblSlice::F64(y))
                                if x.len() == y.len() && matches!(bop, Bin::Mul) =>
                            {
                                out.clear();
                                out.extend(
                                    x.iter().zip(y).map(|(&c, &v)| lgl_to_f64(c, na_real) * v),
                                );
                            }
                            (DblSlice::F64(x), DblSlice::Lgl(y))
                                if x.len() == y.len() && matches!(bop, Bin::Mul) =>
                            {
                                out.clear();
                                out.extend(
                                    x.iter().zip(y).map(|(&v, &c)| v * lgl_to_f64(c, na_real)),
                                );
                            }
                            (xa, yb) => {
                                // a logical operand becomes a double vector, then the plain loop
                                let conv = |s: &DblSlice<'_>| -> Option<Vec<f64>> {
                                    match s {
                                        DblSlice::F64(_) => None,
                                        DblSlice::Lgl(x) => Some(
                                            x.iter().map(|&c| lgl_to_f64(c, na_real)).collect(),
                                        ),
                                    }
                                };
                                let (cx, cy) = (conv(&xa), conv(&yb));
                                let xs: &[f64] = match (&xa, &cx) {
                                    (DblSlice::F64(x), _) => x,
                                    (_, Some(v)) => v,
                                    _ => unreachable!("a logical operand was converted"),
                                };
                                let ys: &[f64] = match (&yb, &cy) {
                                    (DblSlice::F64(y), _) => y,
                                    (_, Some(v)) => v,
                                    _ => unreachable!("a logical operand was converted"),
                                };
                                bin_f64_into(*bop, xs, ys, &mut out);
                            }
                        }
                    }
                    scratch.dbl[*dst] = out;
                }
                FastOp::CmpDbl(cop, sa, sb, dst) => {
                    let mut out = std::mem::take(&mut scratch.lgl[*dst]);
                    {
                        let (mut a0, mut a1, mut b0, mut b1) = ([0.0], [0], [0.0], [0]);
                        let a = resolve_dbl(*sa, ins, scratch, &mut a0, &mut a1);
                        let b = resolve_dbl(*sb, ins, scratch, &mut b0, &mut b1);
                        match (a, b) {
                            (DblSlice::F64(x), DblSlice::F64(y)) => {
                                cmp_f64_into(*cop, x, y, &mut out)
                            }
                            (xa, yb) => {
                                out.clear();
                                let m = xa.len().max(yb.len());
                                let get = |s: &DblSlice<'_>, i: usize| -> f64 {
                                    match s {
                                        DblSlice::F64(x) => at(x, i),
                                        DblSlice::Lgl(x) => lgl_to_f64(at(x, i), na_real),
                                    }
                                };
                                out.extend((0..m).map(|i| {
                                    let (p, q) = (get(&xa, i), get(&yb, i));
                                    if p.is_nan() || q.is_nan() {
                                        NA_INT
                                    } else {
                                        let ok = match cop {
                                            Bin::Lt => p < q,
                                            Bin::Le => p <= q,
                                            Bin::Gt => p > q,
                                            Bin::Ge => p >= q,
                                            Bin::Eq => p == q,
                                            _ => p != q,
                                        };
                                        ok as i32
                                    }
                                }));
                            }
                        }
                    }
                    scratch.lgl[*dst] = out;
                }
                FastOp::BinLgl(is_or, sa, sb, dst) => {
                    let mut out = std::mem::take(&mut scratch.lgl[*dst]);
                    {
                        let (mut a0, mut b0) = ([0], [0]);
                        let x = resolve_lgl(*sa, scratch, &mut a0);
                        let y = resolve_lgl(*sb, scratch, &mut b0);
                        out.clear();
                        let m = x.len().max(y.len());
                        if *is_or {
                            out.extend((0..m).map(|i| {
                                let (p, q) = (at(x, i), at(y, i));
                                if p == 1 || q == 1 {
                                    1
                                } else if p == NA_INT || q == NA_INT {
                                    NA_INT
                                } else {
                                    0
                                }
                            }));
                        } else {
                            out.extend((0..m).map(|i| {
                                let (p, q) = (at(x, i), at(y, i));
                                if p == 0 || q == 0 {
                                    0
                                } else if p == NA_INT || q == NA_INT {
                                    NA_INT
                                } else {
                                    1
                                }
                            }));
                        }
                    }
                    scratch.lgl[*dst] = out;
                }
                FastOp::NegDbl(src, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    {
                        let (mut a0, mut a1) = ([0.0], [0]);
                        let DblSlice::F64(x) = resolve_dbl(*src, ins, scratch, &mut a0, &mut a1)
                        else {
                            unreachable!("NegDbl expects F64")
                        };
                        out.clear();
                        out.extend(x.iter().map(|&v| -v));
                    }
                    scratch.dbl[*dst] = out;
                }
                FastOp::NotLgl(src, dst) => {
                    let mut out = std::mem::take(&mut scratch.lgl[*dst]);
                    {
                        let mut a0 = [0];
                        let x = resolve_lgl(*src, scratch, &mut a0);
                        out.clear();
                        out.extend(x.iter().map(|&v| {
                            if v == NA_INT {
                                NA_INT
                            } else {
                                (v == 0) as i32
                            }
                        }));
                    }
                    scratch.lgl[*dst] = out;
                }
                FastOp::Round0(src, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    {
                        let (mut a0, mut a1) = ([0.0], [0]);
                        out.clear();
                        match resolve_dbl(*src, ins, scratch, &mut a0, &mut a1) {
                            DblSlice::F64(x) => {
                                if !any_of(x, f64::is_nan) {
                                    out.extend(x.iter().map(|&v| v.round_ties_even()));
                                } else {
                                    out.extend(x.iter().map(|&v| {
                                        if v.is_nan() {
                                            if (v.to_bits() & 0xFFFF_FFFF) == na_low {
                                                na_real
                                            } else {
                                                nan
                                            }
                                        } else {
                                            v.round_ties_even()
                                        }
                                    }));
                                }
                            }
                            DblSlice::Lgl(x) => {
                                out.extend(x.iter().map(|&c| lgl_to_f64(c, na_real)));
                            }
                        }
                    }
                    scratch.dbl[*dst] = out;
                }
                FastOp::LibmOp(f, src, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    let res = {
                        let (mut a0, mut a1) = ([0.0], [0]);
                        match resolve_dbl(*src, ins, scratch, &mut a0, &mut a1) {
                            DblSlice::F64(x) => {
                                if libm_warns(*f, x) {
                                    Err(Decline("a math function where R warns"))
                                } else {
                                    libm_into(*f, x, &mut out);
                                    Ok(())
                                }
                            }
                            DblSlice::Lgl(x) => {
                                out.clear();
                                out.extend(x.iter().map(|&c| lgl_to_f64(c, na_real)));
                                if libm_warns(*f, &out) {
                                    Err(Decline("a math function where R warns"))
                                } else {
                                    let tmp: Vec<f64> = out.clone();
                                    libm_into(*f, &tmp, &mut out);
                                    Ok(())
                                }
                            }
                        }
                    };
                    scratch.dbl[*dst] = out;
                    res?;
                }
                FastOp::AbsDbl(src, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    {
                        let (mut a0, mut a1) = ([0.0], [0]);
                        let DblSlice::F64(x) = resolve_dbl(*src, ins, scratch, &mut a0, &mut a1)
                        else {
                            unreachable!("AbsDbl expects F64")
                        };
                        out.clear();
                        out.extend(x.iter().map(|&v| v.abs()));
                    }
                    scratch.dbl[*dst] = out;
                }
                FastOp::Pow2(src, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    {
                        let (mut a0, mut a1) = ([0.0], [0]);
                        let DblSlice::F64(x) = resolve_dbl(*src, ins, scratch, &mut a0, &mut a1)
                        else {
                            unreachable!("Pow2 expects F64")
                        };
                        out.clear();
                        out.extend(x.iter().map(|&v| v * v));
                    }
                    scratch.dbl[*dst] = out;
                }
                FastOp::PMinMaxDbl(is_max, srcs, dst) => {
                    let mut out = std::mem::take(&mut scratch.dbl[*dst]);
                    let res = (|| -> R<()> {
                        let (mut a0, mut a1) = ([0.0], [0]);
                        out.clear();
                        let first = resolve_dbl(srcs[0], ins, scratch, &mut a0, &mut a1);
                        let mut m = first.len();
                        match first {
                            DblSlice::F64(x) => out.extend_from_slice(x),
                            DblSlice::Lgl(x) => {
                                if x.contains(&NA_INT) {
                                    return Err(Decline(
                                        "NA in a logical argument of pmin()/pmax()",
                                    ));
                                }
                                out.extend(x.iter().map(|&c| c as f64));
                            }
                        }
                        for &s in &srcs[1..] {
                            let (mut b0, mut b1) = ([0.0], [0]);
                            let nxt = resolve_dbl(s, ins, scratch, &mut b0, &mut b1);
                            let nl = nxt.len();
                            if nl != 1 && m == 1 {
                                let v0 = out[0];
                                out.resize(nl, v0);
                                m = nl;
                            }
                            match nxt {
                                DblSlice::F64(y) => {
                                    if y.len() == 1 {
                                        let q = y[0];
                                        for r in out.iter_mut() {
                                            if pminmax_takes(*is_max, *r, q) {
                                                *r = q;
                                            }
                                        }
                                    } else {
                                        for (r, &q) in out.iter_mut().zip(y) {
                                            if pminmax_takes(*is_max, *r, q) {
                                                *r = q;
                                            }
                                        }
                                    }
                                }
                                DblSlice::Lgl(y) => {
                                    if y.contains(&NA_INT) {
                                        return Err(Decline(
                                            "NA in a logical argument of pmin()/pmax()",
                                        ));
                                    }
                                    if y.len() == 1 {
                                        let q = y[0] as f64;
                                        for r in out.iter_mut() {
                                            if pminmax_takes(*is_max, *r, q) {
                                                *r = q;
                                            }
                                        }
                                    } else {
                                        for (r, &c) in out.iter_mut().zip(y) {
                                            let q = c as f64;
                                            if pminmax_takes(*is_max, *r, q) {
                                                *r = q;
                                            }
                                        }
                                    }
                                }
                            }
                        }
                        Ok(())
                    })();
                    scratch.dbl[*dst] = out;
                    res?;
                }
            }
        }
        Ok(())
    }
}

fn reduce<'a>(r: Red, x: Vals<'a>, h: &dyn Host) -> R<Vals<'a>> {
    Ok(match (r, x) {
        (Red::Sum, Vals::Dbl(v)) => Vals::Dbl(Cow::Owned(vec![h.sum(&v)])),
        (Red::Mean, Vals::Dbl(v)) => Vals::Dbl(Cow::Owned(vec![h.mean(&v)])),
        (Red::Sum, Vals::Int(v) | Vals::Lgl(v)) => match crate::reduce::sum_int(&v, false) {
            Some(s) => Vals::Int(Cow::Owned(vec![s])),
            None => return Err(Decline("integer sum overflows")),
        },
        (Red::Mean, Vals::Int(v) | Vals::Lgl(v)) => {
            let m = if v.contains(&NA_INT) {
                h.na_real()
            } else {
                h.mean_int(&v)
            };
            Vals::Dbl(Cow::Owned(vec![m]))
        }
        _ => return Err(Decline("sum()/mean() of strings")),
    })
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    // not a const: const f64::from_bits needs Rust 1.83, the MSRV is 1.81
    pub(crate) fn na_real() -> f64 {
        f64::from_bits(0x7ff0_0000_0000_07a2)
    }

    /// The address `Plain` treats as a non-ASCII string.
    pub(crate) const NON_ASCII: usize = usize::MAX;

    pub(crate) struct Plain {
        pub(crate) draws: Vec<f64>,
    }

    impl Host for Plain {
        fn na_real(&self) -> f64 {
            na_real()
        }
        fn na_str(&self) -> usize {
            0
        }
        fn str_ascii(&self, s: usize) -> bool {
            s != NON_ASCII
        }
        fn runif(&mut self, n: usize) -> R<Vec<f64>> {
            Ok(self.draws.drain(..n).collect())
        }
        fn math2(&mut self, _kind: u8, x: &[f64], y: &[f64], m: usize) -> R<Vec<f64>> {
            Ok((0..m)
                .map(|i| x[i % x.len()].powf(y[i % y.len()]))
                .collect())
        }
        fn modulus(&self, x: &[f64], y: &[f64], m: usize, _div: bool) -> R<Vec<f64>> {
            Ok((0..m)
                .map(|i| x[i % x.len()].rem_euclid(y[i % y.len()]))
                .collect())
        }
        fn cum(&self, _product: bool, x: &[f64]) -> Vec<f64> {
            x.iter()
                .scan(0.0, |s, &v| {
                    *s += v;
                    Some(*s)
                })
                .collect()
        }
        fn cov(&self, x: &[f64], y: &[f64]) -> f64 {
            let (mx, my) = (self.mean(x), self.mean(y));
            let s: f64 = x.iter().zip(y).map(|(a, b)| (a - mx) * (b - my)).sum();
            s / (x.len() - 1) as f64
        }
        fn cov_narm(&self, x: &[f64]) -> f64 {
            let v: Vec<f64> = x.iter().copied().filter(|v| !v.is_nan()).collect();
            self.cov(&v, &v)
        }
        fn sum(&self, x: &[f64]) -> f64 {
            x.iter().sum()
        }
        fn mean(&self, x: &[f64]) -> f64 {
            self.sum(x) / x.len() as f64
        }
        fn mean_int(&self, x: &[i32]) -> f64 {
            x.iter().map(|&v| v as f64).sum::<f64>() / x.len() as f64
        }
        fn prod(&self, x: &[f64], na_rm: bool) -> f64 {
            x.iter().filter(|v| !na_rm || !v.is_nan()).product()
        }
        fn rand2(&mut self, _norm: bool, a: f64, b: f64, n: usize) -> R<Vec<f64>> {
            Ok(self.draws.drain(..n).map(|u| a + (b - a) * u).collect())
        }
        fn unif_index(&mut self, dn: f64, n: usize) -> R<Vec<i32>> {
            Ok(self
                .draws
                .drain(..n)
                .map(|u| (u * dn).floor() as i32 + 1)
                .collect())
        }
        fn sample_int(&mut self, n: usize, size: usize, _replace: bool) -> R<Vec<i32>> {
            self.unif_index(n as f64, size)
        }
        fn sample_int_prob(
            &mut self,
            n: usize,
            size: usize,
            _replace: bool,
            _prob: &[f64],
        ) -> R<Vec<i32>> {
            self.unif_index(n as f64, size)
        }
        fn nan(&self) -> f64 {
            f64::NAN
        }
        fn dist(
            &mut self,
            kind: u8,
            x: &[f64],
            a: &[f64],
            b: &[f64],
            m: usize,
            _lower: bool,
            _log: bool,
        ) -> R<Vec<f64>> {
            // a stand-in: the logistic distribution function (kind 1 makes NaN)
            Ok((0..m)
                .map(|i| {
                    let (x, a, b) = (x[i % x.len()], a[i % a.len()], b[i % b.len()]);
                    if kind == 1 {
                        f64::NAN
                    } else {
                        1.0 / (1.0 + (-(x - a) / b).exp())
                    }
                })
                .collect())
        }
        fn rdist(&mut self, kind: u8, a: &[f64], _b: &[f64], n: usize) -> R<Vals<'static>> {
            let v: Vec<f64> = self
                .draws
                .drain(..n)
                .enumerate()
                .map(|(i, u)| a[i % a.len()] + u)
                .collect();
            Ok(if kind <= 1 {
                Vals::Int(Cow::Owned(v.iter().map(|&x| x as i32).collect()))
            } else {
                Vals::Dbl(Cow::Owned(v))
            })
        }
    }

    #[test]
    fn if_draw1_cast() {
        let mut h = Plain {
            draws: vec![0.25, 0.75],
        };
        let k = |x: Konst| Box::new(Node::Const(x));
        // if (FALSE) runif(1) else 2: the branch not taken does not draw
        let lazy = Node::If(
            k(Konst::Lgl(0)),
            Box::new(Node::Draw1(false, k(Konst::Dbl(0.0)), k(Konst::Dbl(1.0)))),
            Some(k(Konst::Int(2))),
        );
        assert!(matches!(eval(&lazy, &[], 5, &mut h).unwrap(), Vals::Int(v) if v[..] == [2]));
        assert_eq!(
            h.draws.len(),
            2,
            "if() drew from the branch it did not take"
        );
        // one draw whatever n is
        let d = Node::Draw1(false, k(Konst::Dbl(0.0)), k(Konst::Dbl(4.0)));
        assert!(matches!(eval(&d, &[], 5, &mut h).unwrap(), Vals::Dbl(v) if v[..] == [1.0]));
        // NA condition, two-value condition: R errs
        assert!(eval(
            &Node::If(
                k(Konst::Lgl(NA_INT)),
                k(Konst::Int(1)),
                Some(k(Konst::Int(2)))
            ),
            &[],
            1,
            &mut h
        )
        .is_err());
        let two = Vals::Lgl(Cow::Owned(vec![1, 0]));
        assert!(eval(
            &Node::If(
                Box::new(Node::Input(0)),
                k(Konst::Int(1)),
                Some(k(Konst::Int(2)))
            ),
            &[two],
            2,
            &mut h
        )
        .is_err());
        let x = Vals::Dbl(Cow::Owned(vec![-1.7, 2.9, f64::NAN, na_real()]));
        let got = eval(&Node::Cast(true, Box::new(Node::Input(0))), &[x], 4, &mut h).unwrap();
        assert!(matches!(got, Vals::Int(v) if v[..] == [-1, 2, NA_INT, NA_INT]));
        let big = Vals::Dbl(Cow::Owned(vec![3e9]));
        assert!(eval(
            &Node::Cast(true, Box::new(Node::Input(0))),
            &[big],
            1,
            &mut h
        )
        .is_err());
        let l = Vals::Lgl(Cow::Owned(vec![1, NA_INT]));
        let got = eval(
            &Node::Cast(false, Box::new(Node::Input(0))),
            &[l],
            2,
            &mut h,
        )
        .unwrap();
        assert!(
            matches!(got, Vals::Dbl(v) if v[0] == 1.0 && v[1].to_bits() == na_real().to_bits())
        );
    }

    #[test]
    fn coalesce_in_sample_index() {
        let mut h = Plain {
            draws: vec![0.1, 0.9, 0.5],
        };
        // coalesce(x, 0L): double; NaN is missing too
        let ins = [dbl(&[1.0, na_real(), f64::NAN])];
        let c = Node::Coalesce(vec![Node::Input(0), Node::Const(Konst::Int(0))]);
        let Vals::Dbl(v) = eval(&c, &ins, 3, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(*v, [1.0, 0.0, 0.0]);
        // 2 %in% c(1, 2) on integers; doubles with NA decline
        let t = Vals::Int(Cow::Owned(vec![1, 2]));
        let x = Vals::Int(Cow::Owned(vec![2, 3, NA_INT]));
        let Vals::Lgl(v) = is_in(&x, &t, &h).unwrap() else {
            panic!()
        };
        assert_eq!(*v, [1, 0, 0]);
        assert!(is_in(&dbl(&[na_real()]), &dbl(&[1.0]), &h).is_err());
        // sample(c(10, 20), 3, TRUE) and sample(5, 0, TRUE)
        let s = sample(dbl(&[10.0, 20.0]), Some(3), true, None, &mut h).unwrap();
        assert!(matches!(s, Vals::Dbl(v) if *v == [10.0, 20.0, 20.0]));
        assert!(
            matches!(sample(dbl(&[5.0]), Some(0), true, None, &mut h).unwrap(), Vals::Int(v) if v.is_empty())
        );
        assert!(sample(dbl(&[2.5]), Some(1), true, None, &mut h).is_err());
        // x[i]: NA and past the end give NA; 0 declines
        let i = Vals::Int(Cow::Owned(vec![2, NA_INT, 9]));
        let Vals::Dbl(v) = index(dbl(&[1.0, 2.0]), &i, &h).unwrap() else {
            panic!()
        };
        assert_eq!(
            (v[0], v[1].to_bits(), v[2].to_bits()),
            (2.0, na_real().to_bits(), na_real().to_bits())
        );
        assert!(index(dbl(&[1.0]), &Vals::Int(Cow::Owned(vec![0])), &h).is_err());
        // sum(x, na.rm = TRUE) skips NA
        let Vals::Dbl(v) = reduce_na_rm(Red::Sum, dbl(&[1.0, na_real(), 2.0]), &h).unwrap() else {
            panic!()
        };
        assert_eq!(v[0], 3.0);
    }

    fn dbl(v: &[f64]) -> Vals<'static> {
        Vals::Dbl(Cow::Owned(v.to_vec()))
    }
    fn lgl(v: &[i32]) -> Vals<'static> {
        Vals::Lgl(Cow::Owned(v.to_vec()))
    }
    fn input(k: usize) -> Box<Node> {
        Box::new(Node::Input(k))
    }
    fn num(x: f64) -> Box<Node> {
        Box::new(Node::Const(Konst::Dbl(x)))
    }

    #[test]
    fn three_valued_logic_and_comparisons() {
        let mut h = Plain { draws: vec![] };
        let ins = [lgl(&[1, 0, NA_INT, NA_INT]), lgl(&[NA_INT, NA_INT, 0, 1])];
        let and = eval(&Node::Bin(Bin::And, input(0), input(1)), &ins, 4, &mut h).unwrap();
        let or = eval(&Node::Bin(Bin::Or, input(0), input(1)), &ins, 4, &mut h).unwrap();
        assert!(matches!(and, Vals::Lgl(v) if *v == [NA_INT, 0, 0, NA_INT]));
        assert!(matches!(or, Vals::Lgl(v) if *v == [1, NA_INT, NA_INT, 1]));
        let ins = [dbl(&[1.0, f64::NAN, 3.0])];
        let lt = eval(&Node::Bin(Bin::Lt, input(0), num(2.0)), &ins, 3, &mut h).unwrap();
        assert!(matches!(lt, Vals::Lgl(v) if *v == [1, NA_INT, 0]));
    }

    #[test]
    fn integer_overflow_declines_and_division_is_double() {
        let mut h = Plain { draws: vec![] };
        let ins = [Vals::Int(Cow::Owned(vec![i32::MAX, NA_INT]))];
        let one = Box::new(Node::Const(Konst::Int(1)));
        let add = Node::Bin(Bin::Add, input(0), one.clone());
        assert_eq!(
            eval(&add, &ins, 2, &mut h).unwrap_err().0,
            "integer overflow warns"
        );
        let div = eval(&Node::Bin(Bin::Div, input(0), one), &ins, 2, &mut h).unwrap();
        let Vals::Dbl(d) = div else { panic!() };
        assert_eq!(d[0], i32::MAX as f64);
        assert_eq!(d[1].to_bits(), na_real().to_bits());
    }

    #[test]
    fn pick_takes_the_first_true_condition() {
        let (c1, c2, c3): (&[i32], &[i32], &[i32]) = (&[1, 0, NA_INT, 0], &[1, 1, 1, 0], &[1]);
        let (v1, v2): (&[i32], &[i32]) = (&[10, 11, 12, 13], &[20]);
        // vector and scalar values, a vector default, `NA` no match
        assert_eq!(
            pick(4, &[c1, c2], &[v1, v2], Some(&[0, 1, 2, 3]), -1),
            [10, 20, 20, 3]
        );
        // no default: NA; a scalar TRUE condition last catches the rest
        assert_eq!(pick(4, &[c1, c2], &[v1, v2], None, -1), [10, 20, 20, -1]);
        assert_eq!(pick(4, &[c1, c3], &[v1, v2], None, -1), [10, 20, 20, 20]);
        // a scalar FALSE condition first is skipped
        assert_eq!(
            pick(4, &[&[0], c2], &[v1, v1], Some(&[7]), -1),
            [10, 11, 12, 7]
        );
    }

    #[test]
    fn case_when_and_if_else_follow_dplyr() {
        let mut h = Plain { draws: vec![] };
        let ins = [dbl(&[1.0, 5.0, f64::NAN]), lgl(&[NA_INT])];
        // case_when(x > 2 ~ x, x > 0 ~ 0L, .default = NA): common type double
        let cw = Node::CaseWhen(
            vec![
                (Node::Bin(Bin::Gt, input(0), num(2.0)), Node::Input(0)),
                (
                    Node::Bin(Bin::Gt, input(0), num(0.0)),
                    Node::Const(Konst::Int(0)),
                ),
            ],
            Some(input(1)),
        );
        let Vals::Dbl(v) = eval(&cw, &ins, 3, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(v[0], 0.0);
        assert_eq!(v[1], 5.0);
        assert_eq!(v[2].to_bits(), na_real().to_bits());
        // a scalar condition with a vector value warns in dplyr: decline
        let bad = Node::CaseWhen(vec![(Node::Const(Konst::Lgl(1)), Node::Input(0))], None);
        assert!(eval(&bad, &ins, 3, &mut h).is_err());
        // if_else(): unspecified NA takes the other branch's type
        let ie = Node::IfElse(
            Box::new(Node::Bin(Bin::Gt, input(0), num(2.0))),
            Box::new(Node::Const(Konst::Str(7))),
            input(1),
        );
        let Vals::Str(s) = eval(&ie, &ins, 3, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(*s, [0, 7, 0]);
    }

    #[test]
    fn pmin_keeps_the_first_of_ties_and_the_last_nan() {
        let mut h = Plain { draws: vec![] };
        let ins = [dbl(&[0.0, 2.0]), dbl(&[-0.0, 1.0])];
        let Vals::Dbl(v) = eval(
            &Node::PMinMax(false, vec![Node::Input(0), Node::Input(1)]),
            &ins,
            2,
            &mut h,
        )
        .unwrap() else {
            panic!()
        };
        assert!(v[0].is_sign_positive() && v[1] == 1.0);
        let other = f64::from_bits(f64::NAN.to_bits() | 7);
        let ins = [
            dbl(&[f64::NAN, 1.0, f64::NAN]),
            dbl(&[1.0, f64::NAN, other]),
        ];
        let Vals::Dbl(v) = eval(
            &Node::PMinMax(true, vec![Node::Input(0), Node::Input(1)]),
            &ins,
            3,
            &mut h,
        )
        .unwrap() else {
            panic!()
        };
        assert!(v[0].is_nan() && v[1].is_nan() && v[2].to_bits() == other.to_bits());
    }

    #[test]
    fn logical_index() {
        let h = Plain { draws: vec![] };
        let x = Vals::Int(Cow::Borrowed(&[10, 20, 30][..]));
        let run = |i: &[i32]| match index(x.clone(), &Vals::Lgl(Cow::Borrowed(i)), &h) {
            Ok(Vals::Int(v)) => v.into_owned(),
            _ => panic!("not an integer vector"),
        };
        assert_eq!(run(&[1, 0, 1]), [10, 30]);
        assert_eq!(run(&[1, 0]), [10, 30]); // recycled
        assert_eq!(run(&[NA_INT, 0, 1]), [NA_INT, 30]);
        assert_eq!(run(&[0, 0, 0, 1]), [NA_INT]); // past the end
        assert_eq!(run(&[]), [0; 0]);
        assert_eq!(run(&[0, NA_INT, 1]), [NA_INT, 30]);
    }

    #[test]
    fn random_rank() {
        let mut h = Plain {
            draws: vec![0.9, 0.5, 0.1, 0.2],
        };
        let x = Vals::Dbl(Cow::Borrowed(&[2.0, 0.0, -0.0, 2.0][..]));
        match rank_random(x, &mut h) {
            Ok(Vals::Int(v)) => assert_eq!(v.into_owned(), [4, 2, 1, 3]),
            _ => panic!("not an integer vector"),
        }
    }

    #[test]
    fn group2_sets_rep_tabulate_dist() {
        let h = Plain { draws: vec![] };
        let d = |v: Vec<f64>| Vals::Dbl(Cow::Owned(v));
        let i = |v: Vec<i32>| Vals::Int(Cow::Owned(v));
        let ints = |v: Vals| match v {
            Vals::Int(x) | Vals::Lgl(x) => x.into_owned(),
            other => panic!("{other:?}"),
        };
        let dbls = |v: Vals| match v {
            Vals::Dbl(x) => x.iter().map(|e| e.to_bits()).collect::<Vec<_>>(),
            other => panic!("{other:?}"),
        };
        // NA matches NA only, NaN NaN only, -0 matches 0
        let x = d(vec![na_real(), f64::NAN, -0.0, 0.0, 1.0, 5.0]);
        let t = d(vec![f64::NAN, na_real(), 0.0]);
        assert_eq!(
            ints(vec2(Vec1::Match(0), vec![x.clone(), t], &h).unwrap()),
            [2, 1, 3, 3, 0, 0]
        );
        assert_eq!(
            ints(
                vec2(
                    Vec1::Match(NA_INT),
                    vec![i(vec![2, NA_INT]), d(vec![2.0])],
                    &h
                )
                .unwrap()
            ),
            [1, NA_INT]
        );
        assert_eq!(
            ints(vec2(Vec1::Duplicated(false), vec![x.clone()], &h).unwrap()),
            [0, 0, 0, 1, 0, 0]
        );
        assert_eq!(
            ints(vec2(Vec1::Duplicated(true), vec![x], &h).unwrap()),
            [0, 0, 1, 0, 0, 0]
        );
        // the first of equal values kept (its bits), the common type
        let u = vec2(
            Vec1::Union,
            vec![d(vec![-0.0, 0.0, 2.0]), i(vec![2, 3, 3])],
            &h,
        )
        .unwrap();
        assert_eq!(
            dbls(u),
            [(-0.0f64).to_bits(), 2f64.to_bits(), 3f64.to_bits()]
        );
        let s = vec2(Vec1::Setdiff, vec![i(vec![3, 1, 3, 2]), d(vec![2.0])], &h).unwrap();
        assert_eq!(ints(s), [3, 1]);
        let n = vec2(Vec1::Intersect, vec![i(vec![3, 1, 3]), d(vec![3.0])], &h).unwrap();
        assert_eq!(dbls(n), [3f64.to_bits()]);
        // as.integer() first, then counts of 1..max
        let tb = vec2(
            Vec1::Tabulate(false),
            vec![d(vec![2.7, -1.0, na_real(), 3.0])],
            &h,
        );
        assert_eq!(ints(tb.unwrap()), [0, 1, 1]);
        let tb = vec2(Vec1::Tabulate(true), vec![i(vec![1, 2]), d(vec![3.9])], &h);
        assert_eq!(ints(tb.unwrap()), [1, 1, 0]);
        assert!(vec2(Vec1::Tabulate(false), vec![d(vec![3e9])], &h).is_err());
        // rep(): each, then length.out or times
        let r = |t, l, e, args: Vec<Vals<'static>>| {
            ints(
                vec2(
                    Vec1::Rep(t, l, e),
                    [vec![i(vec![1, 2, 3])], args].concat(),
                    &h,
                )
                .unwrap(),
            )
        };
        assert_eq!(
            r(true, false, true, vec![i(vec![2]), i(vec![2])]),
            [1, 1, 2, 2, 3, 3, 1, 1, 2, 2, 3, 3]
        );
        assert_eq!(r(false, true, false, vec![d(vec![5.0])]), [1, 2, 3, 1, 2]);
        assert_eq!(
            r(true, true, false, vec![i(vec![1]), d(vec![f64::NAN])]),
            [1, 2, 3]
        );
        assert_eq!(r(true, false, false, vec![i(vec![0, 2, 1])]), [2, 2, 3]);
        assert_eq!(
            r(false, true, true, vec![d(vec![2.0]), d(vec![1e10])]),
            [1, 1]
        );
        assert!(vec2(
            Vec1::Rep(false, true, true),
            vec![i(vec![1]), i(vec![2]), i(vec![0])],
            &h
        )
        .is_err());
        assert!(vec2(
            Vec1::Rep(true, false, false),
            vec![i(vec![1, 2]), i(vec![1, 2, 3])],
            &h
        )
        .is_err());
        // a NaN or NA in: NA if any is NA, else R's NaN; a new NaN declines
        let mut h = h;
        let p = crate::more::dist(
            0,
            true,
            false,
            vec![d(vec![0.0, f64::NAN]), d(vec![0.0]), i(vec![NA_INT, 1])],
            &mut h,
        );
        assert_eq!(dbls(p.unwrap()), [na_real().to_bits(), f64::NAN.to_bits()]);
        assert!(crate::more::dist(
            1,
            true,
            false,
            vec![d(vec![0.5]), d(vec![0.0]), d(vec![1.0])],
            &mut h
        )
        .is_err());
    }

    #[test]
    fn order_is_stable_and_radix_agrees_with_the_short_path() {
        // -0 ties 0, NaN and NA tie at the end, also decreasing
        let x = Vals::Dbl(Cow::Owned(vec![0.0, -0.0, na_real(), f64::NAN, 1.0, -0.0]));
        assert_eq!(order_rows(&x, false, 1).unwrap(), [0, 1, 5, 4, 2, 3]);
        assert_eq!(order_rows(&x, true, 1).unwrap(), [4, 0, 1, 5, 2, 3]);
        assert_eq!(order_rows(&x, false, 0).unwrap(), [2, 3, 0, 1, 5, 4]);
        assert_eq!(order_rows(&x, false, 2).unwrap(), [0, 1, 5, 4]);
        // sorted already (ties included): the identity, without the radix passes
        let s = Vals::Dbl(Cow::Owned(vec![-1.0, -0.0, 0.0, -0.0, 2.0]));
        assert_eq!(order_rows(&s, false, 1).unwrap(), [0, 1, 2, 3, 4]);
        // past the short path: the same order as a stable comparison sort
        let v: Vec<i32> = (0..5000).map(|i| (i * 7919 % 211) - 100).collect();
        let mut want: Vec<usize> = (0..v.len()).collect();
        want.sort_by(|&a, &b| v[b].cmp(&v[a]));
        assert_eq!(
            order_rows(&Vals::Int(Cow::Owned(v)), true, 1).unwrap(),
            want
        );
    }

    #[test]
    fn draws_come_in_evaluation_order() {
        let mut h = Plain {
            draws: vec![0.1, 0.9, 0.2, 0.3],
        };
        // runif(n()) < 0.5 & runif(n()) < 0.5 draws the left n first
        let r = || Box::new(Node::Bin(Bin::Lt, Box::new(Node::Runif), num(0.5)));
        let e = Node::Bin(Bin::And, r(), r());
        let Vals::Lgl(v) = eval(&e, &[], 2, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(*v, [1, 0]);
    }

    #[test]
    fn failed_allocations_decline() {
        // a capacity overflow fails without allocating anything
        assert!(try_vec::<f64>(usize::MAX).is_err());
        assert!(filled(0i32, usize::MAX).is_err());
        assert_eq!(filled(1.5, 3).unwrap(), [1.5; 3]);
    }

    #[test]
    fn group3_draws_recycle_vector_parameters() {
        let mut h = Plain {
            draws: vec![0.5, 0.5, 0.5, 0.5],
        };
        // rgamma(n(), shape = c(1, 2)): the stand-in adds the recycled parameter
        let e = Node::RDist(
            5,
            false,
            Box::new(Node::ConstVec(Vals::Dbl(Cow::Owned(vec![1.0, 2.0])))),
            None,
        );
        let Vals::Dbl(v) = eval(&e, &[], 3, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(*v, [1.5, 2.5, 1.5]);
        let e = Node::RDist(
            2,
            false,
            Box::new(Node::ConstVec(Vals::Dbl(Cow::Owned(vec![1.0, 2.0])))),
            None,
        );
        assert!(eval(&e, &[], 1, &mut h).is_err());
    }

    #[test]
    fn cse_shares_pure_subtrees_and_respects_writes_and_draws() {
        let dbls = |v: Vals| -> Vec<u64> {
            let Vals::Dbl(x) = v else { panic!() };
            x.iter().map(|d| d.to_bits()).collect()
        };
        // Flocking-like shared subexpression: (x - ox) repeated inside and across rules
        let dx = || Node::Bin(Bin::Sub, Box::new(Node::Input(0)), Box::new(Node::Input(1)));
        let torus_dx = || {
            Node::Bin(
                Bin::Sub,
                Box::new(dx()),
                Box::new(Node::Bin(
                    Bin::Mul,
                    num(0.5),
                    Box::new(Node::Bin(
                        Bin::Div,
                        Box::new(dx()),
                        Box::new(Node::Input(2)),
                    )),
                )),
            )
        };
        let r0 = torus_dx();
        let r1 = Node::Bin(Bin::Mul, num(-1.0), Box::new(torus_dx()));
        let mut rules = vec![r0, r1];
        let slots = compile_cse(&mut rules, &[None, None]);
        assert_eq!(slots, 2);
        let ins = vec![
            Vals::Dbl(Cow::Owned(vec![1.0, 4.0])),
            Vals::Dbl(Cow::Owned(vec![2.0, 1.0])),
            Vals::Dbl(Cow::Owned(vec![10.0])),
        ];
        let mut h = Plain { draws: vec![] };
        let mut cache = vec![None; slots];
        let v0 = eval_cse(&rules[0], &ins, 2, &mut h, &mut cache).unwrap();
        let v1 = eval_cse(&rules[1], &ins, 2, &mut h, &mut cache).unwrap();
        assert_eq!(dbls(v0), [(-0.95_f64).to_bits(), 2.85_f64.to_bits()]);
        assert_eq!(dbls(v1), [0.95_f64.to_bits(), (-2.85_f64).to_bits()]);

        // writes invalidate downstream CSE slots for the modified input
        let sum_a = || {
            Node::Bin(
                Bin::Add,
                Box::new(Node::Input(0)),
                Box::new(Node::Const(Konst::Int(1))),
            )
        };
        let mut w_rules = vec![sum_a(), sum_a()];
        let w_slots = compile_cse(&mut w_rules, &[Some(0), None]);
        assert_eq!(w_slots, 0);

        // RNG draws are never shared
        let draw_expr = || {
            Node::Bin(
                Bin::Add,
                Box::new(Node::Runif),
                Box::new(Node::Const(Konst::Dbl(1.0))),
            )
        };
        let mut d_rules = vec![draw_expr(), draw_expr()];
        let d_slots = compile_cse(&mut d_rules, &[None, None]);
        assert_eq!(d_slots, 0);
        let mut hd = Plain {
            draws: vec![0.1, 0.2, 0.3, 0.4],
        };
        let mut d_cache = vec![None; d_slots];
        let d0 = eval_cse(&d_rules[0], &[], 2, &mut hd, &mut d_cache).unwrap();
        let d1 = eval_cse(&d_rules[1], &[], 2, &mut hd, &mut d_cache).unwrap();
        assert_eq!(dbls(d0), [1.1_f64.to_bits(), 1.2_f64.to_bits()]);
        assert_eq!(dbls(d1), [1.3_f64.to_bits(), 1.4_f64.to_bits()]);
    }

    #[test]
    fn fast_dbl_prog_matches_eval_cse_bit_for_bit() {
        let dx = || Node::Bin(Bin::Sub, Box::new(Node::Input(0)), Box::new(Node::Input(1)));
        let torus = || {
            Node::Bin(
                Bin::Sub,
                Box::new(dx()),
                Box::new(Node::Bin(
                    Bin::Mul,
                    Box::new(Node::Input(3)),
                    Box::new(Node::Fun(
                        Fun::Round(false),
                        vec![
                            Node::Bin(Bin::Div, Box::new(dx()), Box::new(Node::Input(3))),
                            Node::Const(Konst::Dbl(0.0)),
                        ],
                    )),
                )),
            )
        };
        let sep_mask = || Node::Bin(Bin::Lt, Box::new(Node::Input(2)), Box::new(Node::Input(4)));
        let r0 = torus();
        let r1 = Node::Bin(
            Bin::Mul,
            Box::new(sep_mask()),
            Box::new(Node::Unary(Un::Neg, Box::new(torus()))),
        );
        let r2 = Node::Input(5);
        let r3 = Node::Libm(
            Libm::Sqrt,
            Box::new(Node::Bin(
                Bin::Add,
                Box::new(Node::Fun(
                    Fun::Pow,
                    vec![Box::new(Node::Input(0))]
                        .into_iter()
                        .map(|b| *b)
                        .chain(std::iter::once(Node::Const(Konst::Int(2))))
                        .collect(),
                )),
                Box::new(Node::Const(Konst::Dbl(1.0))),
            )),
        );
        let mut rules = vec![r0, r1, r2, r3];
        let slots = compile_cse(&mut rules, &[None; 4]);
        let fp = FastDblProg::compile(&rules, slots).expect("compiles to FastDblProg");

        let na = na_real();
        let ins = vec![
            Vals::Dbl(Cow::Owned(vec![10.0, 145.0, -0.0, na, f64::NAN, 75.0])),
            Vals::Dbl(Cow::Owned(vec![140.0, 5.0, 0.0, 1.0, 2.0, 0.0])),
            Vals::Dbl(Cow::Owned(vec![0.5, 2.0, 0.9, na, 0.5, 1.0])),
            Vals::Dbl(Cow::Owned(vec![150.0])),
            Vals::Dbl(Cow::Owned(vec![1.0])),
            Vals::Dbl(Cow::Owned(vec![0.1, -0.2, 0.3, na, -0.5, 0.6])),
        ];
        assert!(fp.can_run(&ins, 6));

        let mut h = Plain { draws: vec![] };
        let mut cache = vec![None; slots];
        let mut scratch = FastScratch::default();
        fp.eval(&ins, na, f64::NAN, &mut scratch).unwrap();

        for (i, rule) in rules.iter().enumerate() {
            let expected = eval_cse(rule, &ins, 6, &mut h, &mut cache).unwrap();
            let got = fp.outputs()[i].as_vals(&ins, &scratch);
            match (expected, got) {
                (Vals::Dbl(e), Vals::Dbl(g)) => {
                    assert_eq!(g.len(), e.len(), "rule {i} length mismatch");
                    for (j, (&gv, &ev)) in g.iter().zip(e.iter()).enumerate() {
                        // NaN * NaN may pick either operand's sign bit on x86_64;
                        // check exact bits otherwise and R's low-32 NA payload for NaN.
                        let same = gv.to_bits() == ev.to_bits()
                            || (gv.is_nan()
                                && ev.is_nan()
                                && (gv.to_bits() & 0xFFFF_FFFF) == (ev.to_bits() & 0xFFFF_FFFF));
                        assert!(
                            same,
                            "rule {i} row {j} mismatch: {:016x} vs {:016x}",
                            gv.to_bits(),
                            ev.to_bits()
                        );
                    }
                }
                (Vals::Lgl(e), Vals::Lgl(g)) => assert_eq!(&*g, &*e, "rule {i} mismatch"),
                _ => panic!("type mismatch at rule {i}"),
            }
        }
    }

    #[test]
    fn pick2_recycles_and_tolerates_an_unused_empty_branch() {
        let na = NA_INT;
        assert_eq!(pick2(&[1, 0, na], &[1, 2, 3], &[7, 8, 9], -1), [1, 8, -1]);
        assert_eq!(pick2(&[1, 0, na], &[5], &[7, 8, 9], -1), [5, 8, -1]);
        assert_eq!(pick2(&[1, 0, na], &[1, 2, 3], &[4], -1), [1, 4, -1]);
        assert_eq!(pick2(&[1, 0, na], &[5], &[4], -1), [5, 4, -1]);
        assert_eq!(pick2(&[1, 1], &[5, 6], &[], -1), [5, 6]);
        assert_eq!(pick2(&[0, 0], &[], &[5, 6], -1), [5, 6]);
    }

    #[test]
    fn group_csr_matches_group_rows() {
        let ints = |v: &[i32]| Vals::Int(Cow::Owned(v.to_vec()));
        let na = NA_INT;
        let cases = vec![
            ints(&[]),
            ints(&[na, na, na]),
            ints(&(1..=50).collect::<Vec<_>>()),
            ints(&[1, 1, 2, 2, 2, 7]),
            ints(&[4, 4, 4]),
            ints(&[-3, 0, 0, 5]),
            ints(&[1, 2, na]),
            ints(&[5, 3, 5, 1, 3, 3, 9, 1, 5]),
            ints(&[-4, 2, -4, -1, na, 2, 0, na]),
            ints(&[0, 1_000_000, 7, 1_000_000, -1_000_000, 7]),
            Vals::Lgl(Cow::Owned(vec![1, na, 0, 1, 0, na, 1])),
            Vals::Dbl(Cow::Owned(vec![0.0, -0.0, 2.5, 0.0, -1.0, 2.5])),
            Vals::Dbl(Cow::Owned(vec![1.0, f64::NAN])),
            Vals::Dbl(Cow::Owned(vec![3.0, -0.0, 1.0, 3.0, 0.0, -7.0])),
            Vals::Dbl(Cow::Owned(vec![3.0, -2_147_483_648.0, 1e12, 3.0])),
            Vals::Str(Cow::Owned(vec![1])),
        ];
        for k in &cases {
            let want = group_rows(k).map(|g| {
                let sizes: Vec<usize> = g.iter().map(Vec::len).collect();
                (g.into_iter().flatten().collect::<Vec<_>>(), sizes)
            });
            assert_eq!(group_csr(k), want);
            if singletons(k) {
                let n = k.len();
                assert_eq!(want, Some(((0..n).collect(), vec![1; n])));
            }
        }
        assert!(singletons(&cases[2]) && !singletons(&cases[3]) && !singletons(&cases[0]));
        assert!(!singletons(&cases[6]) && !singletons(&cases[5]));
    }

    #[test]
    fn blocks_locals_short_logic_elem_and_subassign() {
        let mut h = Plain {
            draws: vec![0.2, 0.9, 0.1, 0.8],
        };
        let k = |x: Konst| Box::new(Node::Const(x));

        // 1. Ultimatum-game-style block:
        // { pr <- input(0); pa <- input(1);
        //   offer <- if (a && b) offer_v[[pr]] else 0;
        //   out <- payoff;
        //   if (offer >= min_v[[pa]]) {
        //     out[[pr]] <- out[[pr]] + (10 - offer);
        //     out[[pa]] <- out[[pa]] + offer;
        //   };
        //   out }
        let ultimatum = Node::Block(vec![
            Node::Let(0, input(0)), // pr
            Node::Let(1, input(1)), // pa
            Node::Let(
                2,
                Box::new(Node::If(
                    Box::new(Node::ShortLogic(true, input(2), input(3))),
                    Box::new(Node::Elem(input(4), Box::new(Node::Local(0)))),
                    Some(num(0.0)),
                )),
            ), // offer
            Node::Let(3, input(5)), // out <- payoff
            Node::If(
                Box::new(Node::Bin(
                    Bin::Ge,
                    Box::new(Node::Local(2)),
                    Box::new(Node::Elem(input(6), Box::new(Node::Local(1)))),
                )),
                Box::new(Node::Block(vec![
                    Node::SetLocalElem(
                        3,
                        Box::new(Node::Local(0)),
                        Box::new(Node::Bin(
                            Bin::Add,
                            Box::new(Node::Elem(
                                Box::new(Node::Local(3)),
                                Box::new(Node::Local(0)),
                            )),
                            Box::new(Node::Bin(Bin::Sub, num(10.0), Box::new(Node::Local(2)))),
                        )),
                    ),
                    Node::SetLocalElem(
                        3,
                        Box::new(Node::Local(1)),
                        Box::new(Node::Bin(
                            Bin::Add,
                            Box::new(Node::Elem(
                                Box::new(Node::Local(3)),
                                Box::new(Node::Local(1)),
                            )),
                            Box::new(Node::Local(2)),
                        )),
                    ),
                ])),
                None,
            ),
            Node::Local(3),
        ]);
        let ins = vec![
            Vals::Int(Cow::Owned(vec![1])), // pr = 1
            Vals::Int(Cow::Owned(vec![3])), // pa = 3
            lgl(&[1]),                      // a = TRUE
            lgl(&[1]),                      // b = TRUE
            dbl(&[4.0, 2.0, 5.0]),          // offer_v
            dbl(&[10.0, 20.0, 30.0]),       // payoff
            dbl(&[5.0, 5.0, 3.0]),          // min_v
        ];
        let Vals::Dbl(out) = eval(&ultimatum, &ins, 3, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(&*out, &[16.0, 20.0, 34.0]);

        // Rejected offer: 1-arm `if` false in statement position leaves `out` unchanged
        let mut ins_rej = ins.clone();
        ins_rej[2] = lgl(&[0]); // a = FALSE -> offer = 0 < min_v[[3]] = 3
        let Vals::Dbl(out_rej) = eval(&ultimatum, &ins_rej, 3, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(&*out_rej, &[10.0, 20.0, 30.0]);

        // 2. Ising-style block:
        // { Ediff <- 2 * spin * nbr;
        //   accept <- (Ediff <= 0) | (runif(n()) < exp(-Ediff / temp));
        //   if_else(black == side & accept, -spin, spin) }
        let ising = Node::Block(vec![
            Node::Let(
                0,
                Box::new(Node::Bin(
                    Bin::Mul,
                    Box::new(Node::Bin(Bin::Mul, num(2.0), input(0))),
                    input(1),
                )),
            ),
            Node::Let(
                1,
                Box::new(Node::Bin(
                    Bin::Or,
                    Box::new(Node::Bin(Bin::Le, Box::new(Node::Local(0)), num(0.0))),
                    Box::new(Node::Bin(
                        Bin::Lt,
                        Box::new(Node::Runif),
                        Box::new(Node::Libm(
                            Libm::Exp,
                            Box::new(Node::Bin(
                                Bin::Div,
                                Box::new(Node::Unary(Un::Neg, Box::new(Node::Local(0)))),
                                input(2),
                            )),
                        )),
                    )),
                )),
            ),
            Node::IfElse(
                Box::new(Node::Bin(
                    Bin::And,
                    Box::new(Node::Bin(Bin::Eq, input(3), input(4))),
                    Box::new(Node::Local(1)),
                )),
                Box::new(Node::Unary(Un::Neg, input(0))),
                input(0),
            ),
        ]);
        let ising_ins = vec![
            dbl(&[1.0, 1.0, -1.0, 1.0]),             // spin
            dbl(&[2.0, 2.0, 2.0, -2.0]),             // nbr -> Ediff = [4, 4, -4, -4]
            dbl(&[4.0]),                             // temp -> exp(-1) ~= 0.3679
            Vals::Int(Cow::Owned(vec![1, 1, 1, 0])), // black
            Vals::Int(Cow::Owned(vec![1])),          // side
        ];
        // draws = [0.2, 0.9, 0.1, 0.8]
        // row 0: Ediff=4, 0.2 < 0.3679 -> accept=T, black==side=T -> flip (-1)
        // row 1: Ediff=4, 0.9 < 0.3679 -> accept=F, black==side=T -> keep (1)
        // row 2: Ediff=-4 -> accept=T, black==side=T -> flip (1)
        // row 3: Ediff=-4 -> accept=T, black==side=F -> keep (1)
        let Vals::Dbl(spin_out) = eval(&ising, &ising_ins, 4, &mut h).unwrap() else {
            panic!()
        };
        assert_eq!(&*spin_out, &[-1.0, 1.0, 1.0, 1.0]);

        // 3. Short-circuit `&&` / `||` with NA and declining RHS
        let declining_rhs = || Box::new(Node::Elem(input(0), k(Konst::Int(99))));
        let short_and = Node::ShortLogic(true, k(Konst::Lgl(0)), declining_rhs());
        assert!(matches!(
            eval(&short_and, &[dbl(&[1.0])], 1, &mut h).unwrap(),
            Vals::Lgl(v) if *v == [0]
        ));
        let short_or = Node::ShortLogic(false, k(Konst::Lgl(1)), declining_rhs());
        assert!(matches!(
            eval(&short_or, &[dbl(&[1.0])], 1, &mut h).unwrap(),
            Vals::Lgl(v) if *v == [1]
        ));
        // NA && FALSE == FALSE, NA && TRUE == NA, NA || TRUE == TRUE, NA || FALSE == NA
        for (is_and, a, b, want) in [
            (true, NA_INT, 0, 0),
            (true, NA_INT, 1, NA_INT),
            (true, 1, NA_INT, NA_INT),
            (false, NA_INT, 1, 1),
            (false, NA_INT, 0, NA_INT),
            (false, 0, NA_INT, NA_INT),
        ] {
            let e = Node::ShortLogic(is_and, k(Konst::Lgl(a)), k(Konst::Lgl(b)));
            assert!(matches!(
                eval(&e, &[], 1, &mut h).unwrap(),
                Vals::Lgl(v) if *v == [want]
            ));
        }

        // 4. `[[` out-of-bounds declines
        assert!(eval(
            &Node::Elem(input(0), k(Konst::Int(4))),
            &[dbl(&[1.0, 2.0, 3.0])],
            3,
            &mut h
        )
        .is_err());
        assert!(eval(
            &Node::Elem(input(0), k(Konst::Int(0))),
            &[dbl(&[1.0, 2.0, 3.0])],
            3,
            &mut h
        )
        .is_err());

        // 5. `[<-` promotion Int -> Dbl (both integer indices and logical mask)
        let promo_idx = Node::Block(vec![
            Node::Let(0, input(0)), // Int [1, 2, 3]
            Node::SetLocalIdx(
                0,
                Box::new(Node::ConstVec(Vals::Int(Cow::Owned(vec![1, 3])))),
                num(9.5),
            ),
            Node::Local(0),
        ]);
        let Vals::Dbl(pv) = eval(
            &promo_idx,
            &[Vals::Int(Cow::Owned(vec![1, 2, 3]))],
            3,
            &mut h,
        )
        .unwrap() else {
            panic!()
        };
        assert_eq!(&*pv, &[9.5, 2.0, 9.5]);

        let promo_mask = Node::Block(vec![
            Node::Let(0, input(0)),
            Node::SetLocalIdx(
                0,
                Box::new(Node::ConstVec(Vals::Lgl(Cow::Owned(vec![0, 1, 1])))),
                Box::new(Node::ConstVec(Vals::Dbl(Cow::Owned(vec![4.5, 5.5])))),
            ),
            Node::Local(0),
        ]);
        let Vals::Dbl(mv) = eval(
            &promo_mask,
            &[Vals::Int(Cow::Owned(vec![1, 2, 3]))],
            3,
            &mut h,
        )
        .unwrap() else {
            panic!()
        };
        assert_eq!(&*mv, &[1.0, 4.5, 5.5]);

        // 6. 1-arm `if` false in statement position succeeds, in value position declines
        let if_val = Node::If(k(Konst::Lgl(0)), k(Konst::Int(1)), None);
        assert!(eval(&if_val, &[], 1, &mut h).is_err());
        let if_stmt = Node::Block(vec![if_val, Node::Const(Konst::Int(42))]);
        assert!(matches!(
            eval(&if_stmt, &[], 1, &mut h).unwrap(),
            Vals::Int(v) if *v == [42]
        ));

        // 7. CSE skips rules containing blocks/locals/short-logic
        let mut rules = vec![ultimatum];
        assert_eq!(compile_cse(&mut rules, &[None]), 0);
    }
}
