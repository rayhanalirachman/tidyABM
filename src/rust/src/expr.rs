//! The R side of the expression evaluator: `RxProgram`, a set of rules compiled by
//! `R/rust-expr.R` and decoded once per run into `tidyabm_core::expr` trees, evaluated
//! over R's own column vectors (read in place, never copied in) with results handed back
//! as new R vectors. A case the evaluator cannot do exactly makes `eval` return `NULL`
//! and the step runs on the R path (dev/adr/0001).

use crate::rapi::{self, LGLSXP, REALSXP, STRSXP, VECSXP};
use crate::rng::{self, Draw, RRng};
use crate::store::{self, H};
use crate::{reduce, run, typed_error};
use std::os::raw::c_int;

use savvy::ffi::SEXP;
use savvy::{savvy, ListSexp, NullSexp, OwnedListSexp, Sexp};
use std::borrow::Cow;
use std::cell::Cell;
use tidyabm_core::calls::Fun;
use tidyabm_core::expr::{
    self as ce, any_of, Bin, Decline, Host, Konst, Libm, Node, Red, Un, Vals, Vec1,
};
use tidyabm_core::fused::{Fallback, FusedProg, FusedScratch, Sparse};
use tidyabm_core::more::More;

thread_local! {
    /// Why the last `eval()` declined, for coverage reports (main thread only).
    static LAST_DECLINE: Cell<&'static str> = const { Cell::new("") };
}

/// Compiled rules: one tree per rule, and for each rule the input it overwrites
/// once evaluated (a global the later rules of an `abm_global()` step read), or
/// none.
#[savvy]
pub struct RxProgram {
    rules: Vec<Node>,
    writes: Vec<Option<usize>>,
    draws: bool,
    cse_slots: usize,
    fast_cache: std::cell::RefCell<Option<(usize, usize, Option<ce::FastDblProg>)>>,
    fused: std::cell::RefCell<FusedCache>,
    /// each rule split for [`RxProgram::compute_groups`], once asked for
    segs: std::cell::RefCell<Vec<Option<Option<std::rc::Rc<Seg>>>>>,
    // the IR list: keeps the literal strings' CHARSXPs alive
    _ir: H,
}

/// A rule's passes over all groups, and the program of their elementwise parts.
struct Seg {
    per_row: Vec<bool>,
    lifted: tidyabm_core::segment::Lifted,
    prog: RxProgram,
}

/// Fewer rows than this are not worth looking a fused program up for.
const FUSE_MIN_ROWS: usize = 64;

/// Fused programs by rule range and input signature (`None`: not compilable), with
/// the registers they share.
#[derive(Default)]
struct FusedCache {
    entries: Vec<FusedEntry>,
    conds: Vec<CondEntry>,
    scratch: FusedScratch,
}

/// A conditional-update program for rule `rule` updating input `target`.
struct CondEntry {
    rule: usize,
    target: usize,
    key: u128,
    prog: Option<FusedProg>,
    /// fast-RNG gated conditional-update program (`gate & (runif(n()) <op> p)`)
    gated: Option<FusedProg>,
    /// calls left on the whole-column path after a dense change
    skip: u32,
}

/// One rule's result: the whole column, or only the rows a conditional update changes.
pub(crate) enum RuleOut<'a> {
    Full(Vals<'a>),
    Sparse(Sparse),
}

/// What the conditional-update kernel did.
enum CondRun {
    /// not a conditional update (nothing drawn)
    No,
    /// the tree evaluator must run (the draws are on the host's tape)
    Tree,
    Done(Result<Sparse, Decline>),
}

struct FusedEntry {
    start: usize,
    end: usize,
    writes: bool,
    key: u128,
    prog: Option<FusedProg>,
}

fn bad(what: &str) -> savvy::Error {
    typed_error(format!("malformed expression IR: {what}"))
}

fn decode(x: SEXP) -> savvy::Result<Node> {
    let l = ListSexp::try_from(Sexp(x)).map_err(|_| bad("node is not a list"))?;
    let op = match l.get_by_index(0).map(|s| s.into_typed()) {
        Some(savvy::TypedSexp::String(s)) => s.iter().next().unwrap_or("").to_string(),
        _ => return Err(bad("node without an operator")),
    };
    let arg = |i: usize| -> savvy::Result<Node> {
        decode(l.get_by_index(i).ok_or_else(|| bad("missing argument"))?.0)
    };
    let boxed = |i: usize| arg(i).map(Box::new);
    let bin = |b: Bin| -> savvy::Result<Node> { Ok(Node::Bin(b, boxed(1)?, boxed(2)?)) };
    let slot = |i: usize| -> savvy::Result<usize> {
        let k = l.get_by_index(i).ok_or_else(|| bad("slot index"))?.0;
        let k = store::numbers_of::<i32>(k, rapi::INTSXP)?.ok_or_else(|| bad("slot index"))?;
        let v = k.first().copied().ok_or_else(|| bad("empty slot index"))?;
        usize::try_from(v).map_err(|_| bad("negative slot index"))
    };
    Ok(match op.as_str() {
        "const" => {
            let v = l
                .get_by_index(1)
                .ok_or_else(|| bad("const without a value"))?
                .0;
            // SAFETY: main thread; `v` is an element of the protected IR list.
            let (t, n) = unsafe { (rapi::TYPEOF(v), rapi::Rf_xlength(v)) };
            if n != 1 {
                return Err(bad("const of length != 1"));
            }
            Node::Const(match t {
                REALSXP => {
                    Konst::Dbl(store::numbers_of::<f64>(v, REALSXP)?.ok_or_else(|| bad("real"))?[0])
                }
                rapi::INTSXP => Konst::Int(
                    store::numbers_of::<i32>(v, rapi::INTSXP)?.ok_or_else(|| bad("int"))?[0],
                ),
                LGLSXP => Konst::Lgl(logicals_of(v)?[0]),
                STRSXP => Konst::Str(store::chars_of(v)?[0] as usize),
                _ => return Err(bad("const of an unsupported type")),
            })
        }
        "in" => {
            let k = l.get_by_index(1).ok_or_else(|| bad("input index"))?.0;
            let k = store::numbers_of::<i32>(k, rapi::INTSXP)?.ok_or_else(|| bad("input index"))?;
            Node::Input(usize::try_from(k[0]).map_err(|_| bad("negative input"))?)
        }
        "n" => Node::N,
        "runif" => Node::Runif,
        "neg" => match arg(1)? {
            Node::Const(Konst::Dbl(x)) => Node::Const(Konst::Dbl(-x)),
            Node::Const(Konst::Int(x)) if x != tidyabm_core::sample::NA_INT => {
                Node::Const(Konst::Int(-x))
            }
            other => Node::Unary(Un::Neg, Box::new(other)),
        },
        "!" => Node::Unary(Un::Not, boxed(1)?),
        "is.na" => Node::Unary(Un::IsNa, boxed(1)?),
        "is.finite" => Node::Unary(Un::IsFinite, boxed(1)?),
        "is.infinite" => Node::Unary(Un::IsInfinite, boxed(1)?),
        "is.nan" => Node::Unary(Un::IsNaN, boxed(1)?),
        "+" => bin(Bin::Add)?,
        "-" => bin(Bin::Sub)?,
        "*" => bin(Bin::Mul)?,
        "/" => bin(Bin::Div)?,
        "<" => bin(Bin::Lt)?,
        ">" => bin(Bin::Gt)?,
        "<=" => bin(Bin::Le)?,
        ">=" => bin(Bin::Ge)?,
        "==" => bin(Bin::Eq)?,
        "!=" => bin(Bin::Ne)?,
        "&" => bin(Bin::And)?,
        "|" => bin(Bin::Or)?,
        "if_else" => Node::IfElse(boxed(1)?, boxed(2)?, boxed(3)?),
        "case_when" => {
            let pairs = l.get_by_index(1).ok_or_else(|| bad("case_when pairs"))?;
            let pairs = ListSexp::try_from(pairs).map_err(|_| bad("case_when pairs"))?;
            let mut out = Vec::with_capacity(pairs.len());
            for p in pairs.values_iter() {
                let p = ListSexp::try_from(p).map_err(|_| bad("case_when pair"))?;
                let get = |i| p.get_by_index(i).ok_or_else(|| bad("case_when pair"));
                out.push((decode(get(0)?.0)?, decode(get(1)?.0)?));
            }
            let def = match l.get_by_index(2) {
                Some(d) if !d.is_null() => Some(Box::new(decode(d.0)?)),
                _ => None,
            };
            Node::CaseWhen(out, def)
        }
        "pmin" | "pmax" => {
            let args = (1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?;
            Node::PMinMax(op == "pmax", args)
        }
        "exp" => Node::Libm(Libm::Exp, boxed(1)?),
        "log" => Node::Libm(Libm::Ln, boxed(1)?),
        "sqrt" => Node::Libm(Libm::Sqrt, boxed(1)?),
        "log2" => Node::Libm(Libm::Log2, boxed(1)?),
        "log10" => Node::Libm(Libm::Log10, boxed(1)?),
        "log1p" => Node::Libm(Libm::Log1p, boxed(1)?),
        "expm1" => Node::Libm(Libm::Expm1, boxed(1)?),
        "floor" => Node::Libm(Libm::Floor, boxed(1)?),
        "ceiling" => Node::Libm(Libm::Ceiling, boxed(1)?),
        "trunc" => Node::Libm(Libm::Trunc, boxed(1)?),
        "sign" => Node::Libm(Libm::Sign, boxed(1)?),
        "asin" => Node::Libm(Libm::Asin, boxed(1)?),
        "acos" => Node::Libm(Libm::Acos, boxed(1)?),
        "atan" => Node::Libm(Libm::Atan, boxed(1)?),
        "sinh" => Node::Libm(Libm::Sinh, boxed(1)?),
        "cosh" => Node::Libm(Libm::Cosh, boxed(1)?),
        "asinh" => Node::Libm(Libm::Asinh, boxed(1)?),
        "acosh" => Node::Libm(Libm::Acosh, boxed(1)?),
        "atanh" => Node::Libm(Libm::Atanh, boxed(1)?),
        "sum" => Node::Reduce(Red::Sum, boxed(1)?),
        "mean" => Node::Reduce(Red::Mean, boxed(1)?),
        "sum_narm" => Node::ReduceNaRm(Red::Sum, boxed(1)?),
        "mean_narm" => Node::ReduceNaRm(Red::Mean, boxed(1)?),
        "constv" => {
            let v = l.get_by_index(1).ok_or_else(|| bad("constv"))?.0;
            match vals_of(v, false)? {
                // the IR list keeps `v` (and its CHARSXPs) alive
                Some(v) => Node::ConstVec(owned(v)),
                None => return Err(bad("constv of an unsupported type")),
            }
        }
        "^" | "%%" | "%/%" | "round" | "signif" | "log_base" | "cumsum" | "cumprod" | "cummin"
        | "cummax" | "median" | "median_narm" | "var" | "var_narm" | "sd" | "sd_narm"
        | "quantile" | "quantile_narm" | "max_table" | "which" | "which.min" | "which.max"
        | "unique" | "isTRUE" | "bitwAnd" | "rank_average" | "rank_first" | "rank_min"
        | "rank_max" => {
            let f = match op.as_str() {
                "^" => Fun::Pow,
                "%%" => Fun::Mod(false),
                "%/%" => Fun::Mod(true),
                "round" => Fun::Round(false),
                "signif" => Fun::Round(true),
                "log_base" => Fun::LogBase,
                "cumsum" => Fun::CumSum,
                "cumprod" => Fun::CumProd,
                "cummin" => Fun::CumExtreme(false),
                "cummax" => Fun::CumExtreme(true),
                "median" => Fun::Median(false),
                "median_narm" => Fun::Median(true),
                "var" => Fun::Var(false),
                "var_narm" => Fun::Var(true),
                "sd" => Fun::Sd(false),
                "sd_narm" => Fun::Sd(true),
                "quantile" => Fun::Quantile(false),
                "quantile_narm" => Fun::Quantile(true),
                "max_table" => Fun::MaxTable,
                "which" => Fun::Which,
                "which.min" => Fun::WhichExtreme(false),
                "which.max" => Fun::WhichExtreme(true),
                "unique" => Fun::Unique,
                "isTRUE" => Fun::IsTrue,
                "bitwAnd" => Fun::BitwAnd,
                "rank_average" => Fun::Rank(0),
                "rank_first" => Fun::Rank(1),
                "rank_min" => Fun::Rank(2),
                _ => Fun::Rank(3),
            };
            Node::Fun(f, (1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?)
        }
        "atan2" | "beta" | "lbeta" | "choose" | "lchoose" | "gamma" | "lgamma" | "digamma"
        | ":" | "seq1" | "seq_by" | "seq_out" | "range" | "range_narm" | "cor"
        | "weighted.mean" | "weighted.mean_narm" | "anyDuplicated" | "cumany" | "cumall"
        | "cummean" | "lag" | "lead" | "nth" | "row_number" | "min_rank" | "dense_rank"
        | "percent_rank" | "cume_dist" | "na_if" | "findInterval" => {
            let f = match op.as_str() {
                "atan2" => Fun::MathTwo(0),
                "beta" => Fun::MathTwo(1),
                "lbeta" => Fun::MathTwo(2),
                "choose" => Fun::MathTwo(3),
                "lchoose" => Fun::MathTwo(4),
                "gamma" => Fun::Gamma(0),
                "lgamma" => Fun::Gamma(1),
                "digamma" => Fun::Gamma(2),
                ":" => Fun::More(More::Colon),
                "seq1" => Fun::More(More::Seq1),
                "seq_by" => Fun::More(More::SeqBy),
                "seq_out" => Fun::More(More::SeqOut),
                "range" => Fun::More(More::Range(false)),
                "range_narm" => Fun::More(More::Range(true)),
                "cor" => Fun::More(More::Cor),
                "weighted.mean" => Fun::More(More::WeightedMean(false)),
                "weighted.mean_narm" => Fun::More(More::WeightedMean(true)),
                "anyDuplicated" => Fun::More(More::AnyDuplicated),
                "cumany" => Fun::More(More::CumLogic(true)),
                "cumall" => Fun::More(More::CumLogic(false)),
                "cummean" => Fun::More(More::CumMean),
                "lag" => Fun::More(More::Lag(false)),
                "lead" => Fun::More(More::Lag(true)),
                "nth" => Fun::More(More::Nth),
                "row_number" => Fun::More(More::RowRank(0)),
                "min_rank" => Fun::More(More::RowRank(1)),
                "dense_rank" => Fun::More(More::RowRank(2)),
                "percent_rank" => Fun::More(More::RowRank(3)),
                "cume_dist" => Fun::More(More::RowRank(4)),
                "na_if" => Fun::More(More::NaIf),
                _ => Fun::More(More::FindInterval),
            };
            Node::Fun(f, (1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?)
        }
        "coalesce" => Node::Coalesce((1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?),
        "%in%" => Node::In(boxed(1)?, boxed(2)?),
        "sample" => {
            let sz = match l.get_by_index(2) {
                Some(s) if !s.is_null() => Some(Box::new(decode(s.0)?)),
                _ => None,
            };
            let rep = logicals_of(l.get_by_index(3).ok_or_else(|| bad("sample replace"))?.0)?
                .first()
                .copied()
                == Some(1);
            let prob = match l.get_by_index(4) {
                Some(s) if !s.is_null() => Some(Box::new(decode(s.0)?)),
                _ => None,
            };
            Node::Sample(boxed(1)?, sz, rep, prob)
        }
        "runif_ab" => Node::Rand(false, boxed(1)?, boxed(2)?),
        "rnorm_ab" => Node::Rand(true, boxed(1)?, boxed(2)?),
        "[" => Node::Index(boxed(1)?, boxed(2)?),
        "[[" => Node::Elem(boxed(1)?, boxed(2)?),
        "&&" => Node::ShortLogic(true, boxed(1)?, boxed(2)?),
        "||" => Node::ShortLogic(false, boxed(1)?, boxed(2)?),
        "block" => {
            let stmts = l.get_by_index(1).ok_or_else(|| bad("block stmts"))?;
            let stmts = ListSexp::try_from(stmts).map_err(|_| bad("block stmts"))?;
            let mut out = Vec::with_capacity(stmts.len());
            for s in stmts.values_iter() {
                out.push(decode(s.0)?);
            }
            Node::Block(out)
        }
        "for" => Node::For(slot(1)?, boxed(2)?, boxed(3)?),
        "jump" => Node::Jump(
            logicals_of(l.get_by_index(1).ok_or_else(|| bad("jump"))?.0)?.first() == Some(&1),
        ),
        "let" => Node::Let(slot(1)?, boxed(2)?),
        "local" => Node::Local(slot(1)?),
        "set_local_elem" => Node::SetLocalElem(slot(1)?, boxed(2)?, boxed(3)?),
        "set_local_idx" => Node::SetLocalIdx(slot(1)?, boxed(2)?, boxed(3)?),
        "if" => {
            let el = match l.get_by_index(3) {
                Some(s) if !s.is_null() => Some(Box::new(decode(s.0)?)),
                _ => None,
            };
            Node::If(boxed(1)?, boxed(2)?, el)
        }
        "runif_ab1" => Node::Draw1(false, boxed(1)?, boxed(2)?),
        "rnorm_ab1" => Node::Draw1(true, boxed(1)?, boxed(2)?),
        "as_int" => Node::Cast(true, boxed(1)?),
        "as_dbl" => Node::Cast(false, boxed(1)?),
        "abs" => Node::Abs(boxed(1)?),
        "min" | "max" | "min_narm" | "max_narm" => Node::Extreme(
            op.starts_with("max"),
            op.ends_with("_narm"),
            (1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?,
        ),
        "rev" | "head" | "tail" | "diff" | "prod" | "prod_narm" => {
            let v = match op.as_str() {
                "rev" => Vec1::Rev,
                "head" => Vec1::Head,
                "tail" => Vec1::Tail,
                "diff" => Vec1::Diff,
                _ => Vec1::Prod(op == "prod_narm"),
            };
            Node::Vec1(v, (1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?)
        }
        "sort" | "order" => {
            let flag = |i: usize| -> savvy::Result<i32> {
                let v = logicals_of(l.get_by_index(i).ok_or_else(|| bad("sort flag"))?.0)?;
                v.first().copied().ok_or_else(|| bad("sort flag"))
            };
            let dec = flag(2)? == 1;
            let v = if op == "sort" {
                Vec1::Sort(dec)
            } else {
                Vec1::Order(
                    dec,
                    match flag(3)? {
                        0 => 0,
                        1 => 1,
                        _ => 2,
                    },
                )
            };
            Node::Vec1(v, vec![arg(1)?])
        }
        "match" | "duplicated" => {
            // a literal `nomatch` / `fromLast`
            let lit = l.get_by_index(if op == "match" { 3 } else { 2 });
            let lit = lit.ok_or_else(|| bad("match literal"))?.0;
            let v = if op == "match" {
                Vec1::Match(
                    store::numbers_of::<i32>(lit, rapi::INTSXP)?.ok_or_else(|| bad("nomatch"))?[0],
                )
            } else {
                Vec1::Duplicated(logicals_of(lit)?.first() == Some(&1))
            };
            let k = if op == "match" { 3 } else { 2 };
            Node::Vec1(v, (1..k).map(arg).collect::<savvy::Result<Vec<_>>>()?)
        }
        "sin" => Node::Libm(Libm::Sin, boxed(1)?),
        "cos" => Node::Libm(Libm::Cos, boxed(1)?),
        "tan" => Node::Libm(Libm::Tan, boxed(1)?),
        "tanh" => Node::Libm(Libm::Tanh, boxed(1)?),
        "logb" => {
            let base = l.get_by_index(2).and_then(|v| f64::try_from(v).ok());
            Node::Libm(Libm::Log(base.ok_or_else(|| bad("logb base"))?), boxed(1)?)
        }
        "concat" | "union" | "intersect" | "setdiff" | "as_lgl" | "numeric" | "integer" => {
            let v = match op.as_str() {
                "concat" => Vec1::Concat,
                "union" => Vec1::Union,
                "intersect" => Vec1::Intersect,
                "setdiff" => Vec1::Setdiff,
                "as_lgl" => Vec1::AsLogical,
                "numeric" => Vec1::Zeros(false),
                _ => Vec1::Zeros(true),
            };
            Node::Vec1(v, (1..l.len()).map(arg).collect::<savvy::Result<Vec<_>>>()?)
        }
        "tabulate" | "rep" => {
            // the arguments given (`NULL`: not given) and which they are
            let mut given = Vec::new();
            let mut args = vec![arg(1)?];
            for i in 2..l.len() {
                let a = l.get_by_index(i).ok_or_else(|| bad("rep argument"))?;
                given.push(!a.is_null());
                if !a.is_null() {
                    args.push(decode(a.0)?);
                }
            }
            let g = |i: usize| given.get(i).copied().unwrap_or(false);
            let v = if op == "rep" {
                Vec1::Rep(g(0), g(1), g(2))
            } else {
                Vec1::Tabulate(g(0))
            };
            Node::Vec1(v, args)
        }
        "pdist" => {
            let k = l.get_by_index(1).ok_or_else(|| bad("pdist kind"))?.0;
            let k = store::numbers_of::<i32>(k, rapi::INTSXP)?.ok_or_else(|| bad("pdist kind"))?;
            let flag = |i: usize| -> savvy::Result<bool> {
                let v = logicals_of(l.get_by_index(i).ok_or_else(|| bad("pdist flag"))?.0)?;
                Ok(v.first() == Some(&1))
            };
            let kind = u8::try_from(k[0]).map_err(|_| bad("pdist kind"))?;
            Node::Fun(
                Fun::Dist(kind, flag(2)?, flag(3)?),
                (4..7).map(arg).collect::<savvy::Result<Vec<_>>>()?,
            )
        }
        "any" => Node::AnyAll(true, false, boxed(1)?),
        "any_narm" => Node::AnyAll(true, true, boxed(1)?),
        "all" => Node::AnyAll(false, false, boxed(1)?),
        "all_narm" => Node::AnyAll(false, true, boxed(1)?),
        "between" => Node::Between(boxed(1)?, boxed(2)?, boxed(3)?),
        "ifelse" => Node::BaseIfElse(boxed(1)?, boxed(2)?, boxed(3)?),
        "seq_len" => Node::SeqLen(boxed(1)?),
        "seq_along" => Node::SeqAlong(boxed(1)?),
        "length" => Node::Length(boxed(1)?),
        "rank_random" => Node::RankRandom(boxed(1)?),
        "sample_int" => {
            let sz = match l.get_by_index(2) {
                Some(s) if !s.is_null() => Some(Box::new(decode(s.0)?)),
                _ => None,
            };
            let rep = logicals_of(
                l.get_by_index(3)
                    .ok_or_else(|| bad("sample_int replace"))?
                    .0,
            )?
            .first()
            .copied()
                == Some(1);
            let prob = match l.get_by_index(4) {
                Some(s) if !s.is_null() => Some(Box::new(decode(s.0)?)),
                _ => None,
            };
            Node::SampleInt(boxed(1)?, sz, rep, prob)
        }
        "rdist" => {
            let k = l.get_by_index(1).ok_or_else(|| bad("rdist kind"))?.0;
            let k = store::numbers_of::<i32>(k, rapi::INTSXP)?.ok_or_else(|| bad("rdist kind"))?;
            let kind = u8::try_from(k[0]).map_err(|_| bad("rdist kind"))?;
            let one = logicals_of(l.get_by_index(2).ok_or_else(|| bad("rdist one"))?.0)?
                .first()
                .copied()
                == Some(1);
            let b = match l.get_by_index(4) {
                Some(s) if !s.is_null() => Some(Box::new(decode(s.0)?)),
                _ => None,
            };
            Node::RDist(kind, one, boxed(3)?, b)
        }
        other => return Err(bad(&format!("unknown operator `{other}`"))),
    })
}

fn draws(n: &Node) -> bool {
    match n {
        Node::Runif
        | Node::Sample(..)
        | Node::Rand(..)
        | Node::Draw1(..)
        | Node::SampleInt(..)
        | Node::RDist(..)
        | Node::RankRandom(..) => true,
        Node::Const(_)
        | Node::Input(_)
        | Node::N
        | Node::ConstVec(_)
        | Node::Local(_)
        | Node::Jump(_) => false,
        Node::Unary(_, x)
        | Node::Libm(_, x)
        | Node::Reduce(_, x)
        | Node::ReduceNaRm(_, x)
        | Node::Cast(_, x)
        | Node::Abs(x)
        | Node::AnyAll(_, _, x)
        | Node::SeqLen(x)
        | Node::SeqAlong(x)
        | Node::Length(x)
        | Node::Let(_, x) => draws(x),
        Node::Bin(_, a, b)
        | Node::In(a, b)
        | Node::Index(a, b)
        | Node::Elem(a, b)
        | Node::ShortLogic(_, a, b)
        | Node::For(_, a, b)
        | Node::SetLocalElem(_, a, b)
        | Node::SetLocalIdx(_, a, b) => draws(a) || draws(b),
        Node::Fun(_, a)
        | Node::Coalesce(a)
        | Node::Extreme(_, _, a)
        | Node::Vec1(_, a)
        | Node::Block(a) => a.iter().any(draws),
        Node::IfElse(a, b, c) | Node::Between(a, b, c) | Node::BaseIfElse(a, b, c) => {
            draws(a) || draws(b) || draws(c)
        }
        Node::If(a, b, c) => draws(a) || draws(b) || c.as_deref().is_some_and(draws),
        Node::CaseWhen(p, d) => {
            p.iter().any(|(c, v)| draws(c) || draws(v)) || d.as_deref().is_some_and(draws)
        }
        Node::PMinMax(_, a) => a.iter().any(draws),
        Node::Cse(_, _, inner) => draws(inner),
    }
}

/// The number of `Runif` sites of `n` if every node is evaluated element by
/// element with all children always evaluated (so a whole-vector evaluation with
/// per-group draws laid out by the caller equals per-group evaluation); `None`
/// for any other node. `solo`: every group is one row, where `runif(1)` is
/// `runif(n())`. Exhaustive on purpose: a new `Node` must be decided here.
fn runif_sites_of(n: &Node, solo: bool) -> Option<usize> {
    match n {
        Node::Runif => Some(1),
        Node::Draw1(false, a, b)
            if solo
                && matches!(**a, Node::Const(Konst::Dbl(x)) if x == 0.0)
                && matches!(**b, Node::Const(Konst::Dbl(x)) if x == 1.0) =>
        {
            Some(1)
        }
        Node::Const(_) | Node::Input(_) | Node::ConstVec(_) => Some(0),
        Node::Unary(_, x) | Node::Libm(_, x) | Node::Cast(_, x) | Node::Abs(x) => {
            runif_sites_of(x, solo)
        }
        Node::Bin(_, a, b) => Some(runif_sites_of(a, solo)? + runif_sites_of(b, solo)?),
        Node::IfElse(a, b, c) | Node::Between(a, b, c) => {
            Some(runif_sites_of(a, solo)? + runif_sites_of(b, solo)? + runif_sites_of(c, solo)?)
        }
        Node::CaseWhen(p, d) => {
            let mut t = 0;
            for (c, v) in p {
                t += runif_sites_of(c, solo)? + runif_sites_of(v, solo)?;
            }
            if let Some(d) = d.as_deref() {
                t += runif_sites_of(d, solo)?;
            }
            Some(t)
        }
        Node::PMinMax(_, a) | Node::Coalesce(a) => {
            let mut t = 0;
            for x in a {
                t += runif_sites_of(x, solo)?;
            }
            Some(t)
        }
        Node::Cse(_, _, inner) => runif_sites_of(inner, solo),
        Node::Fun(f, args) => {
            use tidyabm_core::calls::Fun;
            match f {
                Fun::Pow
                | Fun::Mod(_)
                | Fun::Round(_)
                | Fun::LogBase
                | Fun::BitwAnd
                | Fun::MathTwo(_)
                | Fun::Gamma(_)
                | Fun::Dist(..) => {
                    let mut t = 0;
                    for x in args {
                        t += runif_sites_of(x, solo)?;
                    }
                    Some(t)
                }
                _ => None,
            }
        }
        Node::In(a, b) if matches!(**b, Node::Const(_) | Node::ConstVec(_)) => {
            runif_sites_of(a, solo)
        }
        Node::BaseIfElse(a, b, c) => {
            // `ifelse(a, b, c)` evaluates `b`/`c` only if `any(a)`/`any(!a)`; allow
            // whole-vector evaluation only when the branches do not draw.
            if runif_sites_of(b, solo)? != 0 || runif_sites_of(c, solo)? != 0 {
                return None;
            }
            runif_sites_of(a, solo)
        }
        Node::N
        | Node::Reduce(..)
        | Node::ReduceNaRm(..)
        | Node::In(..)
        | Node::Sample(..)
        | Node::Rand(..)
        | Node::Index(..)
        | Node::Elem(..)
        | Node::If(..)
        | Node::Block(..)
        | Node::Let(..)
        | Node::For(..)
        | Node::Jump(..)
        | Node::Local(..)
        | Node::SetLocalElem(..)
        | Node::SetLocalIdx(..)
        | Node::ShortLogic(..)
        | Node::Draw1(..)
        | Node::Extreme(..)
        | Node::AnyAll(..)
        | Node::SeqLen(..)
        | Node::SeqAlong(..)
        | Node::Length(..)
        | Node::RankRandom(..)
        | Node::SampleInt(..)
        | Node::RDist(..)
        | Node::Vec1(..) => None,
    }
}

/// The data of a protected logical vector, in place (ALTREP materialised in `protect`).
fn logicals_of<'a>(x: SEXP) -> savvy::Result<&'a [i32]> {
    // SAFETY: main thread; `x` is a protected LGLSXP (checked by every caller).
    let n = unsafe { rapi::Rf_xlength(x) } as usize;
    if n == 0 {
        return Ok(&[]);
    }
    // SAFETY: as above; DATAPTR_OR_NULL never allocates or raises.
    let direct = unsafe { rapi::DATAPTR_OR_NULL(x) } as *const i32;
    if !direct.is_null() {
        // SAFETY: a logical vector's data is `n` ints, fixed while `x` is protected.
        return Ok(unsafe { std::slice::from_raw_parts(direct, n) });
    }
    // SAFETY: as above; LOGICAL_RO may materialise (allocate), hence `protect`.
    unsafe {
        let p = rapi::protect_value(std::ptr::null(), move || rapi::LOGICAL_RO(x))?;
        Ok(std::slice::from_raw_parts(p, n))
    }
}

/// One input as evaluator values, borrowing R's memory; `None` for a type the
/// evaluator does not take.
pub(crate) fn vals_of<'a>(x: SEXP, stack: bool) -> savvy::Result<Option<Vals<'a>>> {
    // SAFETY: main thread; `x` is an element of a protected argument list.
    let t = unsafe { rapi::TYPEOF(x) };
    Ok(Some(match t {
        REALSXP => Vals::Dbl(Cow::Borrowed(store::numbers_of(x, REALSXP)?.unwrap_or(&[]))),
        rapi::INTSXP => Vals::Int(Cow::Borrowed(
            store::numbers_of(x, rapi::INTSXP)?.unwrap_or(&[]),
        )),
        LGLSXP => Vals::Lgl(Cow::Borrowed(logicals_of(x)?)),
        STRSXP => {
            let c = store::chars_of(x)?;
            // SAFETY: a SEXP is a pointer, the size and alignment of a usize; the
            // slice is only read, while `x` keeps its CHARSXPs alive.
            Vals::Str(Cow::Borrowed(unsafe {
                std::slice::from_raw_parts(c.as_ptr() as *const usize, c.len())
            }))
        }
        VECSXP if stack => return stacked(x),
        _ => return Ok(None),
    }))
}

/// A list of vectors of one type, stacked into one (an `abm_global()` input read
/// across groups).
pub(crate) fn stacked<'a>(x: SEXP) -> savvy::Result<Option<Vals<'a>>> {
    let l = ListSexp::try_from(Sexp(x)).map_err(|_| bad("stacked input"))?;
    let mut out: Option<Vals<'a>> = None;
    for part in l.values_iter() {
        // SAFETY: main thread; `part` is an element of a protected list.
        if unsafe { rapi::TYPEOF(part.0) } == VECSXP {
            return Ok(None);
        }
        let Some(v) = vals_of(part.0, false)? else {
            return Ok(None);
        };
        out = Some(match (out, v) {
            (None, v) => owned(v),
            (Some(Vals::Dbl(mut a)), Vals::Dbl(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Dbl(a)
            }
            (Some(Vals::Int(mut a)), Vals::Int(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Int(a)
            }
            (Some(Vals::Lgl(mut a)), Vals::Lgl(b)) => {
                a.to_mut().extend_from_slice(&b);
                Vals::Lgl(a)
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

/// `v` with its data owned, so further parts can be appended.
pub(crate) fn owned(v: Vals<'_>) -> Vals<'static> {
    match v {
        Vals::Dbl(b) => Vals::Dbl(Cow::Owned(b.into_owned())),
        Vals::Int(b) => Vals::Int(Cow::Owned(b.into_owned())),
        Vals::Lgl(b) => Vals::Lgl(Cow::Owned(b.into_owned())),
        Vals::Str(b) => Vals::Str(Cow::Owned(b.into_owned())),
    }
}

struct RHost<'r> {
    rng: Option<&'r mut RRng>,
    /// pre-drawn `runif` sites, reversed (the next site is the last): see
    /// [`RxProgram::compute_one_taped`]; empty = draw from `rng`
    tape: Vec<Vec<f64>>,
    na_real: f64,
    na_str: usize,
    /// an R condition caught while calling R back, re-raised after `eval()`
    err: Option<savvy::Error>,
    win: Option<Box<tidyabm_core::window::Windows>>,
}

impl Host for RHost<'_> {
    fn windows(&mut self) -> Option<&mut Option<Box<tidyabm_core::window::Windows>>> {
        Some(&mut self.win)
    }
    fn na_real(&self) -> f64 {
        self.na_real
    }
    fn na_str(&self) -> usize {
        self.na_str
    }
    fn str_ascii(&self, s: usize) -> bool {
        // SAFETY: `s` is the address of a live CHARSXP (from an input or the IR);
        // R_CHAR gives its NUL-terminated bytes without allocating.
        let p = unsafe { rapi::R_CHAR(s as SEXP) };
        // SAFETY: NUL-terminated, valid while the CHARSXP lives.
        unsafe { std::ffi::CStr::from_ptr(p) }.to_bytes().is_ascii()
    }
    fn runif(&mut self, n: usize) -> Result<Vec<f64>, Decline> {
        if let Some(site) = self.tape.pop() {
            if site.len() != n {
                return Err(Decline("a taped draw of the wrong length"));
            }
            return Ok(site);
        }
        let Some(r) = self.rng.as_deref_mut() else {
            return Err(Decline("a draw outside the RNG scope"));
        };
        let mut v = vec![0.0; n];
        // R's runif(n) is Rf_runif(0, 1) per element
        if let Err(e) = r.fill(&mut v, Draw::Rmath2(rapi::Rf_runif, 0.0, 1.0)) {
            self.err = Some(e);
            return Err(Decline("an R condition while drawing"));
        }
        Ok(v)
    }
    fn math2(&mut self, kind: u8, x: &[f64], y: &[f64], m: usize) -> Result<Vec<f64>, Decline> {
        match call_math2(kind, x, y, m) {
            Ok(v) => Ok(v),
            Err(e) => {
                self.err = Some(e);
                Err(Decline("an R condition in ^, round() or signif()"))
            }
        }
    }
    fn modulus(&self, x: &[f64], y: &[f64], m: usize, div: bool) -> Result<Vec<f64>, Decline> {
        reduce::modulus(x, y, m, div).ok_or(Decline("%% loses accuracy (R warns)"))
    }
    fn cum(&self, product: bool, x: &[f64]) -> Vec<f64> {
        if product {
            reduce::cumprod(x)
        } else {
            reduce::cumsum(x)
        }
    }
    fn cov(&self, x: &[f64], y: &[f64]) -> f64 {
        reduce::cov(x, y)
    }
    fn cov_narm(&self, x: &[f64]) -> f64 {
        reduce::cov_narm(x)
    }
    fn sum(&self, x: &[f64]) -> f64 {
        reduce::sum(x, false)
    }
    fn mean(&self, x: &[f64]) -> f64 {
        reduce::mean(x)
    }
    fn mean_int(&self, x: &[i32]) -> f64 {
        reduce::mean_int(x)
    }
    fn prod(&self, x: &[f64], na_rm: bool) -> f64 {
        reduce::prod(x, na_rm)
    }
    fn rand2(&mut self, norm: bool, a: f64, b: f64, n: usize) -> Result<Vec<f64>, Decline> {
        // a taped `runif(1)`: one draw per one-row group (`runif_sites_of(, solo)`)
        if let Some(site) = self.tape.pop() {
            return Ok(site);
        }
        let Some(r) = self.rng.as_deref_mut() else {
            return Err(Decline("a draw outside the RNG scope"));
        };
        let mut v = vec![0.0; n];
        let f = if norm { rapi::Rf_rnorm } else { rapi::Rf_runif };
        if let Err(e) = r.fill(&mut v, Draw::Rmath2(f, a, b)) {
            self.err = Some(e);
            return Err(Decline("an R condition while drawing"));
        }
        Ok(v)
    }
    fn unif_index(&mut self, dn: f64, n: usize) -> Result<Vec<i32>, Decline> {
        let Some(r) = self.rng.as_deref_mut() else {
            return Err(Decline("a draw outside the RNG scope"));
        };
        if r.is_fast() && dn >= 1.0 && dn <= f64::from(u32::MAX) && dn.fract() == 0.0 {
            let mut ibuf = vec![0u32; n];
            if r.fill_index_u32(&mut ibuf, dn as u32) {
                return Ok(ibuf.into_iter().map(|u| u as i32 + 1).collect());
            }
        }
        let mut v = vec![0.0; n];
        if let Err(e) = r.fill(&mut v, Draw::Index(dn)) {
            self.err = Some(e);
            return Err(Decline("an R condition while drawing"));
        }
        Ok(v.iter().map(|&x| x as i32 + 1).collect())
    }
    fn sample_int(&mut self, n: usize, size: usize, replace: bool) -> Result<Vec<i32>, Decline> {
        if tidyabm_core::sample::check_sample(n, size, replace).is_err() {
            return Err(Decline("sample.int() invalid n or size"));
        }
        let Some(r) = self.rng.as_deref_mut() else {
            return Err(Decline("a draw outside the RNG scope"));
        };
        if (replace || size < 2) && r.is_fast() {
            if let Ok(cn) = u32::try_from(n) {
                let mut ibuf = vec![0u32; size];
                if r.fill_index_u32(&mut ibuf, cn) {
                    return Ok(ibuf.into_iter().map(|u| u as i32 + 1).collect());
                }
            }
        }
        tidyabm_core::sample::sample_int(r, n, size, replace)
            .map_err(|_| Decline("sample.int() failed"))
    }
    fn sample_int_prob(
        &mut self,
        n: usize,
        size: usize,
        replace: bool,
        prob: &[f64],
    ) -> Result<Vec<i32>, Decline> {
        if tidyabm_core::sample::check_sample_prob(n, size, replace, prob, |x| {
            reduce::sum(x, false)
        })
        .is_err()
        {
            return Err(Decline("sample() invalid prob or size"));
        }
        let Some(r) = self.rng.as_deref_mut() else {
            return Err(Decline("a draw outside the RNG scope"));
        };
        tidyabm_core::sample::sample_int_prob(r, n, size, replace, prob)
            .map_err(|_| Decline("sample() with prob failed"))
    }
    fn rdist(
        &mut self,
        kind: u8,
        av: &[f64],
        bv: &[f64],
        n: usize,
    ) -> Result<Vals<'static>, Decline> {
        let Some(r) = self.rng.as_deref_mut() else {
            return Err(Decline("a draw outside the RNG scope"));
        };
        if kind >= 4 {
            // R recycles the parameters; a zero-length one gives NA (R warns)
            if n > 0 && (av.is_empty() || bv.is_empty()) {
                return Err(Decline("rdist() with a zero-length parameter (R warns)"));
            }
            // where R warns (NaN), decline before any draw (measured against R: a
            // zero shape or scale gives rgamma() 0 whatever the other's sign)
            let (f, ok): (crate::rng::Rmath2, fn(f64, f64) -> bool) = match kind {
                4 => (rapi::Rf_rbeta, |a, b| a >= 0.0 && b >= 0.0),
                5 => (rapi::Rf_rgamma, |a, s| {
                    !a.is_nan() && !s.is_nan() && ((a >= 0.0 && s >= 0.0) || a == 0.0 || s == 0.0)
                }),
                6 => (rgeom2, |p, _| {
                    p > 0.0 && p <= 1.0 && ((1.0 - p) / p).is_finite()
                }),
                // `runif()`, `rnorm()` with a parameter per row
                7 => (rapi::Rf_runif, |a, b| {
                    a.is_finite() && b.is_finite() && a <= b
                }),
                8 => (rapi::Rf_rnorm, |a, b| {
                    a.is_finite() && b.is_finite() && b >= 0.0
                }),
                _ => return Err(Decline("unknown rdist kind")),
            };
            let mut v = vec![0.0; n];
            let drawn = if let ([a], [b]) = (av, bv) {
                // one value each (the usual form): checked once, no recycling
                if n > 0 && !ok(*a, *b) {
                    return Err(Decline("rdist() parameter out of range (R warns)"));
                }
                r.fill(&mut v, Draw::Rmath2(f, *a, *b))
            } else {
                if (0..n).any(|i| !ok(av[i % av.len()], bv[i % bv.len()])) {
                    return Err(Decline("rdist() parameter out of range (R warns)"));
                }
                r.fill_vec(&mut v, f, av, bv)
            };
            if let Err(e) = drawn {
                self.err = Some(e);
                return Err(Decline("an R condition while drawing"));
            }
            // R warns "NAs produced" for any NaN (an invalid parameter); the loop
            // replays from the saved `.Random.seed`
            if any_of(&v, f64::is_nan) {
                return Err(Decline("rdist() made NaN (R warns)"));
            }
            return Ok(rdist_out(v, kind == 6));
        }
        let (a, b) = (av[0], bv[0]);
        let fin = a.is_finite() && b.is_finite();
        let (d, ok, as_int) = match kind {
            0 => {
                let sz_ok = a >= 0.0 && a <= i32::MAX as f64 && a.fract() == 0.0;
                (
                    Draw::Rmath2(rapi::Rf_rbinom, a, b),
                    fin && sz_ok && (0.0..=1.0).contains(&b),
                    true,
                )
            }
            1 => (Draw::Rmath1(rapi::Rf_rpois, a), fin && a >= 0.0, true),
            2 => (
                Draw::Rmath1(rapi::Rf_rexp, 1.0 / a),
                fin && a > 0.0 && (1.0 / a).is_finite(),
                false,
            ),
            3 => (Draw::Rmath2(rapi::Rf_rlnorm, a, b), fin && b >= 0.0, false),
            _ => return Err(Decline("unknown rdist kind")),
        };
        if !ok {
            return Err(Decline("rdist() parameter out of range (R warns)"));
        }
        let mut v = vec![0.0; n];
        if let Err(e) = r.fill(&mut v, d) {
            self.err = Some(e);
            return Err(Decline("an R condition while drawing"));
        }
        if v.iter().any(|x| x.is_nan()) {
            return Err(Decline("rdist() made NaN (R warns)"));
        }
        Ok(rdist_out(v, as_int))
    }
    fn nan(&self) -> f64 {
        // SAFETY: reading a static of R's.
        unsafe { rapi::R_NaN }
    }
    fn dist(
        &mut self,
        kind: u8,
        x: &[f64],
        a: &[f64],
        b: &[f64],
        m: usize,
        lower: bool,
        log: bool,
    ) -> Result<Vec<f64>, Decline> {
        match call_dist(kind, [x, a, b], m, lower, log) {
            Ok(v) => Ok(v),
            Err(e) => {
                self.err = Some(e);
                Err(Decline("an R condition in a distribution function"))
            }
        }
    }
}

/// Rmath's distribution functions over `v` = `(x, a, b)`, each of length 1 or `m`.
fn call_dist(
    kind: u8,
    v: [&[f64]; 3],
    m: usize,
    lower: bool,
    log: bool,
) -> savvy::Result<Vec<f64>> {
    let mut out = vec![0.0; m];
    let op = out.as_mut_ptr();
    let [(xp, nx), (ap, na), (bp, nb)] = v.map(|s| (s.as_ptr(), s.len()));
    let (lo, lg) = (c_int::from(lower), c_int::from(log));
    // SAFETY: main thread; `protect` catches a warning R raises; the loop cannot
    // panic and reads and writes within the four slices (operands of length 1 or
    // `m`, checked by the caller).
    unsafe {
        rapi::protect(move || {
            for i in 0..m {
                let x = *xp.add(if nx == 1 { 0 } else { i });
                let a = *ap.add(if na == 1 { 0 } else { i });
                let b = *bp.add(if nb == 1 { 0 } else { i });
                *op.add(i) = match kind {
                    0 => rapi::Rf_pnorm5(x, a, b, lo, lg),
                    1 => rapi::Rf_qnorm5(x, a, b, lo, lg),
                    2 => rapi::Rf_plogis(x, a, b, lo, lg),
                    3 => rapi::Rf_dnorm4(x, a, b, lg),
                    4 => rapi::Rf_dlogis(x, a, b, lg),
                    5 => rapi::Rf_dunif(x, a, b, lg),
                    6 => rapi::Rf_punif(x, a, b, lo, lg),
                    7 => rapi::Rf_qunif(x, a, b, lo, lg),
                    8 => rapi::Rf_dexp(x, a, lg),
                    9 => rapi::Rf_pexp(x, a, lo, lg),
                    10 => rapi::Rf_qexp(x, a, lo, lg),
                    11 => rapi::Rf_dbinom(x, a, b, lg),
                    12 => rapi::Rf_pbinom(x, a, b, lo, lg),
                    13 => rapi::Rf_qbinom(x, a, b, lo, lg),
                    14 => rapi::Rf_dpois(x, a, lg),
                    15 => rapi::Rf_ppois(x, a, lo, lg),
                    16 => rapi::Rf_qpois(x, a, lo, lg),
                    17 => rapi::Rf_dgeom(x, a, lg),
                    18 => rapi::Rf_pgeom(x, a, lo, lg),
                    19 => rapi::Rf_qgeom(x, a, lo, lg),
                    20 => rapi::Rf_dlnorm(x, a, b, lg),
                    21 => rapi::Rf_plnorm(x, a, b, lo, lg),
                    22 => rapi::Rf_qlnorm(x, a, b, lo, lg),
                    23 => rapi::Rf_dbeta(x, a, b, lg),
                    24 => rapi::Rf_pbeta(x, a, b, lo, lg),
                    26 => rapi::Rf_dgamma(x, a, b, lg),
                    27 => rapi::Rf_pgamma(x, a, b, lo, lg),
                    28 => rapi::Rf_qgamma(x, a, b, lo, lg),
                    _ => rapi::Rf_qlogis(x, a, b, lo, lg),
                };
            }
        })
    }?;
    Ok(out)
}

/// R's exported Rmath functions of two numbers (`Host::math2()` lists them) element
/// by element over operands of length 1 or `m`.
fn call_math2(kind: u8, x: &[f64], y: &[f64], m: usize) -> savvy::Result<Vec<f64>> {
    let mut out = vec![0.0; m];
    let (xp, yp, op) = (x.as_ptr(), y.as_ptr(), out.as_mut_ptr());
    let (nx, ny) = (x.len(), y.len());
    // SAFETY: main thread; `protect` catches a warning R raises; the loop cannot
    // panic and reads and writes within the three slices (`x`, `y` of length 1 or
    // `m`, checked by the caller).
    unsafe {
        rapi::protect(move || {
            for i in 0..m {
                let x = *xp.add(if nx == 1 { 0 } else { i });
                let y = *yp.add(if ny == 1 { 0 } else { i });
                *op.add(i) = match kind {
                    0 => rapi::R_pow(x, y),
                    1 => rapi::Rf_fround(x, y),
                    2 => rapi::Rf_fprec(x, y),
                    3 => rapi::Rf_beta(x, y),
                    4 => rapi::Rf_lbeta(x, y),
                    5 => rapi::Rf_choose(x, y),
                    6 => rapi::Rf_lchoose(x, y),
                    7 => rapi::Rf_gammafn(x),
                    8 => rapi::Rf_lgammafn(x),
                    _ => rapi::Rf_digamma(x),
                };
            }
        })
    }?;
    Ok(out)
}

/// `src` into `dst`: of `dst`'s length, or one value recycled.
fn fill_or_copy<T: Copy>(dst: &mut [T], src: &[T]) {
    if src.len() == dst.len() {
        dst.copy_from_slice(src);
    } else {
        dst.fill(src[0]);
    }
}

/// A result as an R vector of `n` elements (a length-1 value recycled).
pub(crate) fn to_r(v: &Vals, n: usize) -> savvy::Result<Sexp> {
    if v.len() != n && v.len() != 1 {
        return Err(bad("result of the wrong length"));
    }
    let pick = |i: usize| if v.len() == 1 { 0 } else { i };
    let ty = match v {
        Vals::Dbl(_) => REALSXP,
        Vals::Int(_) => rapi::INTSXP,
        Vals::Lgl(_) => LGLSXP,
        Vals::Str(_) => STRSXP,
    };
    // SAFETY: main thread; the new vector is protected while filled and returned
    // at once (savvy protects what an entry point returns); writes stay in 0..n;
    // the CHARSXPs set are live (inputs or IR literals); no panic inside.
    let x = unsafe {
        let v: *const Vals = v;
        rapi::protect_value(rapi::R_NilValue, move || {
            let x = rapi::Rf_protect(rapi::Rf_allocVector(ty, n as isize));
            // numbers of the full length are copied in one block (`n > 0`: an empty
            // R vector has no data pointer to write to)
            match &*v {
                Vals::Dbl(d) if n > 0 => {
                    let p = rapi::REAL_OR_NULL(x) as *mut f64;
                    fill_or_copy(std::slice::from_raw_parts_mut(p, n), d);
                }
                Vals::Int(d) | Vals::Lgl(d) if n > 0 => {
                    let p = rapi::DATAPTR_OR_NULL(x) as *mut i32;
                    fill_or_copy(std::slice::from_raw_parts_mut(p, n), d);
                }
                Vals::Dbl(_) | Vals::Int(_) | Vals::Lgl(_) => {}
                Vals::Str(d) => {
                    for i in 0..n {
                        rapi::SET_STRING_ELT(x, i as isize, d[pick(i)] as SEXP);
                    }
                }
            }
            rapi::Rf_unprotect(1);
            x
        })
    }?;
    Ok(Sexp(x))
}

#[savvy]
impl RxProgram {
    /// Decode the IR: `rules` a list of node trees, `writes` (integer, 0-based, -1
    /// for none) the input each rule's result replaces for the rules after it.
    fn new(rules: ListSexp, writes: savvy::IntegerSexp) -> savvy::Result<Self> {
        run(|| {
            let ir = store::keep(rules.inner())?;
            let mut out = Vec::with_capacity(rules.len());
            for r in rules.values_iter() {
                out.push(decode(r.0)?);
            }
            let writes: Vec<Option<usize>> = writes
                .as_slice()
                .iter()
                .map(|&k| usize::try_from(k).ok())
                .collect();
            if writes.len() != out.len() {
                return Err(bad("writes and rules differ in length"));
            }
            let draws = out.iter().any(draws);
            let cse_slots = ce::compile_cse(&mut out, &writes);
            Ok(RxProgram {
                rules: out,
                writes,
                draws,
                cse_slots,
                fast_cache: std::cell::RefCell::new(None),
                fused: std::cell::RefCell::new(FusedCache::default()),
                segs: std::cell::RefCell::new(Vec::new()),
                _ir: ir,
            })
        })
    }

    fn draws(&self) -> savvy::Result<Sexp> {
        run(|| savvy::OwnedLogicalSexp::try_from_scalar(self.draws).map(Into::into))
    }

    /// Evaluate every rule, in order, over `n` rows of `inputs`; each result as an
    /// R vector of `out_n` elements. With `stacked`, an input that is a list of
    /// vectors is their concatenation (a column read across groups); otherwise a
    /// list input declines. `NULL` (and the reason kept for `rs_rx_reason()`)
    /// where R must evaluate the step instead.
    fn eval(&self, inputs: ListSexp, n: i32, out_n: i32, stacked: bool) -> savvy::Result<Sexp> {
        run(|| {
            let n = usize::try_from(n).map_err(|_| bad("negative n"))?;
            let out_n = usize::try_from(out_n).map_err(|_| bad("negative out_n"))?;
            let mut ins = Vec::with_capacity(inputs.len());
            for x in inputs.values_iter() {
                match vals_of(x.0, stacked)? {
                    Some(v) => ins.push(v),
                    None => return declined(Decline("an input of an unsupported type")),
                }
            }
            let res = match self.compute(ins, n, out_n)? {
                Ok(r) => r,
                Err(d) => return declined(d),
            };
            let mut out = OwnedListSexp::new(res.len(), false)?;
            for (i, v) in res.iter().enumerate() {
                out.set_value(i, to_r(v, out_n)?)?;
            }
            Ok(out.into())
        })
    }
}

impl RxProgram {
    /// Rules `start..end` over `n` rows by the fused kernel, if every node compiles for
    /// these inputs: `None` where the tree evaluator must run (the draws made for the
    /// kernel are then on `h.tape`, so it makes none twice). With `writes`, a rule's
    /// result replaces its write target for the rules after it.
    fn fused_rules<'a>(
        &self,
        start: usize,
        end: usize,
        writes: bool,
        ins: &[Vals<'a>],
        n: usize,
        h: &mut RHost<'_>,
    ) -> Option<Result<Vec<Vals<'a>>, Decline>> {
        if n < FUSE_MIN_ROWS || start >= end {
            return None;
        }
        let key = FusedProg::key(ins, n)?;
        let mut fc = self.fused.try_borrow_mut().ok()?;
        let FusedCache {
            entries, scratch, ..
        } = &mut *fc;
        let at = match entries
            .iter()
            .position(|e| e.start == start && e.end == end && e.writes == writes && e.key == key)
        {
            Some(i) => i,
            None => {
                if entries.len() >= 16 {
                    entries.clear();
                }
                let none = vec![None; end - start];
                let w = if writes {
                    &self.writes[start..end]
                } else {
                    &none[..]
                };
                let prog = FusedProg::compile(&self.rules[start..end], w, ins, &*h);
                entries.push(FusedEntry {
                    start,
                    end,
                    writes,
                    key,
                    prog,
                });
                entries.len() - 1
            }
        };
        let prog = entries[at].prog.as_ref();
        let prog = prog.filter(|p| p.row_ops() >= 2)?;
        let mut sites = Vec::with_capacity(prog.sites());
        for _ in 0..prog.sites() {
            match h.runif(n) {
                Ok(v) => sites.push(v),
                Err(d) => return Some(Err(d)),
            }
        }
        match prog.eval(ins, n, &*h, &sites, scratch) {
            Ok(v) => Some(Ok(v)),
            Err(Fallback) => {
                h.tape.extend(sites.into_iter().rev());
                None
            }
        }
    }

    /// Whether [`RxProgram::compute_cond`] may be used: rules that read the inputs
    /// as they were, with no sharing across rules.
    pub(crate) fn can_cond(&self) -> bool {
        self.writes.iter().all(Option::is_none) && (self.cse_slots == 0 || self.rules.len() == 1)
    }

    /// Rule `k` as `if_else(c, new, <input target>)` over `n` rows, by the fused
    /// kernel: the rows where `c` is not `FALSE` and the value changes.
    fn fused_cond(
        &self,
        k: usize,
        target: usize,
        ins: &[Vals<'_>],
        n: usize,
        h: &mut RHost<'_>,
    ) -> CondRun {
        if n < FUSE_MIN_ROWS {
            return CondRun::No;
        }
        let Some(key) = FusedProg::key(ins, n) else {
            return CondRun::No;
        };
        let Ok(mut fc) = self.fused.try_borrow_mut() else {
            return CondRun::No;
        };
        let FusedCache { conds, scratch, .. } = &mut *fc;
        let at = match conds
            .iter()
            .position(|e| e.rule == k && e.target == target && e.key == key)
        {
            Some(i) => i,
            None => {
                if conds.len() >= 16 {
                    conds.clear();
                }
                let prog = FusedProg::compile_cond(&self.rules[k], target, ins, &*h);
                let gated = FusedProg::compile_cond_gated(&self.rules[k], target, ins, &*h);
                conds.push(CondEntry {
                    rule: k,
                    target,
                    key,
                    prog,
                    gated,
                    skip: 0,
                });
                conds.len() - 1
            }
        };
        // Under fast RNG with no pre-filled tape, prefer the gated program so `runif`
        // is drawn only for rows where the non-drawing gate condition holds.
        if h.tape.is_empty() && h.rng.as_ref().is_some_and(|r| r.is_fast()) {
            if let Some(ref gprog) = conds[at].gated {
                let mut r_opt = h.rng.take();
                let eval_res = {
                    let rng = r_opt.as_mut().expect("fast rng");
                    let pure_h = RHost {
                        rng: None,
                        tape: Vec::new(),
                        na_real: h.na_real,
                        na_str: h.na_str,
                        err: None,
                        win: None,
                    };
                    gprog.eval_cond_gated(ins, n, &pure_h, || rng.next_unif_fast(), scratch)
                };
                h.rng = r_opt;
                if let Ok(sp) = eval_res {
                    return CondRun::Done(Ok(sp));
                }
            }
        }
        if conds[at].skip > 0 {
            conds[at].skip -= 1;
            return CondRun::No;
        }
        let Some(prog) = conds[at].prog.as_ref() else {
            return CondRun::No;
        };
        let mut sites = Vec::with_capacity(prog.sites());
        for _ in 0..prog.sites() {
            match h.runif(n) {
                Ok(v) => sites.push(v),
                Err(d) => return CondRun::Done(Err(d)),
            }
        }
        match prog.eval_cond(ins, n, &*h, &sites, scratch) {
            Ok(sp) => {
                // collecting changes costs more than a whole column when most rows change
                if sp.rows.len() * 4 > n {
                    conds[at].skip = 32;
                }
                CondRun::Done(Ok(sp))
            }
            Err(Fallback) => {
                h.tape.extend(sites.into_iter().rev());
                CondRun::Tree
            }
        }
    }

    /// Try evaluating rule `k` (a single conditional update `x ~ if_else(gate & (runif <op> p), new, x)`)
    /// directly via the gated fast-RNG kernel without pre-allocating a length-`n` uniform tape.
    /// Returns `Ok(None)` when not eligible or not under fast RNG.
    pub(crate) fn try_eval_cond_gated_one(
        &self,
        k: usize,
        target: usize,
        ins: &[Vals<'_>],
        n: usize,
    ) -> savvy::Result<Option<Sparse>> {
        if n < FUSE_MIN_ROWS || !rng::is_fast_active() {
            return Ok(None);
        }
        let Some(key) = FusedProg::key(ins, n) else {
            return Ok(None);
        };
        // SAFETY: reading statics of R's.
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        let pure_h = RHost {
            rng: None,
            tape: Vec::new(),
            na_real,
            na_str,
            err: None,
            win: None,
        };
        let Ok(mut fc) = self.fused.try_borrow_mut() else {
            return Ok(None);
        };
        let FusedCache { conds, scratch, .. } = &mut *fc;
        let at = match conds
            .iter()
            .position(|e| e.rule == k && e.target == target && e.key == key)
        {
            Some(i) => i,
            None => {
                if conds.len() >= 16 {
                    conds.clear();
                }
                let prog = FusedProg::compile_cond(&self.rules[k], target, ins, &pure_h);
                let gated = FusedProg::compile_cond_gated(&self.rules[k], target, ins, &pure_h);
                conds.push(CondEntry {
                    rule: k,
                    target,
                    key,
                    prog,
                    gated,
                    skip: 0,
                });
                conds.len() - 1
            }
        };
        let Some(ref gprog) = conds[at].gated else {
            return Ok(None);
        };
        rng::with_rng(|r| {
            if !r.is_fast() {
                return Ok(None);
            }
            Ok(gprog
                .eval_cond_gated(ins, n, &pure_h, || r.next_unif_fast(), scratch)
                .ok())
        })
    }

    /// Try evaluating a single-rule infallible program directly into a private bare
    /// `REALSXP` column `dst_sexp` (zero output allocation, zero copy). `target_in`,
    /// if `Some(tj)`, is the slot in `ins` that currently borrows `dst_sexp`; it is
    /// temporarily replaced before mutating `dst_sexp` so `&[f64]` and `&mut [f64]`
    /// never alias. Returns `Ok(true)` if the column was written in place.
    pub(crate) fn try_eval_into_dbl(
        &self,
        ins: &mut [Vals<'_>],
        target_in: Option<usize>,
        dst_sexp: SEXP,
        mask: Option<&[bool]>,
        n: usize,
    ) -> savvy::Result<bool> {
        if self.rules.len() != 1 || self.draws || n < FUSE_MIN_ROWS {
            return Ok(false);
        }
        // SAFETY: reading type tag of protected SEXP `dst_sexp`.
        if unsafe { rapi::TYPEOF(dst_sexp) } != REALSXP {
            return Ok(false);
        }
        let Some(key) = FusedProg::key(ins, n) else {
            return Ok(false);
        };
        // SAFETY: reading statics of R's.
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        let pure_h = RHost {
            rng: None,
            tape: Vec::new(),
            na_real,
            na_str,
            err: None,
            win: None,
        };
        let Ok(mut fc) = self.fused.try_borrow_mut() else {
            return Ok(false);
        };
        let FusedCache {
            entries, scratch, ..
        } = &mut *fc;
        let at = match entries
            .iter()
            .position(|e| e.start == 0 && e.end == 1 && !e.writes && e.key == key)
        {
            Some(i) => i,
            None => {
                if entries.len() >= 16 {
                    entries.clear();
                }
                let prog = FusedProg::compile(&self.rules[0..1], &[None], ins, &pure_h);
                entries.push(FusedEntry {
                    start: 0,
                    end: 1,
                    writes: false,
                    key,
                    prog,
                });
                entries.len() - 1
            }
        };
        let Some(ref prog) = entries[at].prog else {
            return Ok(false);
        };
        if !prog.can_write_dbl_in_place() || prog.sites() != 0 {
            return Ok(false);
        }
        // SAFETY: `dst_sexp` is verified private bare `REALSXP` of length `n`, main thread.
        let dst_ptr = unsafe { rapi::DATAPTR_OR_NULL(dst_sexp) as *mut f64 };
        if dst_ptr.is_null() {
            return Ok(false);
        }
        // Ensure no other input slot borrows `dst_sexp` (prevents aliasing `&[f64]` / `&mut [f64]`).
        let aliases_other = ins.iter().enumerate().any(|(j, v)| {
            Some(j) != target_in
                && matches!(v, Vals::Dbl(std::borrow::Cow::Borrowed(s)) if std::ptr::eq(s.as_ptr(), dst_ptr))
        });
        if aliases_other {
            return Ok(false);
        }
        let saved = target_in
            .map(|tj| std::mem::replace(&mut ins[tj], Vals::Dbl(std::borrow::Cow::Borrowed(&[]))));
        // SAFETY: `dst_sexp` is private (unshared in `cur_st`), bare `REALSXP` of length `n`,
        // and any borrowing slot in `ins` has been swapped out above.
        let dst_slice = unsafe { std::slice::from_raw_parts_mut(dst_ptr, n) };
        let ok = prog
            .eval_into_dbl(ins, target_in, dst_slice, mask, &pure_h, &[], scratch)
            .is_ok();
        if let (Some(tj), Some(v)) = (target_in, saved) {
            ins[tj] = v;
        }
        Ok(ok)
    }

    /// Every rule over `n` rows of `ins`, as [`RxProgram::compute`] does when no rule
    /// writes an input; a rule with `cond[k] == Some(j)` that is `if_else(c, new,
    /// <input j>)` may come back as only its changes (`RuleOut::Sparse`).
    pub(crate) fn compute_cond<'a>(
        &self,
        ins: &[Vals<'a>],
        n: usize,
        out_n: usize,
        cond: &[Option<usize>],
    ) -> savvy::Result<Result<Vec<RuleOut<'a>>, Decline>> {
        // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        let body = |rng: Option<&mut RRng>| -> savvy::Result<Result<Vec<RuleOut<'a>>, Decline>> {
            let mut h = RHost {
                rng,
                tape: Vec::new(),
                na_real,
                na_str,
                err: None,
                win: None,
            };
            let mut res = Vec::with_capacity(self.rules.len());
            for (k, rule) in self.rules.iter().enumerate() {
                if let Some(Some(t)) = cond.get(k) {
                    match self.fused_cond(k, *t, ins, n, &mut h) {
                        CondRun::No => {}
                        CondRun::Tree => {}
                        CondRun::Done(Ok(sp)) => {
                            // a dense change is cheaper to write as a whole column
                            res.push(if sp.rows.len() * 4 > n {
                                RuleOut::Full(sp.expand(&ins[*t]))
                            } else {
                                RuleOut::Sparse(sp)
                            });
                            continue;
                        }
                        CondRun::Done(Err(d)) => {
                            return match h.err.take() {
                                Some(e) => Err(e),
                                None => Ok(Err(d)),
                            };
                        }
                    }
                }
                let ev = match self.fused_rules(k, k + 1, false, ins, n, &mut h) {
                    Some(r) => r.map(|mut v| v.pop().expect("one result per rule")),
                    None if self.cse_slots > 0 => {
                        let mut cache = vec![None; self.cse_slots];
                        ce::eval_cse(rule, ins, n, &mut h, &mut cache)
                    }
                    None => ce::eval(rule, ins, n, &mut h),
                };
                match ev {
                    Ok(v) if v.len() != out_n && v.len() != 1 => {
                        return Ok(Err(Decline("a result of the wrong length")));
                    }
                    Ok(v) => res.push(RuleOut::Full(v)),
                    Err(d) => {
                        return match h.err.take() {
                            Some(e) => Err(e),
                            None => Ok(Err(d)),
                        };
                    }
                }
            }
            Ok(Ok(res))
        };
        if self.draws {
            rng::with_rng(|r| body(Some(r)))
        } else {
            body(None)
        }
    }

    pub(crate) fn draws_any(&self) -> bool {
        self.draws
    }

    /// The input rule `k` overwrites for the rules after it.
    pub(crate) fn write_of(&self, k: usize) -> Option<usize> {
        self.writes.get(k).copied().flatten()
    }

    pub(crate) fn draws_rule(&self, k: usize) -> bool {
        self.rules.get(k).is_some_and(draws)
    }

    /// Rule `k` alone over `n` rows of `ins` (a step whose rules R and Rust
    /// share: each in its turn); as [`RxProgram::compute`].
    pub(crate) fn compute_one<'a>(
        &self,
        k: usize,
        ins: &[Vals<'a>],
        n: usize,
    ) -> savvy::Result<Result<Vals<'a>, Decline>> {
        let rule = self.rules.get(k).ok_or_else(|| bad("rule out of range"))?;
        if draws(rule) {
            rng::with_rng(|r| self.eval_one(k, ins, n, Some(r), Vec::new()))
        } else {
            self.eval_one(k, ins, n, None, Vec::new())
        }
    }

    /// Rule `k` once per group in passes over all of them ([`tidyabm_core::segment`]):
    /// `ins` are laid out group after group, the groups of `sizes` rows; the result too.
    /// `None` where it must be evaluated group by group (nothing is drawn then).
    pub(crate) fn compute_groups(
        &self,
        k: usize,
        ins: &[Vals],
        per_row: &[bool],
        sizes: &[usize],
        n: usize,
        rng: Option<&mut RRng>,
    ) -> savvy::Result<Option<Result<Vals<'static>, Decline>>> {
        use tidyabm_core::segment;
        if ins
            .iter()
            .zip(per_row)
            .any(|(v, &r)| v.len() != if r { n } else { 1 })
        {
            return Ok(None);
        }
        let seg = {
            let mut segs = self.segs.borrow_mut();
            if segs.len() <= k {
                segs.resize_with(self.rules.len(), || None);
            }
            match &segs[k] {
                Some(None) => return Ok(None),
                Some(Some(s)) if s.per_row == per_row => s.clone(),
                _ => {
                    let made = match segment::lift(&self.rules[k], per_row) {
                        None => None,
                        Some(lifted) => Some(std::rc::Rc::new(Seg {
                            per_row: per_row.to_vec(),
                            prog: RxProgram {
                                rules: lifted.rules.clone(),
                                writes: vec![None; lifted.rules.len()],
                                draws: false,
                                cse_slots: 0,
                                fast_cache: std::cell::RefCell::new(None),
                                fused: std::cell::RefCell::new(FusedCache::default()),
                                segs: std::cell::RefCell::new(Vec::new()),
                                _ir: store::keep(self._ir.get())?,
                            },
                            lifted,
                        })),
                    };
                    segs[k] = Some(made.clone());
                    match made {
                        Some(s) => s,
                        None => return Ok(None),
                    }
                }
            }
        };
        let l = &seg.lifted;
        let mut all: Vec<Vals> = ins
            .iter()
            .map(|v| tidyabm_core::expr::lend(v, None))
            .collect();
        // the draws group after group, each group's sites in the rule's order
        if !l.sites.is_empty() {
            let Some(r) = rng else {
                return Ok(None);
            };
            let mut cols = vec![vec![0.0; n]; l.sites.len()];
            let mut at = 0;
            for &s in sizes {
                for (c, d) in cols.iter_mut().zip(&l.sites) {
                    let f = if d.norm {
                        rapi::Rf_rnorm
                    } else {
                        rapi::Rf_runif
                    };
                    let g = &mut c[at..at + s];
                    if d.per_row {
                        r.fill(g, Draw::Rmath2(f, d.a, d.b))?;
                    } else {
                        r.fill(&mut g[..1], Draw::Rmath2(f, d.a, d.b))?;
                        let x = g[0];
                        g.fill(x);
                    }
                }
                at += s;
            }
            if cols.iter().flatten().any(|x| x.is_nan()) {
                return Ok(Some(Err(Decline("runif()/rnorm() made NaN (R warns)"))));
            }
            all.extend(cols.into_iter().map(|c| Vals::Dbl(Cow::Owned(c))));
        }
        let mut h = self.host(None, Vec::new());
        // a reduction reads only values made before it: the arguments are in that order
        for a in &l.aggs {
            let arg = |j: usize, all: &[Vals]| -> savvy::Result<Result<Vals<'static>, Decline>> {
                Ok(seg.prog.compute_one(j, all, n)?.map(owned))
            };
            let x = match (&a.of, a.keep) {
                (None, _) => None,
                (Some(_), _) => match arg(a.arg, &all)? {
                    Ok(v) => Some(v),
                    Err(d) => return Ok(Some(Err(d))),
                },
            };
            let c = match a.keep {
                None => None,
                Some(j) => match arg(j, &all)? {
                    Ok(v) => Some(v),
                    Err(d) => return Ok(Some(Err(d))),
                },
            };
            match a.spread(x, c, sizes, n, &mut h) {
                Ok(v) => all.push(v),
                Err(d) => return Ok(Some(Err(d))),
            }
        }
        Ok(Some(
            seg.prog.compute_one(l.rules.len() - 1, &all, n)?.map(owned),
        ))
    }

    /// Rule `k` as [`RxProgram::compute_one`], drawing from `rng` the caller already
    /// loaded (one `with_rng` around many calls).
    pub(crate) fn compute_one_rng<'a>(
        &self,
        k: usize,
        ins: &[Vals<'a>],
        n: usize,
        rng: &mut RRng,
    ) -> savvy::Result<Result<Vals<'a>, Decline>> {
        self.eval_one(k, ins, n, Some(rng), Vec::new())
    }

    /// How many `runif(n())` sites rule `k` has, if a whole-vector evaluation with
    /// the sites' draws supplied ([`RxProgram::compute_one_taped`]) equals
    /// evaluating it per group; `None` if it is not of that kind.
    pub(crate) fn runif_sites(&self, k: usize, solo: bool) -> Option<usize> {
        self.rules.get(k).and_then(|r| runif_sites_of(r, solo))
    }

    /// Rule `k` over `n` rows with its `runif` sites read from `tape` (one vector
    /// of length `n` per site, in call order) instead of the generator: no RNG
    /// access. Only for a rule with `runif_sites(k) == Some(tape.len())`. With
    /// `cond == Some(j)` a rule `if_else(c, new, <input j>)` may come back as its
    /// changes only.
    pub(crate) fn compute_one_taped<'a>(
        &self,
        k: usize,
        cond: Option<usize>,
        ins: &[Vals<'a>],
        n: usize,
        mut tape: Vec<Vec<f64>>,
    ) -> savvy::Result<Result<RuleOut<'a>, Decline>> {
        tape.reverse();
        let rule = self.rules.get(k).ok_or_else(|| bad("rule out of range"))?;
        let mut h = self.host(None, tape);
        if let Some(t) = cond {
            match self.fused_cond(k, t, ins, n, &mut h) {
                CondRun::No | CondRun::Tree => {}
                CondRun::Done(Ok(sp)) if h.tape.is_empty() => {
                    return Ok(Ok(if sp.rows.len() * 4 > n {
                        RuleOut::Full(sp.expand(&ins[t]))
                    } else {
                        RuleOut::Sparse(sp)
                    }))
                }
                CondRun::Done(Ok(_)) => return Ok(Err(Decline("taped draws left over"))),
                CondRun::Done(Err(d)) => {
                    return match h.err.take() {
                        Some(e) => Err(e),
                        None => Ok(Err(d)),
                    }
                }
            }
        }
        let (r, left) = self.eval_one_in(k, rule, ins, n, &mut h)?;
        Ok(match r {
            Ok(_) if left != 0 => Err(Decline("taped draws left over")),
            other => other.map(RuleOut::Full),
        })
    }

    /// [`RxProgram::eval_one_left`] without the tape count.
    fn eval_one<'a>(
        &self,
        k: usize,
        ins: &[Vals<'a>],
        n: usize,
        rng: Option<&mut RRng>,
        tape: Vec<Vec<f64>>,
    ) -> savvy::Result<Result<Vals<'a>, Decline>> {
        Ok(self.eval_one_left(k, ins, n, rng, tape)?.0)
    }

    /// A host over R's `NA` values, with `rng` and/or `tape`.
    fn host<'r>(&self, rng: Option<&'r mut RRng>, tape: Vec<Vec<f64>>) -> RHost<'r> {
        // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        RHost {
            rng,
            tape,
            na_real,
            na_str,
            err: None,
            win: None,
        }
    }

    /// The body of `compute_one`: rule `k` over `n` rows with `rng` and/or `tape`;
    /// also the number of tape sites not consumed.
    fn eval_one_left<'a>(
        &self,
        k: usize,
        ins: &[Vals<'a>],
        n: usize,
        rng: Option<&mut RRng>,
        tape: Vec<Vec<f64>>,
    ) -> savvy::Result<(Result<Vals<'a>, Decline>, usize)> {
        let rule = self.rules.get(k).ok_or_else(|| bad("rule out of range"))?;
        let mut h = self.host(rng, tape);
        self.eval_one_in(k, rule, ins, n, &mut h)
    }

    /// Rule `k` (`rule`) over `n` rows by the fused kernel or the tree evaluator, on `h`.
    fn eval_one_in<'a>(
        &self,
        k: usize,
        rule: &Node,
        ins: &[Vals<'a>],
        n: usize,
        h: &mut RHost<'_>,
    ) -> savvy::Result<(Result<Vals<'a>, Decline>, usize)> {
        let r = match self.fused_rules(k, k + 1, false, ins, n, h) {
            Some(r) => r.map(|mut v| v.pop().expect("one result per rule")),
            None if self.cse_slots > 0 => {
                let mut cache = vec![None; self.cse_slots];
                ce::eval_cse(rule, ins, n, h, &mut cache)
            }
            None => ce::eval(rule, ins, n, h),
        };
        let left = h.tape.len();
        match r {
            Ok(v) if v.len() == n || v.len() == 1 => Ok((Ok(v), left)),
            Ok(_) => Ok((Err(Decline("a result of the wrong length")), left)),
            Err(d) => match h.err.take() {
                Some(e) => Err(e),
                None => Ok((Err(d), left)),
            },
        }
    }

    /// Every rule, in order, over `n` rows of `ins` (the later rules seeing the
    /// inputs earlier ones overwrite); `Err(Decline)` where R must evaluate the
    /// step, and also for a result whose length is neither `out_n` nor 1. An R
    /// condition raised while calling R back is the outer `Err`.
    pub(crate) fn compute<'a>(
        &self,
        ins: Vec<Vals<'a>>,
        n: usize,
        out_n: usize,
    ) -> savvy::Result<Result<Vec<Vals<'a>>, Decline>> {
        self.compute_win(ins, n, out_n, None)
    }

    pub(crate) fn rules(&self) -> &[Node] {
        &self.rules
    }

    /// [`RxProgram::compute`] over several stacked groups, `win` telling which rows of
    /// each column count.
    pub(crate) fn compute_win<'a>(
        &self,
        mut ins: Vec<Vals<'a>>,
        n: usize,
        out_n: usize,
        mut win: Option<Box<tidyabm_core::window::Windows>>,
    ) -> savvy::Result<Result<Vec<Vals<'a>>, Decline>> {
        // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        let mut body = |rng: Option<&mut RRng>| -> savvy::Result<Result<Vec<Vals<'a>>, Decline>> {
            let mut h = RHost {
                rng,
                tape: Vec::new(),
                na_real,
                na_str,
                err: None,
                win: win.take(),
            };
            if let Some(r) = self.fused_rules(0, self.rules.len(), true, &ins, n, &mut h) {
                return match r {
                    Ok(v) => Ok(Ok(v)),
                    Err(d) => match h.err.take() {
                        Some(e) => Err(e),
                        None => Ok(Err(d)),
                    },
                };
            }
            let mut res = Vec::with_capacity(self.rules.len());
            let mut cache = if self.cse_slots > 0 {
                vec![None; self.cse_slots]
            } else {
                Vec::new()
            };
            for (rule, w) in self.rules.iter().zip(&self.writes) {
                let ev = if self.cse_slots > 0 {
                    ce::eval_cse(rule, &ins, n, &mut h, &mut cache)
                } else {
                    ce::eval(rule, &ins, n, &mut h)
                };
                match ev {
                    Ok(v) => {
                        if let Some(k) = *w {
                            if k >= ins.len() {
                                return Err(bad("write target out of range"));
                            }
                            ins[k] = v.clone();
                        }
                        res.push(v);
                    }
                    Err(d) => {
                        if let Some(e) = h.err.take() {
                            return Err(e);
                        }
                        return Ok(Err(d));
                    }
                }
            }
            Ok(Ok(res))
        };
        let res = if self.draws {
            rng::with_rng(|r| body(Some(r)))?
        } else {
            body(None)?
        };
        Ok(match res {
            // (`out_n` 0: any length)
            Ok(r) if out_n != 0 && r.iter().any(|v| v.len() != out_n && v.len() != 1) => {
                Err(Decline("a result of the wrong length"))
            }
            other => other,
        })
    }

    /// Evaluate pure rules `start..end` over `n` rows of `ins`, sharing CSE slots.
    pub(crate) fn compute_range<'a>(
        &self,
        start: usize,
        end: usize,
        ins: &[Vals<'a>],
        n: usize,
    ) -> savvy::Result<Result<Vec<Vals<'a>>, Decline>> {
        if start > end || end > self.rules.len() {
            return Err(bad("rule range out of range"));
        }
        if self.writes[start..end].iter().any(Option::is_some) {
            return Err(bad("compute_range with writes"));
        }
        let slice = &self.rules[start..end];
        let any_draws = slice.iter().any(draws);
        // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        let body = |rng: Option<&mut RRng>| -> savvy::Result<Result<Vec<Vals<'a>>, Decline>> {
            let mut h = RHost {
                rng,
                tape: Vec::new(),
                na_real,
                na_str,
                err: None,
                win: None,
            };
            if let Some(r) = self.fused_rules(start, end, false, ins, n, &mut h) {
                return match r {
                    Ok(v) if v.iter().any(|x| x.len() != n && x.len() != 1) => {
                        Ok(Err(Decline("a result of the wrong length")))
                    }
                    Ok(v) => Ok(Ok(v)),
                    Err(d) => match h.err.take() {
                        Some(e) => Err(e),
                        None => Ok(Err(d)),
                    },
                };
            }
            let mut res = Vec::with_capacity(slice.len());
            let mut cache = if self.cse_slots > 0 {
                vec![None; self.cse_slots]
            } else {
                Vec::new()
            };
            for rule in slice {
                let ev = if self.cse_slots > 0 {
                    ce::eval_cse(rule, ins, n, &mut h, &mut cache)
                } else {
                    ce::eval(rule, ins, n, &mut h)
                };
                match ev {
                    Ok(v) => {
                        if v.len() != n && v.len() != 1 {
                            return Ok(Err(Decline("a result of the wrong length")));
                        }
                        res.push(v);
                    }
                    Err(d) => {
                        if let Some(e) = h.err.take() {
                            return Err(e);
                        }
                        return Ok(Err(d));
                    }
                }
            }
            Ok(Ok(res))
        };
        if any_draws {
            rng::with_rng(|r| body(Some(r)))
        } else {
            body(None)
        }
    }

    /// Evaluate pure rules `start..end` over `n` rows of `ins`, reusing `scratch`
    /// via [`ce::FastDblProg`] when applicable, passing each rule's result to `on_rule`.
    pub(crate) fn eval_range_with_scratch<'a, F>(
        &self,
        start: usize,
        end: usize,
        ins: &[Vals<'a>],
        n: usize,
        scratch: &mut ce::FastScratch,
        mut on_rule: F,
    ) -> savvy::Result<Result<(), Decline>>
    where
        F: FnMut(usize, Vals<'_>) -> savvy::Result<Result<(), Decline>>,
    {
        if start > end || end > self.rules.len() {
            return Err(bad("rule range out of range"));
        }
        if self.writes[start..end].iter().any(Option::is_some) {
            return Err(bad("compute_range with writes"));
        }
        if !self.rules[start..end].iter().any(draws) {
            let mut fc = self.fast_cache.borrow_mut();
            if !matches!(fc.as_ref(), Some((s, e, _)) if *s == start && *e == end) {
                *fc = Some((
                    start,
                    end,
                    ce::FastDblProg::compile(&self.rules[start..end], self.cse_slots),
                ));
            }
            if let Some((_, _, Some(ref fp))) = *fc {
                if fp.can_run(ins, n) {
                    // SAFETY: reading statics of R's (R_NaReal and R_NaN).
                    let (na_real, nan) = unsafe { (rapi::R_NaReal, rapi::R_NaN) };
                    return match fp.eval(ins, na_real, nan, scratch) {
                        Ok(()) => {
                            for (idx, out) in fp.outputs().iter().enumerate() {
                                if let Err(d) = on_rule(idx, out.as_vals(ins, scratch))? {
                                    return Ok(Err(d));
                                }
                            }
                            Ok(Ok(()))
                        }
                        Err(d) => Ok(Err(d)),
                    };
                }
            }
        }
        let res = match self.compute_range(start, end, ins, n)? {
            Ok(r) => r,
            Err(d) => return Ok(Err(d)),
        };
        for (idx, v) in res.into_iter().enumerate() {
            if let Err(d) = on_rule(idx, v)? {
                return Ok(Err(d));
            }
        }
        Ok(Ok(()))
    }
}

/// One host held across many evaluations of several programs (a sequential
/// step's agents, one at a time), inside one RNG scope: R's generator is loaded
/// once for the whole step rather than per evaluation.
pub(crate) struct Evaluator<'r> {
    h: RHost<'r>,
}

impl<'r> Evaluator<'r> {
    pub(crate) fn new(rng: Option<&'r mut RRng>) -> Self {
        // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
        let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
        Evaluator {
            h: RHost {
                rng,
                tape: Vec::new(),
                na_real,
                na_str,
                err: None,
                win: None,
            },
        }
    }

    /// The generator, for draws made outside a program (a shuffle).
    pub(crate) fn rng(&mut self) -> Option<&mut RRng> {
        self.h.rng.as_deref_mut()
    }

    /// Rule `k` of `prog` for one row without the heap ([`ce::eval1`]): `None` where
    /// that gives up, and then [`Evaluator::eval`] gives the value.
    pub(crate) fn eval1(
        &self,
        prog: &RxProgram,
        k: usize,
        ins: &[Vals],
        over: &[Option<ce::Sc>],
    ) -> Option<ce::Sc> {
        ce::eval1(prog.rules.get(k)?, ins, over, self.h.na_real)
    }

    /// [`Evaluator::eval1`] reading input `j` as `input(j)` ([`ce::eval1_by`]).
    pub(crate) fn eval1_by<F: Fn(usize) -> Option<ce::Sc>>(
        &self,
        prog: &RxProgram,
        k: usize,
        input: &F,
    ) -> Option<ce::Sc> {
        ce::eval1_by(prog.rules.get(k)?, input, self.h.na_real)
    }

    /// Rule `k` of `prog` over `n` rows of `ins`: as [`RxProgram::compute_one`]
    /// (a result of the wrong length declines; an R condition is the outer `Err`).
    pub(crate) fn eval<'a>(
        &mut self,
        prog: &'r RxProgram,
        k: usize,
        ins: &[Vals<'a>],
        n: usize,
    ) -> savvy::Result<Result<Vals<'a>, Decline>> {
        let rule = prog.rules.get(k).ok_or_else(|| bad("rule out of range"))?;
        match ce::eval(rule, ins, n, &mut self.h) {
            Ok(v) if v.len() == n || v.len() == 1 => Ok(Ok(v)),
            Ok(_) => Ok(Err(Decline("a result of the wrong length"))),
            Err(d) => match self.h.err.take() {
                Some(e) => Err(e),
                None => Ok(Err(d)),
            },
        }
    }
}

/// `assign_rule()`'s write of `value` (length 1 or `rows.len()`) into the rows
/// `rows` of column `old` (`None`: a new column, `NA` elsewhere), in the vctrs
/// common type of the two.
pub(crate) fn assign_rows(
    old: Option<Vals>,
    value: &Vals,
    rows: &[bool],
) -> savvy::Result<Result<Vals<'static>, Decline>> {
    // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    let h = RHost {
        rng: None,
        tape: Vec::new(),
        na_real,
        na_str,
        err: None,
        win: None,
    };
    Ok(ce::assign_rows(old, value.clone(), rows, &h))
}

/// `f` with an evaluator host that has no generator and no functions (R's NA
/// values only), for the typing helpers of `tidyabm_core::expr`.
pub(crate) fn with_host<T>(f: impl FnOnce(&dyn Host) -> T) -> T {
    // SAFETY: reading statics of R's (its NA_real_ and NA_character_).
    let (na_real, na_str) = unsafe { (rapi::R_NaReal, rapi::R_NaString as usize) };
    let h = RHost {
        rng: None,
        tape: Vec::new(),
        na_real,
        na_str,
        err: None,
        win: None,
    };
    f(&h)
}

/// Keep `d` as the reason the last evaluation declined (for `rs_rx_reason()`).
pub(crate) fn note_decline(d: &Decline) {
    LAST_DECLINE.with(|c| c.set(d.0));
}

fn declined(d: Decline) -> savvy::Result<Sexp> {
    note_decline(&d);
    Ok(NullSexp.into())
}

/// Why the last `RxProgram$eval()` returned `NULL`.
/// @noRd
#[savvy]
fn rs_rx_reason() -> savvy::Result<Sexp> {
    run(|| {
        let r = LAST_DECLINE.with(|c| c.get());
        savvy::OwnedStringSexp::try_from_scalar(r).map(Into::into)
    })
}

/// `rgeom(p)` in the two-parameter shape `fill_vec()` takes (`b` unused).
unsafe extern "C" fn rgeom2(p: f64, _b: f64) -> f64 {
    // SAFETY: called only from `RRng::fill_vec()`, inside `protect` with the RNG loaded.
    unsafe { rapi::Rf_rgeom(p) }
}

/// What R returns for draws of an integer distribution: integers when every value
/// fits, else doubles.
fn rdist_out(v: Vec<f64>, as_int: bool) -> Vals<'static> {
    if as_int {
        // one pass, stopping at the first value that does not fit
        let mut i = Vec::with_capacity(v.len());
        for &x in &v {
            if !(0.0..=i32::MAX as f64).contains(&x) {
                return Vals::Dbl(Cow::Owned(v));
            }
            i.push(x as i32);
        }
        return Vals::Int(Cow::Owned(i));
    }
    Vals::Dbl(Cow::Owned(v))
}

impl RxProgram {
    /// Runs `f` with the compiled fast program for rules `start..end`, or `None` when it
    /// does not apply (a rule draws, or the rules are not plain double arithmetic).
    pub(crate) fn with_fast_prog<T>(
        &self,
        start: usize,
        end: usize,
        f: impl FnOnce(Option<&ce::FastDblProg>) -> T,
    ) -> T {
        if start > end || end > self.rules.len() || self.rules[start..end].iter().any(draws) {
            return f(None);
        }
        let mut fc = self.fast_cache.borrow_mut();
        if !matches!(fc.as_ref(), Some((s, e, _)) if *s == start && *e == end) {
            *fc = Some((
                start,
                end,
                ce::FastDblProg::compile(&self.rules[start..end], self.cse_slots),
            ));
        }
        f(fc.as_ref().and_then(|(_, _, p)| p.as_ref()))
    }
}
