//! The interpreter of a model's own functions (`R/helper-native.R`): scalar loops over
//! vectors and matrices, by R's rules, with R's draws. A value or a call whose R answer
//! is not certain here ends in [`Stop::Bail`]; R then runs the function itself.

mod fns;
mod tape;

use crate::rapi;
use crate::reduce;
use crate::rng::{self, with_r_rng, Draw, RRng};
use crate::{decline, run, typed_error};
use savvy::{
    savvy, ListSexp, NotAvailableValue, NullSexp, OwnedIntegerSexp, OwnedListSexp, OwnedRealSexp,
    OwnedStringSexp, Sexp, TypedSexp,
};
use std::borrow::Cow;
use std::cell::Cell;
use std::rc::Rc;
use tidyabm_core::sample::{self, RDraws, NA_INT};

/// A vector, or a matrix of `nrow` rows.
#[derive(Clone)]
struct Arr<T> {
    v: Vec<T>,
    nrow: Option<u32>,
    tag: Tag,
}

/// What R's value has besides its elements and dimensions.
#[derive(Clone, Default)]
enum Tag {
    #[default]
    None,
    /// a matrix's column names (and no row names)
    Cols(Rc<Vec<String>>),
    /// `rowsum()`: the groups that name its rows
    Groups(Rc<Vec<i32>>),
    /// attributes but no names: an element of it is a plain number
    Attr,
    /// names, or something else not followed any further: the elements may be read, the
    /// value itself is not returned
    Lost,
}

/// An R value. A vector of one element without dimensions is a scalar, unless it has a
/// [`Tag`].
#[derive(Clone)]
enum V {
    Null,
    D(f64),
    I(i32),
    L(i32),
    /// one string (never `NA`)
    S(Rc<str>),
    Dv(Rc<Arr<f64>>),
    Iv(Rc<Arr<i32>>),
    Lv(Rc<Arr<i32>>),
    List(Rc<Vec<(String, V)>>),
    /// a function and the frame it was made in
    Fn(u32, u32),
}

enum Stop {
    Bail,
    Break,
    Next,
    /// `return()`: its value is in [`Run::out`]
    Return,
    R(Box<savvy::Error>),
}
fn raised(e: savvy::Error) -> Stop {
    Stop::R(Box::new(e))
}
type R<T> = Result<T, Stop>;
use Stop::Bail;

#[derive(Clone, Copy, PartialEq)]
enum Op {
    Add,
    Sub,
    Mul,
    Div,
    Pow,
    Mod,
    IntDiv,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
}

/// The operators in the order of R's `fn_ops`.
#[rustfmt::skip]
const OPS: [(&str, Op); 15] = [
    ("+", Op::Add), ("-", Op::Sub), ("*", Op::Mul), ("/", Op::Div), ("^", Op::Pow), ("%%", Op::Mod),
    ("%/%", Op::IntDiv), ("==", Op::Eq), ("!=", Op::Ne), ("<", Op::Lt), ("<=", Op::Le), (">", Op::Gt),
    (">=", Op::Ge), ("&", Op::And), ("|", Op::Or),
];

#[derive(Clone, Copy, PartialEq, Debug)]
#[rustfmt::skip]
enum F {
    Min, Max, C, Pmin, Pmax, PminInt, PmaxInt, Order, Sum, Any, All, Mean, Which, WhichMin, WhichMax,
    Length, Numeric, Integer, Logical, SeqLen, SeqAlong, Rep, Cumsum, Abs, Sqrt, Exp, Log, Floor,
    Ceiling, AsInteger, AsNumeric, AsVector, IsNa, IsNull, Rev, Ifelse, Tabulate, Duplicated, Match, Matrix,
    Nrow, Ncol, T, RowSums, ColSums, Plogis, SampleInt, Runif, Not, Colon, Round, Outer,
    Prod, Var, Sd, Median, Range, Diff, Drop, MatProd, CrossProd, In, SetDiff, Union, Intersect,
    Unique, Sort, RowMeans, ColMeans, Row, Col, MaxCol, Sign, Trunc, Sin, Cos, Tanh, Log1p, Expm1,
    Log2, Log10, IsFinite, Head, Tail, Seq, Sample, Rnorm, Rexp, Rpois, Rbinom, Rbeta, Rlnorm, Unlist, Lengths,
    Vector, IsTrue, IsFalse, Split, Hist, Rowsum, RowGroups, Dim, RepLen, IfElse2,
}

#[rustfmt::skip]
fn f_of(name: &str) -> Option<F> {
    Some(match name {
        "min" => F::Min, "max" => F::Max, "c" => F::C, "pmin" => F::Pmin, "pmax" => F::Pmax,
        "pmin.int" => F::PminInt, "pmax.int" => F::PmaxInt, "order" => F::Order, "sum" => F::Sum,
        "any" => F::Any, "all" => F::All, "mean" => F::Mean, "which" => F::Which,
        "which.min" => F::WhichMin, "which.max" => F::WhichMax, "length" => F::Length,
        "numeric" | "double" => F::Numeric, "integer" => F::Integer, "logical" => F::Logical,
        "seq_len" => F::SeqLen, "seq_along" => F::SeqAlong, "rep" | "rep.int" => F::Rep, "cumsum" => F::Cumsum,
        "abs" => F::Abs, "sqrt" => F::Sqrt, "exp" => F::Exp, "log" => F::Log, "floor" => F::Floor,
        "ceiling" => F::Ceiling, "as.integer" => F::AsInteger, "as.numeric" | "as.double" => F::AsNumeric, "as.vector" => F::AsVector,
        "is.na" => F::IsNa, "is.null" => F::IsNull, "rev" => F::Rev, "ifelse" => F::Ifelse,
        "tabulate" => F::Tabulate, "duplicated" => F::Duplicated, "match" => F::Match,
        "matrix" => F::Matrix, "nrow" => F::Nrow, "ncol" => F::Ncol, "t" => F::T,
        "rowSums" => F::RowSums, "colSums" => F::ColSums, "plogis" => F::Plogis,
        "sample.int" => F::SampleInt, "runif" => F::Runif, "!" => F::Not, ":" => F::Colon,
        "round" => F::Round, "outer" => F::Outer, "prod" => F::Prod, "var" => F::Var, "sd" => F::Sd,
        "median" => F::Median, "range" => F::Range, "diff" => F::Diff, "drop" => F::Drop,
        "%*%" => F::MatProd, "crossprod" => F::CrossProd, "%in%" => F::In, "setdiff" => F::SetDiff,
        "union" => F::Union, "intersect" => F::Intersect, "unique" => F::Unique,
        "sort" | "sort.int" => F::Sort, "rowMeans" => F::RowMeans, "colMeans" => F::ColMeans,
        "row" => F::Row, "col" => F::Col, "max.col" => F::MaxCol, "sign" => F::Sign,
        "trunc" => F::Trunc, "sin" => F::Sin, "cos" => F::Cos, "tanh" => F::Tanh,
        "log1p" => F::Log1p, "expm1" => F::Expm1, "log2" => F::Log2, "log10" => F::Log10,
        "is.finite" => F::IsFinite, "head" => F::Head, "tail" => F::Tail, "seq" => F::Seq,
        "sample" => F::Sample, "rnorm" => F::Rnorm, "rexp" => F::Rexp, "rpois" => F::Rpois,
        "rbinom" => F::Rbinom, "rbeta" => F::Rbeta, "rlnorm" => F::Rlnorm, "unlist" => F::Unlist, "lengths" => F::Lengths,
        "vector" => F::Vector, "isTRUE" => F::IsTrue, "isFALSE" => F::IsFalse,
        "rowsum" => F::Rowsum, "split" => F::Split, "hist" => F::Hist, "rowgroups" => F::RowGroups, "dim" => F::Dim,
        "rep_len" => F::RepLen, "if_else" => F::IfElse2,
        _ => return None,
    })
}

/// `(how many frames out, which slot)`
type At = (u32, u32);

enum Nd {
    K(V),
    Var(At),
    Set(At, Box<Nd>),
    /// `x[i] <- v`, `x$a[[j]][i] <- v`: the way to the element, and the value
    SetAt(At, Vec<Step>, Box<Nd>),
    /// `dim(x) <- v`
    SetDim(At, Box<Nd>),
    Block(Vec<Nd>),
    If(Box<Nd>, Box<Nd>, Option<Box<Nd>>),
    For(u32, Box<Nd>, Box<Nd>),
    While(Box<Nd>, Box<Nd>),
    Jump(bool),
    Return(Box<Nd>),
    Lambda(u32),
    /// a function of the script: its frame is around none but the globals
    Global(u32),
    Call(Box<Nd>, Vec<Option<Nd>>),
    Bi(F, Vec<Option<Nd>>),
    /// the flag: a scalar so far ([`Run::sc`] is worth trying)
    Bin(Op, Box<Nd>, Box<Nd>, Cell<bool>),
    Neg(Box<Nd>),
    /// `&&` (`true`), `||`
    Short(bool, Box<Nd>, Box<Nd>),
    /// `x[i]`, `x[[i]]`, `x[i, j]`; `drop`; is it `[[`
    At(Box<Nd>, Vec<Option<Nd>>, bool, bool),
    /// `sapply()` and its like: over what, the function, `vapply()`'s template
    Map(MapKind, Box<Nd>, Box<Nd>, Option<Box<Nd>>),
    /// `rbind()` (`true`), `cbind()`: the names their arguments give, the arguments
    Bind(bool, Vec<String>, Vec<Nd>),
    /// `switch()`: the arms' names, `None` for an arm that falls through
    Switch(Box<Nd>, Vec<String>, Vec<Option<Nd>>),
    List(Vec<String>, Vec<Nd>),
    Field(Box<Nd>, String),
    Stop,
}

enum Step {
    Field(String),
    /// is it `[[`
    Idx(Vec<Option<Nd>>, bool),
}
/// A [`Step`] with its index evaluated.
enum Ix {
    Field(String),
    Idx([Option<V>; 2], usize, bool),
}
#[derive(Clone, Copy, PartialEq)]
enum MapKind {
    Sapply,
    Vapply,
    Lapply,
    Rows,
    Cols,
}

struct Fun {
    slots: usize,
    params: usize,
    defaults: Vec<Option<Nd>>,
    body: Nd,
}

// ---- reading the program ----------------------------------------------------------

fn bad() -> savvy::Error {
    typed_error("not a helper program")
}
fn items(x: Sexp) -> savvy::Result<Vec<Sexp>> {
    Ok(ListSexp::try_from(x)?.values_iter().collect())
}
fn number(x: &Sexp) -> savvy::Result<u32> {
    match Sexp(x.0).into_typed() {
        TypedSexp::Integer(i) if i.len() == 1 && i.as_slice()[0] >= 0 => Ok(i.as_slice()[0] as u32),
        TypedSexp::Real(d) if d.len() == 1 && d.as_slice()[0] >= 0.0 => Ok(d.as_slice()[0] as u32),
        _ => Err(bad()),
    }
}
fn text(x: &Sexp) -> savvy::Result<Vec<String>> {
    match Sexp(x.0).into_typed() {
        TypedSexp::String(s) => Ok(s.iter().map(str::to_string).collect()),
        TypedSexp::Null(_) => Ok(vec![]),
        _ => Err(bad()),
    }
}

fn node(x: Sexp) -> savvy::Result<Nd> {
    let l = items(x)?;
    let tag = text(l.first().ok_or_else(bad)?)?.pop().ok_or_else(bad)?;
    let arg = |k: usize| l.get(k).map(|x| Sexp(x.0)).ok_or_else(bad);
    let sub = |k: usize| arg(k).and_then(node).map(Box::new);
    let at = || Ok::<At, savvy::Error>((number(&arg(1)?)?, number(&arg(2)?)?));
    let many = |k: usize| {
        items(arg(k)?)?
            .into_iter()
            .map(opt)
            .collect::<savvy::Result<Vec<_>>>()
    };
    let all = |k: usize| {
        items(arg(k)?)?
            .into_iter()
            .map(node)
            .collect::<savvy::Result<Vec<_>>>()
    };
    Ok(match tag.as_str() {
        "null" => Nd::K(V::Null),
        "k" => Nd::K(value(&arg(1)?).ok_or_else(bad)?),
        "v" => Nd::Var(at()?),
        "=" => Nd::Set(at()?, sub(3)?),
        "dim=" => Nd::SetDim(at()?, sub(3)?),
        "[=" => {
            let step = |x: Sexp| {
                let l = items(x)?;
                let [kind, what] = &l[..] else {
                    return Err(bad());
                };
                Ok(match text(kind)?.concat().as_str() {
                    "$" => Step::Field(text(what)?.concat()),
                    kind => Step::Idx(
                        items(Sexp(what.0))?
                            .into_iter()
                            .map(opt)
                            .collect::<savvy::Result<Vec<_>>>()?,
                        kind == "[[",
                    ),
                })
            };
            let way = items(arg(3)?)?
                .into_iter()
                .map(step)
                .collect::<savvy::Result<Vec<_>>>()?;
            Nd::SetAt(at()?, way, sub(4)?)
        }
        "{" => Nd::Block(all(1)?),
        "if" => Nd::If(
            sub(1)?,
            sub(2)?,
            if l.len() > 3 { Some(sub(3)?) } else { None },
        ),
        "for" => Nd::For(number(&arg(1)?)?, sub(2)?, sub(3)?),
        "while" => Nd::While(sub(1)?, sub(2)?),
        "jump" => Nd::Jump(yes(&arg(1)?)),
        "return" => Nd::Return(sub(1)?),
        "fn" => Nd::Lambda(number(&arg(1)?)?),
        "fn0" => Nd::Global(number(&arg(1)?)?),
        "call" => Nd::Call(sub(1)?, many(2)?),
        "b" => Nd::Bi(f_of(&text(&arg(1)?)?.concat()).ok_or_else(bad)?, many(2)?),
        "op" => {
            let name = text(&arg(1)?)?.concat();
            let op = OPS.iter().find(|o| o.0 == name).ok_or_else(bad)?.1;
            Nd::Bin(op, sub(2)?, sub(3)?, Cell::new(true))
        }
        "neg" => Nd::Neg(sub(1)?),
        "&&" => Nd::Short(true, sub(1)?, sub(2)?),
        "||" => Nd::Short(false, sub(1)?, sub(2)?),
        "[" => Nd::At(sub(1)?, many(2)?, yes(&arg(3)?), false),
        "[[" => Nd::At(sub(1)?, many(2)?, true, true),
        "map" => Nd::Map(
            match text(&arg(1)?)?.concat().as_str() {
                "sapply" => MapKind::Sapply,
                "vapply" => MapKind::Vapply,
                "lapply" => MapKind::Lapply,
                "rows" => MapKind::Rows,
                "cols" => MapKind::Cols,
                _ => return Err(bad()),
            },
            sub(2)?,
            sub(3)?,
            if l.len() > 4 { Some(sub(4)?) } else { None },
        ),
        "bind" => Nd::Bind(yes(&arg(1)?), text(&arg(2)?)?, all(3)?),
        "switch" => Nd::Switch(sub(1)?, text(&arg(2)?)?, many(3)?),
        "list" => Nd::List(text(&arg(1)?)?, all(2)?),
        "$" => Nd::Field(sub(1)?, text(&arg(2)?)?.concat()),
        "stop" => Nd::Stop,
        _ => return Err(bad()),
    })
}
fn yes(x: &Sexp) -> bool {
    matches!(value(x), Some(V::L(1)))
}
fn opt(x: Sexp) -> savvy::Result<Option<Nd>> {
    if x.is_null() {
        Ok(None)
    } else {
        node(x).map(Some)
    }
}

// ---- values from and to R ----------------------------------------------------------

/// An R value the interpreter takes: a vector or matrix of numbers or logicals, a
/// string, or a list of them.
fn value(x: &Sexp) -> Option<V> {
    let (mut nrow, mut tag) = (None, Tag::None);
    let is_list = matches!(Sexp(x.0).into_typed(), TypedSexp::List(_));
    // SAFETY: main thread; reads the object's attributes only.
    if unsafe { rapi::tidyabm_bare(x.0) } != 1 {
        // SAFETY: as above.
        let mut count = unsafe { rapi::tidyabm_attr_count(x.0) };
        if count > 0 {
            if x.get_class().is_some() {
                return None;
            }
            if is_list {
                if count > 1 || x.get_names().is_none() {
                    return None;
                }
            } else if let Some(d) = x.get_dim() {
                if d.len() != 2 {
                    return None;
                }
                nrow = Some(d[0] as u32);
                count -= 1;
                if count > 0 {
                    tag = col_names(x).filter(|_| count == 1).unwrap_or(Tag::Lost);
                }
            } else {
                tag = if x.get_names().is_some() {
                    Tag::Lost
                } else {
                    Tag::Attr
                };
            }
        }
    }
    let out = match Sexp(x.0).into_typed() {
        TypedSexp::Null(_) => V::Null,
        TypedSexp::Real(d) => dv(d.as_slice().to_vec(), nrow),
        TypedSexp::Integer(i) => iv(i.as_slice().to_vec(), nrow),
        TypedSexp::Logical(l) => lv(l.as_slice_raw().to_vec(), nrow),
        TypedSexp::String(s) if s.len() == 1 && nrow.is_none() && matches!(tag, Tag::None) => {
            let s = s.iter().next()?;
            if s.is_na() {
                return None;
            }
            V::S(s.into())
        }
        TypedSexp::List(l) => {
            let mut out = Vec::with_capacity(l.len());
            for (name, x) in l.iter() {
                out.push((name.to_string(), value(&x)?));
            }
            V::List(Rc::new(out))
        }
        _ => return None,
    };
    Some(out.with(tag))
}

/// A matrix's `dimnames` if they are nothing but column names.
fn col_names(x: &Sexp) -> Option<Tag> {
    let d = x.get_attrib("dimnames").ok()??;
    if d.get_names().is_some() {
        return None;
    }
    let d = items(d).ok()?;
    let [rows, cols] = &d[..] else {
        return None;
    };
    let TypedSexp::String(s) = Sexp(cols.0).into_typed() else {
        return None;
    };
    if !rows.is_null() || s.iter().any(|s| s.is_na()) {
        return None;
    }
    Some(Tag::Cols(Rc::new(s.iter().map(str::to_string).collect())))
}

/// `v` as element `i` of `out`. A new R object is in the (protected) list before
/// anything else is allocated: its attributes, the next element.
fn put(out: &mut OwnedListSexp, i: usize, v: &V) -> R<()> {
    let (n, nrow) = (v.len(), v.nrow());
    if matches!(v.tag(), Tag::Lost | Tag::Attr | Tag::Groups(_)) {
        return Err(Bail);
    }
    let bare: savvy::Result<Sexp> = match v {
        V::Null => Ok(NullSexp.into()),
        V::D(x) => OwnedRealSexp::try_from_slice([*x]).map(Into::into),
        V::I(x) => OwnedIntegerSexp::try_from_slice([*x]).map(Into::into),
        V::L(x) => crate::logicals_out(&[*x]),
        V::S(x) => OwnedStringSexp::try_from_scalar(&**x).map(Into::into),
        V::Dv(a) => OwnedRealSexp::try_from_slice(&a.v).map(Into::into),
        V::Iv(a) => OwnedIntegerSexp::try_from_slice(&a.v).map(Into::into),
        V::Lv(a) => crate::logicals_out(&a.v),
        V::Fn(..) => return Err(Bail),
        V::List(l) => {
            let named = l.iter().any(|x| !x.0.is_empty());
            let mut inner = OwnedListSexp::new(l.len(), named).map_err(raised)?;
            for (k, (name, x)) in l.iter().enumerate() {
                put(&mut inner, k, x)?;
                if named {
                    inner.set_name(k, name).map_err(raised)?;
                }
            }
            Ok(inner.into())
        }
    };
    let bare = bare.map_err(raised)?;
    let mut x = Sexp(bare.0);
    out.set_value(i, bare).map_err(raised)?;
    let mut dims = || -> savvy::Result<()> {
        let Some(r) = nrow else {
            return Ok(());
        };
        // (`d` and `names` keep their protection until they are attached)
        let mut d = OwnedIntegerSexp::new(2)?;
        d[0] = r as i32;
        d[1] = n.checked_div(r as usize).unwrap_or(0) as i32;
        x.set_attrib("dim", Sexp(d.inner()))?;
        if let Tag::Cols(cols) = v.tag() {
            let mut names = OwnedListSexp::new(2, false)?;
            names.set_value(1, OwnedStringSexp::try_from_slice(&cols[..])?)?;
            x.set_attrib("dimnames", Sexp(names.inner()))?;
        }
        Ok(())
    };
    dims().map_err(raised)
}

fn dv(v: Vec<f64>, nrow: Option<u32>) -> V {
    if v.len() == 1 && nrow.is_none() {
        return V::D(v[0]);
    }
    V::Dv(Rc::new(Arr {
        v,
        nrow,
        tag: Tag::None,
    }))
}
fn iv(v: Vec<i32>, nrow: Option<u32>) -> V {
    if v.len() == 1 && nrow.is_none() {
        return V::I(v[0]);
    }
    V::Iv(Rc::new(Arr {
        v,
        nrow,
        tag: Tag::None,
    }))
}
fn lv(v: Vec<i32>, nrow: Option<u32>) -> V {
    if v.len() == 1 && nrow.is_none() {
        return V::L(v[0]);
    }
    V::Lv(Rc::new(Arr {
        v,
        nrow,
        tag: Tag::None,
    }))
}

fn i2d(x: i32) -> f64 {
    if x == NA_INT {
        // SAFETY: reading a static of R's.
        unsafe { rapi::R_NaReal }
    } else {
        f64::from(x)
    }
}

impl V {
    fn len(&self) -> usize {
        match self {
            V::Null => 0,
            V::Dv(a) => a.v.len(),
            V::Iv(a) | V::Lv(a) => a.v.len(),
            V::List(l) => l.len(),
            _ => 1,
        }
    }
    fn nrow(&self) -> Option<u32> {
        match self {
            V::Dv(a) => a.nrow,
            V::Iv(a) | V::Lv(a) => a.nrow,
            _ => None,
        }
    }
    fn tag(&self) -> &Tag {
        match self {
            V::Dv(a) => &a.tag,
            V::Iv(a) | V::Lv(a) => &a.tag,
            _ => &Tag::None,
        }
    }
    fn with(self, tag: Tag) -> V {
        let mut v = match tag {
            Tag::None => self,
            _ => self.long(),
        };
        match &mut v {
            V::Dv(a) => Rc::make_mut(a).tag = tag,
            V::Iv(a) | V::Lv(a) => Rc::make_mut(a).tag = tag,
            _ => {}
        }
        v
    }
    /// a scalar as a vector of one element
    fn long(self) -> V {
        fn one<T>(x: T) -> Rc<Arr<T>> {
            Rc::new(Arr {
                v: vec![x],
                nrow: None,
                tag: Tag::None,
            })
        }
        match self {
            V::D(x) => V::Dv(one(x)),
            V::I(x) => V::Iv(one(x)),
            V::L(x) => V::Lv(one(x)),
            x => x,
        }
    }
    /// a vector of one element as a scalar, whatever its names
    fn short(self) -> V {
        if self.len() == 1 && self.nrow().is_none() {
            if let Ok(x) = self.get(0) {
                return x;
            }
        }
        self
    }
    fn tagged(&self) -> bool {
        !matches!(self.tag(), Tag::None)
    }
    /// may it have names?
    fn named(&self) -> bool {
        !matches!(self.tag(), Tag::None | Tag::Attr)
    }
    /// this value, whose names or attributes in R are not known here
    fn mark(self) -> V {
        self.with(Tag::Lost)
    }
    /// the value of an operation that keeps the attributes of `from`
    fn keep(self, from: &[&V]) -> V {
        if !from.iter().any(|x| x.tagged()) {
            return self;
        }
        if !from.iter().any(|x| x.named()) {
            return self.with(Tag::Attr);
        }
        // (column names pass to a matrix, the first operand's first)
        let known = |x: &&V| matches!(x.tag(), Tag::Cols(_) | Tag::None);
        if self.nrow().is_some() && from.iter().all(known) {
            for x in from {
                if let Tag::Cols(names) = x.tag() {
                    if x.nrow() == self.nrow() && x.len() == self.len() {
                        return self.with(Tag::Cols(names.clone()));
                    }
                }
            }
        }
        self.mark()
    }
    /// a scalar
    #[inline(always)]
    fn sc(&self) -> Option<Sc> {
        match self {
            V::D(x) => Some(Sc::D(*x)),
            V::I(x) => Some(Sc::I(*x)),
            V::L(x) => Some(Sc::L(*x)),
            _ => None,
        }
    }
    fn is_one(&self) -> bool {
        matches!(self, V::D(_) | V::I(_) | V::L(_))
    }
    fn is_dbl(&self) -> bool {
        matches!(self, V::D(_) | V::Dv(_))
    }
    fn is_lgl(&self) -> bool {
        matches!(self, V::L(_) | V::Lv(_))
    }
    /// numbers or logicals, as doubles
    fn dbl(&self) -> R<Cow<'_, [f64]>> {
        Ok(match self {
            V::D(x) => Cow::Borrowed(std::slice::from_ref(x)),
            V::Dv(a) => Cow::Borrowed(&a.v),
            V::I(x) | V::L(x) => Cow::Owned(vec![i2d(*x)]),
            V::Iv(a) | V::Lv(a) => {
                let na = i2d(NA_INT);
                let d = |&x: &i32| if x == NA_INT { na } else { f64::from(x) };
                Cow::Owned(a.v.iter().map(d).collect())
            }
            _ => return Err(Bail),
        })
    }
    /// integers or logicals, as they are stored
    fn ints(&self) -> R<&[i32]> {
        Ok(match self {
            V::I(x) | V::L(x) => std::slice::from_ref(x),
            V::Iv(a) | V::Lv(a) => &a.v,
            _ => return Err(Bail),
        })
    }
    fn lgls(&self) -> R<&[i32]> {
        if self.is_lgl() {
            self.ints()
        } else {
            Err(Bail)
        }
    }
    /// numbers as `!`, `&` and `|` read them
    fn flags(&self) -> R<Cow<'_, [i32]>> {
        if self.is_lgl() {
            return self.ints().map(Cow::Borrowed);
        }
        let flag = |&x: &f64| {
            if x.is_nan() {
                NA_INT
            } else {
                i32::from(x != 0.0)
            }
        };
        Ok(Cow::Owned(self.dbl()?.iter().map(flag).collect()))
    }
    /// one number
    fn num(&self) -> R<f64> {
        match self {
            V::D(x) => Ok(*x),
            V::I(x) | V::L(x) => Ok(i2d(*x)),
            v if v.tagged() && v.len() == 1 && v.nrow().is_none() => v.get(0)?.num(),
            _ => Err(Bail),
        }
    }
    /// a count, a size
    fn count(&self) -> R<usize> {
        let x = self.num()?;
        if (0.0..2_147_483_647.0).contains(&x) {
            Ok(x as usize)
        } else {
            Err(Bail)
        }
    }
    /// the condition of `if`, `while`, `&&`
    fn truth(&self) -> R<bool> {
        match self {
            V::L(x) | V::I(x) if *x != NA_INT => Ok(*x != 0),
            V::D(x) if !x.is_nan() => Ok(*x != 0.0),
            v if v.tagged() && v.len() == 1 => v.get(0)?.truth(),
            _ => Err(Bail),
        }
    }
    /// the elements at `rows` (each inside), as a vector or a matrix of `nrow` rows
    fn pick(&self, rows: &[usize], nrow: Option<u32>) -> R<V> {
        Ok(match self {
            V::Dv(a) => dv(rows.iter().map(|&i| a.v[i]).collect(), nrow),
            V::Iv(a) => iv(rows.iter().map(|&i| a.v[i]).collect(), nrow),
            V::Lv(a) => lv(rows.iter().map(|&i| a.v[i]).collect(), nrow),
            V::D(x) => dv(vec![*x; rows.len()], nrow),
            V::I(x) => iv(vec![*x; rows.len()], nrow),
            V::L(x) => lv(vec![*x; rows.len()], nrow),
            _ => return Err(Bail),
        })
    }
    /// the `n` elements at `at(i)` (each inside), as a vector or a matrix of `nrow` rows
    fn pick_by(&self, n: usize, at: impl Fn(usize) -> usize, nrow: Option<u32>) -> R<V> {
        Ok(match self {
            V::Dv(a) => dv((0..n).map(|i| a.v[at(i)]).collect(), nrow),
            V::Iv(a) => iv((0..n).map(|i| a.v[at(i)]).collect(), nrow),
            V::Lv(a) => lv((0..n).map(|i| a.v[at(i)]).collect(), nrow),
            V::D(x) => dv(vec![*x; n], nrow),
            V::I(x) => iv(vec![*x; n], nrow),
            V::L(x) => lv(vec![*x; n], nrow),
            _ => return Err(Bail),
        })
    }
    /// all elements, as a vector or a matrix of `nrow` rows
    fn shaped(&self, nrow: Option<u32>) -> R<V> {
        Ok(match self {
            V::Dv(a) => dv(a.v.clone(), nrow),
            V::Iv(a) => iv(a.v.clone(), nrow),
            V::Lv(a) => lv(a.v.clone(), nrow),
            x => return x.pick_by(x.len(), |i| i, nrow),
        })
    }
    /// element `i` (inside)
    #[inline]
    fn get(&self, i: usize) -> R<V> {
        Ok(match self {
            V::Dv(a) => V::D(a.v[i]),
            V::Iv(a) => V::I(a.v[i]),
            V::Lv(a) => V::L(a.v[i]),
            V::D(_) | V::I(_) | V::L(_) => self.clone(),
            _ => return Err(Bail),
        })
    }
    fn holds_fn(&self) -> bool {
        matches!(self, V::Fn(..))
    }
}

/// A single index into `n` elements, 0-based.
#[inline]
fn index1(i: &V, n: usize) -> R<usize> {
    let k = match i {
        V::I(i) if *i >= 1 => *i as usize,
        V::D(d) if *d >= 1.0 && *d < 9e15 => *d as usize,
        i if i.tagged() => return index1(&i.clone().short(), n),
        _ => return Err(Bail),
    };
    if k <= n {
        Ok(k - 1)
    } else {
        Err(Bail)
    }
}

/// `f(k)` for each true `l[k]` (an `NA` is not), in order; no branch on the flags.
#[inline(never)]
fn trues<T: Copy>(l: &[i32], f: impl Fn(usize) -> T) -> Vec<T> {
    let on = |x: i32| usize::from(x != 0 && x != NA_INT);
    let count = l.iter().map(|&x| on(x) as u32).sum::<u32>() as usize;
    // (one more place: written to after the last true one)
    let mut out = vec![f(0); if l.is_empty() { 0 } else { count + 1 }];
    let mut k = 0;
    for (i, &x) in l.iter().enumerate() {
        out[k] = f(i);
        k += on(x);
    }
    out.truncate(count);
    out
}
fn holds_na(x: &[i32]) -> bool {
    x.iter().fold(false, |na, &x| na | (x == NA_INT))
}
/// Is every position one of `n` elements?
fn inside(x: &[i32], n: usize) -> bool {
    let n = u32::try_from(n).unwrap_or(u32::MAX);
    x.iter().fold(true, |ok, &k| ok & (k > 0) & (k as u32 <= n))
}
fn inside_d(x: &[f64], n: usize) -> bool {
    let end = (n + 1) as f64;
    x.iter().fold(true, |ok, &k| ok & (k >= 1.0) & (k < end))
}

/// The elements an index vector names, 0-based: positions, positions left out, or a
/// logical of the full length.
fn indices(i: &V, n: usize) -> R<Vec<usize>> {
    if let V::I(_) | V::D(_) = i {
        if i.num()? >= 0.0 {
            return Ok(vec![index1(i, n)?]);
        }
    }
    if i.is_lgl() {
        let l = i.ints()?;
        if l.len() != n || holds_na(l) {
            return Err(Bail);
        }
        return Ok(trues(l, |k| k));
    }
    if let V::Iv(a) = i {
        if inside(&a.v, n) {
            return Ok(a.v.iter().map(|&k| k as usize - 1).collect());
        }
    }
    let x = i.dbl()?;
    if inside_d(&x, n) {
        return Ok(x.iter().map(|&k| k as usize - 1).collect());
    }
    // (R's positions are 32-bit: beyond, an `NA` and a warning)
    let out = |&k: &f64| k <= -1.0 && k > -2_147_483_648.0;
    if !x.is_empty() && x.iter().all(out) {
        let mut keep = vec![true; n];
        for &k in x.iter() {
            if -k < (n + 1) as f64 {
                keep[(-k) as usize - 1] = false;
            }
        }
        return Ok((0..n).filter(|&k| keep[k]).collect());
    }
    Err(Bail)
}

// ---- arithmetic ---------------------------------------------------------------------

fn map2<A: Copy, B: Copy, C>(a: &[A], b: &[B], f: impl Fn(A, B) -> C) -> R<Vec<C>> {
    if a.len() == b.len() {
        Ok(a.iter().zip(b).map(|(&x, &y)| f(x, y)).collect())
    } else if b.len() == 1 {
        Ok(a.iter().map(|&x| f(x, b[0])).collect())
    } else if a.len() == 1 {
        Ok(b.iter().map(|&y| f(a[0], y)).collect())
    } else if a.is_empty() || b.is_empty() {
        Ok(vec![])
    } else if a.len() % b.len() == 0 {
        Ok(a.iter()
            .zip(b.iter().cycle())
            .map(|(&x, &y)| f(x, y))
            .collect())
    } else if b.len() % a.len() == 0 {
        Ok(a.iter().cycle().zip(b).map(|(&x, &y)| f(x, y)).collect())
    } else {
        Err(Bail)
    }
}

/// The dimensions of a result over `a` and `b`.
fn dims2(a: &V, b: &V) -> R<Option<u32>> {
    match (a.nrow(), b.nrow()) {
        (None, None) => Ok(None),
        (Some(r), Some(s)) if r == s && a.len() == b.len() => Ok(Some(r)),
        (Some(r), None) if a.len() >= b.len() && b.len() > 0 => Ok(Some(r)),
        (None, Some(s)) if b.len() >= a.len() && a.len() > 0 => Ok(Some(s)),
        _ => Err(Bail),
    }
}

fn powd(x: f64, y: f64) -> R<f64> {
    if y == 2.0 {
        return Ok(x * x);
    }
    // SAFETY: main thread; `R_pow` is pure for finite arguments.
    if x.is_finite() && y.is_finite() {
        Ok(unsafe { rapi::R_pow(x, y) })
    } else {
        Err(Bail)
    }
}

#[inline]
fn cmp(op: Op, x: f64, y: f64) -> i32 {
    if x.is_nan() || y.is_nan() {
        return NA_INT;
    }
    i32::from(match op {
        Op::Eq => x == y,
        Op::Ne => x != y,
        Op::Lt => x < y,
        Op::Le => x <= y,
        Op::Gt => x > y,
        _ => x >= y,
    })
}
fn and(x: i32, y: i32) -> i32 {
    if (x == 0) | (y == 0) {
        0
    } else if (x == NA_INT) | (y == NA_INT) {
        NA_INT
    } else {
        1
    }
}
fn or(x: i32, y: i32) -> i32 {
    if ((x != 0) & (x != NA_INT)) | ((y != 0) & (y != NA_INT)) {
        1
    } else if (x == NA_INT) | (y == NA_INT) {
        NA_INT
    } else {
        0
    }
}

/// A comparison of vectors (`na`: is an element missing), a loop for each operator.
#[inline(never)]
fn compare<T: Copy + PartialOrd>(op: Op, x: &[T], y: &[T], na: impl Fn(T) -> bool) -> R<Vec<i32>> {
    #[inline(always)]
    fn each<T: Copy>(
        x: &[T],
        y: &[T],
        na: impl Fn(T) -> bool,
        f: impl Fn(T, T) -> bool,
    ) -> R<Vec<i32>> {
        map2(x, y, |x, y| {
            if na(x) | na(y) {
                NA_INT
            } else {
                i32::from(f(x, y))
            }
        })
    }
    match op {
        Op::Eq => each(x, y, na, |x, y| x == y),
        Op::Ne => each(x, y, na, |x, y| x != y),
        Op::Lt => each(x, y, na, |x, y| x < y),
        Op::Le => each(x, y, na, |x, y| x <= y),
        Op::Gt => each(x, y, na, |x, y| x > y),
        _ => each(x, y, na, |x, y| x >= y),
    }
}

/// [`binary`] of two values without names or attributes, written over an operand that
/// nothing else holds where that is possible.
fn binary_own(op: Op, mut a: V, mut b: V) -> R<V> {
    fn over(op: Op, x: &mut [f64], y: &[f64], turned: bool) {
        #[inline(always)]
        fn each(x: &mut [f64], y: &[f64], f: impl Fn(f64, f64) -> f64) {
            if let [y] = *y {
                x.iter_mut().for_each(|x| *x = f(*x, y));
            } else {
                x.iter_mut().zip(y).for_each(|(x, &y)| *x = f(*x, y));
            }
        }
        match (op, turned) {
            (Op::Add, false) => each(x, y, |x, y| x + y),
            (Op::Add, true) => each(x, y, |x, y| y + x),
            (Op::Sub, false) => each(x, y, |x, y| x - y),
            (Op::Sub, true) => each(x, y, |x, y| y - x),
            (Op::Mul, false) => each(x, y, |x, y| x * y),
            (Op::Mul, true) => each(x, y, |x, y| y * x),
            (_, false) => each(x, y, |x, y| x / y),
            (_, true) => each(x, y, |x, y| y / x),
        }
    }
    if matches!(op, Op::Add | Op::Sub | Op::Mul | Op::Div) {
        for turned in [false, true] {
            let (to, with) = if turned { (&mut b, &a) } else { (&mut a, &b) };
            let (V::Dv(x), V::D(_) | V::Dv(_)) = (&mut *to, with) else {
                continue;
            };
            let same = with.len() == x.v.len() && (with.nrow().is_none() || with.nrow() == x.nrow);
            if !same && !matches!(with, V::D(_)) {
                continue;
            }
            if let Some(x) = Rc::get_mut(x) {
                let y = with.dbl()?;
                // (of an `NA` and a `NaN` the first counts, but compilers turn `+` and `*` round)
                if y.iter().fold(false, |na, y| na | y.is_nan()) {
                    break;
                }
                over(op, &mut x.v, &y, turned);
                return Ok(if turned { b } else { a });
            }
        }
    }
    binary(op, &a, &b)
}

#[inline(never)]
fn binary(op: Op, a: &V, b: &V) -> R<V> {
    use Op::*;
    if let (V::D(x), V::D(y)) = (a, b) {
        let (x, y) = (*x, *y);
        match op {
            Add => return Ok(V::D(x + y)),
            Sub => return Ok(V::D(x - y)),
            Mul => return Ok(V::D(x * y)),
            Div => return Ok(V::D(x / y)),
            Eq | Ne | Lt | Le | Gt | Ge => return Ok(V::L(cmp(op, x, y))),
            Pow => return powd(x, y).map(V::D),
            _ => {}
        }
    }
    if let (V::S(x), V::S(y), Eq | Ne) = (a, b, op) {
        return Ok(V::L(i32::from((x == y) == (op == Eq))));
    }
    let nrow = dims2(a, b)?;
    match op {
        And | Or => {
            let (x, y) = (a.flags()?, b.flags()?);
            let v = if op == And {
                map2(&x, &y, and)
            } else {
                map2(&x, &y, or)
            };
            Ok(lv(v?, nrow))
        }
        Eq | Ne | Lt | Le | Gt | Ge => {
            if let (V::I(x), V::I(y)) = (a, b) {
                return Ok(V::L(cmp(op, i2d(*x), i2d(*y))));
            }
            let v = if let (Ok(x), Ok(y)) = (a.ints(), b.ints()) {
                compare(op, x, y, |x| x == NA_INT)
            } else {
                compare(op, &a.dbl()?, &b.dbl()?, f64::is_nan)
            };
            Ok(lv(v?, nrow))
        }
        Add | Sub | Mul | Mod | IntDiv if !a.is_dbl() && !b.is_dbl() => {
            let bad = Cell::new(false);
            let f = |x: i32, y: i32| {
                if x == NA_INT || y == NA_INT {
                    return NA_INT;
                }
                let (x, y) = (i64::from(x), i64::from(y));
                let z = match op {
                    Add => x + y,
                    Sub => x - y,
                    Mul => x * y,
                    _ if y == 0 => i64::MAX,
                    Mod => x - y * (x as f64 / y as f64).floor() as i64,
                    _ => (x as f64 / y as f64).floor() as i64,
                };
                if z.abs() > i64::from(i32::MAX) {
                    bad.set(true);
                }
                z as i32
            };
            let out = map2(a.ints()?, b.ints()?, f)?;
            if bad.get() {
                return Err(Bail);
            }
            Ok(iv(out, nrow))
        }
        Mod | IntDiv => {
            let (x, y) = (a.dbl()?, b.dbl()?);
            if x.len() != y.len() && x.len() != 1 && y.len() != 1 {
                return Err(Bail);
            }
            let m = if x.is_empty() || y.is_empty() {
                0
            } else {
                x.len().max(y.len())
            };
            reduce::modulus(&x, &y, m, op == IntDiv)
                .map(|v| dv(v, nrow))
                .ok_or(Bail)
        }
        Pow => {
            let (x, y) = (a.dbl()?, b.dbl()?);
            let v = map2(&x, &y, powd)?.into_iter().collect::<R<Vec<f64>>>()?;
            Ok(dv(v, nrow))
        }
        _ => {
            let (x, y) = (a.dbl()?, b.dbl()?);
            let v = match op {
                Add => map2(&x, &y, |x, y| x + y),
                Sub => map2(&x, &y, |x, y| x - y),
                Mul => map2(&x, &y, |x, y| x * y),
                _ => map2(&x, &y, |x, y| x / y),
            };
            // (which `NA` or `NaN` an operation on two of them keeps is the machine's
            // affair in R too)
            Ok(dv(v?, nrow))
        }
    }
}

/// A number or a flag, in two registers.
#[derive(Clone, Copy)]
enum Sc {
    D(f64),
    I(i32),
    L(i32),
}
impl From<Sc> for V {
    #[inline]
    fn from(x: Sc) -> V {
        match x {
            Sc::D(x) => V::D(x),
            Sc::I(x) => V::I(x),
            Sc::L(x) => V::L(x),
        }
    }
}
impl Sc {
    #[inline]
    fn num(self) -> f64 {
        match self {
            Sc::D(x) => x,
            Sc::I(x) | Sc::L(x) => i2d(x),
        }
    }
    #[inline]
    fn truth(self) -> Option<bool> {
        match self {
            Sc::D(x) => (!x.is_nan()).then_some(x != 0.0),
            Sc::I(x) | Sc::L(x) => (x != NA_INT).then_some(x != 0),
        }
    }
    /// a position in `n` elements, 0-based
    #[inline]
    fn index(self, n: usize) -> Option<usize> {
        let k = match self {
            Sc::I(i) if i >= 1 => i as usize,
            Sc::D(d) if (1.0..9e15).contains(&d) => d as usize,
            _ => return None,
        };
        (k <= n).then(|| k - 1)
    }
}

/// How many elements of `x` pass `x <op> y`; `None`: another operator, or an `NA`.
#[inline(never)]
fn passing(op: Op, x: &[f64], y: f64) -> Option<i32> {
    #[inline(always)]
    fn count(x: &[f64], y: f64, f: impl Fn(f64, f64) -> bool) -> Option<i32> {
        let (mut n, mut na) = (0, y.is_nan());
        for &x in x {
            n += u32::from(f(x, y));
            na |= x.is_nan();
        }
        i32::try_from(n).ok().filter(|_| !na)
    }
    match op {
        Op::Eq => count(x, y, |x, y| x == y),
        Op::Ne => count(x, y, |x, y| x != y),
        Op::Lt => count(x, y, |x, y| x < y),
        Op::Le => count(x, y, |x, y| x <= y),
        Op::Gt => count(x, y, |x, y| x > y),
        Op::Ge => count(x, y, |x, y| x >= y),
        _ => None,
    }
}

/// [`binary`] of two scalars; `None` leaves it to that one.
#[inline]
fn binary1(op: Op, a: Sc, b: Sc) -> Option<Sc> {
    use Op::*;
    if let (Sc::D(x), Sc::D(y)) = (a, b) {
        match op {
            Add => return Some(Sc::D(x + y)),
            Sub => return Some(Sc::D(x - y)),
            Mul => return Some(Sc::D(x * y)),
            Div => return Some(Sc::D(x / y)),
            _ => {}
        }
    }
    match op {
        Eq | Ne | Lt | Le | Gt | Ge => Some(Sc::L(cmp(op, a.num(), b.num()))),
        Div => Some(Sc::D(a.num() / b.num())),
        Add | Sub | Mul => {
            if let (Sc::I(x) | Sc::L(x), Sc::I(y) | Sc::L(y)) = (a, b) {
                if x == NA_INT || y == NA_INT {
                    return Some(Sc::I(NA_INT));
                }
                let z = match op {
                    Add => x.checked_add(y),
                    Sub => x.checked_sub(y),
                    _ => x.checked_mul(y),
                }?;
                return (z != NA_INT).then_some(Sc::I(z));
            }
            let (x, y) = (a.num(), b.num());
            Some(Sc::D(match op {
                Add => x + y,
                Sub => x - y,
                _ => x * y,
            }))
        }
        And | Or => {
            let (Sc::L(x), Sc::L(y)) = (a, b) else {
                return None;
            };
            Some(Sc::L(if op == And { and(x, y) } else { or(x, y) }))
        }
        _ => None,
    }
}

// ---- running --------------------------------------------------------------------------

enum Slot<'p> {
    Unset,
    Val(V),
    /// an argument not read yet, and the frame it is evaluated in
    Late(&'p Nd, u32),
    /// before a frame's first slot: the frame around it
    Up(u32),
}
struct Run<'p, 'r> {
    fns: &'p [Fun],
    /// the slots of all frames; a frame is known by the place of its first slot
    stack: Vec<Slot<'p>>,
    depth: u32,
    rng: &'r mut RRng,
    turns: u32,
    out: V,
    /// the loops met: how many rounds the tree has done, and then their flat code
    loops: Vec<(&'p Nd, usize, Option<Rc<tape::Tape<'p>>>)>,
}
/// The rounds of a loop after which it is made flat code.
const ROUNDS: usize = 6;

impl<'p> Run<'p, '_> {
    #[inline]
    fn frame(&self, mut f: u32, depth: u32) -> u32 {
        for _ in 0..depth {
            if let Slot::Up(g) = self.stack[f as usize - 1] {
                f = g;
            }
        }
        f
    }
    #[inline]
    fn at_slot(&self, at: At, f: u32) -> usize {
        (self.frame(f, at.0) + at.1) as usize
    }

    /// The value of a slot, its argument evaluated now if it was not before.
    fn force(&mut self, k: usize) -> R<()> {
        if let Slot::Late(nd, from) = self.stack[k] {
            self.stack[k] = Slot::Unset;
            let v = self.ev(nd, from)?;
            self.stack[k] = Slot::Val(v);
        }
        Ok(())
    }
    #[inline]
    fn slot(&mut self, at: At, f: u32) -> R<&V> {
        let k = self.at_slot(at, f);
        self.force(k)?;
        match &self.stack[k] {
            Slot::Val(v) => Ok(v),
            _ => Err(Bail),
        }
    }

    /// A slot already evaluated.
    #[inline]
    fn read(&self, at: At, f: u32) -> Option<&V> {
        match &self.stack[self.at_slot(at, f)] {
            Slot::Val(v) => Some(v),
            _ => None,
        }
    }

    /// The value of an expression that is one number and changes nothing; `None`: ask
    /// [`Run::ev`], nothing has happened yet.
    #[inline(always)]
    fn sc(&self, nd: &Nd, f: u32) -> Option<Sc> {
        match nd {
            Nd::K(v) => v.sc(),
            Nd::Var((0, k)) => match &self.stack[(f + k) as usize] {
                Slot::Val(v) => v.sc(),
                _ => None,
            },
            nd => self.sc_deep(nd, f),
        }
    }
    fn sc_deep(&self, nd: &Nd, f: u32) -> Option<Sc> {
        match nd {
            Nd::K(v) => v.sc(),
            Nd::Var(at) => self.read(*at, f)?.sc(),
            Nd::Bin(op, a, b, scalar) if scalar.get() => {
                binary1(*op, self.sc(a, f)?, self.sc(b, f)?)
            }
            Nd::At(x, idx, true, one) => {
                let Nd::Var(at) = &**x else {
                    return None;
                };
                let x = self.read(*at, f)?;
                if x.named() && !one {
                    return None; // (the element has a name)
                }
                let k = match &idx[..] {
                    [Some(i)] => self.sc(i, f)?.index(x.len())?,
                    [Some(i), Some(j)] => {
                        let r = x.nrow()? as usize;
                        self.sc(i, f)?.index(r)?
                            + r * self.sc(j, f)?.index(x.len().checked_div(r)?)?
                    }
                    _ => return None,
                };
                Some(match x {
                    V::Dv(a) => Sc::D(a.v[k]),
                    V::Iv(a) => Sc::I(a.v[k]),
                    V::Lv(a) => Sc::L(a.v[k]),
                    x => x.sc()?,
                })
            }
            Nd::Neg(x) => match self.sc(x, f)? {
                Sc::D(x) => Some(Sc::D(-x)),
                Sc::I(x) if x != NA_INT => Some(Sc::I(-x)),
                _ => None,
            },
            Nd::Short(is_and, a, b) => {
                if self.sc(a, f)?.truth()? != *is_and {
                    return Some(Sc::L(i32::from(!*is_and)));
                }
                Some(Sc::L(i32::from(self.sc(b, f)?.truth()?)))
            }
            Nd::Bi(F::Length, x) => match x.first()?.as_ref()? {
                Nd::Var(at) => match self.read(*at, f)? {
                    V::Fn(..) => None,
                    v => i32::try_from(v.len()).ok().map(Sc::I),
                },
                _ => None,
            },
            Nd::Bi(F::Not, x) => Some(Sc::L(i32::from(
                !self.sc(x.first()?.as_ref()?, f)?.truth()?,
            ))),
            Nd::Bi(F::AsInteger, x) => match self.sc(x.first()?.as_ref()?, f)? {
                Sc::D(x) if x.abs() < 2_147_483_648.0 => Some(Sc::I(x as i32)),
                Sc::D(_) => None,
                Sc::I(x) | Sc::L(x) => Some(Sc::I(x)),
            },
            Nd::Bi(g @ (F::Min | F::Max), x) => {
                let (mut best, mut dbl) = (None::<f64>, false);
                for x in x {
                    let x = self.sc(x.as_ref()?, f)?;
                    dbl |= matches!(x, Sc::D(_));
                    let v = x.num();
                    if v.is_nan() || matches!(x, Sc::L(_)) {
                        return None;
                    }
                    best = match best {
                        Some(b) if !(if *g == F::Max { v > b } else { v < b }) => best,
                        _ => Some(v),
                    };
                }
                let b = best?;
                Some(if dbl { Sc::D(b) } else { Sc::I(b as i32) })
            }
            // (how many elements pass a test)
            Nd::Bi(F::Sum, x) => {
                let Nd::Bin(op, a, b, _) = x.first()?.as_ref()? else {
                    return None;
                };
                let (Nd::Var(at), Sc::D(b)) = (&**a, self.sc(b, f)?) else {
                    return None;
                };
                let V::Dv(a) = self.read(*at, f)? else {
                    return None;
                };
                passing(*op, &a.v, b).map(Sc::I)
            }
            Nd::If(c, t, Some(e)) => {
                let on = self.sc(c, f)?.truth()?;
                self.sc(if on { t } else { e }, f)
            }
            _ => None,
        }
    }

    /// A condition.
    #[inline]
    fn truth(&mut self, nd: &'p Nd, f: u32) -> R<bool> {
        match self.sc(nd, f).and_then(Sc::truth) {
            Some(x) => Ok(x),
            None => self.ev(nd, f)?.truth(),
        }
    }

    /// A statement whose value nobody reads.
    fn exec(&mut self, nd: &'p Nd, f: u32) -> R<()> {
        match nd {
            Nd::Block(b) => b.iter().try_for_each(|s| self.exec(s, f)),
            Nd::If(c, t, e) => {
                if self.truth(c, f)? {
                    self.exec(t, f)
                } else {
                    e.as_ref().map_or(Ok(()), |e| self.exec(e, f))
                }
            }
            Nd::Set(at, rhs) => {
                let Some(x) = self.sc(rhs, f) else {
                    if at.0 > 0 {
                        return self.ev(nd, f).map(drop);
                    }
                    let v = self.ev(rhs, f)?;
                    self.stack[(f + at.1) as usize] = Slot::Val(v);
                    return Ok(());
                };
                let k = self.at_slot(*at, f);
                match (&mut self.stack[k], x) {
                    (Slot::Val(V::D(o)), Sc::D(x)) => *o = x,
                    (Slot::Val(V::I(o)), Sc::I(x)) | (Slot::Val(V::L(o)), Sc::L(x)) => *o = x,
                    (o, x) => *o = Slot::Val(x.into()),
                }
                Ok(())
            }
            Nd::SetAt(at, way, rhs) => {
                if let [Step::Idx(idx, _)] = &way[..] {
                    if self.set_one(*at, idx, rhs, f).is_some() {
                        return Ok(());
                    }
                }
                let v = self.ev(rhs, f)?;
                self.set_at(*at, way, v, f)
            }
            nd => self.ev(nd, f).map(drop),
        }
    }

    /// `x[i] <- v`, `x[i, j] <- v` of one number in a vector of its type that nothing
    /// else holds; `None`: nothing done.
    #[inline]
    fn set_one(&mut self, at: At, idx: &[Option<Nd>], rhs: &Nd, f: u32) -> Option<()> {
        let v = self.sc(rhs, f)?;
        let x = self.read(at, f)?;
        let k = match idx {
            [Some(i)] => self.sc(i, f)?.index(x.len())?,
            [Some(i), Some(j)] => {
                let r = x.nrow()? as usize;
                self.sc(i, f)?.index(r)? + r * self.sc(j, f)?.index(x.len().checked_div(r)?)?
            }
            _ => return None,
        };
        let g = self.at_slot(at, f);
        let Slot::Val(x) = &mut self.stack[g] else {
            return None;
        };
        match (x, v) {
            (V::Dv(a), v) => Rc::get_mut(a)?.v[k] = v.num(),
            (V::Iv(a), Sc::I(v) | Sc::L(v)) | (V::Lv(a), Sc::L(v)) => Rc::get_mut(a)?.v[k] = v,
            _ => return None,
        }
        Some(())
    }

    /// `args` puts the arguments on the stack, evaluating nothing.
    #[inline(never)]
    fn call(&mut self, fun: &'p Fun, parent: u32, args: impl FnOnce(&mut Vec<Slot<'p>>)) -> R<V> {
        if self.depth > 200 {
            return Err(Bail);
        }
        let before = self.stack.len();
        let me = before as u32 + 1;
        self.stack.push(Slot::Up(parent));
        args(&mut self.stack);
        let given = self.stack.len() - me as usize;
        if given > fun.params {
            return Err(Bail);
        }
        for (k, d) in fun.defaults.iter().enumerate() {
            if k >= given {
                self.stack.push(Slot::Unset);
            }
            let k = me as usize + k;
            if let (Slot::Unset, Some(d)) = (&self.stack[k], d) {
                self.stack[k] = Slot::Late(d, me);
            }
        }
        self.stack
            .resize_with(me as usize + fun.slots, || Slot::Unset);
        self.depth += 1;
        let out = match self.ev(&fun.body, me) {
            Err(Stop::Return) => Ok(std::mem::replace(&mut self.out, V::Null)),
            Err(Stop::Break | Stop::Next) => Err(Bail),
            x => x,
        };
        self.depth -= 1;
        self.stack.truncate(before);
        let out = out?;
        // (a function that outlives the frame it was made in)
        if out.holds_fn() {
            return Err(Bail);
        }
        Ok(out)
    }

    /// Ctrl-C in a long loop.
    fn turn(&mut self) -> R<()> {
        self.turns = self.turns.wrapping_add(1);
        if self.turns & 0xF_FFFF == 0 {
            // SAFETY: main thread, no panic inside.
            unsafe { rapi::protect(|| rapi::R_CheckUserInterrupt()) }.map_err(raised)?;
        }
        Ok(())
    }

    fn loop_id(&mut self, nd: &'p Nd) -> usize {
        let known = self.loops.iter().position(|l| std::ptr::eq(l.0, nd));
        known.unwrap_or_else(|| {
            self.loops.push((nd, 0, None));
            self.loops.len() - 1
        })
    }
    /// The flat code of a loop that has gone round often enough.
    fn flat(&mut self, id: usize, f: u32) -> Option<Rc<tape::Tape<'p>>> {
        self.loops[id].1 += 1;
        if self.loops[id].1 == ROUNDS {
            self.loops[id].2 = tape::make(self, self.loops[id].0, f).map(Rc::new);
        }
        self.loops[id].2.clone()
    }

    fn body(&mut self, nd: &'p Nd, f: u32) -> R<bool> {
        match self.exec(nd, f) {
            Ok(()) | Err(Stop::Next) => Ok(true),
            Err(Stop::Break) => Ok(false),
            Err(e) => Err(e),
        }
    }

    fn ev(&mut self, nd: &'p Nd, f: u32) -> R<V> {
        match nd {
            Nd::K(v) => Ok(v.clone()),
            Nd::Var(at) => self.slot(*at, f).cloned(),
            Nd::Set(at, rhs) => {
                let v = self.ev(rhs, f)?;
                if at.0 > 0 && v.holds_fn() {
                    return Err(Bail);
                }
                let k = self.at_slot(*at, f);
                self.stack[k] = Slot::Val(v.clone());
                Ok(v)
            }
            Nd::SetAt(at, way, rhs) => {
                let v = self.ev(rhs, f)?;
                self.set_at(*at, way, v.clone(), f)?;
                Ok(v)
            }
            Nd::SetDim(at, rhs) => {
                let v = self.ev(rhs, f)?;
                let &[r, c] = &v.dbl()?[..] else {
                    return Err(Bail);
                };
                let k = self.at_slot(*at, f);
                self.force(k)?;
                let Slot::Val(x) = &mut self.stack[k] else {
                    return Err(Bail);
                };
                let (r, c) = (V::D(r).count()?, V::D(c).count()?);
                // (names go; what other attributes would stay is not known)
                if r == 0 || r * c != x.len() || matches!(x.tag(), Tag::Attr | Tag::Lost) {
                    return Err(Bail);
                }
                *x = std::mem::replace(x, V::Null).long().with(Tag::None);
                match x {
                    V::Dv(a) => Rc::make_mut(a).nrow = Some(r as u32),
                    V::Iv(a) | V::Lv(a) => Rc::make_mut(a).nrow = Some(r as u32),
                    _ => return Err(Bail),
                }
                Ok(v)
            }
            Nd::Block(b) => {
                let Some((last, first)) = b.split_last() else {
                    return Ok(V::Null);
                };
                for s in first {
                    self.exec(s, f)?;
                }
                self.ev(last, f)
            }
            Nd::If(c, t, e) => {
                if self.truth(c, f)? {
                    self.ev(t, f)
                } else {
                    e.as_ref().map_or(Ok(V::Null), |e| self.ev(e, f))
                }
            }
            Nd::For(slot, seq, body) => {
                let seq = self.ev(seq, f)?;
                let id = self.loop_id(nd);
                // (R leaves `NULL` when there is nothing to go over)
                if seq.len() == 0 {
                    self.stack[(f + slot) as usize] = Slot::Val(V::Null);
                }
                for i in 0..seq.len() {
                    if let Some(t) = self.flat(id, f) {
                        self.play(&t, Some((seq, i)), f)?;
                        break;
                    }
                    let x = match &seq {
                        V::List(l) => l[i].1.clone(),
                        x => x.get(i)?,
                    };
                    self.stack[(f + slot) as usize] = Slot::Val(x);
                    self.turn()?;
                    if !self.body(body, f)? {
                        break;
                    }
                }
                Ok(V::Null)
            }
            Nd::While(c, body) => {
                let id = self.loop_id(nd);
                loop {
                    if let Some(t) = self.flat(id, f) {
                        self.play(&t, None, f)?;
                        break;
                    }
                    if !self.truth(c, f)? {
                        break;
                    }
                    self.turn()?;
                    if !self.body(body, f)? {
                        break;
                    }
                }
                Ok(V::Null)
            }
            Nd::Jump(b) => Err(if *b { Stop::Break } else { Stop::Next }),
            Nd::Return(x) => {
                self.out = self.ev(x, f)?;
                Err(Stop::Return)
            }
            Nd::Lambda(id) => Ok(V::Fn(*id, f)),
            Nd::Global(id) => Ok(V::Fn(*id, 1)),
            Nd::Call(g, args) => {
                let V::Fn(id, parent) = self.ev(g, f)? else {
                    return Err(Bail);
                };
                let late = |a: &'p Option<Nd>| match a {
                    None => Slot::Unset,
                    Some(Nd::K(v)) => Slot::Val(v.clone()),
                    Some(nd) => Slot::Late(nd, f),
                };
                let fns = self.fns;
                self.call(&fns[id as usize], parent, |to| {
                    to.extend(args.iter().map(late));
                })
            }
            Nd::Bin(op, a, b, scalar) => {
                if scalar.get() {
                    if let Some(x) = self.sc(nd, f) {
                        return Ok(x.into());
                    }
                }
                let a = self.ev(a, f)?;
                let b = self.ev(b, f)?;
                if !a.tagged() && !b.tagged() {
                    let out = binary_own(*op, a, b)?;
                    scalar.set(out.is_one());
                    return Ok(out);
                }
                let out = binary(*op, &a, &b)?;
                scalar.set(out.is_one());
                Ok(out.keep(&[&a, &b]))
            }
            Nd::Neg(x) => match self.ev(x, f)? {
                V::D(x) => Ok(V::D(-x)),
                x if x.is_dbl() => {
                    let out = dv(x.dbl()?.iter().map(|x| -x).collect(), x.nrow());
                    Ok(out.keep(&[&x]))
                }
                x => {
                    let neg = |&i: &i32| if i == NA_INT { i } else { -i };
                    let out = iv(x.ints()?.iter().map(neg).collect(), x.nrow());
                    Ok(out.keep(&[&x]))
                }
            },
            Nd::Short(is_and, a, b) => {
                if self.truth(a, f)? != *is_and {
                    return Ok(V::L(i32::from(!*is_and)));
                }
                Ok(V::L(i32::from(self.truth(b, f)?)))
            }
            Nd::At(x, idx, drop, one) => match self.sc(nd, f) {
                Some(x) => Ok(x.into()),
                None => self.at(x, idx, *drop, *one, f),
            },
            Nd::Map(kind, x, g, like) => self.map(*kind, x, g, like.as_deref(), f),
            Nd::Bind(rows, names, args) => {
                let args = args.iter().map(|a| self.ev(a, f)).collect::<R<Vec<_>>>()?;
                // (names a vector brings would name the other dimension)
                if args.iter().any(|v| v.nrow().is_none() && v.named()) {
                    return Err(Bail);
                }
                fns::bind(*rows, names, &args)
            }
            Nd::Switch(x, names, arms) => {
                let x = self.ev(x, f)?;
                let arm = if let V::S(s) = &x {
                    match names.iter().position(|n| !n.is_empty() && **n == **s) {
                        Some(k) => arms[k..].iter().find_map(Option::as_ref),
                        None => names
                            .iter()
                            .position(String::is_empty)
                            .and_then(|k| arms[k].as_ref()),
                    }
                } else {
                    let k = x.count()?;
                    if k >= 1 && k <= arms.len() {
                        Some(arms[k - 1].as_ref().ok_or(Bail)?)
                    } else {
                        None
                    }
                };
                arm.map_or(Ok(V::Null), |a| self.ev(a, f))
            }
            Nd::List(names, vals) => {
                let mut out = Vec::with_capacity(vals.len());
                for (n, x) in names.iter().zip(vals) {
                    let v = self.ev(x, f)?;
                    if v.holds_fn() {
                        return Err(Bail);
                    }
                    out.push((n.clone(), v));
                }
                Ok(V::List(Rc::new(out)))
            }
            Nd::Field(x, name) => match self.ev(x, f)? {
                V::List(l) => l
                    .iter()
                    .find(|e| e.0 == *name)
                    .map(|e| e.1.clone())
                    .ok_or(Bail),
                _ => Err(Bail),
            },
            Nd::Stop => Err(Bail),
            Nd::Bi(g, args) => match self.sc(nd, f) {
                Some(x) => Ok(x.into()),
                None => self.builtin(*g, args, f),
            },
        }
    }

    #[inline(never)]
    fn at(&mut self, x: &'p Nd, idx: &'p [Option<Nd>], drop: bool, one: bool, f: u32) -> R<V> {
        let x = self.ev(x, f)?;
        if let [i] = idx {
            let i = self.ev(i.as_ref().ok_or(Bail)?, f)?;
            if let (V::List(l), true) = (&x, one) {
                let k = match &i {
                    V::S(s) => l.iter().position(|e| *e.0 == **s).ok_or(Bail)?,
                    i => index1(i, l.len())?,
                };
                return Ok(l[k].1.clone());
            }
            if one {
                return x.get(index1(&i, x.len())?);
            }
            let out = pick1(&x, &i)?;
            // (a matrix's names are lost in a vector of its elements)
            return Ok(match (x.nrow(), x.tag()) {
                (Some(_), Tag::Cols(_)) | (_, Tag::Attr) => out,
                _ if x.tagged() => out.mark(),
                _ => out,
            });
        }
        let nr = x.nrow().ok_or(Bail)? as usize;
        let nc = x.len().checked_div(nr).ok_or(Bail)?;
        let mut ix = [None, None];
        for (o, i) in ix.iter_mut().zip(idx) {
            if let Some(i) = i {
                *o = Some(self.ev(i, f)?);
            }
        }
        if let [Some(V::I(_) | V::D(_)), Some(V::I(_) | V::D(_))] = &ix {
            let (Some(i), Some(j)) = (&ix[0], &ix[1]) else {
                return Err(Bail);
            };
            if drop {
                let out = x.get(index1(i, nr)? + nr * index1(j, nc)?)?;
                return Ok(if x.tagged() { out.mark() } else { out });
            }
        }
        // (one column, one row: no list of places)
        if let (Tag::None, true) = (x.tag(), drop) {
            match &ix {
                [None, Some(j @ (V::I(_) | V::D(_)))] if j.num()? >= 1.0 => {
                    let from = nr * index1(j, nc)?;
                    return x.pick_by(nr, |r| from + r, None);
                }
                [Some(i @ (V::I(_) | V::D(_))), None] if i.num()? >= 1.0 => {
                    let i = index1(i, nr)?;
                    return x.pick_by(nc, |c| i + nr * c, None);
                }
                _ => {}
            }
        }
        let (i, j) = (axis(&ix[0], nr)?, axis(&ix[1], nc)?);
        let flat = drop && (i.len() == 1 || j.len() == 1);
        // (without rows the number of columns would be lost)
        if i.is_empty() && !j.is_empty() && !flat {
            return Err(Bail);
        }
        let nrow = if flat { None } else { Some(i.len() as u32) };
        let out = match &x {
            V::Dv(a) => dv(cells(&a.v, nr, &i, &j), nrow),
            V::Iv(a) => iv(cells(&a.v, nr, &i, &j), nrow),
            V::Lv(a) => lv(cells(&a.v, nr, &i, &j), nrow),
            _ => return Err(Bail),
        };
        Ok(match x.tag() {
            Tag::None => out,
            Tag::Cols(_) if flat && i.len() != 1 => out,
            Tag::Cols(names) if !flat && !j.is_empty() => out.with(Tag::Cols(Rc::new(
                j.iter().map(|&c| names[c].clone()).collect(),
            ))),
            _ => out.mark(),
        })
    }

    /// `sapply()`, `vapply()`, `lapply()`, `apply()`.
    #[inline(never)]
    fn map(&mut self, kind: MapKind, x: &'p Nd, g: &'p Nd, like: Option<&'p Nd>, f: u32) -> R<V> {
        use MapKind::*;
        let x = self.ev(x, f)?;
        let V::Fn(id, parent) = self.ev(g, f)? else {
            return Err(Bail);
        };
        let fns = self.fns;
        let r = x.nrow().unwrap_or(0) as usize;
        let n = match kind {
            Rows | Cols if r == 0 || x.len() == 0 => return Err(Bail),
            Rows => r,
            Cols => x.len() / r,
            _ => x.len(),
        };
        let mut out = Vec::with_capacity(n);
        for i in 0..n {
            self.turn()?;
            let el = match (&x, kind) {
                (V::List(l), _) => l[i].1.clone(),
                (x, Rows) => {
                    let el = x.pick_by(x.len() / r, |j| i + r * j, None)?;
                    if x.tagged() {
                        el.mark()
                    } else {
                        el
                    }
                }
                (x, Cols) => {
                    let el = x.pick_by(r, |j| r * i + j, None)?;
                    match x.tag() {
                        Tag::None | Tag::Cols(_) => el,
                        _ => el.mark(),
                    }
                }
                (x, _) => x.get(i)?,
            };
            out.push(self.call(&fns[id as usize], parent, |to| to.push(Slot::Val(el)))?);
        }
        let named = match &x {
            V::List(l) => l.iter().any(|e| !e.0.is_empty()),
            x if kind == Rows => matches!(x.tag(), Tag::Lost | Tag::Groups(_)),
            x => x.named(),
        };
        if kind == Lapply {
            let name = |i: usize| match &x {
                V::List(l) => Ok(l[i].0.clone()),
                _ if named => Err(Bail),
                _ => Ok(String::new()),
            };
            return (0..n)
                .zip(out)
                .map(|(i, v)| Ok((name(i)?, v)))
                .collect::<R<Vec<_>>>()
                .map(|l| V::List(Rc::new(l)));
        }
        let named = named || out.iter().any(V::named);
        let like = like.map(|l| self.ev(l, f)).transpose()?;
        let out = fns::simplify(kind, out, like.as_ref())?;
        Ok(match out {
            V::List(_) if named => return Err(Bail),
            out if named => out.mark(),
            out => out,
        })
    }

    #[inline(never)]
    fn set_at(&mut self, at: At, way: &'p [Step], v: V, f: u32) -> R<()> {
        if matches!(v, V::Null | V::Fn(..)) {
            return Err(Bail); // (`NULL` takes an element out of a list)
        }
        let mut steps = Vec::with_capacity(way.len());
        for s in way {
            steps.push(match s {
                Step::Field(name) => Ix::Field(name.clone()),
                Step::Idx(idx, one) => {
                    let mut ix = [None, None];
                    for (o, i) in ix.iter_mut().zip(idx) {
                        if let Some(i) = i {
                            *o = Some(self.ev(i, f)?);
                        } else if idx.len() == 1 {
                            return Err(Bail);
                        }
                    }
                    Ix::Idx(ix, idx.len(), *one)
                }
            });
        }
        // (a slot of another frame than the one written to is a copy in R: only `<<-`)
        let g = self.at_slot(at, f);
        self.force(g)?;
        let Slot::Val(x) = &mut self.stack[g] else {
            return Err(Bail);
        };
        let (last, way) = steps.split_last().ok_or(Bail)?;
        let mut x = x;
        for s in way {
            let V::List(l) = x else {
                return Err(Bail);
            };
            let k = list_at(l, s)?;
            x = &mut Rc::make_mut(l).get_mut(k).ok_or(Bail)?.1;
        }
        set(x, last, v)
    }

    #[inline(never)]
    fn builtin(&mut self, g: F, args: &'p [Option<Nd>], f: u32) -> R<V> {
        if g == F::Ifelse {
            let [Some(t), Some(y), Some(n)] = args else {
                return Err(Bail);
            };
            return self.ifelse(t, y, n, f);
        }
        // (at most four arguments but for `c()` and the like)
        let mut few = [V::Null, V::Null, V::Null, V::Null];
        let mut many = vec![];
        let a = if args.len() <= few.len() {
            &mut few[..args.len()]
        } else {
            many.resize(args.len(), V::Null);
            &mut many[..]
        };
        let mut given = 0u32;
        for (k, (x, a)) in args.iter().zip(a.iter_mut()).enumerate() {
            if let Some(x) = x {
                given |= 1 << k.min(31);
                *a = self.ev(x, f)?;
            }
        }
        let has = |k: usize| given & (1 << k) != 0;
        match g {
            F::SampleInt => {
                if !has(0) {
                    return Err(Bail);
                }
                let n = a[0].count()?;
                let size = if has(1) { a[1].count()? } else { n };
                let replace = has(2) && a[2].truth()?;
                if n > 10_000_000 {
                    return Err(Bail); // (R hashes from there on)
                }
                let out = if has(3) && !matches!(a[3], V::Null) {
                    sample::sample_int_prob(self.rng, n, size, replace, &a[3].dbl()?)
                } else {
                    sample::sample_int(self.rng, n, size, replace)
                };
                Ok(iv(out.map_err(|_| Bail)?, None))
            }
            F::Runif => {
                let n = if a[0].len() == 1 {
                    a[0].count()?
                } else {
                    a[0].len()
                };
                let lo = if has(1) { a[1].num()? } else { 0.0 };
                let hi = if has(2) { a[2].num()? } else { 1.0 };
                if !lo.is_finite() || !hi.is_finite() || lo > hi {
                    return Err(Bail);
                }
                if n == 1 && lo == 0.0 && hi == 1.0 {
                    return Ok(V::D(self.rng.unif()));
                }
                let mut out = vec![0.0; n];
                self.rng
                    .fill(&mut out, Draw::Rmath2(rapi::Rf_runif, lo, hi))
                    .map_err(raised)?;
                Ok(dv(out, None))
            }
            _ => {
                let first = a.first().filter(|v| v.tagged()).cloned();
                let tagged = a.iter().any(|v| match v {
                    V::List(l) if g == F::Unlist => l.iter().any(|e| e.1.tagged()),
                    v => v.tagged(),
                });
                let named = a.iter().any(V::named);
                if tagged {
                    for v in a.iter_mut() {
                        *v = std::mem::replace(v, V::Null).short();
                    }
                }
                if let Some(out) = fns::draw(self.rng, g, a, given)? {
                    return Ok(out);
                }
                let need = match g {
                    F::Match | F::Colon => 2,
                    F::Numeric | F::Integer | F::Logical | F::Matrix => 0,
                    _ => usize::from(!args.is_empty()),
                };
                if (0..need).any(|k| !has(k)) {
                    return Err(Bail);
                }
                if !tagged {
                    return pure(g, a, given);
                }
                let first = first.unwrap_or(V::Null);
                let out = pure(g, a, given)?;
                Ok(match fns::attributes(g, &first) {
                    fns::Keeps::Nothing => out,
                    fns::Keeps::First => out.keep(&[&first]),
                    fns::Keeps::Unknown => match out {
                        V::List(_) => return Err(Bail),
                        out if named || g == F::Unlist => out.mark(),
                        out => out.with(Tag::Attr),
                    },
                })
            }
        }
    }

    /// `ifelse()`: each branch evaluated only if some element takes it.
    fn ifelse(&mut self, t: &'p Nd, y: &'p Nd, n: &'p Nd, f: u32) -> R<V> {
        let t = self.ev(t, f)?;
        let l = t.lgls()?;
        if l.contains(&NA_INT) || l.is_empty() {
            return Err(Bail);
        }
        let (some, every) = (l.iter().any(|&x| x != 0), l.iter().all(|&x| x != 0));
        let y = if some { self.ev(y, f)? } else { V::Null };
        let n = if every { V::Null } else { self.ev(n, f)? };
        let long = |v: &V| v.len() == 1 || v.len() >= l.len();
        if (some && !long(&y)) || (!every && !long(&n)) {
            return Err(Bail);
        }
        let row = |len: usize, i: usize| if len == 1 { 0 } else { i };
        if y.is_dbl() || n.is_dbl() {
            let (y, n) = (
                if some { y.dbl()? } else { Cow::Owned(vec![]) },
                if every { Cow::Owned(vec![]) } else { n.dbl()? },
            );
            let pick = |(i, &c): (usize, &i32)| {
                if c != 0 {
                    y[row(y.len(), i)]
                } else {
                    n[row(n.len(), i)]
                }
            };
            let out = dv(l.iter().enumerate().map(pick).collect(), t.nrow());
            return Ok(out.keep(&[&t]));
        }
        let is_int = matches!(y, V::I(_) | V::Iv(_)) || matches!(n, V::I(_) | V::Iv(_));
        let (y, n) = (
            if some { y.ints()? } else { &[] },
            if every { &[] } else { n.ints()? },
        );
        let pick = |(i, &c): (usize, &i32)| {
            if c != 0 {
                y[row(y.len(), i)]
            } else {
                n[row(n.len(), i)]
            }
        };
        let out = l.iter().enumerate().map(pick).collect();
        let out = if is_int {
            iv(out, t.nrow())
        } else {
            lv(out, t.nrow())
        };
        Ok(out.keep(&[&t]))
    }
}

/// The element of a list a step leads to: its place, the list's length for a new one.
fn list_at(l: &[(String, V)], s: &Ix) -> R<usize> {
    let by_name = |s: &str| l.iter().position(|e| e.0 == s).unwrap_or(l.len());
    match s {
        Ix::Field(name) => Ok(by_name(name)),
        Ix::Idx([Some(V::S(name)), None], 1, true) => Ok(by_name(name)),
        Ix::Idx([Some(i), None], 1, true) => index1(i, l.len() + 1),
        _ => Err(Bail),
    }
}

/// `x$name <- v`, `x[[i]] <- v`, `x[i] <- v`, `x[i, j] <- v`
fn set(x: &mut V, s: &Ix, v: V) -> R<()> {
    if let V::List(l) = x {
        let k = list_at(l, s)?;
        let l = Rc::make_mut(l);
        if let Some(e) = l.get_mut(k) {
            e.1 = v;
            return Ok(());
        }
        let name = match s {
            Ix::Field(name) => name.clone(),
            Ix::Idx([Some(V::S(name)), _], ..) => name.to_string(),
            _ => String::new(),
        };
        l.push((name, v));
        return Ok(());
    }
    let Ix::Idx(ix, dims, _) = s else {
        return Err(Bail);
    };
    if matches!(v, V::List(_) | V::S(_)) {
        return Err(Bail);
    }
    let v = &v;
    if let ([Some(i @ (V::I(_) | V::D(_))), None], 1) = (ix, *dims) {
        let k = i.num()?;
        if k >= (x.len() + 1) as f64 && k < 1e8 && x.nrow().is_none() {
            grow(x, k as usize, v)?;
        }
    }
    let n = x.len();
    let one;
    let many;
    let at: &[usize] = match (ix, *dims) {
        ([Some(i @ (V::I(_) | V::D(_))), None], 1) if i.num()? >= 0.0 => {
            one = [index1(i, n)?];
            &one
        }
        ([Some(i), None], 1) => {
            if i.nrow().is_some() && x.nrow().is_some() && !i.is_lgl() {
                return Err(Bail);
            }
            many = indices(i, n)?;
            &many
        }
        _ => {
            let nr = x.nrow().ok_or(Bail)? as usize;
            if nr == 0 {
                return Err(Bail);
            }
            if let [Some(i @ (V::I(_) | V::D(_))), Some(j @ (V::I(_) | V::D(_)))] = ix {
                one = [index1(i, nr)? + nr * index1(j, n / nr)?];
                &one
            } else {
                let (i, j) = (axis(&ix[0], nr)?, axis(&ix[1], n / nr)?);
                let mut at = Vec::with_capacity(i.len() * j.len());
                for &c in &j {
                    at.extend(i.iter().map(|&r| r + nr * c));
                }
                many = at;
                &many
            }
        }
    };
    let m = v.len();
    if m != at.len() && m != 1 && !(at.is_empty() && m > 0) {
        return Err(Bail);
    }
    // the type of the two together
    if v.is_dbl() && !x.is_dbl() {
        *x = dv(x.dbl()?.into_owned(), x.nrow()).with(x.tag().clone());
    } else if matches!(v, V::I(_) | V::Iv(_)) && x.is_lgl() {
        *x = iv(x.ints()?.to_vec(), x.nrow()).with(x.tag().clone());
    }
    if at.is_empty() {
        return Ok(());
    }
    match x {
        V::D(x) => *x = v.dbl()?[m - 1],
        V::I(x) | V::L(x) => *x = v.ints()?[m - 1],
        V::Dv(a) => {
            let a = Rc::make_mut(a);
            if m == 1 {
                let v = v.dbl()?[0];
                at.iter().for_each(|&i| a.v[i] = v);
            } else {
                let v = v.dbl()?;
                at.iter().zip(v.iter()).for_each(|(&i, &v)| a.v[i] = v);
            }
        }
        V::Iv(a) | V::Lv(a) => {
            let a = Rc::make_mut(a);
            let v = v.ints()?;
            at.iter()
                .enumerate()
                .for_each(|(k, &i)| a.v[i] = v[if m == 1 { 0 } else { k }]);
        }
        _ => return Err(Bail),
    }
    Ok(())
}

/// `x` with `n` elements, the new ones `NA`; of the type of `v` where `x` is `NULL`.
fn grow(x: &mut V, n: usize, v: &V) -> R<()> {
    // SAFETY: reading a static of R's.
    let na = unsafe { rapi::R_NaReal };
    if matches!(x, V::Null) {
        *x = v.pick(&[0], None)?.long();
        match x {
            V::Dv(a) => Rc::make_mut(a).v[0] = na,
            V::Iv(a) | V::Lv(a) => Rc::make_mut(a).v[0] = NA_INT,
            _ => return Err(Bail),
        }
    }
    *x = std::mem::replace(x, V::Null).long();
    match x {
        V::Dv(a) => Rc::make_mut(a).v.resize(n, na),
        V::Iv(a) | V::Lv(a) => Rc::make_mut(a).v.resize(n, NA_INT),
        _ => return Err(Bail),
    }
    // (one element is always a scalar here)
    if n == 1 {
        *x = std::mem::replace(x, V::Null).short();
    }
    Ok(())
}

/// The elements of a matrix of `nr` rows in rows `i` and columns `j`.
fn cells<T: Copy>(v: &[T], nr: usize, i: &[usize], j: &[usize]) -> Vec<T> {
    let mut out = Vec::with_capacity(i.len() * j.len());
    for &c in j {
        let col = &v[nr * c..nr * (c + 1)];
        out.extend(i.iter().map(|&r| col[r]));
    }
    out
}

fn axis(i: &Option<V>, n: usize) -> R<Vec<usize>> {
    i.as_ref()
        .map_or_else(|| Ok((0..n).collect()), |i| indices(i, n))
}

/// `x[i]`
fn pick1(x: &V, i: &V) -> R<V> {
    if x.nrow().is_some() && i.nrow().is_some() && !i.is_lgl() {
        return Err(Bail); // (a matrix of positions)
    }
    fn at<T: Copy>(v: &[T], i: &V) -> Option<Vec<T>> {
        match i {
            V::Iv(i) if inside(&i.v, v.len()) => {
                Some(i.v.iter().map(|&k| v[k as usize - 1]).collect())
            }
            V::Dv(i) if inside_d(&i.v, v.len()) => {
                Some(i.v.iter().map(|&k| v[k as usize - 1]).collect())
            }
            V::Lv(i) if i.v.len() == v.len() && !v.is_empty() && !holds_na(&i.v) => {
                Some(trues(&i.v, |k| v[k]))
            }
            _ => None,
        }
    }
    let out = match x {
        V::Dv(a) => at(&a.v, i).map(|v| dv(v, None)),
        V::Iv(a) => at(&a.v, i).map(|v| iv(v, None)),
        V::Lv(a) => at(&a.v, i).map(|v| lv(v, None)),
        _ => None,
    };
    out.map_or_else(|| x.pick(&indices(i, x.len())?, None), Ok)
}

/// The functions of their arguments' values alone. `given`: a bit per argument.
fn pure(g: F, a: &mut [V], given: u32) -> R<V> {
    let has = |k: usize| given & (1 << k) != 0;
    let no_nan = |x: &[f64]| {
        if x.iter().fold(false, |na, x| na | x.is_nan()) {
            Err(Bail)
        } else {
            Ok(())
        }
    };
    let each = |f: fn(f64) -> f64| -> R<V> {
        if let V::D(x) = a[0] {
            return Ok(V::D(f(x)));
        }
        Ok(dv(a[0].dbl()?.iter().map(|&x| f(x)).collect(), a[0].nrow()))
    };
    match g {
        F::Min | F::Max => {
            let up = g == F::Max;
            if let [V::D(x), V::D(y)] = a[..] {
                if !x.is_nan() && !y.is_nan() {
                    return Ok(V::D(if (y > x) == up && x != y { y } else { x }));
                }
            }
            let (mut best, mut dbl) = (None::<f64>, false);
            for v in &*a {
                dbl |= v.is_dbl();
                let x = tidyabm_core::reduce::extreme_f64(&v.dbl()?, up, false, f64::is_nan);
                best = match (best, x) {
                    (_, Some(x)) if x.is_nan() => return Err(Bail),
                    (Some(b), Some(x)) if !(if up { x > b } else { x < b }) => Some(b),
                    (b, x) => x.or(b),
                };
            }
            let b = best.ok_or(Bail)?;
            Ok(if dbl { V::D(b) } else { V::I(b as i32) })
        }
        F::C => {
            if a.iter().any(|v| matches!(v, V::List(_) | V::Fn(..))) {
                return Err(Bail);
            }
            let a = || a.iter().filter(|v| !matches!(v, V::Null));
            let n = a().map(V::len).sum();
            if a().next().is_none() {
                return Ok(V::Null);
            }
            if a().any(V::is_dbl) {
                let mut out = Vec::with_capacity(n);
                for v in a() {
                    out.extend_from_slice(&v.dbl()?);
                }
                return Ok(dv(out, None));
            }
            let mut out = Vec::with_capacity(n);
            for v in a() {
                out.extend_from_slice(v.ints()?);
            }
            Ok(if a().all(V::is_lgl) {
                lv(out, None)
            } else {
                iv(out, None)
            })
        }
        F::Pmin | F::Pmax | F::PminInt | F::PmaxInt => {
            let up = matches!(g, F::Pmax | F::PmaxInt);
            let n = a.iter().map(V::len).max().ok_or(Bail)?;
            if a.iter()
                .any(|v| v.len() == 0 || (v.len() != 1 && v.len() != n))
            {
                return Err(Bail);
            }
            let first = a.first().ok_or(Bail)?;
            // `pmin()` keeps the first argument's dimensions, `pmin.int()` none
            let nrow = if matches!(g, F::Pmin | F::Pmax) && first.len() == n {
                first.nrow()
            } else {
                None
            };
            let mut out = first.dbl()?.into_owned();
            no_nan(&out)?;
            if out.len() != n {
                out = vec![out[0]; n];
            }
            for v in &a[1..] {
                let x = v.dbl()?;
                no_nan(&x)?;
                let best = |o: &mut f64, y: f64| {
                    let take = if up { y > *o } else { y < *o };
                    *o = if take { y } else { *o };
                };
                if let [y] = *x {
                    out.iter_mut().for_each(|o| best(o, y));
                } else {
                    out.iter_mut().zip(x.iter()).for_each(|(o, &y)| best(o, y));
                }
            }
            if a.iter().any(V::is_dbl) {
                return Ok(dv(out, nrow));
            }
            if a.iter().all(V::is_lgl) {
                return Err(Bail);
            }
            Ok(iv(out.into_iter().map(|x| x as i32).collect(), nrow))
        }
        F::Order => {
            let keys = a.iter().map(V::dbl).collect::<R<Vec<_>>>()?;
            let n = keys.first().ok_or(Bail)?.len();
            for k in &keys {
                no_nan(k)?;
                if k.len() != n {
                    return Err(Bail);
                }
            }
            let o = fns::order(&keys);
            Ok(iv(o, None))
        }
        F::Sum => {
            if a[0].is_dbl() {
                return Ok(V::D(reduce::sum(&a[0].dbl()?, false)));
            }
            tidyabm_core::reduce::sum_int(a[0].ints()?, false)
                .map(V::I)
                .ok_or(Bail)
        }
        F::Mean => {
            if a[0].len() == 0 {
                return Err(Bail);
            }
            if !a[0].is_dbl() {
                let x = a[0].ints()?;
                if x.contains(&NA_INT) {
                    return Err(Bail);
                }
                return Ok(V::D(reduce::mean_int(x)));
            }
            Ok(V::D(reduce::mean(&a[0].dbl()?)))
        }
        F::Any | F::All => Ok(V::L(tidyabm_core::reduce::any_all(
            a[0].lgls()?,
            g == F::Any,
            false,
        ))),
        F::Which => {
            let l = a[0].lgls()?;
            if a[0].nrow().is_some() {
                return Err(Bail);
            }
            Ok(iv(trues(l, |i| i as i32 + 1), None))
        }
        F::WhichMin | F::WhichMax => {
            let x = a[0].dbl()?;
            no_nan(&x)?;
            if x.is_empty() {
                return Err(Bail);
            }
            let mut b = 0;
            for i in 1..x.len() {
                if if g == F::WhichMax {
                    x[i] > x[b]
                } else {
                    x[i] < x[b]
                } {
                    b = i;
                }
            }
            Ok(V::I(b as i32 + 1))
        }
        F::Length if matches!(a[0], V::Fn(..)) => Err(Bail),
        F::Length => Ok(V::I(i32::try_from(a[0].len()).map_err(|_| Bail)?)),
        F::Numeric | F::Integer | F::Logical => {
            let n = if has(0) { a[0].count()? } else { 0 };
            Ok(match g {
                F::Numeric => dv(vec![0.0; n], None),
                F::Integer => iv(vec![0; n], None),
                _ => lv(vec![0; n], None),
            })
        }
        F::SeqLen => Ok(iv((1..=a[0].count()? as i32).collect(), None)),
        F::SeqAlong => Ok(iv((1..=a[0].len() as i32).collect(), None)),
        F::Colon => {
            let (from, to) = (a[0].num()?, a[1].num()?);
            if from.fract() != 0.0 || to.fract() != 0.0 || !(from.abs() < 1e9 && to.abs() < 1e9) {
                return Err(Bail);
            }
            let (x, n) = (from as i32, (to - from).abs() as i32);
            Ok(iv(
                (0..=n)
                    .map(|k| if to >= from { x + k } else { x - k })
                    .collect(),
                None,
            ))
        }
        F::Rep => {
            let n = a[0].len();
            let each = if has(2) { a[2].count()? } else { 1 };
            let mut at: Vec<usize> = (0..n)
                .flat_map(|i| std::iter::repeat(i).take(each))
                .collect();
            if has(1) {
                if a[1].len() == 1 {
                    let one = at;
                    at = Vec::with_capacity(one.len() * a[1].count()?);
                    for _ in 0..a[1].count()? {
                        at.extend_from_slice(&one);
                    }
                } else {
                    let times = a[1].dbl()?;
                    if times.len() != at.len() || !times.iter().all(|&t| (0.0..1e9).contains(&t)) {
                        return Err(Bail);
                    }
                    at = at
                        .iter()
                        .zip(times.iter())
                        .flat_map(|(&i, &t)| std::iter::repeat(i).take(t as usize))
                        .collect();
                }
            }
            a[0].pick(&at, None)
        }
        F::Cumsum => {
            let x = a[0].dbl()?;
            if !a[0].is_dbl() {
                return tidyabm_core::reduce::cumsum_int(a[0].ints()?)
                    .map(|v| iv(v, None))
                    .ok_or(Bail);
            }
            no_nan(&x)?;
            Ok(dv(reduce::cumsum(&x), None))
        }
        F::Abs if a[0].is_dbl() => each(f64::abs),
        F::Abs if !a[0].is_lgl() => {
            let x = a[0].ints()?;
            Ok(iv(
                x.iter()
                    .map(|&i| if i == NA_INT { i } else { i.abs() })
                    .collect(),
                a[0].nrow(),
            ))
        }
        F::Sqrt | F::Log => {
            if a[0].dbl()?.iter().any(|&x| x < 0.0 || x.is_nan()) {
                return Err(Bail);
            }
            // (the C library's `log()`, as R's)
            each(if g == F::Sqrt { f64::sqrt } else { f64::ln })
        }
        F::Exp => each(f64::exp),
        F::Floor | F::Ceiling if a[0].is_dbl() => {
            each(if g == F::Floor { f64::floor } else { f64::ceil })
        }
        // SAFETY: main thread; a pure function of Rmath's.
        F::Plogis => each(|x| unsafe { rapi::Rf_plogis(x, 0.0, 1.0, 1, 0) }),
        F::AsNumeric => Ok(dv(a[0].dbl()?.into_owned(), None)),
        F::AsInteger => {
            if !a[0].is_dbl() {
                return Ok(iv(a[0].ints()?.to_vec(), None));
            }
            let x = a[0].dbl()?;
            if !x.iter().all(|x| x.abs() < 2_147_483_648.0) {
                return Err(Bail);
            }
            Ok(iv(x.iter().map(|&x| x as i32).collect(), None))
        }
        F::IsNa => {
            let l = if a[0].is_dbl() {
                a[0].dbl()?.iter().map(|x| i32::from(x.is_nan())).collect()
            } else {
                a[0].ints()?
                    .iter()
                    .map(|&x| i32::from(x == NA_INT))
                    .collect()
            };
            Ok(lv(l, a[0].nrow()))
        }
        // SAFETY: main thread; a pure function of Rmath's.
        F::Round if a[0].is_dbl() => {
            let d = if has(1) { a[1].num()? } else { 0.0 };
            Ok(dv(
                a[0].dbl()?
                    .iter()
                    .map(|&x| unsafe { rapi::Rf_fround(x, d) })
                    .collect(),
                a[0].nrow(),
            ))
        }
        F::Outer => {
            let (m, n) = (a[0].len(), a[1].len());
            if m == 0 || n == 0 || a[0].nrow().or(a[1].nrow()).is_some() || !has(2) {
                return Err(Bail);
            }
            let op = OPS.get(a[2].count()?.wrapping_sub(1)).ok_or(Bail)?.1;
            if op == Op::Mul {
                // (a matrix product in R, which adds to 0: no `-0`, and its own way with `NaN`)
                let (x, y) = (a[0].dbl()?, a[1].dbl()?);
                let col = |&y: &f64| x.iter().map(move |x| 0.0 + x * y);
                let out: Vec<f64> = y.iter().flat_map(col).collect();
                no_nan(&out)?;
                return Ok(dv(out, Some(m as u32)));
            }
            let x = a[0].pick_by(m * n, |i| i % m, Some(m as u32))?;
            let y = a[1].pick_by(m * n, |i| i / m, Some(m as u32))?;
            binary(op, &x, &y)
        }
        F::IsNull => Ok(V::L(i32::from(matches!(a[0], V::Null)))),
        F::Not => {
            let not = |&x: &i32| if x == NA_INT { x } else { i32::from(x == 0) };
            Ok(lv(a[0].flags()?.iter().map(not).collect(), a[0].nrow()))
        }
        F::Rev => {
            let n = a[0].len();
            a[0].pick_by(n, |i| n - 1 - i, None)
        }
        F::Tabulate => {
            let n = if has(1) {
                a[1].count()?
            } else {
                return Err(Bail);
            };
            let mut out = vec![0; n];
            for &x in a[0].dbl()?.iter() {
                if x.is_nan() {
                    return Err(Bail);
                }
                if x >= 1.0 && x < (n + 1) as f64 {
                    out[x as usize - 1] += 1;
                }
            }
            Ok(iv(out, None))
        }
        F::Duplicated | F::Match => {
            let x = a[0].dbl()?;
            no_nan(&x)?;
            let key = |x: f64| (x + 0.0).to_bits(); // (`-0` is `0`)
            if g == F::Duplicated {
                let mut seen = fns::Table::new(x.len());
                let old = |&x: &f64| i32::from(seen.put(key(x), 0).is_some());
                return Ok(lv(x.iter().map(old).collect(), None));
            }
            let t = a[1].dbl()?;
            no_nan(&t)?;
            let mut at = fns::Table::new(t.len());
            for (i, &t) in t.iter().enumerate() {
                at.put(key(t), i as u32 + 1);
            }
            let place = |&x: &f64| at.get(key(x)).map_or(NA_INT, |i| i as i32);
            Ok(iv(x.iter().map(place).collect(), None))
        }
        F::Matrix => {
            let n = a[0].len();
            if !has(0) || n == 0 {
                return Err(Bail);
            }
            let (r, c) = match (has(1), has(2)) {
                (true, true) => (a[1].count()?, a[2].count()?),
                (true, false) => (a[1].count()?, n.div_ceil(a[1].count()?.max(1))),
                (false, true) => (n.div_ceil(a[2].count()?.max(1)), a[2].count()?),
                _ => (n, 1),
            };
            if r == 0 || c == 0 || r * c % n != 0 {
                return Err(Bail);
            }
            let nrow = Some(r as u32);
            if has(3) && a[3].truth()? {
                a[0].pick_by(r * c, |i| (i / r + c * (i % r)) % n, nrow)
            } else if r * c == n {
                a[0].shaped(nrow)
            } else {
                a[0].pick_by(r * c, |i| i % n, nrow)
            }
        }
        F::Nrow | F::Ncol => {
            let r = a[0].nrow().ok_or(Bail)?;
            if r == 0 {
                return Err(Bail);
            }
            Ok(V::I(if g == F::Nrow {
                r as i32
            } else {
                (a[0].len() / r as usize) as i32
            }))
        }
        F::T | F::RowSums | F::ColSums => {
            let r = a[0].nrow().ok_or(Bail)? as usize;
            if r == 0 || a[0].len() == 0 {
                return Err(Bail);
            }
            let c = a[0].len() / r;
            if g == F::T {
                return a[0].pick_by(r * c, |k| k / c + r * (k % c), Some(c as u32));
            }
            let x = a[0].dbl()?;
            no_nan(&x)?;
            if g == F::ColSums {
                return Ok(dv(
                    x.chunks(r).map(|x| reduce::sum(x, false)).collect(),
                    None,
                ));
            }
            let mut row = vec![0.0; c];
            let sums = (0..r).map(|i| {
                row.iter_mut()
                    .enumerate()
                    .for_each(|(j, o)| *o = x[i + r * j]);
                reduce::sum(&row, false)
            });
            Ok(dv(sums.collect(), None))
        }
        _ => fns::more(g, a, given),
    }
}

/// A model function compiled by `fn_compile()`.
#[savvy]
pub struct HelperProgram {
    fns: Vec<Fun>,
    globals: usize,
}

#[savvy]
impl HelperProgram {
    /// `fns`: per function `list(slots, params, defaults, body)`, the first the one to
    /// run; `globals`: how many values it reads from outside.
    fn new(fns: ListSexp, globals: f64) -> savvy::Result<Self> {
        run(|| {
            let fun = |x: Sexp| {
                let l = items(x)?;
                let [slots, params, defaults, body] = &l[..] else {
                    return Err(bad());
                };
                let defaults = items(Sexp(defaults.0))?
                    .into_iter()
                    .map(opt)
                    .collect::<savvy::Result<Vec<_>>>()?;
                let (slots, params) = (number(slots)? as usize, number(params)? as usize);
                Ok(Fun {
                    slots,
                    params,
                    defaults,
                    body: node(Sexp(body.0))?,
                })
            };
            let fns = fns
                .values_iter()
                .map(fun)
                .collect::<savvy::Result<Vec<_>>>()?;
            Ok(HelperProgram {
                fns,
                globals: globals as usize,
            })
        })
    }

    /// The function's value in a list, or `NULL` where only R can tell it (some numbers
    /// may have been drawn by then).
    fn run(&self, args: ListSexp, globals: ListSexp) -> savvy::Result<Sexp> {
        run(|| {
            let slots = |l: &ListSexp| -> Option<Vec<Slot>> {
                l.values_iter().map(|x| value(&x).map(Slot::Val)).collect()
            };
            let (Some(args), Some(mut outer)) = (slots(&args), slots(&globals)) else {
                return decline();
            };
            if self.fns.is_empty() || outer.len() != self.globals {
                return decline();
            }
            outer.insert(0, Slot::Up(1));
            let out = with_r_rng(|rng| {
                let mut r = Run {
                    fns: &self.fns,
                    stack: outer,
                    depth: 0,
                    rng,
                    turns: 0,
                    out: V::Null,
                    loops: vec![],
                };
                match r.call(&self.fns[0], 1, |to| to.extend(args)) {
                    Ok(v) => Ok(Some(v)),
                    Err(Stop::R(e)) => Err(*e),
                    Err(_) => Ok(None),
                }
            })?;
            let Some(out) = out else {
                return decline();
            };
            let mut l = OwnedListSexp::new(1, false)?;
            match put(&mut l, 0, &out) {
                Ok(()) => Ok(l.into()),
                Err(Stop::R(e)) => Err(*e),
                Err(_) => decline(),
            }
        })
    }
}
