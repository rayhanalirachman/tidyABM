//! A rule evaluated once per group (`.by`, the pairs of a match) as a few passes over all
//! groups at once. The reductions (`min(w)`, `sum(strat == "P")`, `n()`) are computed
//! group by group from one whole-column argument; what is left of the rule reads them as
//! columns and is elementwise. Gives what the group-by-group evaluation gives, and
//! applies only where that is certain: see [`lift`].

use crate::calls::Fun;
use crate::expr::{lend, owned, reduce_one, Decline, Host, Konst, Node, Red, Vals};
use crate::sample::NA_INT;
use std::borrow::Cow;

/// A value per group, made of the values the group's rows have in the rule `arg`.
pub struct Agg {
    /// the reduction, of `Input(0)`; `None`: `n()`
    pub of: Option<Node>,
    /// the rules (of [`Lifted::rules`]) giving the values and, for `x[cond]`, the condition
    pub arg: usize,
    pub keep: Option<usize>,
}

/// A draw: per row, or one per group; uniform or normal, with its parameters.
#[derive(Clone, Copy)]
pub struct Site {
    pub per_row: bool,
    pub norm: bool,
    pub a: f64,
    pub b: f64,
}

pub struct Lifted {
    /// The reductions' arguments and, last, the rule itself. Their inputs are the rule's,
    /// then the draws, then the group values in `aggs`, each spread over its group's rows.
    pub rules: Vec<Node>,
    pub aggs: Vec<Agg>,
    pub sites: Vec<Site>,
}

struct Cx<'a> {
    per_row: &'a [bool],
    out: Lifted,
    /// while lifting: draws are inputs `n + SITE + i`, group values `n + AGG + i`
    n: usize,
}

const SITE: usize = 1 << 20;
const AGG: usize = 1 << 21;

/// `rule` split, or `None` if a part is neither elementwise nor a plain reduction, or where
/// a group's one value and its rows' values would meet in a way that depends on lengths.
/// `per_row[k]`: input `k` is a column; the others are one value.
pub fn lift(rule: &Node, per_row: &[bool]) -> Option<Lifted> {
    let mut cx = Cx {
        per_row,
        n: per_row.len(),
        out: Lifted {
            rules: Vec::new(),
            aggs: Vec::new(),
            sites: Vec::new(),
        },
    };
    let (main, _) = cx.node(rule)?;
    let mut out = cx.out;
    out.rules.push(main);
    let (n, ns) = (per_row.len(), out.sites.len());
    for r in &mut out.rules {
        renumber(r, n, ns);
    }
    Some(out)
}

fn renumber(x: &mut Node, n: usize, sites: usize) {
    match x {
        Node::Input(k) if *k >= n + AGG => *k = *k - AGG + sites,
        Node::Input(k) if *k >= n + SITE => *k -= SITE,
        Node::Unary(_, a) | Node::Libm(_, a) | Node::Cast(_, a) | Node::Abs(a) => {
            renumber(a, n, sites)
        }
        Node::Bin(_, a, b) => {
            renumber(a, n, sites);
            renumber(b, n, sites)
        }
        Node::IfElse(a, b, c) | Node::Between(a, b, c) => {
            renumber(a, n, sites);
            renumber(b, n, sites);
            renumber(c, n, sites)
        }
        Node::PMinMax(_, v) | Node::Fun(_, v) | Node::Coalesce(v) => {
            v.iter_mut().for_each(|a| renumber(a, n, sites))
        }
        Node::CaseWhen(p, d) => {
            for (c, v) in p {
                renumber(c, n, sites);
                renumber(v, n, sites)
            }
            if let Some(d) = d {
                renumber(d, n, sites)
            }
        }
        _ => {}
    }
}

impl Cx<'_> {
    fn agg(&mut self, of: Option<Node>, x: Option<&Node>) -> Option<(Node, bool)> {
        let (mut arg, mut keep) = (0, None);
        if let Some(x) = x {
            let (v, c) = match x {
                Node::Index(v, c) if logical(c) => (&**v, Some(&**c)),
                x => (x, None),
            };
            let mut rule = |x: &Node| {
                // (a reduction of one value per group: its length matters)
                let (x, true) = self.node(x)? else {
                    return None;
                };
                self.out.rules.push(x);
                Some(self.out.rules.len() - 1)
            };
            arg = rule(v)?;
            keep = match c {
                Some(c) => Some(rule(c)?),
                None => None,
            };
        }
        self.out.aggs.push(Agg { of, arg, keep });
        let k = self.out.aggs.len() - 1;
        Some((Node::Input(self.n + AGG + k), false))
    }

    fn site(&mut self, s: Site) -> Option<(Node, bool)> {
        self.out.sites.push(s);
        let k = self.out.sites.len() - 1;
        Some((Node::Input(self.n + SITE + k), s.per_row))
    }

    /// The node over all rows, and whether it has a value per row (else per group).
    fn node(&mut self, x: &Node) -> Option<(Node, bool)> {
        let red = || Box::new(Node::Input(0));
        let one = |x: &Node| match x {
            Node::Const(Konst::Dbl(d)) if d.is_finite() => Some(*d),
            Node::Const(Konst::Int(i)) if *i != NA_INT => Some(f64::from(*i)),
            _ => None,
        };
        let b = |s: &mut Self, x: &Node| -> Option<(Box<Node>, bool)> {
            s.node(x).map(|(x, r)| (Box::new(x), r))
        };
        // one value for all groups (`max(0, bonus)`)
        let reduces = matches!(
            x,
            Node::Reduce(..) | Node::ReduceNaRm(..) | Node::Extreme(..) | Node::AnyAll(..)
        );
        if reduces && !self.reads_group(x) {
            return Some((x.clone(), false));
        }
        Some(match x {
            Node::Const(_) => (x.clone(), false),
            Node::Input(k) => (x.clone(), *self.per_row.get(*k)?),
            Node::Cse(_, _, x) => return self.node(x),
            Node::N => return self.agg(None, None),
            Node::Reduce(r, a) => return self.agg(Some(Node::Reduce(*r, red())), Some(a)),
            Node::ReduceNaRm(r, a) => return self.agg(Some(Node::ReduceNaRm(*r, red())), Some(a)),
            Node::Extreme(m, na, v) if v.len() == 1 => {
                let of = Node::Extreme(*m, *na, vec![Node::Input(0)]);
                return self.agg(Some(of), Some(&v[0]));
            }
            Node::AnyAll(any, na, a) => {
                return self.agg(Some(Node::AnyAll(*any, *na, red())), Some(a))
            }
            Node::Runif => {
                return self.site(Site {
                    per_row: true,
                    norm: false,
                    a: 0.0,
                    b: 1.0,
                })
            }
            Node::Rand(norm, p, q) | Node::Draw1(norm, p, q) => {
                return self.site(Site {
                    per_row: matches!(x, Node::Rand(..)),
                    norm: *norm,
                    a: one(p)?,
                    b: one(q)?,
                })
            }
            Node::Unary(o, a) => {
                let (a, r) = b(self, a)?;
                (Node::Unary(*o, a), r)
            }
            Node::Libm(o, a) => {
                let (a, r) = b(self, a)?;
                (Node::Libm(*o, a), r)
            }
            Node::Cast(o, a) => {
                let (a, r) = b(self, a)?;
                (Node::Cast(*o, a), r)
            }
            Node::Abs(a) => {
                let (a, r) = b(self, a)?;
                (Node::Abs(a), r)
            }
            Node::Bin(o, p, q) => {
                let ((p, r), (q, s)) = (b(self, p)?, b(self, q)?);
                (Node::Bin(*o, p, q), r | s)
            }
            Node::IfElse(c, t, f) => {
                let ((c, r), (t, s), (f, u)) = (b(self, c)?, b(self, t)?, b(self, f)?);
                if !r && (s | u) {
                    return None;
                }
                (Node::IfElse(c, t, f), r)
            }
            Node::Between(c, t, f) => {
                let ((c, r), (t, s), (f, u)) = (b(self, c)?, b(self, t)?, b(self, f)?);
                (Node::Between(c, t, f), r | s | u)
            }
            Node::CaseWhen(p, d) => {
                let mut any = false;
                let mut all = true;
                let mut out = Vec::with_capacity(p.len());
                for (c, v) in p {
                    let ((c, r), (v, s)) = (self.node(c)?, self.node(v)?);
                    any |= r | s;
                    all &= r;
                    out.push((c, v));
                }
                let d = match d {
                    Some(d) => {
                        let (d, r) = b(self, d)?;
                        any |= r;
                        Some(d)
                    }
                    None => None,
                };
                if any && !all {
                    return None;
                }
                (Node::CaseWhen(out, d), any)
            }
            Node::PMinMax(m, v) => {
                let (v, r) = self.list(v)?;
                (Node::PMinMax(*m, v), r)
            }
            Node::Fun(f @ (Fun::Pow | Fun::Mod(_)), v) => {
                let (v, r) = self.list(v)?;
                (Node::Fun(*f, v), r)
            }
            _ => return None,
        })
    }

    /// Whether `x` can differ between groups, or may not be evaluated once for all.
    fn reads_group(&self, x: &Node) -> bool {
        match x {
            Node::Const(_) | Node::ConstVec(_) => false,
            Node::Input(k) => self.per_row.get(*k).copied().unwrap_or(true),
            Node::Unary(..)
            | Node::Bin(..)
            | Node::Abs(_)
            | Node::Cast(..)
            | Node::Extreme(..)
            | Node::Cse(..)
            | Node::Reduce(..)
            | Node::ReduceNaRm(..) => {
                let mut any = false;
                x.each_child(&mut |c| any |= self.reads_group(c));
                any
            }
            _ => true,
        }
    }

    fn list(&mut self, v: &[Node]) -> Option<(Vec<Node>, bool)> {
        let mut any = false;
        let mut out = Vec::with_capacity(v.len());
        for x in v {
            let (x, r) = self.node(x)?;
            any |= r;
            out.push(x);
        }
        Some((out, any))
    }
}

/// Whether `c` is logical whatever its inputs are.
fn logical(c: &Node) -> bool {
    use crate::expr::{Bin::*, Un};
    match c {
        Node::Cse(_, _, x) => logical(x),
        Node::Bin(o, ..) => !matches!(o, Add | Sub | Mul | Div),
        Node::Unary(o, _) => *o != Un::Neg,
        _ => false,
    }
}

impl Agg {
    /// The group values over groups of `sizes` rows, spread over the rows. `x`, `c`: the
    /// values of the rules `arg` and `keep`, one per row.
    pub fn spread(
        &self,
        x: Option<Vals>,
        c: Option<Vals>,
        sizes: &[usize],
        n: usize,
        h: &mut dyn Host,
    ) -> Result<Vals<'static>, Decline> {
        fn fill<T: Copy>(v: &[T], sizes: &[usize], n: usize) -> Vec<T> {
            let mut out = Vec::with_capacity(n);
            for (&x, &s) in v.iter().zip(sizes) {
                out.extend(std::iter::repeat(x).take(s));
            }
            out
        }
        let (Some(of), Some(x)) = (&self.of, x) else {
            let v: Option<Vec<i32>> = sizes.iter().map(|&s| i32::try_from(s).ok()).collect();
            let v = v.ok_or(Decline("n() too large"))?;
            return Ok(Vals::Int(Cow::Owned(fill(&v, sizes, n))));
        };
        if x.len() != n || c.as_ref().is_some_and(|c| c.len() != n) {
            return Err(Decline("a reduction of one value"));
        }
        let (x, kept) = match c {
            None => (x, None),
            Some(Vals::Lgl(c)) => {
                let mut kept = Vec::with_capacity(sizes.len());
                let mut at = 0;
                for &s in sizes {
                    kept.push(c[at..at + s].iter().filter(|&&k| k != 0).count());
                    at += s;
                }
                (crate::expr::index_lgl(x, &c, h), Some(kept))
            }
            Some(_) => return Err(Decline("a condition that is not logical")),
        };
        let runs = kept.as_deref().unwrap_or(sizes);
        // the sums and means of doubles without a vector per group
        if let (Vals::Dbl(v), Node::Reduce(r, _)) = (&x, of) {
            let mut at = 0;
            let mut out = Vec::with_capacity(runs.len());
            for &s in runs {
                let g = &v[at..at + s];
                at += s;
                out.push(if *r == Red::Sum { h.sum(g) } else { h.mean(g) });
            }
            return Ok(Vals::Dbl(Cow::Owned(fill(&out, sizes, n))));
        }
        let mut at = 0;
        let mut ints = Vec::new();
        let mut dbls = Vec::new();
        let mut lgl = false;
        for &s in runs {
            let g = lend(&x, Some(at..at + s));
            at += s;
            match reduce_one(of, g, h)? {
                Vals::Int(v) => ints.push(v[0]),
                Vals::Lgl(v) => {
                    lgl = true;
                    ints.push(v[0])
                }
                Vals::Dbl(v) => dbls.push(v[0]),
                Vals::Str(_) => return Err(Decline("a reduction giving a string")),
            }
        }
        Ok(if ints.is_empty() {
            Vals::Dbl(Cow::Owned(fill(&dbls, sizes, n)))
        } else if lgl {
            Vals::Lgl(Cow::Owned(fill(&ints, sizes, n)))
        } else {
            Vals::Int(Cow::Owned(fill(&ints, sizes, n)))
        })
    }
}

/// `v` (its groups one after the other) with row `order[i]` taking value `i`.
pub fn scatter(v: Vals, order: &[usize]) -> Vals<'static> {
    fn put<T: Copy + Default>(v: &[T], order: &[usize]) -> Vec<T> {
        let mut out = vec![T::default(); order.len()];
        for (&i, &x) in order.iter().zip(v) {
            out[i] = x;
        }
        out
    }
    match v {
        v if v.len() != order.len() => owned(v),
        Vals::Lgl(v) => Vals::Lgl(Cow::Owned(put(&v, order))),
        Vals::Int(v) => Vals::Int(Cow::Owned(put(&v, order))),
        Vals::Dbl(v) => Vals::Dbl(Cow::Owned(put(&v, order))),
        Vals::Str(v) => Vals::Str(Cow::Owned(put(&v, order))),
    }
}
