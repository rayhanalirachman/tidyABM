//! A rule evaluated once per group (`.by`, the pairs of a match) as a few passes over all
//! groups at once. The reductions (`min(w)`, `sum(strat == "P")`, `n()`) are computed
//! group by group from one whole-column argument; what is left of the rule reads them as
//! columns and is elementwise. Gives what the group-by-group evaluation gives, and
//! applies only where that is certain: see [`lift`].

use crate::calls::Fun;
use crate::expr::{group_ids, lend, owned, reduce_one, Decline, Host, Konst, Node, Red, Vals};
use crate::sample::NA_INT;
use std::borrow::Cow;
use std::cell::RefCell;
use std::rc::Rc;

/// The rows of a key by group.
pub struct Groups {
    key: Vals<'static>,
    /// each row's group, and the groups' sizes
    pub gids: Vec<u32>,
    pub sizes: Vec<usize>,
    /// whether the groups lie one after the other
    runs: bool,
}

thread_local! {
    /// The last groupings of [`groups_of`], oldest first.
    static KEPT: RefCell<Vec<Rc<Groups>>> = const { RefCell::new(Vec::new()) };
}

/// [`group_ids`] of `key`, which a run asks for at every tick: kept as long as a key
/// with the same content is among the last few.
pub fn groups_of(key: &Vals) -> Option<Rc<Groups>> {
    let same = |g: &Rc<Groups>| match (&g.key, key) {
        (Vals::Int(a), Vals::Int(b)) | (Vals::Lgl(a), Vals::Lgl(b)) => a == b,
        // (by bits: `-0` and `0` are left to the grouping)
        (Vals::Dbl(a), Vals::Dbl(b)) => {
            a.len() == b.len()
                && a.iter()
                    .zip(&b[..])
                    .all(|(a, b)| a.to_bits() == b.to_bits())
        }
        _ => false,
    };
    if let Some(g) = KEPT.with_borrow(|k| k.iter().find(|g| same(g)).cloned()) {
        return Some(g);
    }
    let (gids, sizes) = group_ids(key)?;
    let g = Rc::new(Groups {
        key: owned(lend(key, None)),
        runs: gids.windows(2).all(|w| w[0] <= w[1]),
        gids,
        sizes,
    });
    KEPT.with_borrow_mut(|k| {
        if k.len() == 4 {
            k.remove(0);
        }
        k.push(g.clone());
    });
    Some(g)
}

/// Drop what [`groups_of`] kept.
pub fn forget_groups() {
    KEPT.with_borrow_mut(Vec::clear);
}

/// The sum of each run of `v`, `sizes` long: eight at a time, each in its own order.
#[cfg(any(target_arch = "aarch64", target_os = "windows"))]
fn sum_runs(mut v: &[f64], sizes: &[usize]) -> Vec<f64> {
    let mut out = Vec::with_capacity(sizes.len());
    for s in sizes.chunks(8) {
        let runs: [&[f64]; 8] = std::array::from_fn(|k| {
            let (run, rest) = v.split_at(s.get(k).copied().unwrap_or(0));
            v = rest;
            run
        });
        let m = s.iter().copied().min().unwrap_or(0);
        let mut t = [0.0; 8];
        if s.len() == 8 {
            let heads: [&[f64]; 8] = runs.map(|r| &r[..m]);
            #[allow(clippy::needless_range_loop)] // one row of all eight at a time
            for i in 0..m {
                for k in 0..8 {
                    t[k] += heads[k][i];
                }
            }
        }
        let from = if s.len() == 8 { m } else { 0 };
        for k in 0..s.len() {
            out.push(runs[k][from..].iter().fold(t[k], |t, x| t + x));
        }
    }
    out
}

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
    /// whether the rule has a value per row (else one per group)
    pub by_row: bool,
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
            by_row: false,
        },
    };
    let (main, by_row) = cx.node(rule)?;
    let mut out = cx.out;
    out.by_row = by_row;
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

    /// Evaluate and spread this group reduction directly over unpermuted rows, avoiding permuting input columns or scattering outputs.
    pub fn spread_unpermuted(
        &self,
        x: Option<Vals>,
        c: Option<Vals>,
        groups: &Groups,
        n: usize,
        h: &mut dyn Host,
    ) -> Result<Vals<'static>, Decline> {
        let (gids, sizes) = (&groups.gids[..], &groups.sizes[..]);
        let ng = sizes.len();
        fn spread_by_gid<T: Copy>(v: &[T], g: &Groups) -> Vec<T> {
            if g.runs {
                let mut out = Vec::with_capacity(g.gids.len());
                for (&v, &m) in v.iter().zip(&g.sizes) {
                    out.resize(out.len() + m, v);
                }
                return out;
            }
            g.gids.iter().map(|&g| v[g as usize]).collect()
        }
        let (Some(of), Some(x)) = (&self.of, x) else {
            let v: Option<Vec<i32>> = sizes.iter().map(|&s| i32::try_from(s).ok()).collect();
            let v = v.ok_or(Decline("n() too large"))?;
            return Ok(Vals::Int(Cow::Owned(spread_by_gid(&v, groups))));
        };
        if x.len() != n || c.as_ref().is_some_and(|c| c.len() != n) {
            return Err(Decline("a reduction of one value"));
        }
        #[cfg(any(target_arch = "aarch64", target_os = "windows"))]
        match &c {
            None => {
                if let (Vals::Dbl(v), Node::Reduce(Red::Sum, _)) = (&x, of) {
                    if groups.runs {
                        let acc = sum_runs(v, sizes);
                        return Ok(Vals::Dbl(Cow::Owned(spread_by_gid(&acc, groups))));
                    }
                    let mut acc = vec![0.0f64; ng];
                    for (&val, &g) in v.iter().zip(gids) {
                        acc[g as usize] += val;
                    }
                    return Ok(Vals::Dbl(Cow::Owned(spread_by_gid(&acc, groups))));
                }
                if let (Vals::Dbl(v), Node::ReduceNaRm(Red::Sum, _)) = (&x, of) {
                    let mut acc = vec![0.0f64; ng];
                    for (&val, &g) in v.iter().zip(gids) {
                        if !val.is_nan() {
                            acc[g as usize] += val;
                        }
                    }
                    return Ok(Vals::Dbl(Cow::Owned(spread_by_gid(&acc, groups))));
                }
            }
            Some(Vals::Lgl(cm)) => {
                if let (Vals::Dbl(v), Node::Reduce(Red::Sum, _)) = (&x, of) {
                    let na_real = h.na_real();
                    let mut acc = vec![0.0f64; ng];
                    for ((&val, &m), &g) in v.iter().zip(cm.iter()).zip(gids) {
                        if m == 1 {
                            acc[g as usize] += val;
                        } else if m == NA_INT {
                            acc[g as usize] += na_real;
                        }
                    }
                    return Ok(Vals::Dbl(Cow::Owned(spread_by_gid(&acc, groups))));
                }
                if let (Vals::Dbl(v), Node::ReduceNaRm(Red::Sum, _)) = (&x, of) {
                    let mut acc = vec![0.0f64; ng];
                    for ((&val, &m), &g) in v.iter().zip(cm.iter()).zip(gids) {
                        if m == 1 && !val.is_nan() {
                            acc[g as usize] += val;
                        }
                    }
                    return Ok(Vals::Dbl(Cow::Owned(spread_by_gid(&acc, groups))));
                }
            }
            _ => {}
        }
        // Bucket `x` (filtered by `c` when present) in ascending row order per group,
        // matching `group_csr` + `spread` bit for bit across all reductions and platforms.
        let mut counts = vec![0usize; ng];
        match &c {
            None => counts.copy_from_slice(sizes),
            Some(Vals::Lgl(cm)) => {
                for (&m, &g) in cm.iter().zip(gids) {
                    if m != 0 {
                        counts[g as usize] += 1;
                    }
                }
            }
            Some(_) => return Err(Decline("a condition that is not logical")),
        }
        let mut offs = Vec::with_capacity(ng + 1);
        offs.push(0usize);
        for &cnt in &counts {
            offs.push(offs.last().unwrap() + cnt);
        }
        let total_kept = *offs.last().unwrap();
        let mut cur = offs[..ng].to_vec();
        let na_real = h.na_real();
        let na_str = h.na_str();
        let grouped: Vals<'static> = match (&x, &c) {
            (Vals::Dbl(xs), None) => {
                let mut buf = vec![0.0f64; total_kept];
                for (&v, &g) in xs.iter().zip(gids) {
                    let p = &mut cur[g as usize];
                    buf[*p] = v;
                    *p += 1;
                }
                Vals::Dbl(Cow::Owned(buf))
            }
            (Vals::Dbl(xs), Some(Vals::Lgl(cm))) => {
                let mut buf = vec![0.0f64; total_kept];
                for ((&v, &m), &g) in xs.iter().zip(cm.iter()).zip(gids) {
                    if m != 0 {
                        let p = &mut cur[g as usize];
                        buf[*p] = if m == NA_INT { na_real } else { v };
                        *p += 1;
                    }
                }
                Vals::Dbl(Cow::Owned(buf))
            }
            (Vals::Int(xs) | Vals::Lgl(xs), None) => {
                let is_lgl = matches!(x, Vals::Lgl(_));
                let mut buf = vec![0i32; total_kept];
                for (&v, &g) in xs.iter().zip(gids) {
                    let p = &mut cur[g as usize];
                    buf[*p] = v;
                    *p += 1;
                }
                if is_lgl {
                    Vals::Lgl(Cow::Owned(buf))
                } else {
                    Vals::Int(Cow::Owned(buf))
                }
            }
            (Vals::Int(xs) | Vals::Lgl(xs), Some(Vals::Lgl(cm))) => {
                let is_lgl = matches!(x, Vals::Lgl(_));
                let mut buf = vec![0i32; total_kept];
                for ((&v, &m), &g) in xs.iter().zip(cm.iter()).zip(gids) {
                    if m != 0 {
                        let p = &mut cur[g as usize];
                        buf[*p] = if m == NA_INT { NA_INT } else { v };
                        *p += 1;
                    }
                }
                if is_lgl {
                    Vals::Lgl(Cow::Owned(buf))
                } else {
                    Vals::Int(Cow::Owned(buf))
                }
            }
            (Vals::Str(xs), None) => {
                let mut buf = vec![0usize; total_kept];
                for (&v, &g) in xs.iter().zip(gids) {
                    let p = &mut cur[g as usize];
                    buf[*p] = v;
                    *p += 1;
                }
                Vals::Str(Cow::Owned(buf))
            }
            (Vals::Str(xs), Some(Vals::Lgl(cm))) => {
                let mut buf = vec![0usize; total_kept];
                for ((&v, &m), &g) in xs.iter().zip(cm.iter()).zip(gids) {
                    if m != 0 {
                        let p = &mut cur[g as usize];
                        buf[*p] = if m == NA_INT { na_str } else { v };
                        *p += 1;
                    }
                }
                Vals::Str(Cow::Owned(buf))
            }
            _ => unreachable!("condition verified logical"),
        };
        if let (Vals::Dbl(v), Node::Reduce(r, _)) = (&grouped, of) {
            let mut out = Vec::with_capacity(ng);
            for g in 0..ng {
                let sl = &v[offs[g]..offs[g + 1]];
                out.push(if *r == Red::Sum {
                    h.sum(sl)
                } else {
                    h.mean(sl)
                });
            }
            return Ok(Vals::Dbl(Cow::Owned(spread_by_gid(&out, groups))));
        }
        let mut ints = Vec::new();
        let mut dbls = Vec::new();
        let mut lgl = false;
        for g in 0..ng {
            let sl = lend(&grouped, Some(offs[g]..offs[g + 1]));
            match reduce_one(of, sl, h)? {
                Vals::Int(v) => ints.push(v[0]),
                Vals::Lgl(v) => {
                    lgl = true;
                    ints.push(v[0]);
                }
                Vals::Dbl(v) => dbls.push(v[0]),
                Vals::Str(_) => return Err(Decline("a reduction giving a string")),
            }
        }
        Ok(if ints.is_empty() {
            Vals::Dbl(Cow::Owned(spread_by_gid(&dbls, groups)))
        } else if lgl {
            Vals::Lgl(Cow::Owned(spread_by_gid(&ints, groups)))
        } else {
            Vals::Int(Cow::Owned(spread_by_gid(&ints, groups)))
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
