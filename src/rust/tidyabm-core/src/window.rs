//! Which rows a reduction over several stacked groups can skip: a column only some
//! groups have is `NA` in the others, so `sum(loan, na.rm = TRUE)` need only look at the
//! firms, and `sum(loan[.group == "firm"])` too. The skipped rows add nothing, so the
//! value is the one over all rows, bit for bit.

use crate::calls::Fun;
use crate::expr::{lend, Bin, Konst, Node, Red, Un, Vals};

/// A column of the stacked groups.
pub struct Col {
    /// the rows outside which it is missing
    pub rows: (usize, usize),
    /// its vector holds those rows only
    pub compact: bool,
    /// for `.group`: each group's name and rows
    pub runs: Vec<(usize, (usize, usize))>,
}

/// The stacked groups' columns, the first inputs of the program.
pub struct Windows {
    pub n: usize,
    pub cols: Vec<Col>,
}

type W = (usize, usize);

fn both(a: W, b: W) -> W {
    (a.0.max(b.0), a.1.min(b.1))
}

fn hull(a: W, b: W) -> W {
    match (a.0 < a.1, b.0 < b.1) {
        (true, true) => (a.0.min(b.0), a.1.max(b.1)),
        (true, false) => a,
        _ => b,
    }
}

impl Windows {
    /// Outside these rows `x` is `NA`.
    fn known(&self, x: &Node) -> W {
        let all = (0, self.n);
        match x {
            Node::Input(k) => self.cols.get(*k).map_or(all, |c| c.rows),
            Node::Cse(_, _, x) | Node::Cast(_, x) | Node::Abs(x) | Node::Libm(_, x) => {
                self.known(x)
            }
            Node::Unary(Un::Neg | Un::Not, x) => self.known(x),
            Node::Bin(Bin::And | Bin::Or, a, b) => hull(self.known(a), self.known(b)),
            Node::Bin(_, a, b) => both(self.known(a), self.known(b)),
            Node::IfElse(c, t, f) => both(self.known(c), hull(self.known(t), self.known(f))),
            Node::PMinMax(_, v) => v.iter().fold(all, |w, x| both(w, self.known(x))),
            Node::Between(x, ..) => self.known(x),
            _ => all,
        }
    }

    /// Outside these rows `c` is `FALSE`.
    fn not_false(&self, c: &Node) -> W {
        let all = (0, self.n);
        match c {
            Node::Cse(_, _, x) => self.not_false(x),
            Node::Unary(Un::Not, x) => {
                let mut inner = x.as_ref();
                while let Node::Cse(_, _, z) = inner {
                    inner = z.as_ref();
                }
                match inner {
                    Node::Unary(Un::IsNa | Un::IsNaN, v) => self.known(v),
                    _ => all,
                }
            }
            Node::Bin(Bin::And, a, b) => both(self.not_false(a), self.not_false(b)),
            Node::Bin(Bin::Or, a, b) => hull(self.not_false(a), self.not_false(b)),
            Node::Bin(Bin::Eq, a, b) => match (&**a, &**b) {
                (Node::Input(k), Node::Const(Konst::Str(s)))
                | (Node::Const(Konst::Str(s)), Node::Input(k)) => self
                    .cols
                    .get(*k)
                    .and_then(|c| c.runs.iter().find(|r| r.0 == *s))
                    .map_or(all, |r| r.1),
                _ => all,
            },
            _ => all,
        }
    }

    /// Whether `x` has a value per row (`Some(false)`: one value), worked out row by row
    /// without a warning; `None` for anything else.
    fn per_row(&self, x: &Node, ins: &[Vals]) -> Option<bool> {
        let of = |v: &[&Node]| {
            v.iter()
                .try_fold(false, |any, x| Some(any | self.per_row(x, ins)?))
        };
        match x {
            Node::Const(_) => Some(false),
            Node::Input(k) if *k < self.cols.len() => Some(true),
            Node::Input(k) => (ins.get(*k)?.len() == 1).then_some(false),
            Node::Cse(_, _, x) | Node::Abs(x) | Node::Unary(_, x) | Node::Cast(false, x) => {
                of(&[x])
            }
            Node::Bin(_, a, b) => of(&[a, b]),
            // the condition decides the length
            Node::IfElse(a, b, c) | Node::Between(a, b, c) => {
                of(&[b, c])?;
                of(&[a])
            }
            Node::PMinMax(_, v) | Node::Coalesce(v) => of(&v.iter().collect::<Vec<_>>()),
            _ => None,
        }
    }

    /// The rows that count in a reduction of `x`, if not all do.
    pub fn of_arg(&self, x: &Node, na_rm: bool, sum: bool, ins: &[Vals]) -> Option<W> {
        let inner = |x: &Node| self.per_row(x, ins) == Some(true);
        let w = match x {
            Node::Index(v, c) => {
                if !is_logical_cmp(c) || !inner(v) || !inner(c) {
                    return None;
                }
                let w = self.not_false(c);
                if na_rm {
                    both(w, both(self.known(v), self.known(c)))
                } else {
                    w
                }
            }
            _ => {
                if let Some((c, kv)) = self.same_indexed(x, ins) {
                    let w = self.not_false(c);
                    if na_rm {
                        both(w, both(kv, self.known(c)))
                    } else {
                        w
                    }
                } else if !inner(x) {
                    return None;
                } else {
                    let w = if sum { self.not_false(x) } else { (0, self.n) };
                    if na_rm {
                        both(w, self.known(x))
                    } else {
                        w
                    }
                }
            }
        };
        (w.0 < w.1 && w.1 - w.0 < self.n).then_some(w)
    }

    /// Elementwise tree over one or more `v_i[c]` leaves sharing the exact same logical
    /// filter `c` (plus optional scalar constants/inputs), e.g. `lossg[.group == "firm"] - seize[.group == "firm"]`.
    fn same_indexed<'a>(&self, x: &'a Node, ins: &[Vals]) -> Option<(&'a Node, W)> {
        fn merge_cond<'a>(
            a: Option<(&'a Node, W)>,
            b: Option<(&'a Node, W)>,
            all: W,
        ) -> Option<Option<(&'a Node, W)>> {
            match (a, b) {
                (None, None) => Some(None),
                (Some(p), None) | (None, Some(p)) => Some(Some((p.0, both(p.1, all)))),
                (Some((c1, w1)), Some((c2, w2))) => {
                    same_cond_ast(c1, c2).then_some(Some((c1, both(w1, w2))))
                }
            }
        }
        fn walk<'a>(w: &Windows, x: &'a Node, ins: &[Vals]) -> Option<Option<(&'a Node, W)>> {
            match x {
                Node::Cse(_, _, inner) => walk(w, inner, ins),
                Node::Const(_) => Some(None),
                Node::Input(k) if *k >= w.cols.len() && ins.get(*k)?.len() == 1 => Some(None),
                Node::Index(v, c) => {
                    if !is_logical_cmp(c)
                        || w.per_row(v, ins) != Some(true)
                        || w.per_row(c, ins) != Some(true)
                    {
                        return None;
                    }
                    Some(Some((c.as_ref(), w.known(v))))
                }
                Node::Abs(a) | Node::Unary(_, a) | Node::Cast(false, a) => walk(w, a, ins),
                Node::Bin(_, a, b) => {
                    let ra = walk(w, a, ins)?;
                    let rb = walk(w, b, ins)?;
                    merge_cond(ra, rb, (0, w.n))
                }
                _ => None,
            }
        }
        walk(self, x, ins).flatten()
    }

    /// The reduction `x` makes of one argument: the argument, `na.rm`, and whether it
    /// is a sum.
    fn arg(x: &Node) -> Option<(&Node, bool, bool)> {
        match x {
            Node::Reduce(r, x) => Some((x, false, *r == Red::Sum)),
            Node::ReduceNaRm(r, x) => Some((x, true, *r == Red::Sum)),
            Node::Extreme(_, na_rm, v) if v.len() == 1 => Some((&v[0], *na_rm, false)),
            Node::AnyAll(any, na_rm, x) => Some((x, *na_rm, *any)),
            Node::Fun(Fun::Median(na_rm) | Fun::Var(na_rm) | Fun::Sd(na_rm), v) if v.len() == 1 => {
                Some((&v[0], *na_rm, false))
            }
            Node::Fun(Fun::Quantile(na_rm), v) if v.len() == 2 => Some((&v[0], *na_rm, false)),
            _ => None,
        }
    }

    /// The rows of the inputs that count in the reduction `node`, and how many.
    pub fn narrow<'b>(&self, node: &Node, ins: &'b [Vals]) -> Option<(Vec<Vals<'b>>, usize)> {
        let (x, na_rm, sum) = Self::arg(node)?;
        let (lo, hi) = self.of_arg(x, na_rm, sum, ins)?;
        let sub = ins.iter().enumerate().map(|(k, v)| match self.cols.get(k) {
            // a column the argument does not read may hold other rows
            Some(c) if c.compact && (lo < c.rows.0 || hi > c.rows.1) => lend(v, Some(0..0)),
            Some(c) if c.compact => lend(v, Some(lo - c.rows.0..hi - c.rows.0)),
            Some(_) => lend(v, Some(lo..hi)),
            None => lend(v, None),
        });
        Some((sub.collect(), hi - lo))
    }

    /// Marks in `full` the columns `node` reads outside the rows they are known in.
    pub fn mark_full(&self, node: &Node, ins: &[Vals], full: &mut [bool]) {
        if let Some(w) = Self::arg(node).and_then(|(x, na_rm, sum)| self.of_arg(x, na_rm, sum, ins))
        {
            let x = Self::arg(node).expect("a reduction").0;
            self.mark(x, Some(w), ins, full);
            return;
        }
        self.mark(node, None, ins, full);
    }

    /// Accumulates in `used[k]` the row hull `(lo, hi)` over which column `k` is actually read.
    pub fn mark_used(&self, node: &Node, ins: &[Vals], used: &mut [Option<W>]) {
        if let Some(w) = Self::arg(node).and_then(|(x, na_rm, sum)| self.of_arg(x, na_rm, sum, ins))
        {
            let x = Self::arg(node).expect("a reduction").0;
            self.mark_used_in(x, Some(w), ins, used);
            return;
        }
        self.mark_used_in(node, None, ins, used);
    }

    fn mark_used_in(&self, node: &Node, w: Option<W>, ins: &[Vals], used: &mut [Option<W>]) {
        if let Node::Input(k) = node {
            if *k < self.cols.len() {
                let span = w.unwrap_or((0, self.n));
                used[*k] = Some(match used[*k] {
                    Some(prev) => hull(prev, span),
                    None => span,
                });
            }
            return;
        }
        node.each_child(&mut |x| match w {
            Some(_) => self.mark_used_in(x, w, ins, used),
            None => self.mark_used(x, ins, used),
        });
    }

    fn mark(&self, node: &Node, w: Option<W>, ins: &[Vals], full: &mut [bool]) {
        if let Node::Input(k) = node {
            if let Some(c) = self.cols.get(*k) {
                full[*k] |= !w.is_some_and(|w| w.0 >= c.rows.0 && w.1 <= c.rows.1);
            }
            return;
        }
        node.each_child(&mut |x| match w {
            Some(_) => self.mark(x, w, ins, full),
            None => self.mark_full(x, ins, full),
        });
    }
}

fn is_logical_cmp(mut c: &Node) -> bool {
    while let Node::Cse(_, _, inner) = c {
        c = inner;
    }
    matches!(c, Node::Bin(op, ..) if !matches!(op, Bin::Add | Bin::Sub | Bin::Mul | Bin::Div))
}

fn same_cond_ast(mut a: &Node, mut b: &Node) -> bool {
    while let Node::Cse(_, _, inner) = a {
        a = inner;
    }
    while let Node::Cse(_, _, inner) = b {
        b = inner;
    }
    match (a, b) {
        (Node::Input(x), Node::Input(y)) => x == y,
        (Node::Const(x), Node::Const(y)) => match (x, y) {
            (Konst::Lgl(p), Konst::Lgl(q)) | (Konst::Int(p), Konst::Int(q)) => p == q,
            (Konst::Dbl(p), Konst::Dbl(q)) => p.to_bits() == q.to_bits(),
            (Konst::Str(p), Konst::Str(q)) => p == q,
            _ => false,
        },
        (Node::Unary(ox, x), Node::Unary(oy, y)) => ox == oy && same_cond_ast(x, y),
        (Node::Bin(ox, a1, a2), Node::Bin(oy, b1, b2)) => {
            ox == oy && same_cond_ast(a1, b1) && same_cond_ast(a2, b2)
        }
        _ => false,
    }
}
