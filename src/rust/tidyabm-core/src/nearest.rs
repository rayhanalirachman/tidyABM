//! Nearest-candidate search for `abm_match(pair = "nearest")` on one or two
//! coordinates. Both searches return what the full scan returns, to the bit: the
//! candidate with the least `dx * dx (+ dy * dy)`, the first of ties in row order.

/// One coordinate: every row's value, and the length it wraps round, if it does.
#[derive(Clone, Copy)]
pub struct Axis<'a> {
    pub x: &'a [f64],
    pub wrap: Option<f64>,
}

impl Axis<'_> {
    #[inline(always)]
    fn gap(&self, a: f64, b: f64) -> f64 {
        let d = (a - b).abs();
        match self.wrap {
            Some(l) => d.min(l - d),
            None => d,
        }
    }
    /// Finite, and inside the space where it wraps: what the searches need.
    fn plain(&self, rows: &[usize]) -> bool {
        rows.iter().all(|&i| {
            self.x[i].is_finite() && self.wrap.map_or(true, |l| (0.0..=l).contains(&self.x[i]))
        })
    }
}

/// For each row of `subs`, its nearest other row of `cands` (ascending) and the
/// squared distance, `None` without one at a finite distance.
pub fn nearest(axes: &[Axis], subs: &[usize], cands: &[usize]) -> Vec<Option<(usize, f64)>> {
    // (an index pays from about a dozen candidates on)
    let index = cands.len() > 12 && axes.iter().all(|a| a.plain(subs) && a.plain(cands));
    let sq = |a: &Axis, s: usize, c: usize| {
        let d = a.gap(a.x[s], a.x[c]);
        d * d
    };
    match axes {
        [x] if index => on_line(x, subs, cands),
        [x, y] if index => on_plane(x, y, subs, cands),
        [x] => scan(subs, cands, |s, c| sq(x, s, c)),
        [x, y] => scan(subs, cands, |s, c| sq(x, s, c) + sq(y, s, c)),
        _ => scan(subs, cands, |s, c| {
            axes.iter().fold(0.0, |t, a| t + sq(a, s, c))
        }),
    }
}

fn scan(
    subs: &[usize],
    cands: &[usize],
    d2: impl Fn(usize, usize) -> f64,
) -> Vec<Option<(usize, f64)>> {
    subs.iter()
        .map(|&s| {
            let mut best = Best(usize::MAX, f64::INFINITY);
            for &c in cands.iter().filter(|&&c| c != s) {
                best.offer(c, d2(s, c));
            }
            best.get()
        })
        .collect()
}

/// Keeps the least distance, the first row of ties.
struct Best(usize, f64);

impl Best {
    #[inline(always)]
    fn offer(&mut self, c: usize, d: f64) {
        if d < self.1 || (d == self.1 && c < self.0) {
            *self = Best(c, d);
        }
    }
    fn get(self) -> Option<(usize, f64)> {
        (self.0 != usize::MAX && self.1.is_finite()).then_some((self.0, self.1))
    }
}

/// For each row of `subs`, the other row of `cands` with the least sum of `|d|` (or `d^2`
/// where flagged) over the columns, the first of ties, and that sum (its root if `root`).
/// `None` where a value or a sum is not finite: the search needs their order.
/// shortcut: walks outwards on the first column only, slow where that is nearly constant;
/// index both columns if a model needs it.
pub fn least_sum(
    terms: &[(&[f64], bool)],
    root: bool,
    subs: &[usize],
    cands: &[usize],
) -> Option<Vec<Option<(usize, f64)>>> {
    let finite = |rows: &[usize]| {
        rows.iter()
            .all(|&i| terms.iter().all(|(x, _)| x[i].is_finite()))
    };
    if !finite(subs) || !finite(cands) {
        return None;
    }
    let one = |&(x, sq): &(&[f64], bool), s: usize, c: usize| {
        let d = x[c] - x[s];
        if sq {
            d * d
        } else {
            d.abs()
        }
    };
    let end = |t: f64| if root { t.sqrt() } else { t };
    let (first, others) = terms.split_first()?;
    let x = first.0;
    let mut ord = cands.to_vec();
    ord.sort_unstable_by(|&a, &b| x[a].total_cmp(&x[b]));
    subs.iter()
        .map(|&s| {
            let mut best = Best(usize::MAX, f64::INFINITY);
            let mut hi = ord.partition_point(|&c| x[c] < x[s]);
            let mut lo = hi;
            let mut other = false;
            while lo > 0 || hi < ord.len() {
                let up = lo == 0 || (hi < ord.len() && x[ord[hi]] - x[s] <= x[s] - x[ord[lo - 1]]);
                let c = if up {
                    hi += 1;
                    ord[hi - 1]
                } else {
                    lo -= 1;
                    ord[lo]
                };
                let t = one(first, s, c);
                // (the other terms only add to it)
                if end(t) > best.1 {
                    break;
                }
                if c != s {
                    other = true;
                    best.offer(c, end(others.iter().fold(t, |t, o| t + one(o, s, c))));
                }
            }
            match best.get() {
                None if other => None,
                b => Some(b),
            }
        })
        .collect()
}

/// The distinct values in order, each with its first two rows (the second for a
/// chooser that is the first); from the chooser's place outwards both ways.
fn on_line(ax: &Axis, subs: &[usize], cands: &[usize]) -> Vec<Option<(usize, f64)>> {
    let mut ord = cands.to_vec();
    ord.sort_by(|&a, &b| ax.x[a].total_cmp(&ax.x[b]));
    let mut vals: Vec<(f64, usize, usize)> = Vec::with_capacity(ord.len());
    for c in ord {
        match vals.last_mut() {
            Some(v) if v.0 == ax.x[c] => {
                // (0 and -0 are one value in two runs: keep the two least rows)
                if c < v.1 {
                    (v.1, v.2) = (c, v.1);
                } else if c < v.2 {
                    v.2 = c;
                }
            }
            _ => vals.push((ax.x[c], c, usize::MAX)),
        }
    }
    let m = vals.len();
    subs.iter()
        .map(|&s| {
            let sx = ax.x[s];
            let at = vals.partition_point(|v| v.0 < sx);
            let mut best = Best(usize::MAX, f64::INFINITY);
            // false: past the best, nothing further out this way is nearer
            let mut look = |k: usize| {
                let (x, first, second) = vals[k];
                let c = if first == s { second } else { first };
                if c == usize::MAX {
                    return true;
                }
                let dx = ax.gap(sx, x);
                let d = dx * dx;
                best.offer(c, d);
                d <= best.1
            };
            if ax.wrap.is_some() {
                let _ = (0..m).all(|o| look((at + o) % m));
                let _ = (1..=m).all(|o| look((at + m - o) % m));
            } else {
                let _ = (at..m).all(&mut look);
                let _ = (0..at).rev().all(&mut look);
            }
            best.get()
        })
        .collect()
}

/// Cells along one axis over the candidates' range (or the whole axis if it wraps).
struct Cells {
    n: usize,
    from: f64,
    w: f64,
    wrap: bool,
}

impl Cells {
    fn of(&self, v: f64) -> usize {
        // (a `NaN` from a range of no width casts to 0)
        (((v - self.from) / self.w) as usize).min(self.n - 1)
    }
    /// The steps of at most `k` from cell `c` that lead to a cell, each cell once.
    #[inline(always)]
    fn steps(&self, c: usize, k: isize) -> std::ops::RangeInclusive<isize> {
        let (n, c) = (self.n as isize, c as isize);
        let (lo, hi) = if self.wrap {
            ((n - 1) / 2, n / 2)
        } else {
            (c, n - 1 - c)
        };
        -k.min(lo)..=k.min(hi)
    }
    #[inline(always)]
    fn at(&self, c: usize, o: isize) -> usize {
        (c as isize + o).rem_euclid(self.n as isize) as usize
    }
}

/// About two candidates a cell; cells ring by ring until no further one can be nearer.
fn on_plane(ax: &Axis, ay: &Axis, subs: &[usize], cands: &[usize]) -> Vec<Option<(usize, f64)>> {
    let range = |a: &Axis| match a.wrap {
        Some(l) => (0.0, l),
        None => cands
            .iter()
            .fold((f64::INFINITY, f64::NEG_INFINITY), |(lo, hi), &c| {
                (lo.min(a.x[c]), hi.max(a.x[c]))
            }),
    };
    let ((x0, x1), (y0, y1)) = (range(ax), range(ay));
    let (lx, ly) = (x1 - x0, y1 - y0);
    let per = 2.0 / cands.len() as f64;
    let side = (lx * ly * per).sqrt().max(lx.max(ly) * per);
    let cells = |from: f64, len: f64, wrap: bool| {
        let n = ((len / side) as usize).max(1);
        Cells {
            n,
            from,
            w: len / n as f64,
            wrap,
        }
    };
    let (gx, gy) = (
        cells(x0, lx, ax.wrap.is_some()),
        cells(y0, ly, ay.wrap.is_some()),
    );
    let cell = |i: usize| gx.of(ax.x[i]) + gy.of(ay.x[i]) * gx.n;
    let mut start = vec![0u32; gx.n * gy.n + 1];
    for &c in cands {
        start[cell(c) + 1] += 1;
    }
    for k in 1..start.len() {
        start[k] += start[k - 1];
    }
    let mut fill = start.clone();
    let mut items = vec![(0.0f64, 0.0f64, 0usize); cands.len()];
    for &c in cands {
        let f = &mut fill[cell(c)];
        items[*f as usize] = (ax.x[c], ay.x[c], c);
        *f += 1;
    }
    // the least gap to a cell one ring further out, a little less for rounding
    let step = gx.w.min(gy.w) * (1.0 - 1e-9);
    let rings = gx.n.max(gy.n) as isize;
    subs.iter()
        .map(|&s| {
            let (sx, sy) = (ax.x[s], ay.x[s]);
            let (cx, cy) = (gx.of(sx), gy.of(sy));
            let mut best = Best(usize::MAX, f64::INFINITY);
            for k in 0..rings {
                let near = (k - 1) as f64 * step;
                if k > 1 && best.1 < near * near {
                    break;
                }
                let mut look = |ox: isize, uy: usize| {
                    let b = gx.at(cx, ox) + uy * gx.n;
                    for &(x, y, c) in &items[start[b] as usize..start[b + 1] as usize] {
                        if c != s {
                            let (dx, dy) = (ax.gap(sx, x), ay.gap(sy, y));
                            best.offer(c, dx * dx + dy * dy);
                        }
                    }
                };
                // the ring: its first and last row of cells whole, the ends of the others
                let across = gx.steps(cx, k);
                for oy in gy.steps(cy, k) {
                    let uy = gy.at(cy, oy);
                    if oy.abs() == k {
                        across.clone().for_each(|ox| look(ox, uy));
                    } else {
                        [-k, k]
                            .into_iter()
                            .filter(|o| across.contains(o))
                            .for_each(|ox| look(ox, uy));
                    }
                }
            }
            best.get()
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn same_as_the_full_scan() {
        let mut u = 88172645463325252u64;
        let mut unif = || {
            u ^= u << 13;
            u ^= u >> 7;
            u ^= u << 17;
            (u >> 11) as f64 / (1u64 << 53) as f64
        };
        for case in 0..400 {
            let n = 2 + case % 90;
            // spread out, on a coarse lattice (ties), clustered, and all in one place
            let mut pts = |l: f64| -> Vec<f64> {
                (0..n)
                    .map(|_| match case % 4 {
                        0 => unif() * l,
                        1 => (unif() * 5.0).floor() * l / 5.0,
                        2 => l * 0.5 + (unif() - 0.5) * if unif() < 0.9 { 1e-3 } else { l * 0.9 },
                        _ => l * 0.25,
                    })
                    .collect()
            };
            let (x, y) = (pts(10.0), pts(3.0));
            let subs: Vec<usize> = (0..n).filter(|i| i % 3 != 0 || case % 5 == 0).collect();
            let cands: Vec<usize> = (0..n).filter(|i| i % 2 == 0 || case % 3 == 0).collect();
            for wrap in [[None, None], [Some(10.0), Some(3.0)], [Some(10.0), None]] {
                let a = [
                    Axis {
                        x: &x,
                        wrap: wrap[0],
                    },
                    Axis {
                        x: &y,
                        wrap: wrap[1],
                    },
                ];
                for d in 1..=2 {
                    let all = scan(&subs, &cands, |s, c| {
                        let g = |a: &Axis| a.gap(a.x[s], a.x[c]);
                        a[..d].iter().fold(0.0, |t, a| t + g(a) * g(a))
                    });
                    let got = if d == 1 {
                        on_line(&a[0], &subs, &cands)
                    } else {
                        on_plane(&a[0], &a[1], &subs, &cands)
                    };
                    assert_eq!(got, all, "case {case}, {d}-d, {wrap:?}");
                    assert_eq!(nearest(&a[..d], &subs, &cands), all);
                }
            }
        }
    }
}
