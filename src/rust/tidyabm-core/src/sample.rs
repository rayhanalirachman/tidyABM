//! Sampling algorithms on top of R's own generator: this module decides which draws to
//! make and how to turn them into indices, so it is testable without R (dev/adr/0002).

use std::collections::HashSet;

/// R's integer and logical NA (`NA_integer_`, `NA`): the most negative `i32`.
pub const NA_INT: i32 = i32::MIN;

/// Rows per call of [`Gated::decide`] at most (a power of two).
const GATE: usize = 1024;

/// The test `u <op> p` of a gated draw: true where `u < p` if `lt`, `u == p` if `eq`,
/// `u > p` if `gt`; with `exp`, `p` is `exp()` of what is given.
#[derive(Clone, Copy)]
pub struct DrawTest {
    pub lt: bool,
    pub eq: bool,
    pub gt: bool,
    pub exp: bool,
}

/// The buffers of a gated conditional update over one chunk of rows.
pub struct Gated {
    /// the rows that drew, in order
    rows: Vec<u32>,
    /// per row: 0 unchanged, `NA_INT` to `NA`, else to the new value
    dec: [i32; GATE],
    u: [f64; GATE],
    p: [f64; GATE],
    on: [bool; GATE],
    acc: [i32; GATE],
    /// known values of `exp()`: argument bits and result (`exp(0) = 1` everywhere at first)
    exps: [(u64, f64); 64],
    /// chunks left without looking `exps` up, after one with mostly new arguments
    skip: u32,
}

impl Default for Gated {
    fn default() -> Self {
        Gated {
            rows: Vec::new(),
            dec: [0; GATE],
            u: [0.0; GATE],
            p: [0.0; GATE],
            on: [false; GATE],
            acc: [0; GATE],
            exps: [(0, 1.0); 64],
            skip: 0,
        }
    }
}

// Each pass is a loop of its own without a branch on the data, which is random.
impl Gated {
    /// Decide `gate & (auto | u <op> thresh)` per row, with one draw `u` for each row whose
    /// gate is not `FALSE` and whose `auto` is not `TRUE`, in row order (`thresh`: per
    /// row, or one value). Gives the
    /// decisions per row, and the rows that drew: without `auto` only those are decided.
    pub fn decide(
        &mut self,
        gate: &[i32],
        auto: Option<&[i32]>,
        thresh: &[f64],
        t: DrawTest,
        mut draw: impl FnMut(&mut [f64]),
    ) -> (&[i32], &[u32]) {
        let n = gate.len();
        assert!(n <= GATE);
        match auto {
            Some(a) => {
                self.dec[..n].copy_from_slice(gate);
                to_draw(gate.iter().zip(a), &mut self.on, |(&g, &a)| {
                    (g != 0) & (a != 1)
                });
            }
            None => to_draw(gate.iter(), &mut self.on, |&g| g != 0),
        }
        true_positions(&self.on[..n], &mut self.rows, |i| i as u32);
        let k = self.rows.len();
        draw(&mut self.u[..k]);
        match thresh {
            &[x] => self.p[..k].fill(if t.exp { x.exp() } else { x }),
            x => {
                take_into(x, &self.rows, &mut self.p);
                if t.exp {
                    self.exp_p(k);
                }
            }
        }
        test_draws(&self.u[..k], &self.p, t, &mut self.acc);
        let acc = &self.acc[..k];
        if has_na(gate) || auto.is_some_and(has_na) {
            for (&i, &c) in self.rows.iter().zip(acc) {
                let i = i as usize;
                let to_na = match c {
                    0 => auto.is_some_and(|a| a[i] == NA_INT),
                    _ => gate[i] == NA_INT,
                };
                self.dec[i] = if to_na { NA_INT } else { c };
            }
        } else {
            scatter(&self.rows, acc, &mut self.dec);
        }
        (&self.dec[..n], &self.rows)
    }

    /// `exp()` of the first `k` values of `p`.
    #[inline(never)]
    fn exp_p(&mut self, k: usize) {
        if self.skip > 0 {
            self.skip -= 1;
            self.p[..k].iter_mut().for_each(|p| *p = p.exp());
            return;
        }
        let mut new = 0;
        for p in &mut self.p[..k] {
            let b = p.to_bits();
            let e = &mut self.exps[(b.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> 58) as usize];
            if e.0 != b {
                *e = (b, p.exp());
                new += 1;
            }
            *p = e.1;
        }
        if 2 * new > k {
            self.skip = 32;
        }
    }
}

#[inline(never)]
fn to_draw<R>(rows: impl Iterator<Item = R>, on: &mut [bool; GATE], f: impl Fn(R) -> bool) {
    for (o, r) in on.iter_mut().zip(rows) {
        *o = f(r);
    }
}

/// The set bits of each byte value, in order.
static BITS: [[u8; 8]; 256] = {
    let mut t = [[0; 8]; 256];
    let mut b = 0;
    while b < 256 {
        let (mut j, mut k) = (0, 0);
        while j < 8 {
            if b >> j & 1 == 1 {
                t[b][k] = j as u8;
                k += 1;
            }
            j += 1;
        }
        b += 1;
    }
    t
};

/// `f(i)` for each true `m[i]`, in order, as all of `out`: eight rows at a time from a
/// table, without a branch on `m`.
#[inline(never)]
pub fn true_positions<T: Copy>(m: &[bool], out: &mut Vec<T>, f: impl Fn(usize) -> T) {
    // eight are written whatever the byte holds
    let count = m.iter().map(|&b| u32::from(b)).sum::<u32>() as usize;
    out.resize(count + 8, f(0));
    // eight false rows are skipped only where that is the rule (else a mispredicted branch)
    let sparse = count < m.len() / 32;
    let mut k = 0;
    let eights = m.chunks_exact(8);
    let tail = m.len() - eights.remainder().len();
    for (w, c) in eights.enumerate() {
        let x = u64::from_le_bytes(std::array::from_fn(|j| u8::from(c[j])));
        if sparse && x == 0 {
            continue;
        }
        // the eight 0/1 bytes as the bits of the top byte
        let set = &BITS[(x.wrapping_mul(0x0102_0408_1020_4080) >> 56) as usize];
        let at: [T; 8] = std::array::from_fn(|j| f(8 * w + usize::from(set[j])));
        out[k..k + 8].copy_from_slice(&at);
        // and their sum
        k += (x.wrapping_mul(0x0101_0101_0101_0101) >> 56) as usize;
    }
    for (i, &b) in m.iter().enumerate().skip(tail) {
        out[k] = f(i);
        k += usize::from(b);
    }
    out.truncate(k);
}

/// Whether a logical vector may hold an `NA` (it is the only negative value).
fn has_na(x: &[i32]) -> bool {
    x.iter().fold(0, |a, &v| a | v) < 0
}

#[inline(never)]
fn take_into(x: &[f64], rows: &[u32], out: &mut [f64]) {
    for (o, &i) in out.iter_mut().zip(rows) {
        *o = x[i as usize];
    }
}

/// The test per draw: 1, 0, or `NA_INT` for a `NaN` threshold.
#[inline(never)]
fn test_draws(u: &[f64], p: &[f64], t: DrawTest, acc: &mut [i32]) {
    for ((a, &u), &p) in acc.iter_mut().zip(u).zip(p) {
        let hit = ((u < p) & t.lt) | ((u == p) & t.eq) | ((u > p) & t.gt);
        *a = (i32::from(p.is_nan()) << 31) | i32::from(hit);
    }
}

#[inline(never)]
fn scatter(rows: &[u32], x: &[i32], out: &mut [i32; GATE]) {
    for (&i, &x) in rows.iter().zip(x) {
        out[i as usize % GATE] = x;
    }
}

/// A source of R's uniform draws. The bridge crate implements it with R's generator;
/// tests use scripted sources.
pub trait RDraws {
    /// One uniform draw in (0, 1), R's `unif_rand()`.
    fn unif(&mut self) -> f64;
    /// One index draw in `0..dn` (as a double), R's `R_unif_index(dn)`.
    fn unif_index(&mut self, dn: f64) -> f64;
    /// Reverse-sort `a` descending, permuting `ib` alongside (matches R's `Rf_revsort`).
    fn revsort(&mut self, a: &mut [f64], ib: &mut [i32]) {
        let mut pairs: Vec<(f64, i32)> = a.iter().copied().zip(ib.iter().copied()).collect();
        pairs.sort_by(|x, y| y.0.total_cmp(&x.0));
        for (i, (v, idx)) in pairs.into_iter().enumerate() {
            a[i] = v;
            ib[i] = idx;
        }
    }
    /// Sum of finite non-negative doubles (bridge uses R's platform `long double` sum).
    fn sum_f64(&self, x: &[f64]) -> f64 {
        x.iter().sum()
    }
}

/// `sample(x)` in place: draws over the values still left, as `sample_int` without
/// replacement (the last draw, over one value, is made too).
pub fn shuffle_in_place<D: RDraws>(r: &mut D, x: &mut [i32]) {
    for k in (1..=x.len()).rev() {
        let j = r.unif_index(k as f64) as usize;
        x.swap(j, k - 1);
    }
    x.reverse();
}

/// `sample.int(n, size, replace)`: `size` 1-based indices into `1..=n`.
///
/// * with replacement: one index draw over `n` per value;
/// * without replacement, for `n > 1e7` and `size <= n / 2` (the condition under
///   which `sample.int()` documents its hash version, `useHash`): draw over `n` and
///   draw again whenever the value was already taken;
/// * otherwise: draw over the values still left, take that value and move the last
///   remaining value into its slot (a partial Fisher-Yates selection).
///
/// Errors (before any draw) when `size > n` without replacement, or when values are
/// asked from an empty population.
pub fn sample_int(
    src: &mut impl RDraws,
    n: usize,
    size: usize,
    replace: bool,
) -> Result<Vec<i32>, String> {
    check_sample(n, size, replace)?;
    let dn = n as f64;
    // (one value is the same draw either way: no need to list the population)
    if replace || size < 2 {
        return Ok((0..size).map(|_| src.unif_index(dn) as i32 + 1).collect());
    }
    if dn > 1e7 && size as f64 <= dn / 2.0 {
        let mut seen = HashSet::with_capacity(size);
        let mut out = Vec::with_capacity(size);
        while out.len() < size {
            let v = src.unif_index(dn) as i32 + 1;
            if seen.insert(v) {
                out.push(v);
            }
        }
        return Ok(out);
    }
    let mut out = Vec::with_capacity(size);
    // a few of many: only the slots that no longer hold their own number are kept
    if size <= 16 && n >= 4 * size {
        let mut moved: Vec<(usize, i32)> = Vec::with_capacity(size);
        for left in (n - size + 1..=n).rev() {
            let at = |m: &[(usize, i32)], j: usize| {
                m.iter()
                    .rev()
                    .find(|e| e.0 == j)
                    .map_or(j as i32 + 1, |e| e.1)
            };
            let j = src.unif_index(left as f64) as usize;
            out.push(at(&moved, j));
            moved.push((j, at(&moved, left - 1)));
        }
        return Ok(out);
    }
    let mut left: Vec<i32> = (1..=n as i32).collect();
    for _ in 0..size {
        let j = src.unif_index(left.len() as f64) as usize;
        out.push(left.swap_remove(j));
    }
    Ok(out)
}

/// The argument checks of [`sample_int`], callable before any RNG state is loaded.
pub fn check_sample(n: usize, size: usize, replace: bool) -> Result<(), String> {
    if n > i32::MAX as usize {
        return Err("`n` is larger than the largest integer".into());
    }
    if size > 0 && n == 0 {
        return Err("cannot sample from an empty population".into());
    }
    if !replace && size > n {
        return Err("cannot take a sample larger than the population without replacement".into());
    }
    Ok(())
}

/// One weighted draw for each of many choosers from the same candidates, nobody
/// drawing itself: what scanning the candidates in descending weight gives, found in
/// the running sums of the weights.
pub struct SharedWeights {
    /// The positive weights, descending, with their rows.
    ord: Vec<(f64, usize)>,
    cum: Vec<f64>,
    /// Each row's place in `ord`.
    place: Vec<u32>,
}

impl SharedWeights {
    /// `None` for tied weights (unless `allow_ties`, which keeps row order) or a sum that overflows.
    pub fn new(cands: &[usize], ws: &[f64], allow_ties: bool) -> Option<Self> {
        let mut ord: Vec<(f64, usize)> = cands
            .iter()
            .map(|&c| (ws[c], c))
            .filter(|p| p.0 > 0.0)
            .collect();
        ord.sort_by(|a, b| b.0.total_cmp(&a.0));
        if !allow_ties && ord.windows(2).any(|p| p[0].0 == p[1].0) {
            return None;
        }
        let mut sum = 0.0;
        let cum: Vec<f64> = ord
            .iter()
            .map(|p| {
                sum += p.0;
                sum
            })
            .collect();
        let mut place = vec![u32::MAX; ws.len()];
        for (k, p) in ord.iter().enumerate() {
            place[p.1] = k as u32;
        }
        sum.is_finite().then_some(Self { ord, cum, place })
    }

    /// Can row `me` draw anybody?
    pub fn any(&self, me: usize) -> bool {
        self.ord.len() > usize::from(self.place[me] != u32::MAX)
    }

    /// The row that the uniform `u` gives row `me`; `None` so near the edge between two
    /// that rounding decides, and the scan has to.
    pub fn pick(&self, me: usize, u: f64) -> Option<usize> {
        let m = self.ord.len();
        let sum = *self.cum.last()?;
        let q = (self.place[me] as usize).min(m);
        let own = if q < m { self.ord[q].0 } else { 0.0 };
        let target = u * (sum - own);
        let mut k = self.cum[..q].partition_point(|&c| c < target);
        if k == q {
            k = (q + 1).min(m);
            k += self.cum[k..].partition_point(|&c| c - own < target);
        }
        let upto = |k: usize| self.cum[k] - if k > q { own } else { 0.0 };
        let before = if k == q + 1 {
            q.checked_sub(1)
        } else {
            k.checked_sub(1)
        };
        let tol = 8.0 * m as f64 * f64::EPSILON * sum;
        (k < m && upto(k) - target > tol && before.map_or(true, |b| target - upto(b) > tol))
            .then(|| self.ord[k].1)
    }
}

/// Argument checks for weighted [`sample_int_prob`], returning the positive weight sum
/// (accumulated via `sum_fn`) before any draw is made.
pub fn check_sample_prob(
    n: usize,
    size: usize,
    replace: bool,
    prob: &[f64],
    sum_fn: impl FnOnce(&[f64]) -> f64,
) -> Result<f64, String> {
    if n > i32::MAX as usize {
        return Err("`n` is larger than the largest integer".into());
    }
    if prob.len() != n {
        return Err("incorrect number of probabilities".into());
    }
    if !replace && size > n {
        return Err("cannot take a sample larger than the population without replacement".into());
    }
    let mut n_pos = 0usize;
    for &p in prob {
        if !p.is_finite() {
            return Err("NA in probability vector".into());
        }
        if p < 0.0 {
            return Err("negative probability".into());
        }
        if p > 0.0 {
            n_pos += 1;
        }
    }
    let sum = sum_fn(prob);
    if n_pos == 0 || !sum.is_finite() || sum <= 0.0 {
        return Err("too few positive probabilities".into());
    }
    if !replace && size > n_pos {
        return Err("too few positive probabilities".into());
    }
    Ok(sum)
}

/// Weighted `sample.int(n, size, replace, prob)`: `size` 1-based indices into `1..=n`.
///
/// Follows the textbook algorithms verified differentially against R:
/// * `replace = true` and more than 200 reasonably probable items (`p_norm * n > 0.1`):
///   Walker's alias method (Walker 1977; Kronmal & Peterson 1979 / Ripley 1987);
/// * `replace = true` otherwise: descending sort (`revsort`) + cumulative scan;
/// * `replace = false`: descending sort (`revsort`) + sequential mass-removal scan.
pub fn sample_int_prob(
    src: &mut impl RDraws,
    n: usize,
    size: usize,
    replace: bool,
    prob: &[f64],
) -> Result<Vec<i32>, String> {
    let sum = check_sample_prob(n, size, replace, prob, |x| src.sum_f64(x))?;
    if size == 0 {
        return Ok(Vec::new());
    }
    let mut p: Vec<f64> = prob.iter().map(|&v| v / sum).collect();
    if replace {
        let dn = n as f64;
        let n_rp = p.iter().filter(|&&v| v * dn > 0.1).count();
        if n_rp > 200 {
            // Walker's alias table: short = FIFO queue, long = LIFO stack
            let mut q: Vec<f64> = p.iter().map(|&v| v * dn).collect();
            let mut alias: Vec<usize> = (0..n).collect();
            let mut short: Vec<usize> = Vec::with_capacity(n);
            let mut long: Vec<usize> = Vec::with_capacity(n);
            for (i, &qi) in q.iter().enumerate() {
                if qi < 1.0 {
                    short.push(i);
                } else {
                    long.push(i);
                }
            }
            let mut sh = 0usize;
            while sh < short.len() && !long.is_empty() {
                let j = short[sh];
                sh += 1;
                let k = *long.last().unwrap();
                alias[j] = k;
                q[k] -= 1.0 - q[j];
                if q[k] < 1.0 {
                    long.pop();
                    short.push(k);
                }
            }
            let mut out = Vec::with_capacity(size);
            for _ in 0..size {
                let k = src.unif_index(dn) as usize;
                let u = src.unif();
                out.push((if u < q[k] { k } else { alias[k] }) as i32 + 1);
            }
            return Ok(out);
        }
        let mut perm: Vec<i32> = (1..=n as i32).collect();
        src.revsort(&mut p, &mut perm);
        for i in 1..n {
            p[i] += p[i - 1];
        }
        let mut out = Vec::with_capacity(size);
        for _ in 0..size {
            let r = src.unif();
            let mut j = 0;
            while j < n - 1 && r > p[j] {
                j += 1;
            }
            out.push(perm[j]);
        }
        return Ok(out);
    }
    let mut perm: Vec<i32> = (1..=n as i32).collect();
    src.revsort(&mut p, &mut perm);
    let mut totalmass = 1.0f64;
    let mut n_cur = n;
    let mut out = Vec::with_capacity(size);
    for _ in 0..size {
        let r = totalmass * src.unif();
        let mut mass = 0.0f64;
        let mut j = 0;
        while j < n_cur - 1 {
            mass += p[j];
            if r <= mass {
                break;
            }
            j += 1;
        }
        out.push(perm[j]);
        totalmass -= p[j];
        if j + 1 < n_cur {
            p.copy_within(j + 1..n_cur, j);
            perm.copy_within(j + 1..n_cur, j);
        }
        n_cur -= 1;
    }
    Ok(out)
}

/// `runif(n) < p` as an R logical vector: `p` has length 1 or `n`; a `NaN` (or NA)
/// probability gives NA. One uniform draw per value, NA or not, as R draws all `n`
/// uniforms before comparing.
pub fn bernoulli(src: &mut impl RDraws, n: usize, p: &[f64]) -> Result<Vec<i32>, String> {
    if p.len() != 1 && p.len() != n {
        return Err(format!("`p` must have length 1 or {n}, not {}", p.len()));
    }
    Ok((0..n)
        .map(|i| {
            let u = src.unif();
            let pi = p[if p.len() == 1 { 0 } else { i }];
            if pi.is_nan() {
                NA_INT
            } else {
                (u < pi) as i32
            }
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn true_positions_are_the_true_rows() {
        let mut g = crate::xoshiro::Xoshiro::seeded(5, 6);
        let mut out = vec![7usize; 3];
        for n in [0, 1, 7, 8, 9, 64, 100, 1024] {
            for p in [0.0, 0.01, 0.3, 0.9, 1.0] {
                let m: Vec<bool> = (0..n).map(|_| g.unif() < p).collect();
                true_positions(&m, &mut out, |i| i);
                let want: Vec<usize> = (0..n).filter(|&i| m[i]).collect();
                assert_eq!(out, want, "{n} rows, {p}");
            }
        }
    }

    /// Row by row: `gate & (auto | u <op> p)` in R's three-valued logic, one draw for a
    /// row whose gate is not `FALSE` and whose `auto` is not `TRUE`.
    #[test]
    fn gated_decisions_match_the_rowwise_rule() {
        let mut g = crate::xoshiro::Xoshiro::seeded(1, 2);
        let mut gated = Gated::default();
        for round in 0..600usize {
            let n = [0, 1, 5, 64, 777, GATE][round % 6];
            // rounds without any NA too
            let na = if round % 4 < 2 { 0.0 } else { 0.1 };
            let mut lgl = |p: f64| match g.unif() {
                u if u < na => NA_INT,
                u => i32::from(u < p),
            };
            let gate: Vec<i32> = (0..n).map(|_| lgl(0.6)).collect();
            let auto: Vec<i32> = (0..n).map(|_| lgl(0.3)).collect();
            let auto = (round % 2 == 0).then_some(&auto[..]);
            // a few repeated arguments of `exp()`, or all different
            let thresh: Vec<f64> = (0..if round % 5 == 0 { 1 } else { n })
                .map(|i| match g.unif() {
                    u if u < na => f64::NAN,
                    _ if round % 3 == 0 => -((i % 4) as f64) / 2.27,
                    u => -u,
                })
                .collect();
            let exp = round % 7 != 0;
            let (lt, eq) = (round % 8 < 4, round % 3 == 0);
            let t = DrawTest {
                lt,
                eq,
                gt: !lt,
                exp,
            };
            let mut u = Vec::new();
            let (dec, drew) = gated.decide(&gate, auto, &thresh, t, |out| {
                g.fill_unif(out);
                u.extend_from_slice(out);
            });
            let mut d = 0;
            for i in 0..n {
                let a = auto.map_or(0, |a| a[i]);
                let mut acc = 1;
                if gate[i] == 0 {
                    assert!(!drew.contains(&(i as u32)));
                    assert!(auto.is_none() || dec[i] == 0);
                    continue;
                }
                if a != 1 {
                    assert_eq!(drew[d] as usize, i);
                    let p = if thresh.len() == 1 {
                        thresh[0]
                    } else {
                        thresh[i]
                    };
                    let p = if exp { p.exp() } else { p };
                    let hit = if lt { u[d] < p } else { u[d] > p } || (eq && u[d] == p);
                    d += 1;
                    acc = match () {
                        _ if hit => 1,
                        _ if p.is_nan() || a == NA_INT => NA_INT,
                        _ => 0,
                    };
                }
                let want = if acc != 0 && gate[i] == NA_INT {
                    NA_INT
                } else {
                    acc
                };
                assert_eq!(dec[i], want, "round {round}, row {i}");
            }
            assert_eq!(d, drew.len());
        }
    }

    /// Plays back index draws as fractions of `dn` and uniforms from a list.
    struct Scripted {
        fracs: Vec<f64>,
        at: usize,
        calls: Vec<f64>,
    }

    impl Scripted {
        fn new(fracs: &[f64]) -> Self {
            Scripted {
                fracs: fracs.to_vec(),
                at: 0,
                calls: vec![],
            }
        }
        fn next(&mut self) -> f64 {
            let f = self.fracs[self.at % self.fracs.len()];
            self.at += 1;
            f
        }
    }

    impl RDraws for Scripted {
        fn unif(&mut self) -> f64 {
            self.next()
        }
        fn unif_index(&mut self, dn: f64) -> f64 {
            self.calls.push(dn);
            (self.next() * dn).floor()
        }
    }

    #[test]
    fn shuffle_in_place_matches_swap_remove() {
        for n in 0..12usize {
            let mut a = Scripted::new(&[0.1, 0.8, 0.45, 0.99, 0.0, 0.6]);
            let mut b = Scripted::new(&[0.1, 0.8, 0.45, 0.99, 0.0, 0.6]);
            let mut x: Vec<i32> = (1..=n as i32).collect();
            let mut want = vec![];
            let mut y = x.clone();
            while !y.is_empty() {
                let j = a.unif_index(y.len() as f64) as usize;
                want.push(y.swap_remove(j));
            }
            shuffle_in_place(&mut b, &mut x);
            assert_eq!(x, want);
            assert_eq!(a.calls, b.calls);
        }
    }

    #[test]
    fn with_replacement_draws_over_n_each_time() {
        let mut s = Scripted::new(&[0.0, 0.999, 0.5]);
        assert_eq!(sample_int(&mut s, 4, 5, true).unwrap(), vec![1, 4, 3, 1, 4]);
        assert_eq!(s.calls, vec![4.0; 5]);
    }

    #[test]
    fn without_replacement_moves_the_last_value_into_the_gap() {
        // always the first slot: 1, then the value moved there from the end, ...
        let mut s = Scripted::new(&[0.0]);
        assert_eq!(
            sample_int(&mut s, 5, 5, false).unwrap(),
            vec![1, 5, 4, 3, 2]
        );
        assert_eq!(s.calls, vec![5.0, 4.0, 3.0, 2.0, 1.0]);
        // always the last slot: n, n-1, ...
        let mut s = Scripted::new(&[0.9999]);
        assert_eq!(sample_int(&mut s, 4, 3, false).unwrap(), vec![4, 3, 2]);
    }

    #[test]
    fn without_replacement_is_a_permutation() {
        let mut s = Scripted::new(&[0.3, 0.7, 0.1, 0.9, 0.5]);
        let mut v = sample_int(&mut s, 50, 50, false).unwrap();
        v.sort_unstable();
        assert_eq!(v, (1..=50).collect::<Vec<_>>());
    }

    #[test]
    fn large_n_redraws_duplicates_over_the_whole_range() {
        // the same fraction twice gives the same value, which is drawn again
        let mut s = Scripted::new(&[0.25, 0.25, 0.5]);
        let n = i32::MAX as usize;
        let v = sample_int(&mut s, n, 2, false).unwrap();
        assert_eq!(v.len(), 2);
        assert_ne!(v[0], v[1]);
        assert_eq!(s.calls, vec![n as f64; 3]);
    }

    #[test]
    fn errors_come_before_any_draw() {
        let mut s = Scripted::new(&[0.5]);
        assert!(sample_int(&mut s, 3, 4, false).is_err());
        assert!(sample_int(&mut s, 0, 1, true).is_err());
        assert!(s.calls.is_empty());
        assert_eq!(sample_int(&mut s, 0, 0, false).unwrap(), Vec::<i32>::new());
        assert_eq!(sample_int(&mut s, 3, 0, true).unwrap(), Vec::<i32>::new());
    }

    #[test]
    fn bernoulli_compares_one_uniform_per_value() {
        let mut s = Scripted::new(&[0.1, 0.6, 0.4, 0.2]);
        assert_eq!(bernoulli(&mut s, 4, &[0.5]).unwrap(), vec![1, 0, 1, 1]);
        let mut s = Scripted::new(&[0.1, 0.6, 0.4]);
        assert_eq!(
            bernoulli(&mut s, 3, &[0.0, f64::NAN, 1.0]).unwrap(),
            vec![0, NA_INT, 1]
        );
        assert_eq!(s.at, 3, "a NaN probability still consumes its draw");
        assert!(bernoulli(&mut s, 3, &[0.1, 0.2]).is_err());
    }

    #[test]
    fn weighted_sample_covers_small_walker_and_without_replacement() {
        // small replace = true (cumulative scan over descending weights)
        let mut s = Scripted::new(&[0.1, 0.5, 0.95]);
        let v = sample_int_prob(&mut s, 3, 3, true, &[1.0, 2.0, 7.0]).unwrap();
        assert_eq!(v, vec![3, 3, 1]);
        assert!(s.calls.is_empty());

        // replace = false (sequential removal, no duplicates)
        let mut s = Scripted::new(&[0.0, 0.0, 0.0]);
        let v = sample_int_prob(&mut s, 3, 3, false, &[1.0, 2.0, 7.0]).unwrap();
        assert_eq!(v, vec![3, 2, 1]);

        // Walker alias path (> 200 reasonably probable items)
        let mut s = Scripted::new(&[0.0, 0.0, 0.5, 0.99]);
        let w = vec![1.0; 201];
        let v = sample_int_prob(&mut s, 201, 2, true, &w).unwrap();
        assert_eq!(v.len(), 2);
        assert_eq!(s.calls, vec![201.0, 201.0]);

        // validation errors come before any draw
        let mut s = Scripted::new(&[0.5]);
        assert!(sample_int_prob(&mut s, 3, 0, true, &[0.0, 0.0, 0.0]).is_err());
        assert!(sample_int_prob(&mut s, 3, 1, true, &[1.0, -1.0, 2.0]).is_err());
        assert!(sample_int_prob(&mut s, 3, 1, true, &[1.0, f64::NAN, 2.0]).is_err());
        assert!(sample_int_prob(&mut s, 3, 1, true, &[1.0, f64::INFINITY, 2.0]).is_err());
        assert!(sample_int_prob(&mut s, 3, 2, false, &[0.0, 0.0, 1.0]).is_err());
        assert!(sample_int_prob(&mut s, 3, 1, true, &[1.0, 2.0]).is_err());
        assert_eq!(s.at, 0);
        assert_eq!(
            sample_int_prob(&mut s, 3, 0, true, &[1.0, 2.0, 3.0]).unwrap(),
            Vec::<i32>::new()
        );
    }

    #[test]
    fn shared_weights_draw_what_the_scan_draws() {
        let mut v = 88172645463325252u64;
        let mut unif = || {
            v ^= v << 13;
            v ^= v >> 7;
            v ^= v << 17;
            (v >> 11) as f64 / (1u64 << 53) as f64
        };
        for case in 0..300 {
            let n = 1 + case % 40;
            let ws: Vec<f64> = (0..n)
                .map(|i| {
                    if i % 7 == 3 {
                        0.0
                    } else {
                        unif().powi(1 + (case % 9) as i32)
                    }
                })
                .collect();
            let cands: Vec<usize> = (0..n).filter(|c| case % 3 == 0 || c % 2 == 0).collect();
            let sw = SharedWeights::new(&cands, &ws, false).unwrap();
            for me in 0..n {
                let mut pos: Vec<(f64, usize)> = cands
                    .iter()
                    .filter(|&&c| c != me && ws[c] > 0.0)
                    .map(|&c| (ws[c], c))
                    .collect();
                assert_eq!(sw.any(me), !pos.is_empty());
                if pos.is_empty() {
                    continue;
                }
                let total: f64 = cands.iter().filter(|&&c| c != me).map(|&c| ws[c]).sum();
                pos.sort_by(|a, b| b.0.total_cmp(&a.0));
                for _ in 0..50 {
                    let u = unif();
                    let mut cs = 0.0;
                    let hit = pos.iter().find(|p| {
                        cs += p.0 / total;
                        u <= cs
                    });
                    if let Some(got) = sw.pick(me, u) {
                        assert_eq!(got, hit.unwrap().1);
                    }
                }
            }
        }
    }
}
