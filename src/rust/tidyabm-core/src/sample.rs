//! Sampling algorithms on top of R's own generator: this module decides which draws to
//! make and how to turn them into indices, so it is testable without R (dev/adr/0002).

use std::collections::HashSet;

/// R's integer and logical NA (`NA_integer_`, `NA`): the most negative `i32`.
pub const NA_INT: i32 = i32::MIN;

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
    let mut left: Vec<i32> = (1..=n as i32).collect();
    let mut out = Vec::with_capacity(size);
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
