//! `abm_neighbours()` kernels: the network fast path's folds.
//!
//! [`nb_fold`] is the R engine's `nb_fold()` (R/network-steps.R) over the same
//! padded neighbour index: column `j` of the index holds each agent's `j`-th
//! neighbour as a 1-based row, `n + 1` where the agent has fewer. The R function
//! adds `c(x, 0)[col]` to a running sum that starts at `0`, one column at a time,
//! in plain double arithmetic (R's vectorised `+`, no long double); this does the
//! same additions in the same order, so the bits agree on every platform. A row
//! whose sum is `NA`/`NaN` makes it decline: which of the two a sum that met both
//! comes out as is down to `rowsum()`, which the R engine calls for those rows.

/// `sum()` (`mean = false`) or `mean()` of `x` over each agent's neighbours, or
/// `None` where the R engine's `nb_fold()` has to answer (some agent with
/// neighbours sums to `NA`/`NaN`, or the index is malformed). `cols` are the
/// index columns, `cnt` the neighbour counts, `na` R's `NA_real_` (read from R at
/// run time, never a Rust constant).
pub fn nb_fold(mean: bool, x: &[f64], cols: &[&[i32]], cnt: &[i32], na: f64) -> Option<Vec<f64>> {
    let n = x.len();
    if cnt.len() != n || cols.iter().any(|c| c.len() != n) {
        return None;
    }
    // c(x, 0)[k], with `k` 1-based and `n + 1` the zero pad: `k = 0` is turned
    // down by the wrap, a negative `k` by its size
    let mut pad = Vec::with_capacity(n + 1);
    pad.extend_from_slice(x);
    pad.push(0.0);
    let at = |k: i32| -> Option<f64> { pad.get((k as usize).wrapping_sub(1)).copied() };
    let mut s = vec![0.0f64; n];
    // four columns a pass, added in column order (as [`nb_fold_int()`] does)
    let mut four = cols.chunks_exact(4);
    for c in &mut four {
        let (a, b, c, d) = (&c[0][..n], &c[1][..n], &c[2][..n], &c[3][..n]);
        for (i, si) in s.iter_mut().enumerate() {
            *si = *si + at(a[i])? + at(b[i])? + at(c[i])? + at(d[i])?;
        }
    }
    for col in four.remainder() {
        for (si, &k) in s.iter_mut().zip(col.iter()) {
            *si += at(k)?;
        }
    }
    if s.iter().zip(cnt).any(|(v, &c)| v.is_nan() && c != 0) {
        return None;
    }
    if !mean {
        for (v, &c) in s.iter_mut().zip(cnt) {
            if c == 0 {
                *v = na;
            }
        }
        return Some(s);
    }
    let mut out: Vec<f64> = s.iter().zip(cnt).map(|(v, &c)| v / f64::from(c)).collect();
    // base's second pass: the mean of the residuals, where the first was finite;
    // a pad's residual is set to 0 after the subtraction, as the R code does
    let mut r = vec![0.0f64; n];
    let off = |k: i32, m: f64| {
        let d = pad[k as usize - 1] - m;
        if k as usize == n + 1 {
            0.0
        } else {
            d
        }
    };
    let mut four = cols.chunks_exact(4);
    for c in &mut four {
        let (a, b, c, d) = (&c[0][..n], &c[1][..n], &c[2][..n], &c[3][..n]);
        for (i, (ri, &m)) in r.iter_mut().zip(&out).enumerate() {
            *ri = *ri + off(a[i], m) + off(b[i], m) + off(c[i], m) + off(d[i], m);
        }
    }
    for col in four.remainder() {
        for ((ri, &k), &m) in r.iter_mut().zip(col.iter()).zip(&out) {
            *ri += off(k, m);
        }
    }
    for i in 0..n {
        if out[i].is_finite() {
            out[i] += r[i] / f64::from(cnt[i]);
        }
        if cnt[i] == 0 {
            out[i] = na;
        }
    }
    Some(out)
}

/// The R engine's `nb_fold_int()` for an integer or logical `x` (as `i32`, `NA`
/// as [`crate::sample::NA_INT`]): `Ok(sums)` with `NA` for agents without
/// neighbours, or for `mean` the sums divided by the counts as doubles (`na` for
/// none). Sums are exact (`i64`); `None` where the R engine has to answer: a
/// neighbourhood that meets `NA`, a sum outside the integer range, a bad index.
pub fn nb_fold_int(
    mean: bool,
    x: &[i32],
    cols: &[&[i32]],
    cnt: &[i32],
    na: f64,
) -> Option<Result<Vec<i32>, Vec<f64>>> {
    use crate::sample::NA_INT;
    let n = x.len();
    if cnt.len() != n || cols.iter().any(|c| c.len() != n) {
        return None;
    }
    let top = x.iter().fold(0u32, |m, v| m.max(v.unsigned_abs()));
    // no `NA` and no sum that can leave the integer range: nothing to check inside
    if u64::from(top) * cols.len() as u64 <= i32::MAX as u64 {
        let mut pad = Vec::with_capacity(n + 1);
        pad.extend_from_slice(x);
        pad.push(0);
        let mut t = vec![0i32; n];
        let at = |k: i32| pad.get((k as usize).wrapping_sub(1)).copied();
        // four columns a pass (a von Neumann grid in one, a Moore grid in two)
        let mut four = cols.chunks_exact(4);
        for c in &mut four {
            let (a, b, c, d) = (&c[0][..n], &c[1][..n], &c[2][..n], &c[3][..n]);
            for (i, ti) in t.iter_mut().enumerate() {
                *ti += at(a[i])? + at(b[i])? + at(c[i])? + at(d[i])?;
            }
        }
        for col in four.remainder() {
            for (ti, &k) in t.iter_mut().zip(col.iter()) {
                *ti += at(k)?;
            }
        }
        return Some(fold_out(mean, t.into_iter().map(i64::from), cnt, na));
    }
    let mut s = vec![0i64; n];
    for col in cols {
        for (si, &k) in s.iter_mut().zip(col.iter()) {
            let k = usize::try_from(k).ok()?;
            match k {
                _ if k >= 1 && k <= n => {
                    let v = x[k - 1];
                    if v == NA_INT {
                        return None;
                    }
                    *si += i64::from(v);
                    if si.unsigned_abs() > i32::MAX as u64 {
                        return None;
                    }
                }
                _ if k == n + 1 => {}
                _ => return None,
            }
        }
    }
    Some(fold_out(mean, s.into_iter(), cnt, na))
}

fn fold_out(
    mean: bool,
    s: impl Iterator<Item = i64>,
    cnt: &[i32],
    na: f64,
) -> Result<Vec<i32>, Vec<f64>> {
    use crate::sample::NA_INT;
    if !mean {
        return Ok(s
            .zip(cnt)
            .map(|(v, &c)| if c == 0 { NA_INT } else { v as i32 })
            .collect());
    }
    Err(s
        .zip(cnt)
        .map(|(v, &c)| if c == 0 { na } else { v as f64 / f64::from(c) })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn integer_folds_are_exact_and_decline_na() {
        let c1 = [2, 1, 4];
        let c2 = [3, 4, 4];
        let cols: [&[i32]; 2] = [&c1, &c2];
        let cnt = [2, 1, 0];
        let s = nb_fold_int(false, &[1, 0, 1], &cols, &cnt, na()).unwrap();
        assert_eq!(s, Ok(vec![1, 1, crate::sample::NA_INT]));
        let Err(m) = nb_fold_int(true, &[1, 0, 1], &cols, &cnt, na()).unwrap() else {
            panic!()
        };
        assert_eq!((m[0], m[1], m[2].to_bits()), (0.5, 1.0, na().to_bits()));
        assert!(nb_fold_int(false, &[1, crate::sample::NA_INT, 1], &cols, &cnt, na()).is_none());
        // the checked path: exact at the limit, declined past it
        let big = [1, i32::MAX - 1, 1];
        let s = nb_fold_int(false, &big, &cols, &cnt, na()).unwrap();
        assert_eq!(s, Ok(vec![i32::MAX, 1, crate::sample::NA_INT]));
        assert!(nb_fold_int(false, &[1, i32::MAX, 1], &cols, &cnt, na()).is_none());
        // five columns: one pass of four, one left over
        let five: [&[i32]; 5] = [&c1, &c2, &c1, &c2, &c1];
        let s = nb_fold_int(false, &[1, 0, 1], &five, &[5, 3, 0], na()).unwrap();
        assert_eq!(s, Ok(vec![2, 3, crate::sample::NA_INT]));
        for bad in [0, -1, 5] {
            let c = [bad, 1, 4];
            let cols: [&[i32]; 1] = [&c];
            assert!(nb_fold_int(false, &[1, 0, 1], &cols, &cnt, na()).is_none());
            assert!(nb_fold(false, &[1.0, 0.0, 1.0], &cols, &cnt, na()).is_none());
        }
    }

    fn na() -> f64 {
        f64::from_bits(0x7ff0_0000_0000_07a2)
    }

    #[test]
    fn sums_and_means_in_index_order() {
        // agents 1..3; 1 has neighbours 2, 3; 2 has 1; 3 has none (pad = 4)
        let x = [1.0, 2.0, 4.0];
        let c1 = [2, 1, 4];
        let c2 = [3, 4, 4];
        let cols: [&[i32]; 2] = [&c1, &c2];
        let cnt = [2, 1, 0];
        let s = nb_fold(false, &x, &cols, &cnt, na()).unwrap();
        assert_eq!(s[0], 6.0);
        assert_eq!(s[1], 1.0);
        assert_eq!(s[2].to_bits(), na().to_bits());
        let m = nb_fold(true, &x, &cols, &cnt, na()).unwrap();
        assert_eq!(m[0], 3.0);
        assert_eq!(m[1], 1.0);
        assert_eq!(m[2].to_bits(), na().to_bits());
    }

    #[test]
    fn declines_nan_sums_and_bad_indices() {
        let x = [f64::NAN, 2.0];
        let c1 = [2, 1];
        let cols: [&[i32]; 1] = [&c1];
        assert!(nb_fold(false, &x, &cols, &[1, 1], na()).is_none());
        let bad = [5, 1];
        let cols: [&[i32]; 1] = [&bad];
        assert!(nb_fold(false, &[1.0, 2.0], &cols, &[1, 1], na()).is_none());
    }
}
